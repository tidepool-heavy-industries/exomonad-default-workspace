{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

-- | Search an unfamiliar checkout, then compare specific files side by side.
-- Like search_text, a hit is a navigation hint. Only browse opens a citation.
module Project.CrossReferences (References, references, mentions, wireIndex, checks) where

import Tidepool.Abort (Abort, tryAs)
import Tidepool.Records (FsError)
import Control.Monad.Freer (Eff, Member)
import Data.Char (isAlphaNum)
import Data.Either (isLeft)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import qualified Project.Lenses as L
import qualified Project.Slots as S
import Tidepool.Aeson.FromJSON (FromJSON)
import Tidepool.Agent.Contract
  ( AsServerT, Call, JsonSchema, Sync, type (:-), presentWith, syncTool, raiseContextOrdered )
import Tidepool.Agent.Watch (Watches)
import Tidepool.Effects.Core (Commands)
import Tidepool.Effects.Authored (FsRead)
import qualified Tidepool.File as F

data Symbol = Symbol {symbol :: Text, within :: Maybe [Text], view :: Maybe Text} deriving Generic
instance FromJSON Symbol
instance JsonSchema Symbol

data References mode = References
  { xref :: mode :- Sync (Call Symbol (Either Text (S.Page [Text]))) } deriving Generic

references :: (Member Commands e, Member Watches e, Member FsRead e, Member Abort e)
           => (L.Lookup -> Eff e (Either Text ())) -> References (AsServerT (Eff e))
references admit = References $ presentWith (either id S.present) $ syncTool
  "Find an exact symbol across the checkout. Optional within lists up to six files to compare. Name a view to retain producer, wire or consumer. Open a hit with browse to cite it." $
  \(Symbol name files target) -> do
    let key = fromMaybe "xref" target
        label = T.take 240 (T.unwords ("xref" : name : fromMaybe [] files))
    allowed <- raiseContextOrdered (admit (L.Discovery label))
    case allowed >> select name files key of
      Left why -> pure (Left why)
      Right [] -> L.inspect (lookupSymbol name 4 key)
      Right paths -> do
        panes <- raiseContextOrdered $ mapM (tryAs @FsError . F.readSnapshot) paths
        let rows = zip paths (map (either (Left . T.pack . show) (Right . F.snapshotText)) panes)
        Right <$> S.single "inspection" key key (name:paths) (compareFiles name rows)

lookupSymbol :: Text -> Int -> Text -> Either Text L.Recipe
lookupSymbol name context key
  | mentions name name = L.searchText (L.Search ("\\b" <> name <> "\\b") Nothing Nothing (Just context) (Just key))
  | otherwise = Left "Use one identifier."

-- The joined identifier is a search seed. Only opened, verified lines count
-- as evidence. Keep this index short enough to accompany the two claims.
wireIndex :: (Member Commands e, Member Abort e, Member Watches e) => Text -> Eff e Text
wireIndex name = do
  hits <- either (pure . Left) L.execute (lookupSymbol name 0 "wire")
  let summary = either ("Lookup incomplete. " <>) id hits
  pure ("Navigation hits for " <> name <> " (verify in browse):\n" <>
    if T.length summary <= 2400 then summary else T.take 2400 summary <> "… [truncated]")

select :: Text -> Maybe [Text] -> Text -> Either Text [Text]
select name scope key
  | not (mentions name name) = Left "Use one identifier."
  | T.null (T.strip key) || T.any (== '\0') key = Left "Use a nonblank slot name."
  | Just paths <- scope, null paths || length paths > 6 = Left "Omit within or choose 1–6 files."
  | otherwise = mapM L.relative (fromMaybe [] scope)

-- Reserve each file a fair share of the page, including failed reads.
compareFiles :: Text -> [(Text, Either Text Text)] -> Text
compareFiles name rows = T.unlines (map pane rows)
  where
    budget = div S.pageBudget (max 1 (length rows)) - 1
    pane (path, outcome) = bounded (path <> "\n" <> either ("Unavailable: " <>) hits outcome)
    bounded t | T.length t <= budget = t
              | otherwise = T.take (budget - 1) t <> "…"
    hits text = case splitAt 6 (extract name text) of
      ([], _) -> "No exact identifier."
      (matches, more) -> T.unlines matches <> if null more then "" else "Further occurrences omitted."

mentions :: Text -> Text -> Bool
mentions name line = not (T.null name) && elem name (T.split (\c -> c /= '_' && not (isAlphaNum c)) line)

extract :: Text -> Text -> [Text]
extract name text = walk "" (zip [1 :: Int ..] (T.lines text))
  where
    numbered (k,row) = T.pack (show k) <> " " <> row
    walk _ [] = []
    walk anchor (row@(_,line):rest) =
      let label = numbered row
          here = if function line then label else anchor
          continue = walk here rest
          context = [here | not (T.null here), here /= label] ++ [label] ++ map numbered (take 5 rest)
      in if mentions name line then T.unlines context : continue else continue
    function line = (T.isInfixOf "fn " line && not (T.isPrefixOf "//" (T.stripStart line)))
      || (T.isInfixOf " :: " line && T.stripStart line == line)

checks :: [(Text, Bool)]
checks =
  [ ("enclosing function", any (T.isPrefixOf "1 fn read() {\n2   Get") (extract "Get" "fn read() {\n  Get(value)\n}"))
  , ("variant spelling", all (not . mentions "Get") ["GetNext", "Get_v1", "get", "noGet"])
  , ("exact match", mentions "Get_v1" "A::Get_v1()")
  , ("arbitrary checkout", select "Get" Nothing "wire" == Right [])
  , ("open world", select "Get" (Just ["./unexpected.rs"]) "detail" == Right ["unexpected.rs"])
  , ("invalid symbol", all (\x -> isLeft (select x Nothing "wire")) ["", "x|y", "A::B"])
  , ("bounds", all (\xs -> isLeft (select "Get" (Just xs) "wire")) [[], ["../x"], replicate 7 "x"])
  , ("missing file alongside a hit", all (\s -> T.isInfixOf s partial) ["Unavailable: missing", "1 Get", "No exact"])
  , ("oversized first pane leaves the second", T.length large <= S.pageBudget && T.isInfixOf "next\n1 Get" large) ]
  where
    partial = compareFiles "Get" [("a",Left "missing"), ("b",Right "Get"), ("c",Right "GetNext")]
    large = compareFiles "Get" [("first",Right ("Get " <> T.replicate S.pageBudget "x")), ("next",Right "Get")]
