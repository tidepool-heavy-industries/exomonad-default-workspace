{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- The worker points into an open, versioned view. The tool obtains the
-- actual source for the citation and the parent verifies the reply checkout.
module Project.Variants
  ( ChangedContract (..), contractBrief, prepareSweep, SiblingSite (..), Assignment (..)
  , Classification (..), Decision (..), VariantReport (..)
  , Selection, paired, Refusal (..), submit, speculate, checks ) where

import Tidepool.Abort (Abort, tryAs)
import Tidepool.Records (FsError)
import Control.Monad.Freer (Eff, Member)
import Data.Char (isAlphaNum)
import Data.List (findIndex, nub)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import qualified Project.Browse as B
import Project.Inspect (settle)
import Project.ProofOfRead (Citation, citePair)
import Project.Sandbox (validOid)
import qualified Project.Slots as S
import Tidepool.Aeson.FromJSON (FromJSON (..), Result (..), fromJSON, withText)
import Tidepool.Aeson.Value (ToJSON, Value, object, (.=))
import Tidepool.Agent.Contract (JsonSchema (..), ContextOrderedEffects, raiseContextOrdered)
import Tidepool.Agent.Reply (Replies, RequestScope (..), currentRequest)
import Tidepool.Effects.Authored (FsRead)
import Tidepool.Effects.Core (ContextReadWrite)
import qualified Tidepool.File as F
import Tidepool.Inspection.Display (WorkbenchDisplay (..))

data ChangedContract = ChangedContract
  { owner :: Text, anchorLine :: Int, changedBy :: Text
  , rule :: Text, preconditions :: [Text] } deriving (Eq, Show, Generic)
instance FromJSON ChangedContract
instance JsonSchema ChangedContract

-- A fresh reader needs both the conditional rule and the premises the
-- operator supplied for this checkout.
contractBrief :: ChangedContract -> Text
contractBrief basis = T.unlines $
  ("Rule in " <> owner basis <> " — " <> rule basis) :
  map ("Assume " <>) (preconditions basis)

data SiblingSite = SiblingSite
  { path :: Text, revision :: Text, target :: Text } deriving (Eq, Show, Generic)
instance FromJSON SiblingSite
instance JsonSchema SiblingSite

prepareSweep :: ChangedContract -> [SiblingSite] -> Either Text (ChangedContract, [SiblingSite])
prepareSweep contract proposed
  | null sites || length sites > 6 || length (nub sites) /= length sites =
      Left "Select 1–6 distinct siblings for one seven-actor wave."
  | anchorLine basis < 1 || any (T.null . T.strip) (owner basis : rule basis : map target sites) =
      Left "Supply the owner file, a positive anchorLine, the rule and each target name."
  | not (all validOid (changedBy basis : map revision sites)) =
      Left "Every revision must be a full commit id."
  | otherwise = Right (basis, sites)
  where
    -- Git emits lowercase IDs. Use that spelling for identity, dispatch and settlement.
    basis = contract { changedBy = T.toLower (changedBy contract) }
    sites = [s { revision = T.toLower (revision s) } | s <- proposed]

data Assignment = Assignment ChangedContract SiblingSite deriving (Eq, Show)

data Selection = Selection { ownerStart :: Maybe Int, siblingStart :: Maybe Int }
  deriving Generic
instance FromJSON Selection
instance JsonSchema Selection

-- Keep the pair together. Navigation is a hint. The issued versions and
-- actual visible line ranges below determine which citations can settle.
paired :: (Member FsRead e, Member Abort e) => ChangedContract -> SiblingSite -> Selection
       -> Eff (ContextOrderedEffects e) (Either Text B.Page)
paired basis site (Selection left right) = do
  found <- case right of
    Just n -> pure (Right n)
    Nothing -> do
      source <- raiseContextOrdered (tryAs @FsError $ F.readSnapshot (path site))
      pure $ case source of
        Left err -> Left (T.pack (show err))
        Right src -> locate (target site) (F.snapshotText src)
  case found of
    Left err -> pure (Left err)
    Right lineNo -> do
      let first = maybe (max 1 (anchorLine basis - 16)) id left
          name = pairSlot (Selection left right)
      page <- B.readPage $ B.Request (owner basis) (Just name) (Just first) (Just (through first))
        (Just [B.Range (path site) (Just lineNo) (Just (through lineNo))])
      pure (labelled <$> page)
  where
    -- Keep the two definitions open while a reader follows a reference.
    -- Each 80-line slice covers the nearby branch and its enclosing signature.
    through start | start > maxBound - 79 = maxBound
                  | otherwise = start + 79
    labelled page = case S.entries page of
      [a,b] -> page { S.entries = [tag "ownerLine" a, tag "siblingLine" b] }
      _ -> page
    tag label entry = entry { S.shown = label <> " in " <> S.shown entry }

pairSlot :: Selection -> Text
pairSlot (Selection Nothing Nothing) = "pair"
pairSlot _ = "detail"

-- Prefer declarations to earlier calls and comments. These are navigation
-- hints only. A caller can always open a specific line with siblingStart.
locate :: Text -> Text -> Either Text Int
locate symbol text
  | T.null symbol = Left "Supply a target name."
  | Just i <- findIndex declaration rows = Right (i + 1)
  | Just i <- findIndex (elem symbol . T.split (not . nameChar)) rows = Right (max 1 (i - 10))
  | otherwise = Left "No matching identifier. Supply siblingStart after inspecting the history."
  where
    rows = T.lines text
    nameChar c = isAlphaNum c || c == '_' || c == '\'' || c == '$'
    -- Keep operators together so an equality test cannot look like a binding.
    operator c = c `elem` ("=:<>!/-" :: String)
    tokens = filter (not . T.null) . map T.strip . T.groupBy
      (\a b -> nameChar a && nameChar b || operator a && operator b)
    declaration row = symbol `T.isInfixOf` row &&
      case break (== symbol) (tokens row) of
        (_, []) -> False
        ([], _ : rest) -> case rest of
          "::" : _ -> True
          _ -> equation rest
        (before, _ : after) -> case modifiers before of
          [k] | k `elem` ["fn", "def", "function", "func"] -> callable after
              | k `elem` ["const", "let", "var", "type", "interface", "class", "enum"] -> True
          "func" : "(" : receiver -> ")" `elem` receiver && callable after
          _ -> typed before && (callable after || take 1 after `elem` [[";"], ["="]])
    -- A keyword argument such as test(mode=True) is inside an open
    -- parenthesis. Only accept an equals sign after complete patterns.
    equation ("=":_) = True
    equation ("(":rest) = case dropWhile (\t -> t /= ")" && t /= "=") rest of
      ")":more -> equation more
      _ -> False
    equation (word:rest) = T.all nameChar word && equation rest
    equation [] = False
    callable (t:_) = t `elem` ["(", "[", "<"]
    callable [] = False
    modifiers ("pub":"(":rest) = modifiers (drop 1 (dropWhile (/= ")") rest))
    modifiers (q:rest) | q `elem` ["pub", "async", "unsafe", "const", "export", "default", "declare"]
                         && not (null rest) = modifiers rest
    modifiers prefix = prefix
    typed (t:rest) = t `notElem` ["return", "await", "throw", "new", "if", "while", "case"]
      && T.all nameChar t && all (\w -> w == "*" || T.all nameChar w) rest
    typed [] = False

data Classification = Consistent | MismatchedAssumption | Unrelated deriving (Eq, Show)
instance FromJSON Classification where
  parseJSON = withText "classification" $ \name -> case name of
    "Consistent" -> Success Consistent
    "MismatchedAssumption" -> Success MismatchedAssumption
    "Unrelated" -> Success Unrelated
    _ -> Error "Classify as Consistent, MismatchedAssumption or Unrelated."
instance JsonSchema Classification where
  jsonSchema _ = object ["type" .= ("string" :: Text), "enum" .= map (T.pack . show)
                         [Consistent, MismatchedAssumption, Unrelated]]

data Decision = Decision
  { classification :: Classification, ownerLine :: Int, siblingLine :: Int, reason :: Text }
  deriving Generic
instance FromJSON Decision
instance JsonSchema Decision

data VariantReport = VariantReport SiblingSite Classification Citation Citation Text deriving (Eq, Show)
instance WorkbenchDisplay VariantReport where
  workbenchDisplay report = (T.pack (show report), False)

data Refusal = Refusal { explanation :: Text, historyWithoutSource :: Bool } deriving Generic
instance ToJSON Refusal
instance FromJSON Refusal
instance JsonSchema Refusal

speculate :: Value -> Maybe Text
speculate value = case fromJSON value of
  Success (Refusal _ True) -> Just "history_without_source"
  _ -> Nothing

submit :: (Member FsRead e, Member Abort e, Member ContextReadWrite e, Member Replies e) => Decision -> Eff e Refusal
submit (Decision kind left right why) = do
  active <- currentRequest @Assignment @VariantReport
  case active of
    RequestActive _ (Assignment basis site) | not (T.null (T.strip why)) -> do
      (producer, consumer) <- citePair (owner basis, left) (path site, right)
      case (producer, consumer) of
        (_, Left missing) -> do
          views <- S.active @[Text] <$> S.open "inspection"
          pure (Refusal missing (any ((== "git_history") . S.resource) views))
        (Left missing, _) -> pure (Refusal missing False)
        (Right a, Right b) -> do
          issue <- settle (pure active) (const (Right (VariantReport site kind a b why)))
          pure (Refusal issue False)
    RequestActive _ _ -> pure (Refusal "Explain what the two citations establish." False)
    RequestUnavailable issue -> pure (Refusal (T.pack (show issue)) False)

checks :: [(Text, Bool)]
checks =
  [ ("canonical revisions", prepareSweep basis [site] ==
       Right (basis {changedBy = lower}, [site {revision = lower}]))
  , ("one scout per revision and site", refused (prepareSweep basis [site,site {revision = lower}]))
  , ("malformed revision", refused (prepareSweep basis [site {revision = "HEAD"}]))
  , ("hand off every premise", T.lines (contractBrief (ChangedContract "owner" 1 "id" "if present" ["present","loaded"])) ==
      ["Rule in owner — if present","Assume present","Assume loaded"])
  , ("definition pair survives detail", all ((/= pairSlot (Selection Nothing Nothing)) . pairSlot)
      [Selection (Just 1) Nothing, Selection Nothing (Just 1), Selection (Just 1) (Just 1)])
  , ("prefer definition", locate "test" "test()\ntest_case()\nfn test() {}" == Right 3)
  , ("exact identifier", either (const True) (const False) (locate "test" "test_case()"))
  , ("Rust visibility and generics", prefers "pub(crate) async fn test<T>(input: T) -> T {")
  , ("Python coroutine", prefers "    async def test(x):")
  , ("Go receiver", prefers "func (r *Reader) test(x int) bool {")
  , ("Go function", prefers "func test(y []byte) error {")
  , ("Haskell signature", prefers "test :: Bool")
  , ("Haskell equation", prefers "test x = x")
  , ("Haskell binding", prefers "test = True")
  , ("C pointer return", prefers "static const char *test(void) {")
  , ("C declaration", prefers "extern int test;")
  , ("TypeScript function", prefers "export async function test<T>(arg: T) {")
  , ("TypeScript binding", prefers "export const test: Predicate = x => x;")
  , ("TypeScript type", prefers "export interface test {")
  , ("single-letter function", locate "f" "f()\nfn f() {}" == Right 2)
  , ("identifier fallback", locate "test" "call(test)" == Right 1)
  , ("Haskell pattern", prefers "test (Just x) = x")
  , ("empty symbol", refused (locate "" "fn test() {"))
  , ("history-only notice", speculate (object ["explanation" .= ("read" :: Text), "historyWithoutSource" .= True])
      == Just "history_without_source")
  , ("no notice on ordinary refusal", speculate (object ["explanation" .= ("read" :: Text), "historyWithoutSource" .= False]) == Nothing) ]
  where
    lower = T.replicate 20 "a7"
    basis = ChangedContract "owner" 1 (T.toUpper lower) "rule" []
    site = SiblingSite "file" (T.toUpper lower) "binding"
    prefers definition = locate "test" (T.unlines
      [ "// pub fn test()", "# def test():", "-- test :: Bool", "test_case()"
      , "return test();", "x = test(y)", "test == x", "test(mode=True)"
      , "test.value = x", definition ]) == Right 10
    refused (Left _) = True
    refused _ = False
