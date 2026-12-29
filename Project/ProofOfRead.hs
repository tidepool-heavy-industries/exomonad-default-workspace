{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A citation records an exact source line that was open at submission.
-- The request owner binds the returned evidence to the submitted checkout.
module Project.ProofOfRead
  ( Citation, cite, citePair, path, number, source, reference, checks ) where

import Tidepool.Abort (Abort, tryAs)
import Tidepool.Records (FsError)
import Control.Monad.Freer (Eff, Member)
import Data.Either (isLeft)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Project.Browse as B
import qualified Project.Slots as S
import Tidepool.Effects.Authored (FsRead)
import Tidepool.Effects.Core (ContextReadWrite)
import qualified Tidepool.File as F

-- No public constructor, writable record fields or JSON decoder. In particular
-- a recalled FileReference alone cannot establish that a line is still open.
data Citation = Citation Text Int Text F.FileReference deriving Eq

path :: Citation -> Text
path (Citation file _ _ _) = file

number :: Citation -> Int
number (Citation _ n _ _) = n

source :: Citation -> Text
source (Citation _ _ row _) = row

reference :: Citation -> F.FileReference
reference (Citation _ _ _ ref) = ref

instance Show Citation where
  show (Citation file n row _) = T.unpack file ++ ":" ++ show n ++ " " ++ show preview
    where preview | T.length row > 240 = T.take 239 row <> "…"
                  | otherwise = row

type Result = Either Text Citation

cite :: (Member FsRead e, Member Abort e, Member ContextReadWrite e) => Text -> Int -> Eff e Result
cite file n = do
  pages <- S.open B.fileDomain
  reader <- open (S.active pages) file
  pure (reader n)

-- Both locations use one view of the actor's slots. Reuse the observation
-- when a declaration and its caller live in the same file.
citePair :: (Member FsRead e, Member Abort e, Member ContextReadWrite e)
         => (Text, Int) -> (Text, Int) -> Eff e (Result, Result)
citePair (a,i) (b,j) = do
  pages <- S.active <$> S.open B.fileDomain
  left <- open pages a
  right <- if a == b then pure left else open pages b
  pure (left i, right j)

open :: (Member FsRead e, Member Abort e) => [S.Entry B.Observation] -> Text -> Eff e (Int -> Result)
open pages file = case readsFor file pages of
  [] -> pure (const (Left (missing file)))
  views -> do
    snapshot <- tryAs @FsError $ F.readSnapshot file
    pure $ case snapshot of
      Left problem -> const (Left (T.pack (show problem)))
      Right actual -> verify file views actual

type View = (B.Input, F.FileReference, Text)

readsFor :: Text -> [S.Entry B.Observation] -> [View]
readsFor file pages =
  [(input, ref, display) | S.Entry key (B.Read input@(B.Input _ name _ _) ref) display <- pages
                        , name == file, key == F.referencePath ref]

missing :: Text -> Text
missing file = "Open " <> file <> " at the cited line with browse."

verify :: Text -> [View] -> F.FileSnapshot -> Int -> Result
verify file views actual n
  | null covering = Left (missing file)
  | null fresh = Left ("The source changed. Browse " <> file <> " again.")
  | row : _ <- drop (n - 1) (T.lines body), not (T.null (T.strip row)) =
      if any visible fresh
        then Right (Citation file n row ref)
        else Left (missing file)
  | otherwise = Left "Cite a nonblank source line."
  where
    ref = F.snapshotReference actual
    body = F.snapshotText actual
    covering = [(input, version, shown) | (input@(B.Input _ _ first lastShown), version, shown) <- views
                                           , 0 < first, first <= n, n <= lastShown]
    fresh = [(input, shown) | (input, version, shown) <- covering, version == ref]
    -- Re-render the actual displayed range. A lens can label a page, but a
    -- shortened display cannot stand in for all the lines in its payload.
    visible (input, shown) = case B.selectPage S.pageBudget input ref body of
      Right expected -> S.payload expected == B.Read input ref && S.shown expected `T.isSuffixOf` shown
      Left _ -> False

-- Use two observed versions of the recipe file. Even the unchanged line
-- must be read again if an edit elsewhere changed the file identity.
checks :: F.FileSnapshot -> F.FileSnapshot -> [(Text, Bool)]
checks original changed =
  [ ("paired label preserves verbatim line", fmap source (at 2) == Right "  λ")
  , ("original file identity", fmap reference (at 2) == Right ref)
  , ("out of range", all (isLeft . at) [-1, 0, 1, 4])
  , ("blank line", isLeft (at 3))
  , ("stale open page", isLeft (verify file views changed 2))
  , ("absent or retired page", isLeft (verify file [] original 2))
  , ("other file", null (readsFor "other" [entry]))
  , ("wrong resource", null (readsFor file [entry {S.resource = "other"}]))
  , ("publication preview", null (readsFor file [entry {S.payload = B.Written file ref F.Durable}]))
  , ("clipped presentation", isLeft (verify file (readsFor file [entry {S.shown = "short"}]) original 2))
  , ("fresh detail beside stale range", fmap source (verify file (views ++ new) changed 2) == Right "  λ")
  ]
  where
    file = "sample"
    ref = F.snapshotReference original
    page snapshot = case B.selectPage 512 (B.Input "pair" file 2 3) (F.snapshotReference snapshot) (F.snapshotText snapshot) of
      Left _ -> error "missing recipe source"
      Right item -> item { S.shown = "ownerLine in " <> S.shown item }
    entry = page original
    views = readsFor file [entry]
    new = readsFor file [page changed]
    at = verify file views original
