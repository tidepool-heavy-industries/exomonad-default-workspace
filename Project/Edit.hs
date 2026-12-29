{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Exact edits against the latest verified file observation. A successful
-- write publishes its own next version and a preview of the proposed bytes.
module Project.Edit
  ( Input(..), Hunk(..), Write(..), Mode(..), Receipt, Failure(..)
  , editFile, writeFile, render, preview, replacementRange
  ) where

import Tidepool.Abort (Abort, tryAs)
import Prelude hiding (writeFile)
import Control.Monad.Freer (Eff, Member)
import Data.List (sort)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import qualified Project.Browse as Browse
import qualified Project.Slots as Slots
import Tidepool.Aeson (FromJSON(..), ToJSON, Result(..), Value(..), object, withText)
import Tidepool.Aeson.Schema (JsonSchema(..))
import Tidepool.Agent.Contract (ContextOrderedEffects, raiseContextOrdered)
import Tidepool.Effects.Authored (FsRead, FsWrite)
import Tidepool.Effects.Core (ContextReadWrite)
import qualified Tidepool.File as File
import Tidepool.Records (FsError)
import Tidepool.Text.Navigation (retainedLines)

data Input = Input {path :: Text, edits :: [Hunk]} deriving (Generic)
instance FromJSON Input
instance JsonSchema Input

data Hunk = Hunk {old :: Text, new :: Text} deriving (Generic)
instance FromJSON Hunk
instance JsonSchema Hunk

data Mode = Create | Replace deriving (Eq, Show)
instance FromJSON Mode where
  parseJSON = withText "write mode" $ \mode' -> case mode' of
    "create" -> Success Create
    "replace" -> Success Replace
    _ -> Error "Use mode create or replace."
instance JsonSchema Mode where
  jsonSchema _ = object [("type", String "string"), ("enum", Array [String "create", String "replace"])]

data Write = Write {path :: Text, mode :: Mode, contents :: Text} deriving (Generic)
instance FromJSON Write
instance JsonSchema Write

type Receipt = Browse.Page

data Failure = Problem Text | Conflict Text File.CommitOutcome
  deriving (Eq, Show, Generic)
instance ToJSON Failure
instance JsonSchema Failure

editFile :: (Member FsRead effects, Member Abort effects, Member FsWrite effects)
         => Input -> Eff (ContextOrderedEffects effects) (Either Failure Receipt)
editFile (Input file hunks) =
  changeExisting file (File.applyEditsWithRanges [File.Replace a b | Hunk a b <- hunks])

writeFile :: (Member FsRead effects, Member Abort effects, Member FsWrite effects)
          => Write -> Eff (ContextOrderedEffects effects) (Either Failure Receipt)
writeFile (Write file Replace proposal) =
  changeExisting file (\original -> Right (proposal, [replacementRange original proposal]))
writeFile (Write file Create proposal) = do
  pages <- Slots.open Browse.fileDomain
  committed <- raiseContextOrdered (tryAs @FsError $ File.createFile file proposal)
  finish file pages proposal [(0, T.length proposal)] committed

changeExisting :: (Member FsRead effects, Member Abort effects, Member FsWrite effects)
               => Text -> (Text -> Either File.PatchError (Text, [(Int, Int)]))
               -> Eff (ContextOrderedEffects effects) (Either Failure Receipt)
changeExisting file transform = do
  pages <- Slots.open Browse.fileDomain
  observed <- raiseContextOrdered (tryAs @FsError $ File.readSnapshot file)
  case observed of
    Left err -> pure (Left (Problem (T.pack (show err))))
    Right snapshot -> case Browse.expectedFile file (File.snapshotReference snapshot) (Slots.active pages) of
      Left problem -> pure (Left (Problem problem))
      Right expected -> case transform (File.snapshotText snapshot) of
        Left problem -> pure (Left (Problem (explain problem)))
        Right (proposal, ranges) -> do
          committed <- raiseContextOrdered (tryAs @FsError $ File.replaceFile expected proposal)
          finish file pages proposal ranges committed

explain :: File.PatchError -> Text
explain problem = case problem of
  File.EmptyPatch -> "Supply at least one edit."
  File.EmptyAnchor i -> hunk i "supply nonempty old text."
  File.MissingAnchor i -> hunk i "old text was absent."
  File.AmbiguousAnchor i -> hunk i "old text matched several locations. Include more surrounding text."
  File.ReadFailed issue -> T.pack (show issue)
  File.PathMismatch _ _ -> "Destination changed. Browse again before editing."
  File.VersionMismatch _ _ -> "Contents changed. Browse again before editing."
  where hunk i detail = "Edit " <> T.pack (show i) <> " failed, no writes. " <> detail

-- A context transaction may be refused after publication. Always preserve the
-- issued write receipt and never retry the write to repair presentation.
finish :: Member ContextReadWrite effects
       => Text -> Slots.Open -> Text -> [(Int, Int)]
       -> Either FsError File.CommitOutcome -> Eff effects (Either Failure Receipt)
finish file pages proposal ranges result = case result of
  Left problem -> pure (Left (Problem (T.pack (show problem))))
  Right conflict@File.Conflict{} -> pure (Left (Conflict file conflict))
  Right (File.Published ref publication) ->
    let note = case publication of
          File.Durable -> "Saved " <> file
          File.VisibleDurabilityUnconfirmed detail ->
            "Published " <> file <> ". Durability uncertain. Do not replay the write. " <> detail
        observation = Browse.Written file ref publication
        display = note <> "\n" <> preview proposal ranges
    in Right <$> Slots.publish pages (Slots.Entry (File.referencePath ref) observation display)

render :: Either Failure Receipt -> Text
render (Right receipt) = Slots.present receipt
render (Left (Problem detail)) = detail
render (Left (Conflict file (File.Conflict _ Nothing _))) =
  "Creation refused for " <> file <> ". Browse it before replacing."
render (Left (Conflict file _)) = "Conflict in " <> file <> ". Nothing written. Browse again."

-- For a whole-file replacement, treat the region between the shared prefix
-- and suffix as one hunk. Work with character offsets throughout.
replacementRange :: Text -> Text -> (Int, Int)
replacementRange before after = (start, T.length after - common oldTail newTail)
  where
    start = common before after
    oldTail = T.reverse (T.drop start before)
    newTail = T.reverse (T.drop start after)
    common a b = case T.commonPrefixes a b of
      Nothing -> 0
      Just (prefix, _, _) -> T.length prefix

-- Merge adjacent six-line context windows in the final file. The model can
-- recover larger hunks with browse, including the middle of an elided write.
preview :: Text -> [(Int, Int)] -> Text
preview source ranges
  | T.null source = "(empty file)\n"
  | otherwise = T.intercalate "…\n" (map showWindow windows)
  where
    rows = retainedLines source
    total = length rows
    line n = min total (1 + T.count "\n" (T.take n source))
    window (a, b) = (max 1 (line a - 6), min total (line (max a (b - 1)) + 6))
    windows = foldr merge [] (sort (map window ranges))
    merge (a, b) ((c, d) : rest) | c <= b + 1 = (a, max b d) : rest
    merge pair rest = pair : rest
    share = 8192 `div` max 1 (length windows)
    showWindow (a, b) =
      let selected = take (b - a + 1) (drop (a - 1) rows)
          numbered = T.concat (zipWith (\n row -> T.pack (show n) <> " " <> row) [a ..] selected)
          body = numbered <> (if "\n" `T.isSuffixOf` numbered then "" else "\n")
          side = share `div` 2
      in if T.length body <= share then body
         else T.take side body <> "\n… preview shortened, use browse …\n" <> T.takeEnd side body
