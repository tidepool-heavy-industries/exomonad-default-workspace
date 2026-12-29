{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

-- | All ranges in a batch share a slot. Each entry carries its independently
-- verified resolved file and content version, including after a partial trim.
module Project.Browse
  ( Request(..), Range(..), Input(..), Page, Observation(..)
  , resolve, selectPage, readPage, fileDomain, expectedFile, batchBudget
  ) where

import Tidepool.Abort (Abort, tryAs)
import Tidepool.Records (FsError)
import Control.Monad.Freer (Eff, Member)
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty(..))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import qualified Project.Slots as Slots
import Tidepool.Aeson.FromJSON (FromJSON)
import Tidepool.Aeson.Value (ToJSON)
import Tidepool.Agent.Contract (ContextOrderedEffects, JsonSchema, raiseContextOrdered)
import Tidepool.Effects.Authored (FsRead)
import qualified Tidepool.File as File
import qualified Tidepool.Text.Navigation as Navigation

data Request = Request
  { path :: Text, slot :: Maybe Text, firstLine :: Maybe Int, lastLine :: Maybe Int
  , also :: Maybe [Range] }
  deriving (Generic)
instance FromJSON Request
instance JsonSchema Request

data Range = Range { path :: Text, firstLine :: Maybe Int, lastLine :: Maybe Int }
  deriving (Generic)
instance FromJSON Range
instance JsonSchema Range

data Input = Input { slot :: Text, path :: Text, firstLine :: Int, lastLine :: Int }
  deriving (Eq, Show, Generic)
instance FromJSON Input
instance ToJSON Input
instance JsonSchema Input

resolve :: Request -> Either Text Input
resolve (Request file requested first end _) =
  resolveRange (fromMaybe "source" requested) (Range file first end)

resolveRange :: Text -> Range -> Either Text Input
resolveRange name (Range file first end)
  | T.null file || file == "-" = Left "Supply a file path."
  | T.null (T.strip name) = Left "Supply a nonblank slot or omit it."
  | start < 1 = Left "firstLine must be positive."
  | otherwise = case end of
      Just n | n < start -> Left "lastLine must be at least firstLine."
             | otherwise -> Right (Input name file start n)
      Nothing | start > maxBound - offset -> Left "Supply lastLine explicitly for this starting line."
              | otherwise -> Right (Input name file start (start + offset))
  where
    start = fromMaybe 1 first
    offset = 240 - 1

data Observation = Read Input File.FileReference | Written Text File.FileReference File.Publication
  deriving (Eq, Show, Generic)
instance FromJSON Observation
instance ToJSON Observation
instance JsonSchema Observation

type Page = Slots.Page Observation

fileDomain :: Text
fileDomain = "file"

-- An exact spelling must still resolve to its original destination. A fresh
-- alias can use another spelling's observation of that same destination.
-- Always require the newest observed version, including published writes.
expectedFile :: Text -> File.FileReference -> [Slots.Entry Observation] -> Either Text File.FileReference
expectedFile file actual prior = do
  let observations = [pair | entry <- reverse prior, let pair = identify (Slots.payload entry)
                     , Slots.resource entry == File.referencePath (snd pair)]
      same = (== File.referencePath actual) . File.referencePath
  case lookup file observations of
    Just old | not (same old) -> Left "Destination changed. Browse again before editing."
    _ -> case filter same (map snd observations) of
      [] -> Left ("Browse " <> file <> " before replacing its contents.")
      ref:_ | ref /= actual -> Left "Contents changed. Browse again before editing."
            | otherwise -> Right ref
  where
    identify (Read (Input _ path' _ _) ref) = (path', ref)
    identify (Written path' ref _) = (path', ref)

number :: Int -> Text
number = T.pack . show

location :: Input -> Text
location (Input _ file start end) = file <> ":" <> number start <> "-" <> number end

-- Reserve each header and at least one numbered line before any file read.
-- Charge any continuation notices to the same combined budget.
batchBudget :: [Input] -> Either Text Int
batchBudget [] = Left "Request a source page."
batchBudget ranges
  | share < 3 = Left overBudget
  | otherwise = Right share
  where
    reserve p@(Input name _ _ end) = T.length (location p <> " [" <> name <> "]\n")
      + T.length (continued (if end == maxBound then end else end + 1))
    share = (Slots.pageBudget - sum (map reserve ranges)) `div` length ranges

overBudget :: Text
overBudget = "Batch exceeds " <> number Slots.pageBudget <> " characters. Request fewer ranges."

continued :: Int -> Text
continued n = "More available from firstLine " <> number n <> ".\n"

selectPage :: Int -> Input -> File.FileReference -> Text -> Either Text (Slots.Entry Observation)
selectPage budget (Input name file start end) reference body
  | T.null body && start == 1 =
      Right (entry (Input name file 1 1) (file <> " (empty) [" <> name <> "]\n"))
  | otherwise = case drop (start - 1) (Navigation.retainedLines body) of
      [] -> Left (file <> ": No lines at that range.")
      rows -> collect budget start [] rows
  where
    entry chosen = Slots.Entry (File.referencePath reference) (Read chosen reference)
    collect _ n acc [] = done (n - 1) acc ""
    collect remaining n acc (line : rest)
      | cost > remaining && null acc = Left (file <> ": Line " <> number n
          <> " exceeds its " <> number budget <> "-character share. Request fewer pages or use a focused command.")
      | cost > remaining = done (n - 1) acc (continued n)
      | n == end = done n (shown : acc) (if null rest then "" else continued (n + 1))
      | otherwise = collect (remaining - cost) (n + 1) (shown : acc) rest
      where
        shown = number n <> " " <> line <> (if "\n" `T.isSuffixOf` line then "" else "\n")
        cost = T.length shown
    done lastShown acc more =
      let chosen = Input name file start lastShown
          header = location chosen <> " [" <> name <> "]\n"
      in Right (entry chosen (header <> T.concat (reverse acc) <> more))

-- Capture the complete batch before replacing anything. Repeated ranges
-- of one path share a single snapshot.
readPage :: (Member FsRead effects, Member Abort effects)
         => Request -> Eff (ContextOrderedEffects effects) (Either Text Page)
readPage request@(Request _ _ _ _ extra) =
  case resolve request >>= selections of
    Left problem -> pure (Left problem)
    Right (name, ranges, budget) -> do
      let files = nub [file | Input _ file _ _ <- ranges]
      snapshots <- raiseContextOrdered $ mapM (tryAs @FsError . File.readSnapshot) files
      let captured = zip files snapshots
          select p@(Input _ file _ _) = case lookup file captured of
            Just (Right snapshot) -> selectPage budget p (File.snapshotReference snapshot) (File.snapshotText snapshot)
            Just (Left err) -> Left (file <> ": " <> T.pack (show err))
            Nothing -> Left ("Missing observation for " <> file)
      case mapM select ranges of
        Left problem -> pure (Left problem)
        Right [] -> pure (Left "Request a source page.")
        Right (first : rest) -> Right <$> Slots.batch fileDomain name (first :| rest)
  where
    selections first@(Input name _ _ _) = do
      ranges <- (first :) <$> mapM (resolveRange name) (fromMaybe [] extra)
      budget <- batchBudget ranges
      pure (name, ranges, budget)
