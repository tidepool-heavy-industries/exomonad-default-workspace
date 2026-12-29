{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

-- | One CAS file per investigation, independent of the lifetime of its
-- controller. Only observations cross the restart boundary.
module Project.InvestigationsStore
  ( Mode (..), Phase (..), Cleanup (..), Stage (..), Assignment (..)
  , Snapshot (..), Finding (..), Command (..), Output (..), Exit (..)
  , Failure (..), Publication, Recovery (..), create, checkpoint, saved, recover
  , startup, recoveryReminder, reminder, summary, DiscardIssue (..), discardSaved
  , active, interrupt, tombstone, validKey, decodeSnapshot, document
  ) where

import Tidepool.Abort (Abort, tryAs)
import Control.Monad.Freer (Eff, Member)
import Data.List (partition)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Tidepool.Aeson (FromJSON, ToJSON, Value, eitherDecode, fromJSON, resultToEither, toJSON)
import Tidepool.Aeson.Value (encodeValue)
import Tidepool.Effects.Core (FsRead, FsWrite, listDirectory)
import qualified Tidepool.File as File
import Tidepool.Inspection.Display (Display (..))
import Tidepool.Records (FsError (..))

data Mode = Quiet | Normal | Live deriving (Eq, Show, Generic, ToJSON, FromJSON)

data Phase = Running | Stopping | Completed | Blocked | Stopped | Interrupted | Discarded
  deriving (Eq, Show, Generic, ToJSON, FromJSON)

-- A terminal outcome alone does not establish that resources were released.
data Cleanup = Pending | Released | Incomplete [Text]
  deriving (Eq, Show, Generic, ToJSON, FromJSON)

data Stage = Queued | Working | Answered | Cancelled | Skipped | Failed | Ended
  deriving (Eq, Show, Generic, ToJSON, FromJSON)

data Assignment = Assignment
  { question :: Text, revision :: Maybe Text, worker :: Maybe (Int, Int)
  , request :: Maybe Int, stage :: Stage }
  deriving (Eq, Show, Generic, ToJSON, FromJSON)

data Finding = Finding
  { foundBy :: (Int, Int), foundOn :: Int, statement :: Text, evidence :: Value }
  deriving (Eq, Show, Generic, ToJSON, FromJSON)

data Exit = Exited Int | Signalled Int | OutOfMemory Int | CommandCancelled
          | CommandFailed Text | CommandUnconfirmed Text
  deriving (Eq, Show, Generic, ToJSON, FromJSON)

-- A retained excerpt has an explicit completeness flag. Refused reads
-- remain distinct from empty, complete streams.
data Output = Output { excerpt :: Text, completeOutput :: Bool } | Unavailable Text
  deriving (Eq, Show, Generic, ToJSON, FromJSON)

data Command = Command
  { jobId :: Text, exit :: Maybe Exit, stdout :: Maybe Output, stderr :: Maybe Output }
  deriving (Eq, Show, Generic, ToJSON, FromJSON)

data Snapshot = Snapshot
  { key :: Text, mode :: Mode, phase :: Phase, cleanup :: Cleanup
  , assignments :: [Assignment], findings :: [Finding], command :: Maybe Command
  , blockers :: [Text] }
  deriving (Eq, Show, Generic, ToJSON, FromJSON)

data Format = Format { version :: Int, investigation :: Snapshot }
  deriving (Generic, ToJSON, FromJSON)

data Failure
  = InvalidKey Text | Storage FsError | Stale File.CommitOutcome
  | DurabilityUnknown File.FileReference Text | InvalidSnapshot Text
  deriving (Eq, Show)

type Publication = Either Failure File.FileReference

data Recovery = Saved Snapshot | Unreadable Text Failure | NotUpdated Snapshot Failure
  deriving (Eq, Show)

data DiscardIssue = StillActive | SnapshotChanged | CannotDiscard Failure
  deriving (Eq, Show)

instance Display Snapshot where displayTree = displayTree . summary
instance Display Finding where displayTree = displayTree . statement
instance Display Recovery where
  displayTree (Saved snap) = displayTree snap
  displayTree issue = displayTree (T.pack (show issue))
instance Display Failure where displayTree = displayTree . T.pack . show
instance Display DiscardIssue where displayTree = displayTree . T.pack . show

directory :: Text
directory = ".exomonad/state/investigations"

-- ASCII keeps the basename within NAME_MAX including the .json suffix.
validKey :: Text -> Bool
validKey name = not (T.null name) && T.length name <= 250 && T.all safe name
  where
    safe c = c >= 'a' && c <= 'z' || c >= 'A' && c <= 'Z'
          || c >= '0' && c <= '9' || c == '-' || c == '_'

path :: Text -> Text
path name = directory <> "/" <> name <> ".json"

active :: Snapshot -> Bool
active snap = phase snap `elem` [Running, Stopping]

interrupt :: Snapshot -> Snapshot
interrupt snap
  | active snap = snap { phase = Interrupted, assignments = map end (assignments snap)
                        , cleanup = Incomplete (existing <> ["Run ended. Resource release unconfirmed."]) }
  | otherwise = snap
  where
    end a | stage a `elem` [Queued, Working] = a { stage = Ended }
          | otherwise = a
    existing = case cleanup snap of Incomplete xs -> xs; _ -> []

tombstone :: Snapshot -> Snapshot
tombstone snap = snap { phase = Discarded, assignments = [], findings = []
                      , command = Nothing, blockers = [] }

document :: Snapshot -> Value
document = toJSON . Format 1

decodeSnapshot :: Text -> Value -> Either Failure Snapshot
decodeSnapshot name value = do
  Format v snap <- either (Left . InvalidSnapshot) Right (resultToEither (fromJSON value))
  if v /= 1 then Left (InvalidSnapshot "Unsupported investigation format.")
  else if not (validKey name) || name /= key snap then Left (InvalidSnapshot "Mismatched key.")
  else if command snap /= Nothing && not (null (assignments snap))
    then Left (InvalidSnapshot "A command cannot also own worker assignments.")
  else if phase snap == Discarded && snap /= tombstone snap
    then Left (InvalidSnapshot "Discarded investigation still contains results.")
  else if not (active snap) && (cleanup snap == Pending || any live (assignments snap))
    then Left (InvalidSnapshot "Terminal investigation still reports active work.")
  else if active snap && cleanup snap == Released
    then Left (InvalidSnapshot "Active investigation reports released resources.")
  else if any (not . belongsTo snap) (findings snap)
    then Left (InvalidSnapshot "Finding has no matching worker request.")
  else Right snap
  where
    live a = stage a == Queued || stage a == Working
    belongsTo snap f = any (\a -> worker a == Just (foundBy f) && request a == Just (foundOn f))
      (assignments snap)

publication :: Either FsError File.CommitOutcome -> Publication
publication result = case result of
  Left problem -> Left (Storage problem)
  Right conflict@File.Conflict {} -> Left (Stale conflict)
  Right (File.Published ref File.Durable) -> Right ref
  Right (File.Published ref (File.VisibleDurabilityUnconfirmed why)) ->
    Left (DurabilityUnknown ref why)

create :: (Member FsWrite e, Member Abort e) => Snapshot -> Eff e Publication
create snap
  | not (validKey (key snap)) = pure (Left (InvalidKey (key snap)))
  | otherwise = publication <$> (tryAs @FsError $ File.createFile (path (key snap)) (encodeValue (document snap)))

checkpoint :: (Member FsWrite e, Member Abort e) => File.FileReference -> Snapshot -> Eff e Publication
checkpoint ref snap = publication <$> (tryAs @FsError $ File.replaceFile ref (encodeValue (document snap)))

-- | Read the last published state without touching the active controller.
saved :: (Member FsRead e, Member Abort e) => Eff e [Recovery]
saved = map snd <$> readSnapshots (\_ -> pure . Saved)

-- | Only the sole owner at fresh startup or authenticated recovery can decide
-- that the previous controllers have ended. Reload and status use 'saved'.
recover :: (Member FsRead e, Member Abort e, Member FsWrite e) => Eff e [Recovery]
recover = map snd <$> readSnapshots reconcile

reconcile :: (Member FsWrite e, Member Abort e) => File.FileReference -> Snapshot -> Eff e Recovery
reconcile ref snap
  | not (active snap) = pure (Saved snap)
  | otherwise = do
      let ended = interrupt snap
      result <- checkpoint ref ended
      pure (either (NotUpdated ended) (const (Saved ended)) result)

-- The prior phase comes from the exact version used for the conditional write.
readSnapshots :: (Member FsRead e, Member Abort e)
              => (File.FileReference -> Snapshot -> Eff e Recovery)
              -> Eff e [(Maybe Phase, Recovery)]
readSnapshots inspect = do
  names <- listDirectory directory
  case names of
    Left (FsNotFound _) -> pure []
    Left issue -> pure [(Nothing, Unreadable directory (Storage issue))]
    Right files -> mapM readOne [name | file <- files, Just name <- [T.stripSuffix ".json" file]]
  where
    readOne name = readEntry name >>= either
      (\issue -> pure (Nothing, Unreadable name issue))
      (\(ref, snap) -> (,) (Just (phase snap)) <$> inspect ref snap)

-- | A one-shot tail note for an existing conversation. No question, finding
-- body, file diagnostic or untrusted path is interpolated into a reminder.
recoveryReminder :: (Member FsRead e, Member Abort e, Member FsWrite e) => Eff e (Maybe Text)
recoveryReminder = reminder <$> readSnapshots reconcile

reminder :: [(Maybe Phase, Recovery)] -> Maybe Text
reminder records = case messages of
  [] -> Nothing
  _ -> Just (fit 0 messages <> footer)
  where
    (recent, earlier) = partition (\(p, _) -> p == Just Running || p == Just Stopping) records
    messages = [(line, record) | (before, record) <- recent <> earlier, Just line <- [describe before record]]
    interrupted (Saved snap) = phase snap == Interrupted
    interrupted _ = False
    unconfirmed (NotUpdated _ _) = True
    unconfirmed _ = False
    describe _ (Unreadable name _) = Just (safe name <> " unreadable, check the saved file")
    describe before (NotUpdated snap _) = Just
      (report before snap <> ", interruption save unconfirmed")
    describe before (Saved snap)
      | phase snap == Interrupted || cleanup snap /= Released = Just (report before snap)
      | otherwise = Nothing
    safe name | validKey name = name
              | otherwise = "Investigation"
    report before snap = safe (key snap) <> " " <> transition before (phase snap)
      <> ", " <> number (length (findings snap)) <> " verified findings retained"
      <> ", cleanup " <> case cleanup snap of
        Incomplete issues -> "Incomplete (" <> number (length issues) <> " flags)"
        other -> T.pack (show other)
    transition (Just old) new | old /= new = T.pack (show old) <> " -> " <> T.pack (show new)
    transition _ new = T.pack (show new)
    number = T.pack . show
    footer = "Old worker and command handles ended with the previous host. Check I.saved before resuming. I.harvest needs a live handle."
    -- A second crash can turn a fresh interruption into an older record
    -- before the first delivery. Count it even if only the overflow fits.
    -- ASCII keys and fixed text, with room for three decimal Int counts.
    fit _ [] = ""
    fit used remaining@((line,_):rest)
      | next + T.length footer + 128 <= 960 = line <> "\n" <> fit next rest
      | otherwise = number (length remaining) <> " more records in I.saved ("
          <> number (length (filter (interrupted . snd) remaining)) <> " interrupted on disk, "
          <> number (length (filter (unconfirmed . snd) remaining)) <> " unconfirmed writes).\n"
      where next = used + T.length line + 1

readEntry :: (Member FsRead e, Member Abort e) => Text -> Eff e (Either Failure (File.FileReference, Snapshot))
readEntry name
  | not (validKey name) = pure (Left (InvalidKey name))
  | otherwise = do
      readBack <- tryAs @FsError $ File.readSnapshot (path name)
      pure $ do
        file <- either (Left . Storage) Right readBack
        value <- either (Left . InvalidSnapshot) Right (eitherDecode (File.snapshotText file))
        snap <- decodeSnapshot name value
        Right (File.snapshotReference file, snap)

-- | After closing a handle or restarting, discard only the exact terminal
-- observation the owner reviewed. A newer observation needs a new decision.
discardSaved :: (Member FsRead e, Member Abort e, Member FsWrite e)
             => Snapshot -> Eff e (Either DiscardIssue Snapshot)
discardSaved expected
  | active expected = pure (Left StillActive)
  | otherwise = do
      entry <- readEntry (key expected)
      case entry of
        Left issue -> pure (Left (CannotDiscard issue))
        Right (ref, observed)
          | observed /= expected -> pure (Left SnapshotChanged)
          | otherwise -> do
              let empty = tombstone observed
              result <- checkpoint ref empty
              pure (either (Left . CannotDiscard) (const (Right empty)) result)

summary :: Snapshot -> Text
summary snap = key snap <> " " <> T.pack (show (phase snap))
  <> ", " <> T.pack (show (length (findings snap))) <> " verified"
  <> latest <> issue <> release
  where
    concise = T.unwords . T.words . T.take 120
    latest = case reverse (findings snap) of
      [] -> ""
      first : _ -> ", " <> concise (statement first)
    issue = case blockers snap of
      first : _ -> ", " <> concise first
      [] -> maybe "" ((", " <>) . concise . T.pack . show) (command snap >>= exit)
    release = case cleanup snap of
      Released -> ""
      Pending -> ", cleanup pending"
      Incomplete [] -> ", cleanup incomplete"
      Incomplete (first : _) -> ", cleanup incomplete, " <> concise first

startup :: (Member FsRead e, Member Abort e, Member FsWrite e) => Eff e Text
startup = do
  records <- recover
  let observations = [line item | item <- records, visible item]
  pure $ if null observations then "" else T.unlines
    ("Prior investigations. Live workers and heap state ended. Inspect Project.Investigations.saved before deciding whether to resume." : observations)
  where
    visible (Saved snap) = phase snap /= Discarded || cleanup snap /= Released
    visible _ = True
    line (Saved snap) = summary snap
    line (Unreadable name problem) = name <> " unreadable, " <> T.take 160 (T.pack (show problem))
    line (NotUpdated snap problem) = summary snap <> ", interruption could not be saved, "
      <> T.take 160 (T.pack (show problem))
