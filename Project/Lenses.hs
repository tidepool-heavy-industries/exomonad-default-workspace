{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Read-only inspection in one ordered context lane. Only the fixed
-- recipe constructors below select commands, even from Haskell.
module Project.Lenses
  ( Inspection(..), inspection, comparingFiles, inspectionWith, Views(..), Lookup(..), byFile, byRange, recallPage
  , Find(..), Search(..), Diff(..), Recipe, findFiles, searchText, gitDiff
  , arguments, inspect, execute, finish, relative
  , HistoryQuery(..), historyRecipe, recipeSlot
  ) where

import Tidepool.Abort (Abort, tryAs)
import Control.Monad.Freer (Eff, Member)
import Data.Char (isHexDigit)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Exomonad.Contrib.RetainedEvidence
import GHC.Generics (Generic)
import qualified Project.Browse as Browse
import qualified Project.Slots as Slots
import Tidepool.Aeson.FromJSON (FromJSON)
import Tidepool.Agent.Contract
  ( AsServerT, type (:-), Sync, Call, JsonSchema, ContextOrderedEffects
  , presentWith, syncTool, raiseContextOrdered )
import Tidepool.Agent.Watch (Watches)
import qualified Tidepool.Command as Cmd
import Tidepool.Effects.Authored (FsRead)
import Tidepool.Effects.Core (Commands, Reflect)

data Find = Find {glob :: Maybe Text, slot :: Maybe Text} deriving (Generic)
instance FromJSON Find
instance JsonSchema Find

data Search = Search
  { pattern :: Text, paths :: Maybe [Text], globs :: Maybe [Text]
  , context :: Maybe Int, slot :: Maybe Text } deriving (Generic)
instance FromJSON Search
instance JsonSchema Search

data Diff = Diff {base :: Text, paths :: Maybe [Text], slot :: Maybe Text} deriving (Generic)
instance FromJSON Diff
instance JsonSchema Diff

type Page = Slots.Page [Text]

data Inspection mode = Inspection
  { find_files :: mode :- Sync (Call Find (Either Text Page))
  , search_text :: mode :- Sync (Call Search (Either Text Page))
  , browse :: mode :- Sync (Call Browse.Request (Either Text Browse.Page))
  , recall_page :: mode :- Sync (Call Slots.Recall (Either Text Text))
  , git_diff :: mode :- Sync (Call Diff (Either Text Page))
  } deriving (Generic)

data Views = SingleSlot | ByFile | ByRange

-- A caller can budget discovery separately from opening a citation or recall.
data Lookup = Discovery Text | OpenSource Text | Recall deriving (Eq, Show)

inspection, comparingFiles ::
  (Member Commands effects, Member Watches effects, Member FsRead effects, Member Abort effects, Member Reflect effects)
  => Inspection (AsServerT (Eff effects))
inspection = inspectionWith SingleSlot (const (pure (Right ())))
comparingFiles = inspectionWith ByFile (const (pure (Right ())))

-- Debit the task's allowance before reading, including unsuccessful lookups.
-- One browse invocation has a single shared display budget across its ranges.
inspectionWith :: forall effects.
  (Member Commands effects, Member Watches effects, Member FsRead effects, Member Abort effects, Member Reflect effects)
  => Views -> (Lookup -> Eff effects (Either Text ()))
  -> Inspection (AsServerT (Eff effects))
inspectionWith view admit = Inspection
  { find_files = presentWith (either id Slots.present) $ syncTool
      "List tracked files. Optional glob like *.hs or src/**/*.rs. Default slot files." $
        \q@(Find mask _) -> discover ("find " <> fromMaybe "*" mask) (inspect (findFiles q))
  , search_text = presentWith (either id Slots.present) $ syncTool
      "Search a regex pattern. Optional paths and globs are arrays, e.g. globs [\"*.hs\"]. With globs, paths are directories. Context 0-10. Default slot search." $
        \q@(Search regex roots masks _ _) ->
          discover (T.unwords ("search" : regex : concatMap (fromMaybe []) [roots,masks])) (inspect (searchText q))
  , browse = presentWith (either id Slots.present) $ syncTool
      ("Read path from firstLine (default 1) through lastLine (default 240 lines). Batch ranges in also. " <>
        case view of
          SingleSlot -> "Default slot source."
          ByFile -> "Default slot per primary file. Name a slot to keep another range."
          ByRange -> "Different starting lines stay open together. Give a slot to replace a named view.") $
        \q@(Browse.Request path _ _ _ _) -> gated (OpenSource (T.take 240 path)) (Browse.readPage (select q))
  , recall_page = recallWith (admit Recall)
  , git_diff = presentWith (either id Slots.present) $ syncTool
      "Compare a full 40-hex base commit to HEAD. Excludes uncommitted edits. Optional literal relative paths. Default slot diff." $
        \q@(Diff oid _ _) -> discover ("diff " <> oid) (inspect (gitDiff q))
  }
  where
    select = case view of
      SingleSlot -> id
      ByFile -> byFile
      ByRange -> byRange
    discover labelText = gated (Discovery (T.take 240 labelText))
    gated :: Lookup -> Eff (ContextOrderedEffects effects) (Either Text a)
          -> Eff (ContextOrderedEffects effects) (Either Text a)
    gated name action = raiseContextOrdered (admit name) >>= either (pure . Left) (const action)

-- Keep the primary file visible while inspecting a second file.
-- Further reads of one file replace its page unless the caller names a slot.
byFile :: Browse.Request -> Browse.Request
byFile (Browse.Request file Nothing start end rest) =
  Browse.Request file (Just ("source/" <> file)) start end rest
byFile request = request

-- Compare nonadjacent ranges. A write still retires every observation of
-- the same resolved file, independent of its display slot.
byRange :: Browse.Request -> Browse.Request
byRange (Browse.Request file Nothing start end rest) =
  Browse.Request file (Just ("range/" <> file <> "/" <> T.pack (show (fromMaybe 1 start)))) start end rest
byRange request = request

-- Recall returns historical text. Making the result another slot would
-- displace the last recall and mint an endless chain of recall markers.
recallPage :: Member Reflect effects
           => AsServerT (Eff effects) :- Sync (Call Slots.Recall (Either Text Text))
recallPage = recallWith (pure (Right ()))

recallWith :: Member Reflect effects => Eff effects (Either Text ())
           -> AsServerT (Eff effects) :- Sync (Call Slots.Recall (Either Text Text))
recallWith admit = presentWith (either id id) $ syncTool
  "Recover historical text from a marker. Omit entry for the whole batch or select a 1-based entry. Browse current source to cite it." $
  \request -> raiseContextOrdered (admit >>= either (pure . Left) (const (Slots.recall request)))

-- Keep the exact argv with each successful observation for historical recall.
inspect :: (Member Commands effects, Member Abort effects, Member Watches effects)
        => Either Text Recipe -> Eff (ContextOrderedEffects effects) (Either Text Page)
inspect (Left reason) = pure (Left reason)
inspect (Right recipe@(Recipe kind name args)) = do
  body <- raiseContextOrdered (execute recipe)
  traverse (Slots.single "inspection" name (label kind) args) body

data Kind = Files | Matches | Changes | GitHistory
data Recipe = Recipe Kind Text [Text]

arguments :: Recipe -> [Text]
arguments (Recipe _ _ args) = args

recipeSlot :: Recipe -> Text
recipeSlot (Recipe _ name _) = name

label :: Kind -> Text
label Files = "files"
label Matches = "search"
label Changes = "diff"
label GitHistory = "git_history"

-- Bound the expanded path/glob product before materializing the full argv.
-- A request including its slot should fit in a single observation.
prepare :: Kind -> Maybe Text -> [Text] -> Either Text Recipe
prepare kind requested args
  | T.null (T.strip name) || T.any (== '\0') name = Left "Supply a nonblank slot or omit it."
  | fits Slots.pageBudget (name : args) = Right (Recipe kind name args)
  | otherwise = Left "Expanded arguments exceed a page. Request fewer paths or globs."
  where
    name = fromMaybe (label kind) requested
    fits _ [] = True
    fits n (a : rest) = let left = n - T.length a - 1 in left >= 0 && fits left rest

git :: [Text]
git = ["git", "--no-pager", "--no-replace-objects", "-c", "core.fsmonitor=false"]

findFiles :: Find -> Either Text Recipe
findFiles (Find requested name) = do
  filters <- selections includeGlob (fmap (:[]) requested)
  prepare Files name (git ++ ["ls-files", "--cached", "--"] ++ map (":(glob)" <>) filters)

resolvedCommit :: Text -> Either Text Text
resolvedCommit oid
  | T.length oid == 40 && T.all isHexDigit oid = Right (oid <> "^{commit}")
  | otherwise = Left "Supply a full 40-hex commit."

gitDiff :: Diff -> Either Text Recipe
gitDiff (Diff oid requested name) = do
  start <- resolvedCommit oid
  files <- selections relative requested
  prepare Changes name (git ++ ["--literal-pathspecs", "diff", "--no-ext-diff", "--no-textconv",
    "--no-color", "--submodule=short", start, "HEAD", "--"] ++ files)

-- The history tools share a default slot. Only a commit hunk accepts a
-- revision, and all paths are literals rooted in the checkout.
data HistoryQuery
  = Recent (Maybe [Text]) | LogCount Text (Maybe [Text]) | LogMessage Text (Maybe [Text])
  | CommitHunk Text [Text] | LineHistory Text Int Int | BlameLine Text Int

historyRecipe :: HistoryQuery -> Maybe Text -> Either Text Recipe
historyRecipe query requested = do
  args <- case query of
    Recent scope -> listing [] scope
    LogCount term scope -> records term ["-S" <> term] scope
    LogMessage term scope -> records term ["--fixed-strings", "--grep=" <> term] scope
    -- A path-filtered log with -1 can walk back to an earlier change.
    -- Inspect only this commit's tree, including roots and merge commits.
    CommitHunk oid scope -> do
      commit <- resolvedCommit oid
      files <- selections relative (Just scope)
      pure (["diff-tree", "--root", "--patch", "--diff-merges=first-parent"]
        ++ flags ++ [commit, "--"] ++ files)
    LineHistory raw first end -> do
      file <- relative raw
      range <- lineRange first end
      pure (["log"] ++ flags ++ ["--max-count=5", "--patch", "-L", range <> ":" <> file, "HEAD", "--"])
    BlameLine raw line -> do
      file <- relative raw
      range <- lineRange line line
      pure ["blame", "--root", "--no-progress", "--no-ext-diff", "--no-textconv",
        "--no-color-lines", "--no-color-by-age", "-l", "-L", range, "HEAD", "--", file]
  prepare GitHistory requested (git ++ ["--literal-pathspecs"] ++ args)
  where
    flags = ["--no-show-signature", "--no-notes", "--no-ext-diff", "--no-textconv",
             "--no-color", format, "--submodule=short"]
    format = case query of
      CommitHunk {} -> "--format=%H %s%nPatch limited to requested paths"
      _ -> "--format=%H %s"
    records term selector scope
      | T.null (T.strip term) || T.any (`elem` ['\0','\n','\r']) term =
          Left "Supply a nonblank single-line literal."
      | otherwise = listing selector scope
    listing selector scope = do
      files <- selections relative scope
      pure (["log"] ++ flags ++ ["--max-count=20", "--no-patch"] ++ selector ++ ["HEAD", "--"] ++ files)
    -- Five 40-line selections fit within the ordinary 240-line source window.
    lineRange first end
      | first < 1 || end < first || end > 2147483647 || end - first >= 40 =
          Left "Select 1-40 inclusive lines numbered from 1 through 2147483647."
      | otherwise = Right (T.pack (show first) <> "," <> T.pack (show end))

searchText :: Search -> Either Text Recipe
searchText (Search regex requested filters linesAround name)
  | T.null regex || T.any (== '\0') regex = Left "Supply a nonempty regex without NUL."
  | n < 0 || n > 10 = Left "Use 0-10 context lines or browse a larger range."
  | otherwise = do
      roots <- selections literalRoot requested
      masks <- selections includeGlob filters
      prepare Matches name (["rg", "--no-config", "--no-pre", "--no-follow", "--no-ignore-parent",
        "--no-ignore-global", "--no-heading", "--with-filename", "--line-number", "--color=never",
        "--threads=1", "--context=" <> T.pack (show n), "--regexp=" <> regex]
        ++ ["--hidden" | any hidden (roots ++ masks)]
        ++ map ("--glob=/" <>) (anchored roots masks) ++ ["--glob=!.git", "--", "."])
  where
    n = fromMaybe 0 linesAround
    hidden = any ("." `T.isPrefixOf`) . T.splitOn "/"
    literalRoot raw = do
      path <- relative raw
      if T.any (`elem` ['*','?','[',']','{','}']) path then Left "Use globs for wildcards." else Right path
    -- rg follows an explicit symlink operand even with --no-follow. Walk
    -- only the checkout and express every selection as an anchored include.
    anchored [] masks = masks
    anchored roots [] = concatMap (\p -> [p, p <> "/**"]) roots
    anchored roots masks = [p <> "/" <> m | p <- roots, m <- masks]

selections :: (Text -> Either Text Text) -> Maybe [Text] -> Either Text [Text]
selections _ Nothing = Right []
selections _ (Just []) = Left "Omit unused paths or globs instead of passing an empty list."
selections check (Just xs) = mapM check xs

relative :: Text -> Either Text Text
relative raw
  | T.null (T.strip path) || T.any (`elem` ['\0','\r','\n','\\']) path
    || any (`elem` ["", ".", "..", ".git"]) (T.splitOn "/" path) =
      Left "Use checkout-relative paths without empty, .git or parent components."
  | otherwise = Right path
  where
    file = fromMaybe raw (T.stripPrefix "./" raw)
    path = fromMaybe file (T.stripSuffix "/" file)

includeGlob :: Text -> Either Text Text
includeGlob raw = do
  mask <- relative raw
  if "!" `T.isPrefixOf` mask || ":" `T.isPrefixOf` mask then Left "Use positive globs."
    else Right (if "/" `T.isInfixOf` mask then mask else "**/" <> mask)

-- Limit synchronous waits to the same ten seconds as Project.Investigate.
-- The invocation owns cancellation on timeout. Reserve up to four UTF-8
-- bytes per displayed character independently on each stream.
execute :: (Member Commands effects, Member Abort effects, Member Watches effects) => Recipe -> Eff effects (Either Text Text)
execute recipe = Cmd.quiet $ case evidenceBudget (4 * Slots.pageBudget) of
  Left issue -> pure (Left (T.pack (show issue)))
  Right budget -> do
    started <- tryAs @Cmd.CommandError $ Cmd.start (Cmd.argv (arguments recipe))
    case started of
      Left err -> pure (Left (Cmd.renderCommandError err))
      Right job -> do
        status <- tryAs @Cmd.ObservationError $ Cmd.waitFor (Cmd.For (Cmd.seconds 10)) job
        case status of
          Left err -> pure (Left (T.pack (show err)))
          Right (Cmd.CommandFinished _) -> finish recipe <$> recoverRetained budget job
          Right _ -> pure (Left "Inspection timed out after 10s. Narrow the selection.")

finish :: Recipe -> RetainedEvidence -> Either Text Text
finish (Recipe kind _ _) evidence = case retainedStatus evidence of
  Cmd.CommandFinished (Cmd.CommandResult outcome Cmd.CommandClean) -> do
    out <- complete "stdout" (retainedStdout evidence)
    err <- complete "stderr" (retainedStderr evidence)
    case (kind, outcome) of
      _ | not (T.null err) -> Left (T.pack (show outcome) <> ": " <> diagnostic err)
      (Matches, Cmd.CommandExited 1) | T.null out -> Right "No matches."
      (Files, Cmd.CommandExited 0) | T.null out -> Right "No tracked files."
      (Changes, Cmd.CommandExited 0) | T.null out -> Right "No committed changes."
      (GitHistory, Cmd.CommandExited 0) | T.null out -> Right "No matching history."
      (_, Cmd.CommandExited 0)
        | T.length out > Slots.pageBudget -> tooLarge "stdout" out
        | otherwise -> Right out
      _ -> Left (T.pack (show outcome))
  status -> Left ("Inspection did not finish cleanly: " <> T.pack (show status))
  where
    complete _ (StreamEvidence pages StreamComplete) = Right (T.concat (map Cmd.pageText pages))
    complete stream (StreamEvidence pages StreamBudgetReached) =
      tooLarge stream (T.concat (map Cmd.pageText pages))
    complete stream (StreamEvidence _ reason) =
      Left (stream <> " incomplete: " <> T.pack (show reason) <> ". Narrow the selection.")
    -- Offer enough filenames to refine a broad query without replacing
    -- any earlier page with an incomplete observation.
    tooLarge stream text = Left (stream <> " exceeds the " <> T.pack (show Slots.pageBudget)
      <> "-character page. Narrow the selection. Truncated preview:\n" <> T.take 4096 text)
    diagnostic text | T.length text > 512 = T.take 512 text <> "… [diagnostic truncated]"
                    | otherwise = text
