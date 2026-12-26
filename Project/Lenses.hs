{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

-- | Read-only inspection in one ordered context lane. Only the three
-- recipe constructors below select commands, even from Haskell.
module Project.Lenses
  ( Inspection(..), inspection
  , Find(..), Search(..), Diff(..), Recipe, findFiles, searchText, gitDiff
  , arguments, execute, finish, inspect
  ) where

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

inspection ::
  (Member Commands effects, Member Watches effects, Member FsRead effects, Member Reflect effects)
  => Inspection (AsServerT (Eff effects))
inspection = Inspection
  { find_files = presentWith (either id Slots.present) $ syncTool
      "List tracked files. Optional glob like *.hs or src/**/*.rs. Default slot files."
      (inspect . findFiles)
  , search_text = presentWith (either id Slots.present) $ syncTool
      "Search a regex pattern. Optional relative paths, globs like *.hs, context 0-10. With globs, paths are directories. Default slot search."
      (inspect . searchText)
  , browse = presentWith (either id Slots.present) $ syncTool
      "Read path from firstLine (default 1) to lastLine (default 240 lines). Batch more ranges in also. Default slot source."
      Browse.readPage
  , recall_page = presentWith (either id id) $ syncTool
      "Recall a historical batch by its marker reference. Optional entry is 1-based."
      (raiseContextOrdered . Slots.recall)
  , git_diff = presentWith (either id Slots.present) $ syncTool
      "Compare a full 40-hex base commit to HEAD. Excludes uncommitted edits. Optional literal relative paths. Default slot diff."
      (inspect . gitDiff)
  }

-- Keep the exact argv with each successful observation for historical recall.
inspect :: (Member Commands effects, Member Watches effects)
        => Either Text Recipe -> Eff (ContextOrderedEffects effects) (Either Text Page)
inspect (Left reason) = pure (Left reason)
inspect (Right recipe@(Recipe kind name args)) = do
  body <- raiseContextOrdered (execute recipe)
  traverse (Slots.single "inspection" name (label kind) args) body

data Kind = Files | Matches | Changes
data Recipe = Recipe Kind Text [Text]

arguments :: Recipe -> [Text]
arguments (Recipe _ _ args) = args

label :: Kind -> Text
label Files = "files"
label Matches = "search"
label Changes = "diff"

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

gitDiff :: Diff -> Either Text Recipe
gitDiff (Diff oid requested name)
  | T.length oid /= 40 || not (T.all isHexDigit oid) = Left "Supply the full 40-hex base commit."
  | otherwise = do
      files <- selections relative requested
      prepare Changes name (git ++ ["--literal-pathspecs", "diff", "--no-ext-diff", "--no-textconv",
        "--no-color", "--submodule=short", oid <> "^{commit}", "HEAD", "--"] ++ files)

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
execute :: (Member Commands effects, Member Watches effects) => Recipe -> Eff effects (Either Text Text)
execute recipe = Cmd.quiet $ case evidenceBudget (4 * Slots.pageBudget) of
  Left issue -> pure (Left (T.pack (show issue)))
  Right budget -> do
    started <- Cmd.tryStart (Cmd.argv (arguments recipe))
    case started of
      Left err -> pure (Left (Cmd.renderCommandError err))
      Right job -> do
        status <- Cmd.tryObserve (Cmd.For (Cmd.seconds 10)) job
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
