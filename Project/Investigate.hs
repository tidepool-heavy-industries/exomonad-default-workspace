{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Inspect a retained failure on explicit request. The actor decides which
-- findings matter, what the tests prove and whether a repair needs more scope.
module Project.Investigate
  ( investigate
  , Scope (..), scopeOf
  , Diagnostic (..), DiagnosticGroup (..), splitDiagnostics, groupDiagnostics, diagnosticSites
  ) where

import Tidepool.Abort (Abort, tryAs)
import Control.Monad.Freer (Eff, Member)
import Data.Text (Text)
import qualified Data.Text as T
import Exomonad.Contrib.RetainedEvidence
import qualified Project.Reflex as Reflex
import Tidepool.Agent.Watch (Watches)
import qualified Tidepool.Command as Cmd
import Tidepool.Command.Types (Job (..))
import Tidepool.Effects.Core (Commands)

-- These are lexical comparisons against caller-supplied, repository-relative
-- paths. They grant no access. Only a trailing slash designates a directory.
data Scope = InScope | OutsideScope | Unassessed deriving (Eq, Show)

scopeOf :: [Text] -> Text -> Scope
scopeOf owned path
  | null owned || not (safe path) = Unassessed
  | any covers owned = InScope
  | all (safe . base) owned = OutsideScope
  | otherwise = Unassessed
  where
    base name = maybe name id (T.stripSuffix "/" name)
    covers name = safe (base name) &&
      (if "/" `T.isSuffixOf` name then name `T.isPrefixOf` path else name == path)
    safe name = all valid (T.splitOn "/" name)
    valid part = part `notElem` ["", ".", ".."] && not (T.any (`elem` ['\0', '\n', '\r']) part)

data Diagnostic = Diagnostic
  { diagHeadline :: Text
  , diagCode :: Text
  , diagSites :: [(Text, Text)]
  } deriving (Show, Eq)

data DiagnosticGroup = DiagnosticGroup
  { groupHeadline :: Text
  , groupCode :: Text
  , groupShared :: [(Text, Text)]
  , groupPrimaries :: [Text]
  , groupSize :: Int
  } deriving (Show, Eq)

positive :: Text -> Bool
positive t = not (T.null t) && T.any (/= '0') t && T.all (\c -> c >= '0' && c <= '9') t

-- Keep line and column verbatim. Guessing a path from malformed coordinates
-- could attach a scope label to an unrelated file.
location :: Text -> Maybe (Text, Text)
location raw = case T.splitOn ":" raw of
  file : line : column : rest
    | not (T.null file), positive line, positive column ->
        Just (T.intercalate ":" [file,line,column], T.strip (T.intercalate ":" rest))
  _ -> Nothing

ghcLocation :: Text -> Maybe Text
ghcLocation line = do
  (at, message) <- location line
  if "error:" `T.isPrefixOf` message || "warning:" `T.isPrefixOf` message
    then Just at else Nothing

diagnosticSites :: [Text] -> [(Text, Text)]
diagnosticSites = go "primary"
  where
    go _ [] = []
    go label (line : rest)
      | Just at <- ghcLocation line = ("primary", at) : go label rest
      | Just raw <- T.stripPrefix "-->" trimmed
      , Just (at, "") <- location (T.strip raw) = (label, at) : go label rest
      | Just raw <- T.stripPrefix ":::" trimmed
      , Just (at, "") <- location (T.strip raw) = ("related", at) : go label rest
      | any (`T.isPrefixOf` trimmed) ["note:", "help:"] = go trimmed rest
      | otherwise = go label rest
      where trimmed = T.strip line

startsDiagnostic :: Text -> Bool
startsDiagnostic line =
  (any (`T.isPrefixOf` line) ["error:", "error[", "warning:", "warning["]
    && not (any (`T.isPrefixOf` line)
        ["error: could not compile", "warning: ignoring", "warning: build failed", "warning: unused manifest key"]))
  || ghcLocation line /= Nothing

splitDiagnostics :: Text -> [Diagnostic]
splitDiagnostics = chunk . T.lines
  where
    chunk [] = []
    chunk (line : rest)
      | startsDiagnostic line =
          let (body, after) = break startsDiagnostic rest
              code = T.takeWhile (/= ']') (T.drop 1 (snd (T.breakOn "[" line)))
          in Diagnostic line code (diagnosticSites (line : body)) : chunk after
      | otherwise = chunk rest

-- Keep repeated primary occurrences and the exact labels on shared sites.
groupDiagnostics :: [Diagnostic] -> [DiagnosticGroup]
groupDiagnostics = foldr add []
  where
    add d groups =
      let shared = filter ((/= "primary") . fst) (diagSites d)
          sites = [at | ("primary", at) <- diagSites d]
          same g = groupHeadline g == diagHeadline d && groupShared g == shared
      in case break same groups of
          (_, []) -> DiagnosticGroup (diagHeadline d) (diagCode d) shared sites 1 : groups
          (before, g : after) ->
            g {groupPrimaries = sites ++ groupPrimaries g, groupSize = groupSize g + 1}
              : (before ++ after)

-- Each stream gets one full command page. Keep the notebook preview small
-- even when a single line or a repeated error dominates a build log.
pageBudget :: Int
pageBudget = 65536

clip :: Int -> Text -> Text
clip n text
  | T.length text <= n = text
  | otherwise = T.take n text <> "…"

shown :: Show a => a -> Text
shown = T.pack . show

bounded :: Int -> Text -> [a] -> (a -> Text) -> [Text]
bounded n unit rows render = map render (take n rows)
  ++ [shown remaining <> " more " <> unit <> " omitted" | remaining > 0]
  where remaining = length (drop n rows)

-- An input cut by the read budget may end in a partial line. A page with
-- retention gaps or replacement characters is never parsed as source evidence.
streamText :: StreamEvidence -> Text
streamText stream = case streamStop stream of
  StreamComplete -> body
  StreamBudgetReached -> fst (T.breakOnEnd "\n" body)
  _ -> ""
  where body = T.concat (map Cmd.pageText (streamPages stream))

streamLabel :: Cmd.CommandStream -> StreamEvidence -> Text
streamLabel name stream = shown name <> " " <> clip 180 (shown (streamStop stream)) <> endpoint
  where
    endpoint = case reverse (streamPages stream) of
      [] -> ""
      page : _ ->
        let info = Cmd.pageDetails page
        in " bytes=" <> shown (Cmd.outputStart info) <> ".." <> shown (Cmd.outputEnd info)
            <> "/" <> shown (Cmd.outputAvailableEnd info)
            <> if streamStop stream == StreamComplete then ""
               else " read_output offset=" <> shown (Cmd.outputEnd info)
                 <> " lost=" <> shown (Cmd.outputLostBytes info) <> " lossy=" <> shown (Cmd.outputLossy info)

scopeLabel :: [Text] -> Text -> Text
scopeLabel owned path = case scopeOf owned path of
  InScope -> " [in scope]"
  OutsideScope -> " [outside scope]"
  Unassessed -> " [scope unknown]"

renderGroup :: [Text] -> DiagnosticGroup -> Text
renderGroup owned g = clip 200 (groupHeadline g)
  <> " (" <> shown (groupSize g) <> " occurrences)"
  <> T.concat (map ("\n  " <>) (bounded 4 "sites" sites render))
  where
    sites = groupShared g ++ map ((,) "primary") (groupPrimaries g)
    render (label, at) = clip 70 label <> " " <> clip 180 at
      <> scopeLabel owned (T.takeWhile (/= ':') at)

-- Use a single literal identifier from a diagnostic. Never evaluate text from
-- the failed command as shell input, a regular expression, or a Git option.
identifier :: Text -> Maybe Text
identifier headline = case T.splitOn "`" headline of
  _ : token : _ : _ -> case reverse (T.splitOn "::" token) of
    leaf : _ | T.length leaf >= 3 && T.length leaf <= 96
             , T.any letter leaf && T.all word leaf -> Just leaf
    _ -> Nothing
  _ -> Nothing
  where
    letter c = (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')
    word c = letter c || c == '_' || (c >= '0' && c <= '9')

-- Named test output is direct evidence. A search result in a conventional
-- test path is only a candidate until the actor inspects its assertions.
failedTest :: Text -> Bool
failedTest line = "FAILED " `T.isPrefixOf` line ||
  ("test " `T.isPrefixOf` line && " ... FAILED" `T.isSuffixOf` line)

summarize :: [Text] -> Int -> Cmd.CommandStream -> StreamEvidence -> ([Text], [Text])
summarize owned exit name stream = (summary, terms)
  where
    body = streamText stream
    diagnostics = splitDiagnostics body
    (sample, skipped) = splitAt 24 diagnostics
    groups = groupDiagnostics sample
    tests = filter failedTest (T.lines body)
    terms = [term | d <- sample, Just term <- [identifier (diagHeadline d)]]
    summary = [streamLabel name stream]
      ++ ["marker " <> Reflex.reflexClass matched | Just matched <- [Reflex.reflexFor exit body]]
      ++ bounded 4 "failing tests" tests (clip 180)
      ++ bounded 4 "diagnostic groups" groups (renderGroup owned)
      ++ [shown (length skipped) <> " additional diagnostics omitted" | not (null skipped)]
      ++ [clip 350 (T.strip body) | null tests && null groups && not (T.null body)]

-- Git terminates the filename and line number with NUL. A newline may
-- be part of a filename, so never split the output into lines first.
matchRows :: Text -> Maybe [(Text, Text, Text)]
matchRows raw
  | T.null raw = Just []
  | otherwise = do
      (path, afterPath) <- field "\0" raw
      (number, afterNumber) <- field "\0" afterPath
      (line, rest) <- field "\n" afterNumber
      if T.null path || T.any (`elem` ['\r','\n']) path || not (positive number)
        then Nothing
        else ((path, number, line) :) <$> matchRows rest
  where
    field delim body =
      let (part, suffix) = T.breakOn delim body
      in if T.null suffix then Nothing else Just (part, T.drop 1 suffix)

renderMatch :: [Text] -> (Text, Text, Text) -> Text
renderMatch owned (path, line, body) =
  clip 180 path <> ":" <> line <> scopeLabel owned path <> hint <> " " <> clip 130 (T.strip body)
  where
    parts = T.splitOn "/" path
    testLike s = s `elem` ["test", "tests", "tests.rs"] || "test_" `T.isPrefixOf` s
      || any (`T.isSuffixOf` s) ["_test.py", "_test.rs", "_tests.rs", "Tests.hs", "Checks.hs"]
    hint = if any testLike parts then " [test candidate]" else ""

-- Foreground Bash does not capture a starting revision. Keep current worktree
-- matches distinct from sites observed in the retained command.
candidates :: (Member Commands effects, Member Abort effects, Member Watches effects)
  => EvidenceBudget -> [Text] -> Text -> Eff effects [Text]
candidates budget owned term = do
  started <- tryAs @Cmd.CommandError $ Cmd.start (Cmd.argv
    ["git", "grep", "-n", "-z", "-I", "-F", "-w", "--no-color", "--no-textconv", "--threads=1",
     "-e", term, "--", "*.rs", "*.hs", "*.py"])
  case started of
    Left err -> pure [label <> " unavailable " <> clip 200 (Cmd.renderCommandError err)]
    Right job@(Job key) -> do
      observed <- tryAs @Cmd.ObservationError $ Cmd.waitFor (Cmd.For (Cmd.seconds 10)) job
      let heading = label <> " session_id=" <> key
      case observed of
        Right (Cmd.CommandFinished result) -> do
          evidence <- recoverRetained budget job
          pure (heading : renderSearch result evidence)
        Right status -> pure [heading <> " still " <> shown status <> " after 10s, search incomplete"]
        Left err -> pure [heading <> " unavailable " <> clip 200 (shown err)]
  where
    label = "Current tracked Rust/Haskell/Python checkout, git grep " <> term
    renderSearch result evidence =
      let out = retainedStdout evidence
          err = retainedStderr evidence
          rows = streamText out
          status = [clip 240 (shown result), streamLabel Cmd.Stdout out, streamLabel Cmd.Stderr err]
            ++ [clip 200 (streamText err) | not (T.null (streamText err))]
      in status ++ case (Cmd.commandOutcome result, Cmd.commandCleanup result) of
           (Cmd.CommandExited 0, Cmd.CommandClean) ->
             case matchRows rows of
               Just hits | not (null hits) -> bounded 8 "matches" hits (renderMatch owned)
               _ -> ["No complete candidate rows decoded. Inspect the retained grep job."]
           (Cmd.CommandExited 1, Cmd.CommandClean)
             | streamStop out == StreamComplete && streamStop err == StreamComplete
             , T.null (streamText err) && T.null rows -> ["No matches."]
           _ -> ["Search unavailable. Inspect the retained grep job."]

-- | Inspect both retained streams of a failed Bash session. One optional
-- current-tree search gathers candidate references without rerunning the check.
investigate :: (Member Commands effects, Member Abort effects, Member Watches effects)
  => Text -> [Text] -> Eff effects Text
investigate key owned = do
  found <- tryAs @Cmd.CommandError $ Cmd.lookupJob key
  case (found, evidenceBudget pageBudget) of
    (Left issue, _) -> pure (header <> " unavailable " <> clip 220 (Cmd.renderCommandError issue))
    (_, Left issue) -> pure (shown issue)
    (Right retained, Right budget) -> do
      evidence <- recoverRetained budget retained
      case retainedStatus evidence of
        Cmd.CommandFinished result -> case (Cmd.commandOutcome result, Cmd.commandCleanup result) of
          (Cmd.CommandExited exit, Cmd.CommandClean) | exit /= 0 -> do
            let (errors, stderrTerms) = summarize owned exit Cmd.Stderr (retainedStderr evidence)
                (output, stdoutTerms) = summarize owned exit Cmd.Stdout (retainedStdout evidence)
            extra <- case stderrTerms ++ stdoutTerms of
              term : _ -> candidates budget owned term
              [] -> pure ["No quoted identifier to search. Inspect the failed job with read_output."]
            pure (T.unlines ([header, shown result] ++ errors ++ output ++ extra))
          _ -> pure (header <> " " <> clip 240 (shown result) <> "\nNo search. Inspect the original job with read_output.")
        status -> pure (header <> " " <> shown status <> "\nStill live. Observe this session with write_stdin.")
  where header = "session_id=" <> clip 128 key
