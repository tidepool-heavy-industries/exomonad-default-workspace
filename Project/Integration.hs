{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Review and check immutable Git objects. Advance the lead's checkout only
-- after the integrated tree matches the approved blobs and passes its suite.
module Project.Integration
  ( admit, commitCandidate, verify, verifyRepair, Check, assignment, actor
  , candidate, tip, patch, tests, integrate, Joined (..), fastForward, offlineChecks
  ) where

import Data.Either (isLeft, isRight)
import Data.List (nub, sort)
import Data.Text (Text)
import qualified Data.Text as T
import Exomonad.Contrib.Types
  ( Task (..), Candidate (..), reviewCandidateAtSubmission, ReviewedCheckpoint
  , ReviewBasis (..), checkpointBasis, checkpointCandidate, checkpointReceipt )
import qualified Project.Assignments as G
import qualified Project.CandidateChecks as C
import Project.CheckedGit (Runs, Attempt, git, headOid, objectId, step, require, shown)
import Project.Forks (Submission (..))
import Project.Sandbox (validOid)
import Tidepool.Actors.Exomonad (AgentRef, GitOid (..), renderGitOid)
import qualified Tidepool.Actors.Exomonad as A
import qualified Tidepool.Command as Cmd

type Entry = (Text, Text)  -- literal path and full raw Git change
data Evidence = Evidence [Entry] Text C.TestReceipt
data Check = Check G.Assignment AgentRef Candidate Evidence

assignment :: Check -> Task
assignment (Check grant _ _ _) = G.job grant

actor :: Check -> AgentRef
actor (Check _ worker _ _) = worker

candidate :: Check -> Candidate
candidate (Check _ _ proposed _) = proposed

tip :: Check -> GitOid
tip = candidateCommit . candidate

patch :: Check -> Text
patch (Check _ _ _ (Evidence _ body _)) = body

tests :: Check -> C.TestReceipt
tests (Check _ _ _ (Evidence _ _ ran)) = ran

data Joined = Joined { joinedHead :: GitOid, joinedTests :: C.TestReceipt } deriving (Eq, Show)

preflight :: Runs e => GitOid -> Attempt e ()
preflight expected = step headOid $ \actual ->
  if actual /= expected then pure (Left ("expected " <> shown expected <> ", found " <> shown actual))
  else step (git ["status", "--porcelain=v1", "-z", "--untracked-files=all", "--ignore-submodules=none"]) $ \status ->
    pure (require (T.null status) ("unclean integration checkout " <> T.take 500 status))

ancestry :: GitOid -> [GitOid] -> Text -> Either Text ()
ancestry revision expected line = require (T.words line == map renderGitOid (revision : expected))
  ("unexpected commit or parent order " <> T.take 500 line)

parents :: Runs e => GitOid -> [GitOid] -> Attempt e ()
parents revision expected = step (git ["rev-list", "--parents", "-1", renderGitOid revision])
  (pure . ancestry revision expected)

diff :: Runs e => GitOid -> GitOid -> [Text] -> Attempt e Text
diff from to options = git (["diff", "--no-ext-diff", "--no-textconv", "--no-color", "--no-renames",
                             "--ignore-submodules=none"] ++ options ++ [renderGitOid from, renderGitOid to, "--"])

each :: (a -> Attempt e b) -> [a] -> Attempt e [b]
each _ [] = pure (Right [])
each f (x:xs) = step (f x) $ \a -> fmap (fmap (a:)) (each f xs)

-- A missing leaf may be created only directly below an existing tree.
-- ls-tree also distinguishes regular blobs from symlinks and submodules.
admit :: Runs e => G.Plan -> Attempt e ()
admit plan = Cmd.quiet $
  step (preflight start) $ \() ->
  step (each inspectPath scope) $ \_ -> pure (Right ())
  where
    start = G.revision plan
    grants = G.workers plan
    creates file g = G.mayCreate g && G.permits g file
    scope = nub ([(file, creates file g) | g <- grants,
                    file <- ownedPaths (G.job g) ++ C.requiredFiles (G.suite g)] ++
                 [(file, any (creates file) grants) | file <- C.requiredFiles (G.integrated plan)])
    entry file = git ["ls-tree", "-z", renderGitOid start, "--", file]
    inspectPath (file, create) = step (entry file) $ \line -> case T.words line of
      mode:"blob":_ | regular mode -> pure (Right ())
      [] | create, T.null line -> case T.dropEnd 1 (fst (T.breakOnEnd "/" file)) of
        "" -> pure (Right ())
        parent -> step (entry parent) $ \tree ->
          pure (require ("040000 tree " `T.isPrefixOf` tree) ("Expected directory " <> parent))
      _ -> pure (Left ("Missing regular source or test file " <> file <> ". Use full checkout-relative paths. Only owned files with allowCreate can be new."))

regular :: Text -> Bool
regular mode = mode == "100644" || mode == "100755"

entries :: G.Assignment -> Text -> Either Text [Entry]
entries grant raw = do
  rows <- parse (T.splitOn "\0" raw)
  let paths = map fst rows
  require (not (null paths) && nub paths == paths) "Expected a nonempty patch with distinct paths."
  pure (sort rows)
  where
    parse [""] = Right []
    parse (header:file:more)
      | Just meta <- T.stripPrefix ":" header
      , [oldMode, newMode, old, new, op] <- T.words meta
      , all validOid [old,new] && old /= new && new /= zero
      , G.permits grant file
      , (op == "M" && regular oldMode && oldMode == newMode && old /= zero)
        || (op == "A" && G.mayCreate grant && oldMode == "000000" && old == zero && newMode == "100644")
      = ((file,header):) <$> parse more
      | otherwise = Left ("Unexpected path, mode or object change: " <> file)
    parse _ = Left "Incomplete raw Git diff."
    zero = T.replicate 40 "0"

rawOptions :: [Text]
rawOptions = ["--raw", "--no-abbrev", "-z", "-O/dev/null"]

-- Reviewers see the complete diff within a bounded first message.
bounded :: Text -> Either Text Text
bounded body = body <$ require ("\n@@ " `T.isInfixOf` body && T.length body <= 8192
  && not ("Binary files " `T.isInfixOf` body)) "Supply a text patch of at most 8192 characters for review."

certify :: Runs e => G.Assignment -> GitOid -> GitOid -> Attempt e Evidence
certify grant parent rev =
  let base = taskSource (G.job grant) in
  step (parents rev [parent]) $ \() ->
  step (diff base rev rawOptions) $ \raw ->
  step (pure (entries grant raw)) $ \rows ->
  step (diff base rev ["--check"]) $ \_ ->
  step (diff base rev ["--stat","--patch","--unified=3"]) $ \body ->
  step (pure (bounded body)) $ \preview ->
  step (C.runChecks rev (G.suite grant)) $ \receipt ->
  pure (Right (Evidence rows preview receipt))

changed :: G.Assignment -> Text -> Either Text [Text]
changed grant status = do
  records <- case reverse (T.splitOn "\0" status) of
    "":xs -> Right (reverse xs)
    _ -> Left "Incomplete Git status."
  require (not (null records)) "Edit an owned file before submitting."
  mapM path records
  where
    path row = do
      let (code,file) = T.splitAt 3 row
      require (G.permits grant file && (code `elem` [" M ","M  ","MM "] ||
        (G.mayCreate grant && code `elem` ["?? ","A  ","AM "])))
        ("Expected only owned modifications and permitted creations, found " <> row)
      pure file

commit :: Runs e => GitOid -> [GitOid] -> Text -> Attempt e GitOid
commit tree lineage message = objectId $
  ["commit-tree",renderGitOid tree] ++ concatMap (\rev -> ["-p",renderGitOid rev]) lineage ++ ["-m",message]

-- A failed check leaves editable staged changes at the original HEAD.
commitCandidate :: Runs e => G.Assignment -> GitOid -> Text -> Attempt e C.TestReceipt
commitCandidate grant parent message
  | T.null (T.strip message) || T.any (== '\0') message = pure (Left "Supply a commit summary.")
  | otherwise = Cmd.quiet $
      step headOid $ \current ->
      step (pure (require (current == parent) "The assigned checkout moved.")) $ \() ->
      step (git ["status","--porcelain=v1","-z","--no-renames","--untracked-files=all"]) $ \status ->
      step (pure (changed grant status)) $ \paths ->
      step (git (["add","--"] ++ paths)) $ \_ ->
      step (objectId ["write-tree"]) $ \tree ->
      step (commit tree [current] message) $ \rev ->
      step (certify grant parent rev) $ \(Evidence _ _ receipt) ->
      step (git ["update-ref","HEAD",renderGitOid rev,renderGitOid current]) $ \_ ->
      step (preflight rev) $ \() -> pure (Right receipt)

-- Compare each typed settlement against its actor, worktree, request start,
-- and independently inspected cumulative patch, including a repaired tip.
verifyOne :: Runs e => G.Assignment -> GitOid -> Submission -> Attempt e Check
verifyOne grant parent (Submitted job worker reply) =
  step (pure bind) $ \(proposed, paths) ->
  step (certify grant parent (candidateCommit proposed)) $ \evidence@(Evidence rows _ _) ->
  pure $ Check grant worker proposed evidence <$
    require (sort paths == map fst rows) "Settlement paths differ from the inspected patch."
  where
    start = taskSource job
    receipt = A.responseExecution reply
    observation = A.responseWorktree reply
    bind = do
      require (job == G.job grant &&
        A.agentIdentity worker == (A.executionActorId receipt, A.executionActorIncarnation receipt))
        "Mismatched assignment or response actor."
      proposed <- reviewCandidateAtSubmission (A.responseValue reply) observation
      require (validOid (renderGitOid (candidateCommit proposed))) "Invalid candidate."
      case observation of
        A.WorktreeObserved tree initial state -> do
          require (Just (A.treeId tree) == fmap A.worktreeId (A.agentBoundWorktree worker)
                && A.treeId tree == A.observedWorktreeId state
                && initial == parent && A.sourceHead tree == start && A.baseHead state == start)
            "Worker checkout, request start or source mismatch."
          Right (proposed, A.committedPaths state)
        _ -> Left "Missing worker observation."

verify :: Runs e => G.Plan -> [Submission] -> Attempt e [Check]
verify plan submissions = Cmd.quiet $
  step (preflight start) $ \() ->
  step (pure (require (length grants == length submissions) "Incomplete batch.")) $ \() ->
  each (uncurry (`verifyOne` start)) (zip grants submissions)
  where
    start = G.revision plan
    grants = G.workers plan

verifyRepair :: Runs e => Check -> Submission -> Attempt e Check
verifyRepair (Check grant worker prior _) row@(Submitted _ agent _)
  | A.agentIdentity worker == A.agentIdentity agent =
      Cmd.quiet (verifyOne grant (candidateCommit prior) row)
  | otherwise = pure (Left "Expected a repair from the original implementer.")

approved :: G.Plan -> [(Check, ReviewedCheckpoint)] -> Either Text ()
approved plan rows = do
  let grants = [g | (Check g _ _ _,_) <- rows]
      implementers = map (actor . fst) rows
      reviewers = map (A.responseExecution . checkpointReceipt . snd) rows
      identities = map A.agentIdentity implementers ++
        [(A.executionActorId r,A.executionActorIncarnation r) | r <- reviewers]
      trees = [A.worktreeId tree | agent <- implementers, Just tree <- [A.agentBoundWorktree agent]]
      distinct xs = nub xs == xs
  require (grants == G.workers plan && distinct identities &&
           length trees == length grants && distinct trees && distinct (map (tip . fst) rows))
    "Expected independent reviewers and disjoint workers for every assignment."
  mapM_ (\(checked,approval) -> require (
    checkpointBasis approval == AssignedTask (assignment checked) &&
    checkpointCandidate approval == candidate checked) "Missing approval of the exact candidate.") rows

-- Create a merge object without an index or a working tree. Binding the
-- union of changed blob IDs also rules out unreviewed merge-driver output.
merged :: Runs e => GitOid -> [GitOid] -> Attempt e GitOid
merged start = go start [start]
  where
    go previous _ [] = pure (Right previous)
    go previous prior (next:rest) =
      let lineage = prior ++ [next] in
      step (objectId ["merge-tree","--write-tree",renderGitOid previous,renderGitOid next]) $ \tree ->
      step (commit tree lineage "Merge independently reviewed assignments") $ \rev ->
      go rev lineage rest

-- An ignored local file is absent from the preflight status. A new
-- tracked path must still leave that file untouched.
fastForward :: GitOid -> [Text]
fastForward joined = ["merge","--ff-only","--no-edit","--no-overwrite-ignore",renderGitOid joined]

integrate :: Runs e => G.Plan -> [(Check, ReviewedCheckpoint)] -> Attempt e Joined
integrate plan accepted = Cmd.quiet $
  step (pure (approved plan accepted)) $ \() ->
  step (preflight start) $ \() ->
  step (merged start tips) $ \joined ->
  step (parents joined (start:tips)) $ \() ->
  step (diff start joined rawOptions) $ \raw ->
  step (pure (require (expected == raw) "Joined paths, modes or blobs differ from the approved patch.")) $ \() ->
  step (diff start joined ["--check"]) $ \_ ->
  step (C.runChecks joined (G.integrated plan)) $ \receipt ->
  step (preflight start) $ \() ->
  step (git (fastForward joined)) $ \_ ->
  step (preflight joined) $ \() ->
  pure (Right (Joined joined receipt))
  where
    start = G.revision plan
    tips = map (tip . fst) accepted
    expected = T.concat [meta <> "\0" <> path <> "\0" | (path,meta) <- sort
      (concat [rows | (Check _ _ _ (Evidence rows _ _),_) <- accepted])]

offlineChecks :: [(Text, Bool)]
offlineChecks =
  [ ("single parent", isRight (parentsOf [old] [old]))
  , ("wrong base", isLeft (parentsOf [old] [other]))
  , ("extra parent", isLeft (parentsOf [old] [old,other]))
  , ("ordered merge", isRight (parentsOf [old,other] [old,other]))
  , ("parent reordering", isLeft (parentsOf [old,other] [other,old]))
  , ("regular patch", ok False raw)
  , ("implementation and new test", ok True (raw <> added))
  , ("creation needs grant", not (ok False added))
  , ("repeated path", not (ok True (raw <> raw)))
  , ("unexpected path", not (ok True (T.replace file "extra.py" raw)))
  , ("empty patch", not (ok True ""))
  , ("gitlink", not (ok True (T.replace " 100644 " " 160000 " raw)))
  , ("mode change", not (ok True (T.replace " 100644 " " 100755 " raw)))
  , ("same blob", not (ok True (T.replace new old raw)))
  , ("untrusted oid", not (validOid "--all"))
  , ("large patch", isLeft (bounded ("\n@@ " <> T.replicate 8192 "a")))
  , ("binary patch", isLeft (bounded ("\n@@ x\nBinary files y")))
  , ("retry staged creation", status True "AM " testFile)
  , ("retry staged edit", status False "MM " file)
  , ("outside grant", not (status True " M " "sibling"))
  , ("reject deletion", not (status True " D " file))
  , ("creation disabled", not (status False "?? " testFile))
  ]
  where
    [old,new,other,zero] = map (T.replicate 40) ["a","b","c","0"]
    parentsOf want got = ancestry (GitOid new) (map GitOid want) (T.unwords (new:got))
    file = "src/api.py"
    testFile = "tests/test_api.py"
    raw = ":100644 100644 " <> old <> " " <> new <> " M\0" <> file <> "\0"
    added = ":000000 100644 " <> zero <> " " <> new <> " A\0" <> testFile <> "\0"
    test = C.CheckSpec C.PythonUnittest testFile
    grant permit = case G.prepare C.pythonProject (G.Batch (GitOid old)
      [G.AssignmentSpec "api" "repair" [file,testFile] permit [test]] [test]) of
      Right plan | [worker] <- G.workers plan -> worker
      Right _ -> error "Expected exactly one test worker"
      Left issue -> error (T.unpack issue)
    ok create = isRight . entries (grant create)
    status create code path = isRight (changed (grant create) (code <> path <> "\0"))
