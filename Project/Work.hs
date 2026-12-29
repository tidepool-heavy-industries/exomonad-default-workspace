{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MonoLocalBinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE TypeApplications #-}

-- Authored project requests and exact-source review. Context, workspace and
-- installed tools remain explicit choices at each spawn.
module Project.Work
  ( task, projectPrompt, taskContext, reviewContext, decisionContext
  , withDecision, updateDecision, designQuestion, raiseQuestion, resolveQuestion
  , WorkspaceEffects, workspaceAgentSpec, CodingEffects, CodingRequirements, coderSpec, coderSpecFor, WorkAdmissionError (..)
  , spawnTask, implement, reviewCandidate, reviewCommit, requestReview, repair
  , candidateAtSubmission, reviewCandidateAtSubmission, admitReviewedCheckpoint
  , requestIncorporation, consultDesign, unownedPaths
  ) where

import Control.Monad.Freer (Eff, Member)
import Data.Text (Text)
import qualified Data.Text as Text
import Tidepool.Actors.Exomonad
import Tidepool.Effects.Authored (FsRead, FsWrite)
import Tidepool.Effects.Core
  ( Actor, ActorContext, AgentLaunch, AgentInspection, AgentControl, Commands
  , BoundWorktree, WorktreeRegistry, WorktreeAllocation, WorktreeIntegration
  , Notifications, Jev, Console, Reflect, Source, Journal, RepoEvent, ResourceScopes, Sleep, GitRef (..))
import Tidepool.Agent.Contract (AgentSpec (afterTurn), ConcurrentEffects, HasInstalledAgentApi, KnownToolEffects)
import Tidepool.Introspection (Introspection)
import Tidepool.Model (Model, KnownFamily, SpawnAgent)
import qualified Project.WorkspaceSpec as Installed
import qualified Project.Tools as Tools
import qualified Project.Watchdog as Watchdog
import Tidepool.Worktree (renderGitOid)
import qualified Tidepool.Command as Cmd
import Exomonad.Contrib.Types
import Project.Evidence (numstatFiles)
import Exomonad.Workspace (workspacePrompt)

-- This workspace chooses its installed API directly. The runtime does not
-- infer tools or authority from the worker's task, prompt, model or label.
type WorkspaceEffects =
  '[Replies, Watches, ActorContext, AgentLaunch, AgentInspection, AgentControl
   , BoundWorktree, WorktreeRegistry, WorktreeAllocation, WorktreeIntegration
   , Notifications, Jev, Commands, Console, Actor, Reflect
   , Source, Journal, RepoEvent, ResourceScopes, Sleep, Introspection, Abort]

workspaceAgentSpec :: AgentSpec (Tools.WorkspaceTools WorkspaceEffects) WorkspaceEffects
workspaceAgentSpec = Installed.agentSpec

-- Only assigned coders need file tools. Reviewer and specialist specs still
-- instantiate the ordinary workspace row.
type CodingEffects = FsRead ': FsWrite ': WorkspaceEffects

-- The lead and workers install the same policy with their own effect rows.
type CodingRequirements effects =
  ( KnownToolEffects effects, ConcurrentEffects effects
  , Member Commands effects, Member Abort effects, Member Watches effects, Member Console effects
  , Member Jev effects, Member Reflect effects, Member Replies effects
  , Member BoundWorktree effects, Member FsRead effects, Member FsWrite effects
  , Member Journal effects, Member Notifications effects, Member ActorContext effects )

coderSpec :: CodingRequirements effects => AgentSpec (Tools.CodingTools effects) effects
coderSpec = coderWith mempty

-- Scope is supplied by the issuing assignment for both fresh and captured
-- workers. The check covers observed publications. Integration still checks
-- all changed paths in the submitted commit.
coderSpecFor :: Task -> AgentSpec (Tools.CodingTools CodingEffects) CodingEffects
coderSpecFor job = coderWith (Watchdog.stayWithin (ownedPaths job))

coderWith :: CodingRequirements effects => Watchdog.Rules -> AgentSpec (Tools.CodingTools effects) effects
coderWith additional = (Tools.withFileTools Installed.agentSpec)
  { afterTurn = Just (Watchdog.watchWith (additional <> Watchdog.codingRules)) }

-- Admission failure retains a successfully spawned idle actor when only its
-- request was refused. Execution and authored Outcome errors remain separate.
data WorkAdmissionError
  = WorkSpawnRefused SpawnError
  | WorkRequestRefused AgentRef RequestError
  deriving (Show)

task :: Text -> Text -> [Text] -> Text -> GitOid -> Task
task name objective owned accept source = Task
  { taskName = name
  , planPath = ".exomonad/WORKBENCH.md"
  , taskSource = source
  , obligation = objective
  , rationale = ""
  , ownedPaths = owned
  , acceptance = accept
  , acceptedDecisions = []
  }

-- Keys are the workspace's authored resource names; selecting prose grants no
-- permission and does not create a runtime role.
projectPrompt :: Text -> Text
projectPrompt name = case workspacePrompt name of
  Just body -> body
  Nothing -> error ("Missing configured project prompt: " <> Text.unpack name)

taskContext :: Task -> Text
taskContext task = Text.unlines $
  [ "Plan: " <> planPath task
  , "Source: " <> renderGitOid (taskSource task)
  , "Obligation: " <> obligation task
  , "Why: " <> rationale task
  , "Owned source: " <> Text.intercalate ", " (ownedPaths task)
  , "Acceptance: " <> acceptance task
  , "Open the owned files with browse. Use edit or write, then run focused checks with bash. Put respond on the final line of a Haskell cell."
  ] ++ map decisionContext (acceptedDecisions task)

-- Only call after the owning decision and source incorporation have been checked.
-- Replace this question's old decision; keep unrelated accepted choices intact.
withDecision :: AcceptedDecision -> Task -> Task
withDecision decision task = task
  { taskSource = decisionSource decision
  , acceptedDecisions = filter (not . sameQuestion (decisionQuestion decision) . decisionQuestion)
      (acceptedDecisions task) ++ [decision]
  }

raiseQuestion :: Question -> Attention -> Attention
raiseQuestion question current = filter (not . sameQuestion question) current ++ [question]

-- An answer for an older revision of a question cannot clear its newer finding.
resolveQuestion :: AcceptedDecision -> Attention -> Attention
resolveQuestion decision = filter (/= decisionQuestion decision)

-- Render only the actionable answer and its exact correlation. Detailed question
-- evidence remains recoverable from the retained question and named source.
decisionContext :: AcceptedDecision -> Text
decisionContext decision = Text.unlines
  [ questionKey question <> " @" <> renderGitOid (questionSource details) <> " " <> questionPlan details
  , questionFinding details
  , decisionSummary decision
  , "Decision source: " <> renderGitOid (decisionSource decision)
  , Text.intercalate "; " (decisionEvidence decision)
  ]
  where
    question = decisionQuestion decision
    details = questionDetails question

updateDecision
  :: (Member Abort effects, Member Replies effects)
  => Request result -> AcceptedDecision -> Eff effects RequestUpdate
updateDecision response = updateRequest response . decisionContext

-- Separate creation from activation so a coordinator can prepare every
-- checkout before any of the workers start their typed requests.
spawnTask
  :: (KnownFamily modelFamily, Member (SpawnAgent modelFamily) effects, Member AgentLaunch effects, Member Abort effects)
  => Model modelFamily -> Workspace -> Task -> Eff effects AgentRef
spawnTask model workspace work =
  spawnSubagent (FreshCtx (taskContext work)) workspace
    ((defaultSpawnOptions model (coderSpecFor work))
      { spawnInstructions = Just (projectPrompt "task"), spawnLabel = Just (taskName work) })

implement
  :: (KnownFamily modelFamily, Member (SpawnAgent modelFamily) effects, Member AgentLaunch effects, Member Abort effects, Member Replies effects)
  => Model modelFamily -> Task -> Eff effects (Either WorkAdmissionError (Request (Outcome Candidate), Progress WorkProgress))
implement model work = do
  spawned <- tryAs @SpawnError $ spawnTask model (ForkWorktree currentCheckout) work
  case spawned of
    Left issue -> pure (Left (WorkSpawnRefused issue))
    Right worker -> do
      admitted <- tryAs @RequestError $ requestWithProgress @WorkProgress @(Outcome Candidate) worker work defaultRequestOptions
      pure (either (Left . WorkRequestRefused worker) Right admitted)

-- Exact-scope reviews return findings to their requester because there is no
-- owning Task with which to address a retained implementer.
repairOwnerContext :: RepairOwner -> Text
repairOwnerContext owner = case owner of
  OwnerRepairs -> "Repair owner: your requester. Return Repair findings; it will repair and commission the exact revised source. Do not queue work behind its pending delivery."
  RetainedImplementer actor -> "Repair owner: retained implementer " <> Text.pack (show actor)
    <> ". Use repair for direct follow-up; keep your review pending while its separate request runs."

reviewContext :: ReviewRequest -> Text
reviewContext request = Text.unlines
  [ basisContext
  , "Candidate: " <> renderGitOid (candidateCommit (reviewInput request))
  , "Claimed checks: " <> Text.intercalate "; " (reportedChecks (reviewInput request))
  , "Remaining product gates: " <> Text.intercalate "; " (remainingGates (reviewInput request))
  , ownerContext
  ]
  where
    (basisContext, ownerContext) = case reviewBasis request of
      AssignedTask task -> (taskContext task, repairOwnerContext (repairOwner request))
      ExactScope base owned accept ->
        (Text.unlines
          [ "Base: " <> renderGitOid base
          , "Owned source: " <> Text.intercalate ", " owned
          , "Acceptance: " <> accept
          ], repairOwnerContext OwnerRepairs)

-- A task reviewer can consult a specialist and start a fresh consumer.
-- Both are fresh requests on the selected model. Neither needs to fork.
type TaskReviewEffects modelFamily = SpawnAgent modelFamily ': WorkspaceEffects

taskReviewerSpec :: KnownFamily modelFamily => Model modelFamily
  -> AgentSpec (Tools.WorkspaceTools (TaskReviewEffects modelFamily)) (TaskReviewEffects modelFamily)
taskReviewerSpec _ = Installed.agentSpec

reviewCandidate
  :: (KnownFamily modelFamily, Member (SpawnAgent modelFamily) effects, Member AgentLaunch effects, Member Abort effects, Member Replies effects)
  => Model modelFamily -> Task -> RepairOwner -> Candidate
  -> Eff effects (Either WorkAdmissionError (Request (Outcome ReviewDecision), Progress WorkProgress))
reviewCandidate model work owner candidate =
  reviewWith ((defaultSpawnOptions model (taskReviewerSpec model))
    { spawnPermissions = modelPermissions [allowSpawnAgent model] })
    (taskName work <> " review") (ReviewRequest (AssignedTask work) candidate owner)

reviewCommit
  :: (KnownFamily modelFamily, Member (SpawnAgent modelFamily) effects, Member AgentLaunch effects, Member Abort effects, Member Replies effects)
  => Model modelFamily -> Text -> GitOid -> GitOid -> Text -> [Text]
  -> Eff effects (Either WorkAdmissionError (Request (Outcome ReviewDecision), Progress WorkProgress))
reviewCommit model name base commit accept owned = requestReview model name $
  ReviewRequest (ExactScope base owned accept) (Candidate commit [] []) OwnerRepairs

-- After the original review response settles, a producer can call
-- 'admitReviewedCheckpoint' with its ReviewRequest and Request handle, then
-- publish the returned checkpoint through 'withReviewedCheckpoint'. The router
-- retains it with ordinary progress and decides whether to notify its owner.

-- Ownership gate: which paths a candidate range actually touched outside its
-- declared ownership. A command failure is unavailable evidence, never an
-- empty passing diff.
unownedPaths
  :: (Member Commands effects, Member Abort effects, Member Watches effects)
  => GitOid -> GitOid -> [Text] -> Eff effects [Text]
unownedPaths base candidate owned = do
  let range = renderGitOid base <> ".." <> renderGitOid candidate
  result <- Cmd.run (Cmd.argv ["git", "diff", "--numstat", range])
  case (Cmd.failure result, Cmd.stdout result, Cmd.commandCleanup (Cmd.commandResult result)) of
    (Nothing, Right stat, Cmd.CommandClean) -> pure [path | (_, _, path) <- numstatFiles stat, path `notElem` owned]
    unavailable -> error ("unownedPaths: git diff --numstat " <> Text.unpack range <> " failed: " <> show unavailable)

-- Direct requests and exact-scope reviews keep the ordinary workspace row.
requestReview
  :: (KnownFamily modelFamily, Member (SpawnAgent modelFamily) effects, Member AgentLaunch effects, Member Abort effects, Member Replies effects)
  => Model modelFamily -> Text -> ReviewRequest
  -> Eff effects (Either WorkAdmissionError (Request (Outcome ReviewDecision), Progress WorkProgress))
requestReview model = reviewWith (defaultSpawnOptions model workspaceAgentSpec)

reviewWith
  :: (KnownFamily modelFamily, Member (SpawnAgent modelFamily) effects, Member AgentLaunch effects, Member Abort effects, Member Replies effects
     , HasInstalledAgentApi tools child, KnownEffects child, KnownToolEffects child, ConcurrentEffects child)
  => SpawnOptions modelFamily tools child -> Text -> ReviewRequest
  -> Eff effects (Either WorkAdmissionError (Request (Outcome ReviewDecision), Progress WorkProgress))
reviewWith options name input = do
  spawned <- tryAs @SpawnError $ spawnSubagent (FreshCtx (reviewContext input))
    (ForkWorktree (atRef (GitRef (renderGitOid (candidateCommit (reviewInput input))))))
    (options { spawnInstructions = Just (projectPrompt "review"), spawnLabel = Just name })
  case spawned of
    Left issue -> pure (Left (WorkSpawnRefused issue))
    Right reviewer -> do
      admitted <- tryAs @RequestError $ requestWithProgress @WorkProgress @(Outcome ReviewDecision) reviewer input defaultRequestOptions
      pure (either (Left . WorkRequestRefused reviewer) Right admitted)

-- Exact-scope findings return to the owner. A retained implementer receives an
-- independent caller-owned request; no implicit lifetime transfer is needed.
repair
  :: (Member Abort effects, Member Replies effects)
  => Text -> ReviewRequest -> Candidate -> [Text]
  -> Eff effects (Either ReviewDecision (Request (Outcome Candidate)))
repair name reviewRequest candidate findings = case reviewBasis reviewRequest of
  ExactScope _ _ _ -> pure (Left (Repair candidate findings))
  AssignedTask work -> case repairOwner reviewRequest of
    OwnerRepairs -> pure (Left (Repair candidate findings))
    RetainedImplementer worker -> Right <$> request @(Outcome Candidate) worker
      (RepairTask work candidate findings)
      (defaultRequestOptions { requestLabel = Just name, requestGuidance = Just (projectPrompt "repair") })

requestIncorporation
  :: (Member Abort effects, Member Replies effects)
  => AgentRef -> Text -> Task -> PlanAmendment
  -> Eff effects (Request Incorporation)
requestIncorporation recipient name work amendment = request @Incorporation recipient
  (IncorporationTask work amendment)
  (defaultRequestOptions { requestLabel = Just name, requestGuidance = Just (projectPrompt "incorporate") })

-- Build a complete packet from evidence already bound in the workbench. Record
-- updates add alternatives or narrow the unblocked obligation when needed.
designQuestion :: Task -> Candidate -> Text -> DesignQuestion
designQuestion task candidate finding = DesignQuestion
  { questionPlan = planPath task
  , questionSource = candidateCommit candidate
  , questionFinding = finding
  , questionEvidence = reportedChecks candidate
  , questionAlternatives = []
  , questionUnblocks = [obligation task]
  }

consultDesign
  :: (KnownFamily modelFamily, Member (SpawnAgent modelFamily) effects, Member AgentLaunch effects, Member Abort effects, Member Replies effects, Member Watches effects)
  => DesignSlot modelFamily -> DesignQuestion
  -> Eff effects (Either WorkAdmissionError (Request DesignAnswer, Watch (Either ResponseFailure DesignAnswer)))
consultDesign slot question = do
  let model = specialistModel slot
  spawned <- tryAs @SpawnError $ spawnSubagent (FreshCtx (designContext slot question))
    (ForkWorktree (atRef (GitRef (renderGitOid (questionSource question)))))
    ((defaultSpawnOptions model workspaceAgentSpec)
      { spawnInstructions = Just (projectPrompt "specialist"), spawnLabel = Just (specialistLabel slot) })
  case spawned of
    Left issue -> pure (Left (WorkSpawnRefused issue))
    Right expert -> do
      admitted <- tryAs @RequestError $ request @DesignAnswer expert question defaultRequestOptions
      case admitted of
        Left issue -> pure (Left (WorkRequestRefused expert issue))
        Right reply -> do
          ready <- watch (Just (specialistWatch slot)) (settlement reply)
          pure (Right (reply, ready))

designContext :: DesignSlot modelFamily -> DesignQuestion -> Text
designContext slot question = Text.unlines
  [ "Declared specialist plan: " <> specialistPlan slot
  , "Waiting component: " <> questionPlan question
  , "Source: " <> renderGitOid (questionSource question)
  , "Finding: " <> questionFinding question
  , "Evidence: " <> Text.intercalate "; " (questionEvidence question)
  , "Alternatives: " <> Text.intercalate "; " (questionAlternatives question)
  , "Unblocks: " <> Text.intercalate "; " (questionUnblocks question)
  ]
