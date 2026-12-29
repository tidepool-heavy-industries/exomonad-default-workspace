{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module Project.PatchReview (reviewAll, reviewerSpec, Verdict (..), verdict, checks) where

import Control.Monad.Freer (Eff, Member)
import Data.Text (Text)
import qualified Data.Text as T
import Exomonad.Contrib.Types
import GHC.Generics (Generic)
import Project.Inspect (settle)
import Project.Integration (Check, assignment, actor, candidate, patch, tip, tests, verifyRepair)
import Project.Forks (Submission(..))
import qualified Project.CandidateChecks as C
import qualified Tidepool.Actors.Exomonad as A
import qualified Project.Browse as B
import qualified Project.Slots as Slots
import Project.Lenses (byRange, recallPage)
import qualified Project.Watchdog as W
import Tidepool.Actors.Exomonad
  ( Abort, tryAs, RequestError, SpawnError
  , AgentLaunch, Workspace(ForkWorktree), atRef, Replies, ResponseResult(responseValue),
    defaultRequestOptions, Watches, settledResponse, await, renderGitOid, request,
    SpawnOptions(spawnLabel), SpawnContext(FreshCtx), defaultSpawnOptions, spawnSubagent )
import Tidepool.Aeson.FromJSON (FromJSON)
import Tidepool.Agent.Reply (currentRequest)
import Tidepool.Agent.Contract
  ( AgentSpec (..), type (:-), Call, Sync, JsonSchema, defaultSpec, presentWith, tool, syncTool )
import Tidepool.Effects.Authored (FsRead)
import Tidepool.Effects.Core (ActorContext, Commands, GitRef (..), Jev, Journal, Notifications, Reflect)
import Tidepool.Model (Model, KnownFamily, SpawnAgent)

data Verdict = Verdict { approve :: Bool, rationale :: Text } deriving (Generic)
instance FromJSON Verdict
instance JsonSchema Verdict

data ReviewTools mode = ReviewTools
  { browse :: mode :- Sync (Call B.Request (Either Text B.Page))
  , recall_page :: mode :- Sync (Call Slots.Recall (Either Text Text))
  , decide_review :: mode :- Call Verdict Text
  } deriving (Generic)

verdict :: Verdict -> ReviewRequest -> Either Text (Outcome ReviewDecision)
verdict (Verdict yes reason) current
  | T.null (T.strip reason) = Left "Explain the decisive evidence or the repair needed."
  | yes = Right (Produced (Accepted (ReviewedCandidate (reviewBasis current) proposal [] reason)))
  | otherwise = Right (Produced (Repair proposal [reason]))
  where proposal = reviewInput current

reviewing :: W.Rules
reviewing = W.openRequest <> W.exactRule "review_ready" W.Repeated detect
  where
    detect sample | W.Inspecting <- W.signal sample =
      Just (W.Advise "Your patch and check receipt are in the first message. Use decide_review now, including the remaining concern if you cannot approve.")
    detect _ = Nothing

type Reviewing = '[Replies, FsRead, Reflect, ActorContext, Notifications, Jev, Journal, Abort]

reviewerSpec :: AgentSpec ReviewTools Reviewing
reviewerSpec = defaultSpec
  { specTools = ReviewTools
      (presentWith (either id Slots.present) $ syncTool
        "Read the surrounding source. Use just path for 240 lines. Different starting lines stay visible together."
        (B.readPage . byRange))
      recallPage
      $ presentWith id $ tool
      "Settle the assigned patch review. Give approve and a concrete rationale. If declining, state the smallest required repair."
      (settle currentRequest . verdict)
  , afterTurn = Just (W.watchWith reviewing)
  }

brief :: Check -> Text
brief check = T.unlines
  [ "Review only this patch against its assignment. Check correctness, meaningful coverage and regressions."
  , obligation job
  , "Base " <> renderGitOid (taskSource job) <> "  Tip " <> renderGitOid (tip check)
  , "Worker submission " <> T.intercalate ", " (reportedChecks (candidate check))
  , "Independently replayed " <> C.summary (tests check)
  , patch check
  , "You own the verdict. Use browse once if a helper or oracle needs checking. The diff is complete."
  , "Call decide_review with approve and a concrete rationale. It sends the typed review reply. After Reply submitted, finish in one sentence." ]
  where job = assignment check

-- A negative verdict can authorize one more request to the same worker.
-- Only acceptance of that worker's new tip by a fresh reviewer can merge it.
data Decision = Approved ReviewedCheckpoint | Changes [Text]

decide :: Candidate -> Either ReviewEvidenceIssue ReviewedCheckpoint -> Either Text Decision
decide _ (Right checkpoint) = Right (Approved checkpoint)
decide expected (Left (CheckpointNeedsRepair actual notes))
  | expected == actual && not (null notes) && all (not . T.null . T.strip) notes = Right (Changes notes)
  | otherwise = Left "Repair must identify the exact candidate and a concrete finding."
decide _ (Left issue) = Left (T.pack (show issue))

reviewAll :: (KnownFamily f, Member (SpawnAgent f) effects, Member AgentLaunch effects,
              Member Replies effects, Member Watches effects, Member Commands effects, Member Abort effects)
  => Model f -> [Check] -> Eff effects (Either Text [(Check,ReviewedCheckpoint)])
reviewAll model batch = do
  pending <- mapM launch batch
  first <- mapM (either (pure . Left) observe) pending
  case sequence first of
    Left issue -> pure (Left issue)
    Right decisions -> do
      requested <- mapM repair (zip batch decisions)
      sequence <$> mapM (either (pure . Left) id) requested
  where
    launch check = do
      let job = assignment check
          input = ReviewRequest (AssignedTask job) (candidate check) (RetainedImplementer (actor check))
          label = taskName job <> " review"
      started <- tryAs @SpawnError $ spawnSubagent (FreshCtx (brief check))
        (ForkWorktree (atRef (GitRef (renderGitOid (tip check)))))
        ((defaultSpawnOptions model reviewerSpec) {spawnLabel = Just label})
      case started of
        Left issue -> pure (Left (T.pack (show issue)))
        Right reviewer -> do
          result <- tryAs @RequestError $ request @(Outcome ReviewDecision) reviewer input defaultRequestOptions
          pure (either (Left . T.pack . show) (Right . (,,) input reviewer) result)

    observe (input, reviewer, reply) = do
      ready <- await (settledResponse reply)
      case ready of
        Right (Right receipt)
          | let issued = A.responseExecution receipt
          , A.agentIdentity reviewer == (A.executionActorId issued,A.executionActorIncarnation issued)
          , A.WorktreeObserved tree start state <- A.responseWorktree receipt
          , Just (A.treeId tree) == fmap A.worktreeId (A.agentBoundWorktree reviewer)
          , start == candidateCommit (reviewInput input) && A.sourceHead tree == start
          , A.baseHead state == start && null (A.committedPaths state) ->
              decide (reviewInput input) <$> admitReviewedCheckpoint input reply
          | otherwise -> pure (Left "Review actor or checkout mismatch.")
        failure -> pure (Left (T.pack (show failure)))

    repair (check, Approved ok) = pure (Right (pure (Right (check,ok))))
    repair (check, Changes notes) = do
      let message = "Repair your last submission, then call submit_candidate again. Reviewer findings:\n"
            <> T.unlines notes
      result <- tryAs @RequestError $ request @(Outcome Candidate) (actor check)
        (RepairTask (assignment check) (candidate check) notes)
        (defaultRequestOptions { A.requestGuidance = Just message })
      pure (either (Left . T.pack . show) (Right . recheck check) result)

    recheck check reply = do
      ready <- await (settledResponse reply)
      case ready of
        Right (Right receipt) -> case responseValue receipt of
          Blocked why _ -> pure (Left ("Repair blocked. " <> why))
          Produced updated -> do
            checked <- verifyRepair check
              (Submitted (assignment check) (actor check) receipt {responseValue = updated})
            case checked of
              Left why -> pure (Left why)
              Right new -> do
                result <- launch new >>= either (pure . Left) observe
                pure $ case result of
                  Right (Approved ok) -> Right (new,ok)
                  Right (Changes notes) -> Left ("Repair limit reached. " <> T.unlines notes)
                  Left issue -> Left issue
        failure -> pure (Left (T.pack (show failure)))

checks :: [(Text, Bool)]
checks =
  [ ("repair", permitted expected ["Handle empty input."])
  , ("empty finding", not (permitted expected [" "]))
  , ("no finding", not (permitted expected []))
  , ("changed candidate", not (permitted expected {reportedChecks = []} ["x"]))
  ]
  where
    expected = Candidate (A.GitOid (T.replicate 40 "3")) ["replayed"] []
    permitted actual notes = case decide expected (Left (CheckpointNeedsRepair actual notes)) of
      Right (Changes findings) -> findings == notes
      _ -> False
