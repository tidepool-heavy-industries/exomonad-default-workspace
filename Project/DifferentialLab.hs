{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module Project.DifferentialLab (Lab, Tools, differentialSpec, investigate) where

import Control.Monad.Freer (Eff, Member)
import Data.Text (Text)
import qualified Data.Text as T
import Exomonad.Contrib.Types (Candidate (..), reviewCandidateAtSubmission)
import GHC.Generics (Generic)
import Project.CheckedGit (Runs, headOid, require, shown)
import qualified Project.ExperimentLedger as L
import Project.LabWorker (Question (..), labWorker)
import qualified Project.Sandbox as Box
import qualified Project.Watchdog as W
import qualified Tidepool.Actor.Record as R
import Tidepool.Actors.Exomonad
  ( tryAs, RequestError, SpawnError
  , AgentLaunch, Actor, Workspace(ForkWorktree), atRef, GitOid, Replies, renderGitOid
  , agentIdentity, responseExecution, responseValue, responseWorktree
  , executionActorId, executionActorIncarnation
  , RequestOptions(requestLabel, requestGuidance), defaultRequestOptions
  , settledResponse, await, request, SpawnOptions(spawnLabel), SpawnContext(FreshCtx)
  , defaultSpawnOptions, spawnSubagent )
import Tidepool.Aeson.FromJSON (FromJSON)
import Tidepool.Aeson.Value (ToJSON)
import Tidepool.Agent.Contract
  ( AgentSpec (..), type (:-), Call, Sync, JsonSchema, defaultSpec, presentWith
  , syncTool, raiseContextOrdered )
import Tidepool.Effects.Core (Reflect, ActorContext, GitRef (..), Jev, Journal, Notifications)
import Tidepool.Model (KnownFamily, Model, SpawnAgent)

type Lab f e =
  (KnownFamily f, Runs e, Member AgentLaunch e, Member Actor e, Member Replies e,
   Member (SpawnAgent f) e, Member Reflect e, Member ActorContext e,
   Member Notifications e, Member Journal e, Member Jev e)
type Experiment input obs =
  (JsonSchema input, FromJSON input, ToJSON input, ToJSON obs, Eq obs)

data Tools mode = Tools { start_lab :: mode :- Sync (Call Question Text) } deriving Generic

differentialSpec :: (Lab f e, Experiment input obs)
                 => Model f -> (GitOid -> L.RunnerSpec input obs) -> AgentSpec Tools e
differentialSpec model build = defaultSpec
  { specTools = Tools $ presentWith id $ syncTool
      "Pass the goal in one sentence. A fresh investigator reads the control and probes both programs. Returns all checked results and job references." $
      \(Question topic) -> raiseContextOrdered $ do
        base <- headOid
        either pure (\rev -> investigate model (build rev) topic) base
  , afterTurn = Just (W.watchWith mempty) }

investigate :: (Lab f e, Experiment input obs) => Model f -> L.RunnerSpec input obs -> Text -> Eff e Text
investigate model plan topic
  | not (all (Box.validOid . renderGitOid . L.revision) [source, L.witness plan]) =
      pure "Pin both programs to full Git revisions."
  | null files || not (all (\file -> Box.sourcePath file && file `elem` L.sources source) files) =
      pure "Select visible files from the control program."
  | otherwise = do
      admitted <- tryAs @SpawnError $ spawnSubagent (FreshCtx brief) (ForkWorktree (atRef (GitRef (renderGitOid rev))))
        ((defaultSpawnOptions model (labWorker plan)) {spawnLabel = Just "experiment"})
      case admitted of
        Left err -> pure (shown err)
        Right worker -> do
          owner <- R.start (L.ledger plan worker)
          let api = R.client owner
          issued <- tryAs @RequestError $ request @L.Finding worker (L.ticket api)
            (defaultRequestOptions {requestGuidance = Just guidance, requestLabel = Just "experiment"})
          outcome <- case issued of
            Left err -> pure (Left (shown err))
            Right pending -> do
              result <- await (settledResponse pending)
              records <- R.call (L.records api) ()
              pure $ case result of
                Right (Right reply) -> do
                  let execution = responseExecution reply
                  require (agentIdentity worker ==
                    (executionActorId execution,executionActorIncarnation execution))
                    "Unexpected experiment author."
                  _ <- reviewCandidateAtSubmission (Candidate rev [] []) (responseWorktree reply)
                  L.verify records (responseValue reply)
                problem -> Left ("Unsettled request. " <> shown problem)
          _ <- R.finish owner
          pure (either id id outcome)
  where
    source = L.control plan
    rev = L.revision source
    files = L.visibleFiles plan
    brief = T.unlines
      [ topic
      , "Search the control at " <> T.intercalate ", " files <> " and browse the relevant lines. " <> L.instructions plan
      , "The witness is a black box. Form two competing explanations and design small, discriminating samples."
      , "Use the same hypothesis label for related samples. Fold one false lead with fold_branch after two distinct matches." ]
    guidance = "Aim for a small reproducer. Once you have one negative pair folded and one divergence, call respond {}. The ledger sends every tested case. After Reply submitted finish in one sentence."
