{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

module Project.Coordinator (Coordinator, CoordinatorTools, coordinatorSpec, runBatch, checks) where

import Control.Monad.Freer (Eff, Member)
import Data.Either (isLeft, isRight)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Exomonad.Contrib.Types
  ( Task (..), checkpointReceipt, Outcome (..), ReviewDecision (..), reviewRationale )
import GHC.Generics (Generic)
import qualified Project.Assignments as G
import qualified Project.CandidateChecks as C
import Project.Forks (reviewSubmissions, SubmissionReport (..))
import Project.Inspect (Inspecting)
import Project.Implementer (forkImplementers)
import qualified Project.Integration as I
import qualified Project.Lenses as L
import qualified Project.InspectionBudget as Budget
import Project.PatchReview (reviewAll)
import qualified Project.Watchdog as W
import Project.WorkflowExamples (awaitCandidates)
import Tidepool.Actors.Exomonad (AgentLaunch, Replies, renderGitOid, responseValue)
import Tidepool.Aeson.FromJSON (decode)
import Tidepool.Agent.Contract
  ( AgentSpec (..), Call, type (:-), Sync, defaultSpec, presentWith, syncTool, raiseContextOrdered )
import Tidepool.Effects.Core
  ( ConversationTurn (..), ConversationTurnState (..), ConversationRole (..), TurnItem (..), Reflect, reflect )
import Tidepool.Model (KnownFamily, Model, SpawnAgent)

type Coordinator f effects =
  ( KnownFamily f, Inspecting effects, Member (SpawnAgent f) effects
  , Member AgentLaunch effects, Member Replies effects )

data CoordinatorTools mode = CoordinatorTools
  { inspect :: L.Inspection mode
  , coordinate :: mode :- Sync (Call G.Batch Text)
  } deriving (Generic)

coordinatorSpec :: Coordinator f effects => Model f -> C.Catalog -> AgentSpec CoordinatorTools effects
coordinatorSpec model catalog = defaultSpec
  { specTools = CoordinatorTools views $ presentWith id $ syncTool
      ("Delegate when paths are clear. Four scope calls total, including parallel calls. Use find_files {\"glob\":\"*billing*\"} then one browse with also for multiple ranges. After coordinate returns you can use git_diff once. One corrected batch is allowed. Give base (full HEAD), disjoint assignments with name, objective, ownedPaths, allowCreate and checks, and integrationChecks. "
       <> "List every edit and creation in ownedPaths. Use full checkout-relative test paths. Use {\"runner\":\"unittest\",\"target\":\"tests/test_api.py\"}. "
       <> targets <> "Fork, test, review, allow one repair per worker and verify the merged revision.")
      (raiseContextOrdered . coordinateHere model catalog)
  , afterTurn = Just (W.watchWith W.delegation)
  }
  where
    scope = L.inspectionWith L.ByFile (admitRead budget)
    comparison = L.inspectionWith L.ByFile (admitRead diffBudget)
    views = scope { L.git_diff = L.git_diff comparison }
    targets = case map fst (C.registered catalog) of
      [] -> "This profile accepts unittest only. Repeat affected test files under integrationChecks. "
      names -> "Registered project targets: " <> T.intercalate ", " names <> ". "

-- Mailbox reminders and separate result turns do not begin new assignments.
-- Include every attempted inspection in the pending provider batch. A batch
-- that would cross the bound must be narrowed before it can do any work.
type Admission = [ConversationTurn] -> Either Text ()

admitRead :: Member Reflect e => Admission -> L.Lookup -> Eff e (Either Text ())
admitRead _ L.Recall = pure (Right ())
admitRead admit _ = either (Left . T.pack . show) admit <$> reflect depth

depth :: Int
depth = 24

-- Missing-file diagnostics are useful to correct an assignment. They can
-- also turn repeated preflight into unbounded file discovery, so charge
-- coordinate calls from the same history before touching the checkout.
coordinateHere :: Coordinator f e => Model f -> C.Catalog -> G.Batch -> Eff e Text
coordinateHere model catalog batch = do
  history <- reflect depth
  either pure (const (runBatch model catalog batch)) (either (Left . T.pack . show) proposals history)

budget, diffBudget, proposals :: Admission
budget = taskCalls scopeLimit

-- A completed attempt opens one final comparison, including when the lead
-- needs to verify that a refusal left HEAD unchanged. Retrying the batch
-- never replenishes that comparison or grants a fifth discovery call.
diffBudget = taskCalls $ \calls -> case dropWhile (not . answered) calls of
  [] -> scopeLimit calls
  _:later -> limit 1 "Final comparison used. Report the result."
    (filter comparisonCall later)

answered, comparisonCall :: Budget.Issued -> Bool
answered c = proposalCall c && not (null (Budget.outputs c))
comparisonCall c = Budget.tool c == "git_diff"

scopeLimit :: [Budget.Issued] -> Either Text ()
scopeLimit calls = limit 4 "Four scope calls used. Delegate using the known files, or ask for scope."
  (filter comparisonCall (takeWhile (not . answered) calls) ++
   filter (\c -> Budget.tool c `elem` ["find_files","search_text","browse"]) calls)

-- Malformed requests cannot enter the handler or perform a preflight.
proposals = taskCalls $ limit 2 "Both assignment attempts used. Report the obstacle and ask for scope." .
  filter proposalCall

proposalCall :: Budget.Issued -> Bool
proposalCall call = Budget.tool call == "coordinate" && isJust (decode (Budget.arguments call) :: Maybe G.Batch)

limit :: Int -> Text -> [Budget.Issued] -> Either Text ()
limit cap refusal calls
  | Budget.attempts calls <= cap = Right ()
  | otherwise = Left refusal

taskCalls :: ([Budget.Issued] -> Either Text ()) -> Admission
taskCalls admit turns
  | length current >= depth = Left "Task history clipped. Report the obstacle to the operator."
  | otherwise = admit (Budget.issued (reverse current))
  where
    current = takeWhile (not . closed) (reverse turns)
    closed t = case turnState t of
      TurnCompleted _ -> not (any called (turnItems t)) && not (null [() | TurnMessage RoleAssistant _ <- turnItems t])
      _ -> False
    called TurnToolCall{} = True
    called _ = False

runBatch :: Coordinator f effects => Model f -> C.Catalog -> G.Batch -> Eff effects Text
runBatch model catalog batch = case G.prepare catalog batch of
  Left why -> pure (refused why)
  Right plan -> I.admit plan >>= either (pure . refused) (const (launch plan))
  where
    refused = ("Integration refused. " <>)
    launch plan = do
      candidates <- forkImplementers model plan >>= awaitCandidates
      case reviewSubmissions candidates of
        ReadyForReview rows -> I.verify plan rows >>= either (pure . refused) (review plan)
        problem -> pure (refused (T.take 2000 (T.pack (show problem))))
    review plan verified = do
      decisions <- reviewAll model verified
      case decisions of
        Left why -> pure (refused why)
        Right accepted -> do
          joined <- I.integrate plan accepted
          pure $ case joined of
            Left why -> "Integration failed. " <> why
            Right result -> T.unlines $
              [ "Verified merge " <> renderGitOid (I.joinedHead result)
              , "Integrated checks " <> C.summary (I.joinedTests result) ] ++ map approved accepted
    approved (check, proof) =
      let reason = case responseValue (checkpointReceipt proof) of
            Produced (Accepted decision) -> reviewRationale decision
            _ -> "Missing rationale."
      in taskName (I.assignment check) <> " " <> C.summary (I.tests check) <> " approved. " <> reason

checks :: [(Text,Bool)]
checks =
  [ ("early", isRight (budget []))
  , ("four together", isRight (budget [calls 4]))
  , ("oversized parallel batch", isLeft (budget [calls 5]))
  , ("result fragments", isRight (budget [calls 3, done 3]))
  , ("pending fifth", isLeft (budget [calls 4, done 4]))
  , ("recall is free", isRight (budget [calls 3, done 3, turn [TurnToolCall "x" "recall_page" "{}"]]))
  , ("mail is not a reset", isLeft (budget [calls 4, done 4, turn [TurnMessage RoleUser "note"]]))
  , ("next task", isRight (budget [calls 4, done 4, turn [TurnMessage RoleAssistant "finished"]]))
  , ("reused ids", isRight (budget [calls 2,done 2,(calls 2) {turnIdentity = "later"}]))
  , ("one amended batch", isRight (proposals [proposal, rejected, proposal]))
  , ("invalid JSON never touched the checkout", isRight (proposals [malformed,rejected,proposal,rejected,proposal]))
  , ("no path probes", isLeft (proposals [proposal, rejected, proposal, rejected, proposal]))
  , ("new task gets its own budget", isRight (proposals
      [proposal, rejected, proposal, rejected, turn [TurnMessage RoleAssistant "finished"], proposal]))
  , ("preflight diff costs one", isLeft (diffBudget [calls 4, done 4, diff 1]))
  , ("pending coordination", isLeft (diffBudget [calls 4, done 4, proposal, diff 1]))
  , ("malformed proposal", isLeft (diffBudget [calls 4, done 4, malformed, rejected, diff 1]))
  , ("one final diff", isRight (diffBudget (after ++ [diff 1])))
  , ("no extra discovery", isLeft (budget (after ++ [calls 1])))
  , ("final diff preserves unused scope", isRight (budget
      [calls 3, done 3, proposal, rejected, diff 1, done 1, calls 1]))
  , ("earlier diff still spent scope", isLeft (budget
      [calls 3, done 3, diff 1, done 1, proposal, rejected, diff 1, done 1, calls 1]))
  , ("two comparisons together", isLeft (diffBudget (after ++ [diff 2])))
  , ("corrected batch keeps comparison count", isLeft (diffBudget (after ++ [diff 1, done 1, proposal, rejected, diff 1])))
  , ("new task does not inherit final diff", isLeft (diffBudget
      (after ++ [turn [TurnMessage RoleAssistant "finished"], calls 4, done 4, diff 1])))
  , ("clipped", isLeft (budget (replicate depth (turn []))))
  ]
  where
    turn = ConversationTurn "r" (TurnCompleted Nothing) [] Nothing Nothing
    batch = "{\"base\":\"" <> T.replicate 40 "a" <> "\",\"assignments\":[],\"integrationChecks\":[]}"
    proposal = turn [TurnToolCall "p" "coordinate" batch]
    malformed = turn [TurnToolCall "p" "coordinate" (batch <> "}")]
    rejected = (turn [TurnToolResult "p" "refused"]) {turnState = TurnUnknown}
    after = [calls 4, done 4, proposal, rejected]
    diff n = turn [TurnToolCall i "git_diff" "{}" | i <- ids n]
    ids n = map (T.pack . show) [1..(n :: Int)]
    calls n = turn [TurnToolCall i "browse" "{}" | i <- ids n]
    done n = (turn [TurnToolResult i "r" | i <- ids n]) {turnState = TurnUnknown}
