{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module Project.Implementer (forkImplementers) where

import Tidepool.Abort (Abort, abort)
import Control.Monad.Freer (Eff, Member)
import Data.Text (Text)
import qualified Data.Text as T
import Exomonad.Contrib.Types (Candidate (..), Outcome (..), Task (..), RepairTask (..))
import GHC.Generics (Generic)
import qualified Project.Assignments as G
import qualified Project.CandidateChecks as C
import qualified Project.Edit as Edit
import Project.Forks (candidateHere, forkTasksUsing)
import Project.Inspect (InspectionEffects, settle)
import qualified Project.Integration as I
import qualified Project.Lenses as L
import qualified Project.Watchdog as W
import Project.WorkflowExamples (CandidateAdmission)
import Tidepool.Actors.Exomonad
  ( AgentLaunch, Replies, GitOid, renderGitOid, SpawnOptions(spawnInstructions,
    spawnLabel), SpawnError (..), SpawnContext(FreshCtx), defaultSpawnOptions, spawnSubagent )
import Tidepool.Aeson.FromJSON (FromJSON)
import Tidepool.Agent.Contract
  ( AgentSpec (..), type (:-), Call, JsonSchema, Sync, defaultSpec, presentWith, syncTool, raiseContextOrdered )
import Tidepool.Agent.Reply (RequestScope (..), RequestScopeError (..), currentRequest)
import Tidepool.Effects.Authored (FsWrite)
import Tidepool.Effects.Core (BoundWorktree)
import Tidepool.Model (KnownFamily, Model, SpawnAgent)

type Implementing = FsWrite ': BoundWorktree ': InspectionEffects

newtype Commit = Commit { summary :: Text } deriving Generic
instance FromJSON Commit
instance JsonSchema Commit

newtype Obstacle = Obstacle { reason :: Text } deriving Generic
instance FromJSON Obstacle
instance JsonSchema Obstacle

data NewFile = NewFile { path :: Text, contents :: Text } deriving Generic
instance FromJSON NewFile
instance JsonSchema NewFile

data Tools mode = Tools
  { inspection :: L.Inspection mode
  , edit :: mode :- Sync (Call Edit.Input (Either Edit.Failure Edit.Receipt))
  , write :: mode :- Sync (Call NewFile (Either Edit.Failure Edit.Receipt))
  , submit_candidate :: mode :- Sync (Call Commit Text)
  , report_blocker :: mode :- Sync (Call Obstacle Text)
  } deriving Generic

implementerSpec :: G.Assignment -> AgentSpec Tools Implementing
implementerSpec grant = defaultSpec
  { specTools = Tools (L.inspectionWith L.ByRange (const (authorized grant)))
      (presentWith Edit.render $ syncTool "Apply exact edits [{old,new}] to a browsed owned path." editOwned)
      (presentWith Edit.render $ syncTool "Create an absent owned file when the assignment allows creation." createOwned)
      (presentWith id $ syncTool
        "Run checks and respond with the checked Outcome Candidate. This completes your request. After Reply submitted, finish in one sentence. On failure repair and retry."
        (\(Commit message) -> raiseContextOrdered (reply grant (publish grant message))))
      (presentWith id $ syncTool "Stop with the specific reason you cannot submit." $
        \(Obstacle why) -> raiseContextOrdered (reply grant (const (pure (block why)))))
  , afterTurn = Just (W.watchWith (W.openRequest <> focus))
  }
  where
    focus = W.exactRule "focus_patch" W.Third $ \sample -> case W.signal sample of
      W.Inspecting -> Just (W.Advise "Make the smallest useful edit now. submit_candidate runs checks and sends the typed reply. After Reply submitted, finish in one sentence.")
      _ -> Nothing
    editOwned input@(Edit.Input file _)
      | G.permits grant file = guarded (Edit.editFile input)
      | otherwise = pure (Left (Edit.Problem "Edit only your assigned files."))
    createOwned (NewFile file body)
      | G.mayCreate grant && G.permits grant file = guarded (Edit.writeFile (Edit.Write file Edit.Create body))
      | otherwise = pure (Left (Edit.Problem "Creation is not authorized for this path."))
    guarded change = raiseContextOrdered (authorized grant) >>= either (pure . Left . Edit.Problem) (const change)
    block why | T.null (T.strip why) = Left "Describe the obstacle."
              | otherwise = Right (Blocked why [])

type OutcomeForTip = Either Text (Outcome Candidate)

-- The retained worker receives a new typed request on a repair, with the
-- original assignment and the exact parent the reviewer inspected.
type Respond = OutcomeForTip -> Eff Implementing Text

active :: G.Assignment -> Eff Implementing (Either Text (GitOid,Respond))
active grant = do
  scope <- currentRequest @Task @(Outcome Candidate)
  case scope of
    RequestActive _ work | work == G.job grant -> pure (open scope (taskSource work))
    RequestUnavailable RequestTypeMismatch -> do
      repair <- currentRequest @RepairTask @(Outcome Candidate)
      pure $ case repair of
        RequestActive _ note | repairAssignment note == G.job grant ->
          open repair (candidateCommit (repairInput note))
        _ -> Left "No matching repair request."
    RequestUnavailable NoCurrentRequest ->
      pure (Left "Request closed. Finish with a short summary. The tool already handled your reply.")
    _ -> pure (Left "No matching active assignment.")
  where
    open :: RequestScope a (Outcome Candidate) -> GitOid -> Either Text (GitOid,Respond)
    open scope parent = Right (parent,\result -> settle (pure scope) (const result))

authorized :: G.Assignment -> Eff Implementing (Either Text ())
authorized grant = fmap (const ()) <$> active grant

reply :: G.Assignment -> (GitOid -> Eff Implementing OutcomeForTip) -> Eff Implementing Text
reply grant act = do
  target <- active grant
  case target of
    Right (parent,respond) -> act parent >>= respond
    Left why -> pure why

publish :: G.Assignment -> Text -> GitOid -> Eff Implementing OutcomeForTip
publish grant message parent = do
  result <- I.commitCandidate grant parent message
  case result of
    Left why -> pure (Left why)
    Right receipt -> do
      proposed <- candidateHere [C.summary receipt] ["Independent review and integrated replay"]
      pure (either (Left . T.pack . show) (Right . Produced) proposed)

-- The workbench and its instructions travel together. Only the plan's tasks
-- can receive a writer, each forked at its own committed source.
forkImplementers :: (KnownFamily f, Member (SpawnAgent f) e, Member AgentLaunch e, Member Abort e, Member Replies e)
  => Model f -> G.Plan -> Eff e [CandidateAdmission]
forkImplementers model plan = forkTasksUsing spawn (map G.job grants)
  where
    grants = G.workers plan
    spawn checkout work = case filter ((== work) . G.job) grants of
      [grant] -> spawnSubagent (FreshCtx (assignment work)) checkout
        ((defaultSpawnOptions model (implementerSpec grant))
          {spawnLabel = Just (taskName work), spawnInstructions = Just instructions})
      _ -> abort (SpawnRefused "Expected a unique authorized assignment.")
    assignment work = T.unlines
      [ obligation work, "Owned files " <> T.intercalate ", " (ownedPaths work)
      , "Base " <> renderGitOid (taskSource work), acceptance work ]
    instructions = T.unlines
      [ "Open the owned files with browse. Use find_files or search_text for related definitions."
      , "Make a focused edit. For an authorized new file, write takes its path and contents."
      , "Call submit_candidate with a short commit summary. It runs your checks in isolation, commits a passing patch and handles respond for you."
      , "On a failed check, fix your files and retry. Reply submitted means the lead has your candidate. Finish in one sentence."
      , "For a new repair request, address its finding on your current tip and submit again. Use report_blocker for a concrete obstacle." ]
