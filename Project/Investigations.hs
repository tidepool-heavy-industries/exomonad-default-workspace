{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

-- | A record actor owns one investigation or one command. The caller retains
-- its control handle. Workers receive only a route for submitting evidence.
module Project.Investigations
  ( Worker, witnessWorker, witnessWorkerWith, witnessTools, math, files
  , Handle, start, startWith, background, backgroundWith
  , status, list, harvest, stop, discard, close
  , Status (..), Admission (..), Receipt (..), Ticket, Proposal, Result (..)
  , propose, proposal, complete, decodeFinding, spawnDisposition
  , Mode (..), Phase (..), Cleanup (..), Stage (..), Assignment (..)
  , Snapshot (..), Finding (..), Command (..), Output (..), Exit (..)
  , Recovery (..), Failure (..), startup, saved, recover, summary, DiscardIssue (..), discardSaved
  ) where

import Tidepool.Abort (Abort, tryAs)
import Control.Monad (foldM, unless, when)
import Control.Monad.Freer (Eff, Member)
import Data.List (find)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Void (absurd)
import GHC.Generics (Generic)
import Project.InvestigationsStore
import qualified Project.Jig as Jig
import qualified Tidepool.Actor as Actor
import qualified Tidepool.Actor.Record as R
import Tidepool.Actors.Exomonad
  ( AgentRef, AgentLaunch, AgentControl, Actor, Notifications, Replies, SpawnAgent
  , NotificationError, NotificationReceipt, sendMessage, agentIdentity, agentBoundWorktree
  , ActorInputOrigin (..), SpawnContext (..), Workspace (..), atRef, defaultSpawnOptions
  , spawnSubagent, SpawnError (..), SpawnRetainedResources (..), SpawnCleanup (..)
  , Request, RequestError, requestWithProgress, requestId, defaultRequestOptions
  , ProgressState (..), ResponseResult (..), ResponseFailure (..), ExecutionReceipt (..)
  , WorktreeEvidence (..), StopOutcome (..), stopAgent, CancelRequestOutcome (..), cancelRequest
  , KnownEffects (knownEffects), Subset, KnownFamily, Model, allowSpawnAgent, modelPermissions )
import Tidepool.Aeson (FromJSON, ToJSON, Value, fromJSON, resultToEither, toJSON)
import qualified Tidepool.Agent.Contract as A
import Tidepool.Agent.Reply
  ( RequestScope (..), currentRequest, reply, ReplyError, replyRequestId, requestIdNumber )
import qualified Tidepool.Command as Cmd
import Tidepool.Command.Types (Job (..))
import Tidepool.Effects.Core
  ( Commands, FsRead, FsWrite, Reflect
  , WorktreeAllocation, BoundWorktree, WorktreeRegistry
  , GitOid (..), GitRef (..), WorktreeHandle (handleReceipt), WorktreeReceipt (sourceHead) )
import Tidepool.Inspection.Display (Display (..), WorkbenchDisplay (..))
import qualified Tidepool.Worktree as WT

type Submit = R.Request (Int, Proposal) (Either Text ())
data Ticket = Ticket Text Submit
newtype Proposal = Proposal Value deriving (Eq, Show)
data Result = Done | Final Proposal | Obstacle Text deriving (Eq, Show)

instance WorkbenchDisplay Ticket where
  workbenchDisplay (Ticket prompt _) = (prompt, False)
instance WorkbenchDisplay Result where
  workbenchDisplay (Obstacle why) = (why, False)
  workbenchDisplay _ = ("Submitted.", False)

proposal :: ToJSON a => a -> Proposal
proposal = Proposal . toJSON

-- | For a compiled worker with no notebook. Acknowledgement comes from
-- the controller after verification and publication, independently of reply.
propose :: (Member Replies e, Member Actor e, ToJSON a) => a -> Eff e (Either Text ())
propose input = do
  scope <- currentRequest @Ticket @Result
  case scope of
    RequestUnavailable why -> pure (Left (shown why))
    RequestActive target (Ticket _ endpoint) ->
      R.call endpoint (requestIdNumber (replyRequestId target), proposal input)

complete :: (Member Abort e, Member Replies e) => Maybe Text -> Eff e Text
complete issue = do
  scope <- currentRequest @Ticket @Result
  case scope of
    RequestUnavailable why -> pure (shown why)
    RequestActive target _ -> either shown absurd <$> tryAs @ReplyError (reply target (maybe Done Obstacle issue))

decodeFinding :: FromJSON a => Finding -> Either Text a
decodeFinding = resultToEither . fromJSON . evidence

-- A pure, domain-specific checker constructs the statement. The worker
-- cannot choose the statement or the request and actor recorded on a finding.
type Verify = Proposal -> Either Text (Text, Value)

proof :: (FromJSON a, ToJSON a) => (a -> Either Text Text) -> Verify
proof check (Proposal input) = do
  value <- resultToEither (fromJSON input)
  fact <- check value
  -- A record decoder can ignore extra fields. Only the decoded witness has
  -- been checked, so persist its own encoding and deduplicate on that value.
  if T.null (T.strip fact) then Left "Empty verified statement." else Right (fact, toJSON value)

type Base = '[Actor, Replies, Notifications, AgentControl, Commands, FsWrite, Abort]
type WorkerEffects modelFamily =
  SpawnAgent modelFamily ': AgentLaunch ': BoundWorktree ': WorktreeRegistry ': WorktreeAllocation
    ': FsRead ': Reflect ': Base

type Spec tools e =
  (A.HasInstalledAgentApi tools e, KnownEffects e, A.KnownToolEffects e, A.ConcurrentEffects e)

data Worker modelFamily = Worker
  { prompt :: Text, source :: Maybe GitOid, model :: Model modelFamily
  , launch :: Handler (WorkerEffects modelFamily) (Either SpawnError AgentRef)
  , verify :: Verify }

data Finish = Finish { blocker :: Maybe Text } deriving (Generic, FromJSON, A.JsonSchema)

data WitnessTools w extra mode = WitnessTools
  { companion :: extra mode
  , submit :: mode A.:- Jig.ProgressTool w
  , finish :: mode A.:- Jig.SettlementTool Finish
  } deriving Generic

-- | Add the same witness protocol to a custom spec, including a file reader.
-- The controller verifies each submission before acknowledging it.
witnessTools :: forall w extra e. (ToJSON w, Member Abort e, Member Replies e, Member Actor e)
             => extra (A.AsServerT (Eff e)) -> Text -> WitnessTools w extra (A.AsServerT (Eff e))
witnessTools tools description = WitnessTools
  { companion = tools
  , submit = A.presentWith (either id (const "Verified and saved.")) $
      A.syncTool description propose
  , finish = A.presentWith id $ A.syncTool
      "Send {} after a verified submission. Otherwise explain the blocker." (complete . blocker)
  }

-- | Supply the model, description of the submit tool, question and pure verifier.
witnessWorker :: forall w f. (KnownFamily f, FromJSON w, ToJSON w, A.JsonSchema w)
              => Model f -> Text -> Text -> (w -> Either Text Text) -> Worker f
witnessWorker selection = witnessWorkerWith selection A.NoTools

-- | Splice additional math tools alongside submit and finish.
witnessWorkerWith :: forall w f extra.
  (KnownFamily f, FromJSON w, ToJSON w, A.JsonSchema w, A.HasInstalledAgentApi extra Jig.MathEffects)
  => Model f -> extra (A.AsServerT (Eff Jig.MathEffects))
  -> Text -> Text -> (w -> Either Text Text) -> Worker f
witnessWorkerWith selection tools description =
  math selection (Jig.mathSpec (witnessTools @w tools description))

math :: (KnownFamily modelFamily, Spec tools e, Subset e Jig.MathEffects, FromJSON a, ToJSON a)
     => Model modelFamily -> A.AgentSpec tools e -> Text -> (a -> Either Text Text) -> Worker modelFamily
math selection spec questionText =
  plan selection spec questionText Nothing

-- | Only an exact commit is admitted. The managed fork starts from tracked
-- content, with no working-copy changes or private state directory.
files :: (KnownFamily modelFamily, Spec tools e, Subset e Jig.InvestigatorEffects, FromJSON a, ToJSON a)
      => Model modelFamily -> A.AgentSpec tools e -> GitOid -> Text -> (a -> Either Text Text) -> Worker modelFamily
files selection spec selected questionText =
  plan selection spec questionText (Just selected)

plan :: (KnownFamily modelFamily, Spec tools e, FromJSON a, ToJSON a)
     => Model modelFamily -> A.AgentSpec tools e -> Text -> Maybe GitOid
     -> (a -> Either Text Text) -> Worker modelFamily
plan selection spec questionText seed check = Worker questionText seed selection
  (tryAs @SpawnError $ spawnSubagent (FreshCtx questionText) workspace (defaultSpawnOptions selection spec))
  (proof check)
  where workspace = maybe SameDir (ForkWorktree . atRef . GitRef . WT.renderGitOid) seed

data Admission = CannotSave Failure | InvalidPlan Text | LaunchRefused Text
  deriving (Eq, Show)

-- Keep original runtime outcomes while the machine is available. Recovery
-- contains observations only and has no route to a live request or command.
data Receipt
  = SpawnRefusal SpawnError
  | RequestRefusal (Int, Int) RequestError
  | SubscriptionRefusal R.AttachmentError
  | Answer Int (Either ResponseFailure (ResponseResult Result))
  | Cancellation Int CancelRequestOutcome
  | Retirement (Int, Int) StopOutcome
  | CommandRefusal Cmd.CommandError
  | CommandStop Cmd.Job (Either Cmd.CommandError ())
  | CommandReceipt Cmd.Job Cmd.CommandResult
  deriving Show

data Status = Status
  { snapshot :: Snapshot, publication :: Publication, receipts :: [Receipt]
  , notices :: [Either NotificationError NotificationReceipt] }
  deriving Show

instance Display Status where displayTree = displayTree . describe
instance Display Admission where displayTree = displayTree . shown

describe :: Status -> Text
describe view = summary (snapshot view) <> case publication view of
  Right _ -> ""
  Left issue -> ", save failed, " <> T.take 160 (shown issue)

shown :: Show a => a -> Text
shown = T.pack . show

data PendingWorker = PendingWorker
  { workerRef :: AgentRef, pendingRequest :: Request Result
  , committedSource :: Maybe GitOid, verifyInput :: Verify }

data State = State
  { owner :: AgentRef, view :: Status, workers :: [PendingWorker], retiring :: [AgentRef]
  , job :: Maybe Cmd.Job, cleanupIssues :: [Text] }

data Controller mode = Controller
  { private :: mode R.:- R.State State
  , begin :: mode R.:- R.Call Submit R.NoReply
  , claim :: mode R.:- R.Call (Int, Proposal) (R.Reply (Either Text ()))
  , update :: mode R.:- R.Event (Int, ProgressState Proposal)
  , answer :: mode R.:- R.Event (Int, Either ResponseFailure (ResponseResult Result))
  , completed :: mode R.:- R.Event Cmd.CommandResult
  , retire :: mode R.:- R.Call () R.NoReply
  , query :: mode R.:- R.Call () (R.Reply Status)
  , cancel :: mode R.:- R.Call () (R.Reply Status)
  , erase :: mode R.:- R.Call () (R.Reply (Either Text Status))
  } deriving Generic

type Handler effects = R.Handler State (R.LocalEffects Controller effects)
type Controls e = (Member Actor e, Member Replies e, Member Notifications e,
                   Member AgentControl e, Member Commands e, Member FsWrite e, Member Abort e)

data Handle = Handle Text (R.ActorHandle Controller)
instance Display Handle where displayTree (Handle name _) = displayTree ("Investigation " <> name)
instance Show Handle where show (Handle name actor) = T.unpack name <> " " <> show actor

client :: Handle -> Controller R.Client
client (Handle _ actor) = R.client actor

status :: Member Actor e => Handle -> Eff e Status
status handle = R.call (query (client handle)) ()

list :: Member Actor e => [Handle] -> Eff e [Status]
list = mapM status

harvest :: Member Actor e => Handle -> Eff e [Finding]
harvest handle = findings . snapshot <$> status handle

stop :: Member Actor e => Handle -> Eff e Status
stop handle = R.call (cancel (client handle)) ()

discard :: Member Actor e => Handle -> Eff e (Either Text Status)
discard handle = R.call (erase (client handle)) ()

-- | Retire the observer only after all work has settled. Closing leaves
-- saved results intact. A subsequent operation must use the durable snapshot.
close :: Member Actor e => Handle -> Eff e (Either Text Status)
close handle@(Handle _ actor) = do
  observed <- status handle
  if active (snapshot observed) then pure (Left "Stop first and wait for terminal status.")
    else do
      outcome <- R.finish actor
      pure $ case outcome of
        Actor.Completed final -> Right (view final)
        Actor.Failed why -> Left (shown why)
        Actor.Cancelled why -> Left (shown why)
        Actor.Unavailable why -> Left (shown why)

type Start e = (Member Actor e, Member FsWrite e, Member Abort e)

start :: (Start e, KnownFamily modelFamily)
      => AgentRef -> Text -> [Worker modelFamily] -> Eff e (Either Admission Handle)
start = startWith Normal

startWith :: (Start e, KnownFamily modelFamily)
          => Mode -> AgentRef -> Text -> [Worker modelFamily] -> Eff e (Either Admission Handle)
startWith attention who name plans
  | null plans = pure (Left (InvalidPlan "Supply at least one worker."))
  | any (T.null . T.strip . prompt) plans = pure (Left (InvalidPlan "Empty worker question."))
  | any (maybe False (not . exactCommit) . source) plans = pure (Left (InvalidPlan "Expected a full commit OID."))
  | otherwise = open who initial $ \state -> R.start $
      R.withModelPermissions (modelPermissions (map (allowSpawnAgent . model) plans))
        (definition state (activate plans))
  where
    initial = Snapshot name attention Running Pending (map assignment plans) [] Nothing []
    assignment w = Assignment (prompt w) (WT.renderGitOid <$> source w) Nothing Nothing Queued
    exactCommit (GitOid oid) = T.length oid `elem` [40, 64]
      && T.all (\c -> c >= '0' && c <= '9' || c >= 'a' && c <= 'f') oid

background :: Start e => AgentRef -> Text -> Cmd.Command -> Eff e (Either Admission Handle)
background = backgroundWith Normal

backgroundWith :: Start e => Mode -> AgentRef -> Text -> Cmd.Command -> Eff e (Either Admission Handle)
backgroundWith attention who name work =
  open who (Snapshot name attention Running Pending [] [] Nothing [])
    (\state -> R.start (definition state (startCommand work)))

open :: Start e => AgentRef -> Snapshot -> (State -> Eff e (R.ActorHandle Controller))
     -> Eff e (Either Admission Handle)
open who initial spawn = do
  published <- create initial
  case published of
    Left issue -> pure (Left (CannotSave issue))
    Right ref -> do
      actor <- spawn (State who (Status initial (Right ref) [] []) [] [] Nothing [])
      let routes = R.client actor
      accepted <- R.trySend (begin routes) (claim routes)
      case accepted of
        Right () -> pure (Right (Handle (key initial) actor))
        Left reason -> do
          _ <- R.finish actor
          failed <- checkpoint ref initial { phase = Blocked, blockers = [reason], cleanup = Released }
          pure (Left (either CannotSave (const (LaunchRefused reason)) failed))

definition :: (KnownEffects e, Controls e) => State -> (Submit -> Handler e ())
           -> R.ActorSpec Controller (R.LocalEffects Controller e)
definition initial launchOne = R.definition ("investigation/" <> key (current initial))
  (Actor.Selected knownEffects) Controller
  { private = initial, begin = launchOne, claim = submitProposal
  , update = R.on mempty onProgress, answer = R.on mempty onAnswer
  , completed = R.on mempty onCommand, retire = retireNext
  , query = const (R.gets view), cancel = stopAll, erase = discardTerminal }

current :: State -> Snapshot
current = snapshot . view

changeView :: (Status -> Status) -> State -> State
changeView f state = state { view = f (view state) }

record :: Receipt -> State -> State
record receipt = changeView (\result -> result { receipts = receipt : receipts result })

withSnapshot :: (Snapshot -> Snapshot) -> State -> State
withSnapshot edit = changeView (\result -> result { snapshot = edit (snapshot result) })

problem :: Text -> State -> State
problem reason = withSnapshot (\snap -> snap { blockers = blockers snap ++ [reason] })

incomplete :: Text -> State -> State
incomplete issue state = state { cleanupIssues = cleanupIssues state ++ [issue] }

-- Every transition goes through the same publication and notification owner.
-- A failed CAS fences further writes. The live state stays queryable.
commit :: Controls e => State -> Handler e ()
commit next = do
  previous <- R.gets view
  let updated = settle next
      snap = current updated
  published <- case publication previous of
    Left issue -> pure (Left issue)
    Right ref -> checkpoint ref snap
  let now = (view updated) { publication = published }
  sent <- if shouldNotify previous now
    then do
      outcome <- sendMessage (owner updated) ("Investigation " <> describe now)
      pure (outcome : notices now)
    else pure (notices now)
  R.put updated { view = now { notices = sent } }

settle :: State -> State
settle state = withSnapshot settleSnapshot state
  where
    settleSnapshot snap
      | not (active snap) = snap
      | not (null (workers state) && null (retiring state)) || job state /= Nothing
        || any ((== Queued) . stage) (assignments snap) = case cleanupIssues state of
          [] -> snap
          issues -> snap { cleanup = Incomplete issues }
      | otherwise = snap {phase = terminal snap, cleanup = release}
    terminal snap
      | phase snap == Stopping = Stopped
      | null (blockers snap) = Completed
      | otherwise = Blocked
    release = case cleanupIssues state of [] -> Released; issues -> Incomplete issues

shouldNotify :: Status -> Status -> Bool
shouldNotify previous now = case mode snap of
  Quiet -> False
  Normal -> null (notices previous) && (blocked || terminal)
  Live -> blocked || terminal || findings old /= findings snap
  where
    old = snapshot previous
    snap = snapshot now
    terminal = active old && not (active snap)
    blocked = blockers old /= blockers snap || case (publication previous, publication now) of
      (Right _, Left _) -> True
      _ -> False

-- | The actionable cause and the worker, if any, still requiring retirement.
-- A partial failure retains the exact child even after confirmed cleanup.
-- Keep the full receipt separately so a short notice can lead with the cause.
spawnDisposition :: SpawnError -> (Text, Maybe AgentRef)
spawnDisposition issue = case issue of
  SpawnInvalidSpec invalid -> (shown invalid, Nothing)
  SpawnRefused why -> (why, Nothing)
  SpawnPartialFailure retained outcome why -> (why, case (retained, outcome) of
    (_, SpawnCleanupConfirmed) -> Nothing
    (SpawnRetainedActor child, _) -> Just child
    (SpawnRetainedWorkspace _, _) -> Nothing)

-- Start one idle agent per mailbox input. Request submission and event
-- attachment do not wait for the worker to execute a model round.
activate :: KnownFamily modelFamily => [Worker modelFamily] -> Submit -> Handler (WorkerEffects modelFamily) ()
activate plans endpoint = do
  state <- R.get
  let snap = current state
      next = length (takeWhile ((/= Queued) . stage) (assignments snap))
  case drop next plans of
    w : rest | phase snap == Running -> do
      launched <- launch w
      after <- case launched of
        Left issue -> do
          let (cause, remaining) = spawnDisposition issue
              identity = case issue of
                SpawnPartialFailure (SpawnRetainedActor child) _ _ -> Just (agentIdentity child)
                _ -> Nothing
              failed = record (SpawnRefusal issue) . problem cause . assign identity Nothing Failed $ state
              observed = case issue of
                SpawnPartialFailure _ (SpawnCleanupUnconfirmed why) _ -> incomplete why failed
                _ -> failed
          maybe (pure observed) (\child -> scheduleRetirement child observed) remaining
        Right child -> do
          let childId = Just (agentIdentity child)
              refuse why = scheduleRetirement child . problem why . assign childId Nothing Failed
          if not (matchingFork w child) then refuse "Worker checkout differs from requested source." state
            else do
              submitted <- tryAs @RequestError $ requestWithProgress @Proposal @Result child
                (Ticket (prompt w) endpoint) defaultRequestOptions
              case submitted of
                Left issue -> refuse (shown issue) (record (RequestRefusal (agentIdentity child) issue) state)
                Right (pending, changes) -> do
                  self <- R.self @Controller
                  let n = requestIdNumber (requestId pending)
                      activeWorker = PendingWorker child pending (source w) (verify w)
                      assigned = assign childId (Just n) Working state
                  progress <- R.attach (update self) ((,) n <$> R.progress changes)
                  settled <- R.attach (answer self) ((,) n <$> R.settlement pending)
                  case settled of
                    Left issue -> do
                      cancellation <- cancelRequest pending
                      scheduleRetirement child $ assignWork n Failed . problem (shown issue)
                        . record (Cancellation n cancellation) . record (SubscriptionRefusal issue) $ assigned
                    Right () -> do
                      let watching = assigned { workers = activeWorker : workers assigned }
                      pure $ case progress of
                        Left issue -> problem (shown issue) (record (SubscriptionRefusal issue) watching)
                        Right () -> watching
      commit after
      unless (null rest) $ do
        self <- R.self @Controller
        R.send (begin self) endpoint
    _ -> pure ()
  where
    assign child req disposition = withSnapshot $ \snap ->
      let (before, after) = break ((== Queued) . stage) (assignments snap)
      in case after of
          [] -> snap
          a : rest -> snap { assignments = before ++ [a {worker = child, request = req, stage = disposition}] ++ rest }

matchingFork :: Worker modelFamily -> AgentRef -> Bool
matchingFork w child = case source w of
  Nothing -> True
  Just expected -> case handleReceipt <$> agentBoundWorktree child of
    Just receipt -> sourceHead receipt == expected && WT.snapshotRef receipt == Nothing
    Nothing -> False

assignWork :: Int -> Stage -> State -> State
assignWork n disposition = withSnapshot $ \snap -> snap
  {assignments = [if request a == Just n then a {stage = disposition} else a | a <- assignments snap]}

number :: PendingWorker -> Int
number = requestIdNumber . requestId . pendingRequest

accept :: PendingWorker -> Proposal -> State -> Either Text State
accept pending input state = do
  (fact, value) <- verifyInput pending input
  let finding = Finding (agentIdentity (workerRef pending)) (number pending) fact value
  pure $ withSnapshot (\snap -> if finding `elem` findings snap then snap
    else snap {findings = findings snap ++ [finding]}) state

submitProposal :: Controls e => (Int, Proposal) -> Handler e (Either Text ())
submitProposal (n, input) = do
  origin <- R.sender @Controller
  state <- R.get
  case find ((== n) . number) (workers state) of
    Just pending
      | origin == ActorMessageFrom (agentIdentity (workerRef pending)), phase (current state) == Running ->
          case accept pending input state of
            Left why -> pure (Left why)
            Right updated -> do
              when (current updated /= current state) (commit updated)
              result <- R.gets (publication . view)
              pure (either (Left . ("Verified, save failed. " <>) . shown) (const (Right ())) result)
    _ -> pure (Left "This worker has no matching active request.")

onProgress :: Controls e => (Int, ProgressState Proposal) -> Handler e ()
onProgress (n, event) = do
  state <- R.get
  case find ((== n) . number) (workers state) of
    Just pending | phase (current state) == Running -> case event of
      ProgressUpdate _ input -> case accept pending input state of
        Right updated -> when (current updated /= current state) (commit updated)
        Left _ -> pure ()
      ProgressRejected issue -> commit (problem (shown issue) state)
      _ -> pure ()
    _ -> pure ()

onAnswer :: Controls e => (Int, Either ResponseFailure (ResponseResult Result)) -> Handler e ()
onAnswer (n, event) = do
  state <- R.get
  case find ((== n) . number) (workers state) of
    Nothing -> pure ()
    Just pending -> do
      let received = record (Answer n event) state { workers = filter ((/= n) . number) (workers state) }
          failed why = problem why (assignWork n Failed received)
          verified updated = assignWork n Answered updated
          stopping = phase (current state) == Stopping
          settled = case event of
            Left ResponseCancelled | stopping -> assignWork n Cancelled received
            Left (ResponseTargetCancelled _) | stopping -> assignWork n Cancelled received
            Left issue -> failed (shown issue)
            Right result -> case confirm pending result of
              Left why -> failed why
              Right (Obstacle why) -> failed why
              Right Done
                | any ((== n) . foundOn) (findings (current state)) -> verified received
                | otherwise -> failed "Worker finished without a verified finding."
              Right (Final input) -> either failed verified (accept pending input received)
      if stopping && any (scheduled n) (receipts (view state))
        then commit settled
        else scheduleRetirement (workerRef pending) settled >>= commit
  where
    scheduled ident (Cancellation actual decision) =
      ident == actual && decision /= CancellationAlreadyTerminal
    scheduled _ _ = False

confirm :: PendingWorker -> ResponseResult Result -> Either Text Result
confirm pending reply
  | requestIdNumber (executionRequest receipt) /= number pending
    || (executionActorId receipt, executionActorIncarnation receipt) /= agentIdentity child =
      Left "Settlement does not belong to this worker and request."
  | otherwise = case (committedSource pending, agentBoundWorktree child, responseWorktree reply) of
      (Nothing, _, _) -> Right (responseValue reply)
      (Just expected, Just bound, WorktreeObserved receiptTree initial observed)
        | handleReceipt bound == receiptTree
        , initial == expected
        , initial == sourceHead receiptTree
        , WT.observedWorktreeId observed == WT.treeId receiptTree
        , WT.baseHead observed == expected
        , WT.WorkingState (WT.DirtySummary [] [] [] _) Nothing <- WT.workingState observed
        , WT.headOid (WT.submittedHead observed) == initial -> Right (responseValue reply)
      _ -> Left "Settlement did not confirm the worker checkout."
  where
    child = workerRef pending
    receipt = responseExecution reply

-- Retirement runs in its own turn, after the finding and request outcome
-- have been checkpointed. Each release receipt belongs to exactly one agent.
scheduleRetirement :: Member Actor e => AgentRef -> State -> Handler e State
scheduleRetirement child state = do
  self <- R.self @Controller
  R.send (retire self) ()
  pure state { retiring = retiring state ++ [child] }

retireNext :: Controls e => () -> Handler e ()
retireNext () = do
  state <- R.get
  case retiring state of
    [] -> pure ()
    child : rest -> do
      outcome <- stopAgent child
      let identity = agentIdentity child
          retired = record (Retirement identity outcome) state { retiring = rest }
          issue = shown identity <> " " <> shown outcome
          uncertain = incomplete issue retired
          refused = case find (belongsTo identity) (workers state) of
            Nothing -> problem issue uncertain
            Just pending -> problem issue . assignWork (number pending) Ended $
              uncertain { workers = filter (not . belongsTo identity) (workers state) }
      commit $ case outcome of
        StoppedNow -> retired
        StoppedRetaining _ -> uncertain
        StoppedReleasing -> uncertain
        AlreadyStopped -> uncertain
        StopUnavailable -> refused
        StopUnauthorized -> refused
        StopFailed _ -> refused
  where
    belongsTo identity = (== identity) . agentIdentity . workerRef

startCommand :: Cmd.Command -> Submit -> Handler Base ()
startCommand work _ = do
  started <- tryAs @Cmd.CommandError $ Cmd.background work
  state <- R.get
  case started of
    Left issue -> commit (problem (Cmd.renderCommandError issue) (record (CommandRefusal issue) state))
    Right running@(Job ident) -> do
      self <- R.self @Controller
      subscribed <- R.attach (completed self) (R.command running)
      let observed = withSnapshot (\snap -> snap
            { command = Just (Command ident Nothing Nothing Nothing) }) state
      case subscribed of
        Right () -> commit observed { job = Just running }
        Left issue -> do
          result <- tryAs @Cmd.CommandError (Cmd.cancel running)
          commit $ incomplete "Command completion unavailable after cancellation request."
            . problem (shown issue) . record (CommandStop running result)
            . record (SubscriptionRefusal issue) $ observed

onCommand :: Controls e => Cmd.CommandResult -> Handler e ()
onCommand receipt = do
  state <- R.get
  case job state of
    Nothing -> pure ()
    Just running@(Job ident) -> do
      out <- readOutput running Cmd.Stdout
      err <- readOutput running Cmd.Stderr
      -- Completion may precede release. Read the same job once, never wait.
      refreshed <- case Cmd.commandCleanup receipt of
        Cmd.CommandRetained -> tryAs @Cmd.CommandError (Cmd.status running)
        _ -> pure (Right (Cmd.CommandFinished receipt))
      let result = case refreshed of
            Right (Cmd.CommandFinished later)
              | Cmd.commandOutcome later == Cmd.commandOutcome receipt -> later
            _ -> receipt
          outcome = Cmd.commandOutcome result
          finished = record (CommandReceipt running result) . withSnapshot (\snap -> snap
            { command = Just (Command ident (Just (exitStatus outcome)) (Just out) (Just err)) }) $
              state {job = Nothing}
          observed = case outcome of
            Cmd.CommandExited 0 -> finished
            Cmd.CommandCancelled | phase (current state) == Stopping -> finished
            _ -> problem (shown outcome) finished
      commit $ case Cmd.commandCleanup result of
        Cmd.CommandClean -> observed
        other -> incomplete (shown other) observed

-- One small page per stream keeps handlers bounded for verbose commands.
-- The original job remains available for explicit further reads.
readOutput :: (Member Commands e, Member Abort e) => Cmd.Job -> Cmd.CommandStream -> Eff e Output
readOutput running stream = do
  result <- tryAs @Cmd.CommandError $ Cmd.readPage running stream (Cmd.OutputSlice 0 4096)
  pure $ case result of
    Left issue -> Unavailable (Cmd.renderCommandError issue)
    Right page ->
      let p = Cmd.pageDetails page
          whole = Cmd.outputFinished p && Cmd.outputStart p == 0 && Cmd.outputEnd p == Cmd.outputAvailableEnd p
            && Cmd.outputLostBytes p == 0 && not (Cmd.outputLossy p)
            && not (Cmd.outputLeadingFragment p || Cmd.outputTrailingFragment p)
      in Output (Cmd.pageText page) whole

exitStatus :: Cmd.CommandOutcome -> Exit
exitStatus outcome = case outcome of
  Cmd.CommandExited code -> Exited code
  Cmd.CommandSignalled signal -> Signalled signal
  Cmd.CommandOutOfMemory limit -> OutOfMemory limit
  Cmd.CommandCancelled -> CommandCancelled
  Cmd.CommandFailed why -> CommandFailed why
  Cmd.CommandUnconfirmed why -> CommandUnconfirmed why

stopAll :: Controls e => () -> Handler e Status
stopAll () = do
  state <- R.get
  when (phase (current state) == Running) $ do
    let stopping = withSnapshot (\snap -> snap {phase = Stopping,
          assignments = [case stage a of Queued -> a { stage = Skipped }; _ -> a | a <- assignments snap]}) state
    -- A cancellation request alone need not interrupt a running model.
    -- Retire each target after asking for cancellation, preserving a reply
    -- already accepted by the runtime for normal settlement instead.
    stopped <- foldM cancelWorker stopping (workers state)
    case job state of
      Nothing -> commit stopped
      Just running -> do
        result <- tryAs @Cmd.CommandError (Cmd.cancel running)
        let requested = record (CommandStop running result) stopped
        commit $ case result of
          Left issue -> incomplete (shown issue) (problem (shown issue) requested)
          Right () -> requested
  R.gets view
  where
    cancelWorker state pending = do
      outcome <- cancelRequest (pendingRequest pending)
      let requested = record (Cancellation (number pending) outcome) state
      case outcome of
        CancellationAlreadyTerminal -> pure requested
        CancellationRejected why -> scheduleRetirement (workerRef pending) (incomplete (shown why) requested)
        _ -> scheduleRetirement (workerRef pending) requested

discardTerminal :: Controls e => () -> Handler e (Either Text Status)
discardTerminal () = do
  state <- R.get
  let snap = current state
  if active snap then pure (Left "Stop first. Findings are retained until the work ends.")
    else case publication (view state) of
      Left issue -> pure (Left (shown issue))
      Right ref -> do
        let empty = tombstone snap
        result <- checkpoint ref empty
        case result of
          Left issue -> pure (Left (shown issue))
          Right _ -> do
            let discarded = Status empty result [] []
            R.put state {view = discarded}
            pure (Right discarded)
