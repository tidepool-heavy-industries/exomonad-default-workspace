{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

-- | Model-free recipes. Each worker activation remains open until the
-- controlled reply or Stop, so reads exercise a genuinely unfinished request.
module Project.InvestigationsChecks
  ( commands, agents, authority, witness, restart, checks, pureChecks
  , withCalculator, invoke
  , demoSpec, fileSpec, released, withExtraField, canonical, launchChecks ) where

import Tidepool.Abort (Abort)
import Control.Monad (void)
import Control.Monad.Freer (Eff, Member)
import Data.Either (isLeft)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import qualified Project.Investigations as I
import qualified Project.InvestigationsExamples as E
import qualified Project.InvestigationsStore as S
import qualified Project.Jig as Jig
import qualified Tidepool.Agent.Contract as A
import Tidepool.Actors.Exomonad
  ( Actor, Replies, AgentRef, agentIdentity, StopOutcome (..), Model, KnownFamily
  , SpawnError (..), SpawnRetainedResources (..), SpawnCleanup (..) )
import Tidepool.Aeson (Value (..), object, (.=), toJSON)
import qualified Tidepool.Check as C
import Tidepool.Effects.Core (FsRead)

-- A constrained notebook lets a model-free driver exercise both progress
-- paths. The shipped child example has only its compiled handlers.
type DemoEffects = '[Replies, Actor]
demoSpec :: A.AgentSpec (A.ConcurrentHaskellTools DemoEffects) DemoEffects
demoSpec = A.defaultConcurrentWorkbenchSpec

type FileEffects = '[Replies, Actor, FsRead, Abort]
fileSpec :: A.AgentSpec (A.ConcurrentHaskellTools FileEffects) FileEffects
fileSpec = A.defaultConcurrentWorkbenchSpec

-- A recipe cell can drive request progress, but it has no provider invocation
-- to own context edits. The hosted Persona check exercises a slotted calculator.
data Calculator mode = Calculator
  { haskell :: mode A.:- A.Sync (A.HaskellCell Jig.MathEffects)
  , total :: mode A.:- A.Sync (A.Call E.Change Integer)
  } deriving Generic

calculator :: Calculator (A.AsServerT (Eff Jig.MathEffects))
calculator = Calculator
  { haskell = A.haskellSync (A.haskellTools @Jig.MathEffects)
  , total = A.presentWith (T.pack . show) $ A.syncTool "Total the coins." $ \(E.Change q d) ->
      pure (25 * toInteger q + 10 * toInteger d) }

description :: Text
description = "Submit the counts of quarters and dimes."

withCalculator :: KnownFamily f => Model f -> I.Worker f
withCalculator selection = I.witnessWorkerWith selection calculator description
  "Use total to make 95 cents. Submit the counts, then finish." (E.verifyChange 95)

invoke :: Text -> Value -> Eff (A.ContextOrderedEffects Jig.MathEffects) Text
invoke name input = case A.compileInstalledTools (A.specTools spec) of
  Left issue -> error (show issue)
  Right tools -> either (error . show) A.dispatchPresentation <$> A.dispatch tools name input
  where spec = Jig.mathSpec (I.witnessTools @E.Change calculator description)

witnessSurface :: Bool
witnessSurface = case A.compileInstalledTools (A.specTools spec) of
  Right tools -> case A.declarations tools of
    declared@[_, submit, _] ->
      map A.dtdName declared == ["recall_page", "submit", "finish"]
        && all (\d -> A.dtdImplementation d == A.ResidentHandler && A.dtdSchedule d == A.ContextOrdered) declared
        && A.dtdDescription submit == description
        && A.dtdInputSchema submit == A.jsonSchema (Proxy @E.Change)
    _ -> False
  Left _ -> False
  where spec = Jig.mathSpec (I.witnessTools @E.Change A.NoTools description)

released :: Int -> I.Status -> Bool
released count state = I.cleanup (I.snapshot state) == I.Released
  && [outcome | I.Retirement _ outcome <- I.receipts state] == replicate count StoppedNow

withExtraField :: Value
withExtraField = object ["quarters" .= (1 :: Int), "dimes" .= (7 :: Int), "unchecked" .= True]

canonical :: I.Status -> Bool
canonical state = map I.evidence (I.findings (I.snapshot state)) == [toJSON (E.Change 1 7)]

-- Use a real incarnation to exercise the decision without stopping the owner.
launchChecks :: AgentRef -> Bool
launchChecks child =
  let cause = "Provider attachment refused"
      failure outcome = SpawnPartialFailure (SpawnRetainedActor child) outcome cause
      observe outcome = case I.spawnDisposition (failure outcome) of
        (detail, pending) -> (detail, agentIdentity <$> pending)
  in observe SpawnCleanupConfirmed == (cause, Nothing)
    && observe (SpawnCleanupUnconfirmed "release pending") == (cause, Just (agentIdentity child))

pureChecks :: [(Text, Bool)]
pureChecks =
  [ ("verified progress survives interruption", I.phase interrupted == I.Interrupted
      && I.findings interrupted == [finding] && I.cleanup interrupted /= I.Released
      && map I.stage (I.assignments interrupted) == [I.Ended])
  , ("stopping is not release", I.phase interruptedStop == I.Interrupted
      && I.cleanup interruptedStop /= I.Released)
  , ("repeated recovery is stable", S.interrupt interrupted == interrupted)
  , ("settled work needs no reminder", S.reminder [(Just I.Blocked, I.Saved command)] == Nothing)
  , ("recovery shows current transition and retained count without payload",
      case S.reminder [(Just I.Running, I.Saved interrupted)] of
        Just text -> all (`T.isInfixOf` text)
          ["sample Running -> Interrupted", "1 verified", "cleanup Incomplete", "I.saved"]
          && not (T.isInfixOf (I.statement finding) text)
        _ -> False)
  , ("older interruptions are distinct from fresh ones",
      maybe False (not . T.isInfixOf " -> ") (S.reminder [(Just I.Interrupted, I.Saved interrupted)]))
  , ("unconfirmed writes and unreadable records are explicit",
      let bad = "</system-reminder>"
          records = [(Nothing, I.Unreadable bad (I.InvalidKey bad))
                    ,(Just I.Stopping, I.NotUpdated interruptedStop (I.InvalidKey bad))]
      in case S.reminder records of
        Just text -> T.isInfixOf "unreadable" text && T.isInfixOf "save unconfirmed" text
          && not (T.isInfixOf bad text)
        _ -> False)
  , ("long histories prioritize new interruptions and fit the recovery body",
      let item = I.Saved interrupted { I.key = T.replicate 250 "a" }
          many = replicate 100 (Just I.Interrupted, item) <> [(Just I.Stopping, I.Saved interruptedStop)]
      in case S.reminder many of
        Just text -> T.length text <= 960 && T.isPrefixOf "sample Stopping -> Interrupted" text
          && T.isInfixOf "more records" text
        _ -> False)
  , ("another restart still accounts for interruptions beyond the visible rows",
      let pending = I.Saved interrupted { I.key = T.replicate 250 "b" }
          again = replicate 12 (Just I.Running, pending) <>
            [(Just I.Interrupted, I.Saved interruptedStop)
            ,(Just I.Running, I.NotUpdated interrupted (I.InvalidKey "failed"))]
      in case S.reminder again of
        Just text -> T.length text <= 960 && T.isInfixOf "11 interrupted on disk, 1 unconfirmed" text
          && T.isInfixOf "more records" text
        _ -> False)
  , ("preserve terminal and incomplete cleanup", S.interrupt finished == finished)
  , ("discard erases user payloads", I.phase empty == I.Discarded && null (I.findings empty)
      && null (I.assignments empty) && null (I.blockers empty) && I.command empty == Nothing
      && I.cleanup empty == I.cleanup finished)
  , ("terminal command roundtrip", roundTrip command)
  , ("verified finding roundtrip", roundTrip interrupted)
  , ("reject key substitution", isLeft (S.decodeSnapshot "wrong" (S.document original)))
  , ("reject unknown schema", isLeft (S.decodeSnapshot "sample"
      (object ["version" .= (2 :: Int), "investigation" .= original])))
  , ("reject orphaned finding", isLeft (S.decodeSnapshot "sample"
      (S.document original { I.assignments = [] })))
  , ("reject contradictory state", all (isLeft . S.decodeSnapshot "sample" . S.document)
      [original {I.command = I.command command}, original {I.cleanup = I.Released}
      ,original {I.phase = I.Completed}, interrupted {I.phase = I.Discarded}])
  , ("explain retained evidence and cleanup even with a blocker",
      let text = S.summary interrupted { I.blockers = ["missing input"] }
      in all (`T.isInfixOf` text) [I.statement finding, "missing input", "cleanup incomplete"])
  , ("safe basename", S.validKey "foo_2-me" && all (not . S.validKey)
      ["", ".", "..", "../../root", "one/two", "a.json", "é", T.replicate 251 "x"])
  , ("recheck typed evidence", (I.decodeFinding finding >>= E.verifyChange 95) == Right (I.statement finding))
  , ("reject invalid counts", all (isLeft . E.verifyChange 95)
      [E.Change (-1) 12, E.Change 1 6, E.Change maxBound maxBound])
  , ("untyped claims are not counts", isLeft (I.decodeFinding finding {I.evidence = String "95"}
      :: Either Text E.Change))
  , ("default witness tools expose only recall, typed submit and finish", witnessSurface)
  ]
  where
    finding = I.Finding (3, 2) 9 "3 quarters and 2 dimes make 95 cents." (toJSON (E.Change 3 2))
    original = I.Snapshot "sample" I.Normal I.Running I.Pending
      [I.Assignment "money" Nothing (Just (3, 2)) (Just 9) I.Working] [finding] Nothing []
    interrupted = S.interrupt original
    interruptedStop = S.interrupt original { I.phase = I.Stopping }
    finished = interrupted { I.phase = I.Stopped, I.cleanup = I.Incomplete ["retained"] }
    empty = S.tombstone finished
    command = I.Snapshot "command" I.Quiet I.Blocked I.Released [] []
      (Just (I.Command "actual job" (Just (I.Exited 7)) (Just (I.Output "" True))
        (Just (I.Unavailable "retention failed")))) ["nonzero"]
    roundTrip snap = S.decodeSnapshot (I.key snap) (S.document snap) == Right snap

checks :: Member C.RecipeCheck e => Eff e ()
checks = commands >> agents >> authority >> witness >> restart

imports :: Member C.RecipeCheck e => C.CheckActor -> Eff e ()
imports actor = void $ C.turn actor $ T.unlines
  [ "import qualified Project.Investigations as I"
  , "import qualified Project.InvestigationsChecks as IC"
  , "import qualified Project.InvestigationsExamples as IE"
  ]

commands :: Member C.RecipeCheck e => Eff e ()
commands = do
  owner <- C.root
  imports owner
  C.assertCell owner "investigation evidence and snapshot checks" "length IC.pureChecks == 23 && all snd IC.pureChecks"
  C.assertCell owner "the launch cause leads the notice and confirmed cleanup needs no second stop"
    "IC.launchChecks me"
  void $ C.turn owner $ T.unlines
    [ "let pendingRead = Cmd.withStdin (Cmd.argv [\"sh\",\"-c\",\"read line\"])"
    , "Right waiting <- I.backgroundWith I.Quiet me \"waiting\" pendingRead"
    , "waitingView <- I.status waiting"
    ]
  C.awaitCellBy owner "an open pipe does not block status"
    "\\s -> I.phase (I.snapshot s) == I.Running && I.command (I.snapshot s) /= Nothing"
    "I.status waiting"
  void $ C.turn owner "beforeStop <- I.discard waiting"
  C.assertCell owner "an active job refuses discard"
    "I.phase (I.snapshot waitingView) == I.Running && case beforeStop of { Left _ -> True; _ -> False }"
  void $ C.turn owner "stopView <- I.stop waiting"
  C.assertCell owner "Stop asks the command owner for cancellation before returning"
    "I.phase (I.snapshot stopView) == I.Stopping && case I.receipts stopView of { I.CommandStop _ (Right ()) : _ -> True; _ -> False }"
  C.awaitCellBy owner "Quiet command cancellation reaches terminal state without a notice"
    "\\s -> I.phase (I.snapshot s) == I.Stopped && null (I.notices s) && (I.command (I.snapshot s) >>= I.exit) == Just I.CommandCancelled"
    "I.status waiting"
  void $ C.turn owner "Right forgotten <- I.discard waiting\nRight _ <- I.close waiting"
  C.assertCell owner "explicit discard clears command output" "I.phase (I.snapshot forgotten) == I.Discarded && I.command (I.snapshot forgotten) == Nothing"
  void $ C.turn owner $ T.unlines
    [ "Right diagnostic <- I.background me \"nonzero\" (Cmd.argv [\"sh\",\"-c\",\"printf failure >&2; exit 7\"])"
    , "duplicate <- I.background me \"nonzero\" pendingRead"
    ]
  C.assertCell owner "a duplicate key does not start a second job" "case duplicate of { Left (I.CannotSave (I.Stale _)) -> True; _ -> False }"
  -- The recipe host rejects notifications with NotificationUnavailable.
  -- Count the attempted admissions and require the actual typed refusal.
  C.awaitCellBy owner "one attempted notice, real exit and stderr"
    "\\s -> I.phase (I.snapshot s) == I.Blocked && case (I.notices s, I.command (I.snapshot s)) of { ([Left NotificationUnavailable], Just job) -> I.exit job == Just (I.Exited 7) && I.stderr job == Just (I.Output \"failure\" True); _ -> False }"
    "I.status diagnostic"
  void $ C.turn owner "Right _ <- I.close diagnostic"
  void $ C.turn owner "Right stale <- I.backgroundWith I.Quiet me \"stale\" pendingRead\nrunning <- I.status stale"
  C.assertCell owner "stale writer starts from a live, saved command" "case I.publication running of { Right _ -> I.phase (I.snapshot running) == I.Running; _ -> False }"
  C.writeFile owner ".exomonad/state/investigations/stale.json" "changed externally"
  void $ C.turn owner "lost <- I.stop stale"
  C.assertCell owner "conflicting writers do not overwrite each other" "case I.publication lost of { Left (I.Stale _) -> True; _ -> False }"
  C.awaitCell owner "storage failure does not obstruct cancellation"
    "do { s <- I.status stale; pure (I.phase (I.snapshot s) == I.Stopped) }"
  observed <- C.readFile owner ".exomonad/state/investigations/stale.json"
  C.check "stale CAS preserved the changed file" (observed == "changed externally")
  void $ C.turn owner "Right _ <- I.close stale"

worker :: Text -> Text
worker name = "I.math currentModel IC.demoSpec " <> C.literal name <> " (IE.verifyChange 95)"

agents :: Member C.RecipeCheck e => Eff e ()
agents = do
  owner <- C.root
  imports owner
  void $ C.turn owner ("Right team <- I.start me \"team\" [" <> worker "left" <> ", " <> worker "right" <> "]")
  first <- C.checkActor <$> C.activation
  second <- C.checkActor <$> C.activation
  imports first
  imports second
  void $ C.turn first "import qualified Tidepool.File as File"
  C.refuseCell first "a math worker has no filesystem authority"
    "privateFile <- File.readSnapshot \".exomonad/state/investigations/team.json\""
  void $ C.turn first "bad <- I.propose (IE.Change 1 6)"
  C.assertCell first "invalid progress gets an actionable refusal" "case bad of { Left _ -> True; _ -> False }"
  void $ C.turn first "Right () <- I.propose (IE.Change 3 2)"
  void $ C.turn second "reportProgress (I.proposal (IE.Change 1 7))"
  C.awaitCell owner "independent progress arrives before either final reply"
    "do { [s] <- I.list [team]; fs <- I.harvest team; pure (I.phase (I.snapshot s) == I.Running && null (I.notices s) && length fs == 2 && all (\\a -> I.stage a == I.Working) (I.assignments (I.snapshot s))) }"
  void $ C.turn first "respond I.Done"
  void $ C.turn second "respond (I.Final (I.proposal (IE.Change 1 7)))"
  C.awaitCellBy owner "both workers settle and retire once, with a single Normal notice attempted"
    "\\s -> I.phase (I.snapshot s) == I.Completed && length (I.findings (I.snapshot s)) == 2 && IC.released 2 s && case I.notices s of { [Left NotificationUnavailable] -> True; _ -> False }"
    "I.status team"
  void $ C.turn owner "Right _ <- I.close team"
  void $ C.turn owner ("Right partial <- I.startWith I.Live me \"partial\" [" <> worker "partial progress" <> "]")
  child <- C.checkActor <$> C.activation
  imports child
  void $ C.turn child "Right () <- I.propose IC.withExtraField\nRight () <- I.propose (IE.Change 1 7)"
  void $ C.turn owner "partialView <- I.status partial\nstopping <- I.stop partial"
  C.assertCell owner "unchecked fields cannot enter evidence or duplicate Live progress"
    "length (I.notices partialView) == 1 && IC.canonical partialView"
  C.assertCell owner "Stop requests cancellation of the active request"
    "[n | I.Cancellation n CancellationRequested <- I.receipts stopping] == map I.foundOn (I.findings (I.snapshot partialView))"
  C.awaitCellBy owner "Stop preserves the verified finding separately from retirement"
    "\\s -> I.phase (I.snapshot s) == I.Stopped && length (I.findings (I.snapshot s)) == 1 && IC.released 1 s && length (I.notices s) == 2"
    "I.status partial"
  void $ C.turn owner "Right erased <- I.discard partial\nRight _ <- I.close partial"
  C.assertCell owner "discard clears the verified finding" "null (I.findings (I.snapshot erased))"

authority :: Member C.RecipeCheck e => Eff e ()
authority = do
  owner <- C.root
  imports owner
  baseline <- C.git owner ["rev-parse", "HEAD"]
  C.refuseCell owner "an FsRead spec cannot be passed to a math worker"
    "let unsafeMath = I.math currentModel IC.fileSpec \"unavailable\" (IE.verifyChange 95)"
  void $ C.turn owner ("Right fileTeam <- I.startWith I.Quiet me \"files\" [I.files currentModel IC.fileSpec "
      <> C.gitOidLiteral baseline <> " \"read tracked files\" (IE.verifyChange 95)]")
  reader <- C.checkActor <$> C.activation
  selected <- C.git reader ["rev-parse", "HEAD"]
  C.check "the reader is pinned to the supplied commit" (selected == baseline)
  imports reader
  void $ C.turn reader $ T.unlines
    [ "import qualified Tidepool.File as File"
    , "import Tidepool.Records (FsError (..))"
    , "tracked <- File.readSnapshot \".exomonad/AgentSpec.hs\""
    , "privateFile <- tryAs @FsError $ File.readSnapshot \".exomonad/state/investigations/files.json\""
    ]
  C.assertCell reader "the reader sees tracked content and no private controller snapshot"
    "case privateFile of { Left (FsNotFound _) -> True; _ -> False }"
  C.refuseCell reader "a file worker cannot create files"
    "writeAttempt <- File.createFile \"unwanted\" \"text\""
  C.refuseCell reader "a file worker cannot launch commands"
    "jobAttempt <- Cmd.background (Cmd.argv [\"true\"])"
  void $ C.turn reader "respond (I.Final (I.proposal (IE.Change 3 2)))"
  C.awaitCellBy owner "the submitted checkout and worker identity match the selected source"
    "\\s -> I.phase (I.snapshot s) == I.Completed && length (I.findings (I.snapshot s)) == 1 && IC.released 1 s"
    "I.status fileTeam"
  void $ C.turn owner "Right _ <- I.close fileTeam"
  void $ C.turn owner "Right coins <- I.start me \"coins\" [IE.coins currentModel 95]"
  _ <- C.activation
  void $ C.turn owner "coinStatus <- I.status coins\ncoinStop <- I.stop coins"
  C.assertCell owner "the compiled math example is available for immediate inspection"
    "I.phase (I.snapshot coinStatus) == I.Running && I.phase (I.snapshot coinStop) == I.Stopping"
  C.awaitCellBy owner "the compiled worker retires after Stop"
    "\\s -> I.phase (I.snapshot s) == I.Stopped && IC.released 1 s"
    "I.status coins"
  void $ C.turn owner "Right _ <- I.close coins"

witness :: Member C.RecipeCheck e => Eff e ()
witness = do
  owner <- C.root
  imports owner
  void $ C.turn owner "Right counted <- I.start me \"counted\" [IC.withCalculator currentModel]"
  child <- C.checkActor <$> C.activation
  imports child
  void $ C.turn child $ T.unlines
    [ "import Tidepool.Aeson (object, toJSON)"
    , "amount <- IC.invoke \"total\" (toJSON (IE.Change 1 6))"
    , "refusal <- IC.invoke \"submit\" (toJSON (IE.Change 1 6))"
    , "accepted <- IC.invoke \"submit\" (toJSON (IE.Change 1 7))"
    ]
  C.assertCell child "the calculator, refused attempt and retry share one open request"
    "amount == \"85\" && IE.verifyChange 95 (IE.Change 1 6) == Left refusal && accepted == \"Verified and saved.\""
  void $ C.turn owner "beforeFinish <- I.status counted"
  C.assertCell owner "only the corrected witness is saved before finish"
    "I.phase (I.snapshot beforeFinish) == I.Running && IC.canonical beforeFinish"
  void $ C.turn child "IC.invoke \"finish\" (object [])"
  C.awaitCellBy owner "finish settles the verified request and retires the worker"
    "\\s -> I.phase (I.snapshot s) == I.Completed && IC.canonical s && IC.released 1 s"
    "I.status counted"
  void $ C.turn owner "Right _ <- I.close counted"

restart :: Member C.RecipeCheck e => Eff e ()
restart = do
  owner <- C.root
  imports owner
  void $ C.turn owner ("Right interrupted <- I.startWith I.Quiet me \"interrupted\" [" <> worker "unfinished" <> "]")
  child <- C.checkActor <$> C.activation
  imports child
  void $ C.turn child "Right () <- I.propose (IE.Change 3 2)"
  void $ C.turn owner $ T.unlines
    [ "before <- I.saved"
    , "let [durable] = [s | I.Saved s <- before, I.key s == \"interrupted\"]"
    , "attempted <- I.discardSaved durable"
    ]
  C.assertCell owner "ordinary saved reads do not interrupt a running worker"
    "I.phase durable == I.Running && attempted == Left I.StillActive"
  void C.restart
  fresh <- C.root
  imports fresh
  void $ C.turn fresh "prior <- I.recover\nagain <- I.saved"
  C.assertCell fresh "fresh startup retains the witness and marks the old heap ended"
    "let recovered xs = [s | I.Saved s <- xs, I.key s == \"interrupted\"] in case recovered prior of { [s] -> I.phase s == I.Interrupted && I.cleanup s /= I.Released && map I.decodeFinding (I.findings s) == [Right (IE.Change 3 2)] && recovered again == [s]; _ -> False }"
  void $ C.turn fresh $ T.unlines
    [ "let [historical] = [s | I.Saved s <- prior, I.key s == \"interrupted\"]"
    , "different <- I.discardSaved historical {I.findings = []}"
    , "Right gone <- I.discardSaved historical"
    , "after <- I.saved"
    ]
  C.assertCell fresh "discard requires the reviewed snapshot and retains unresolved cleanup"
    "different == Left I.SnapshotChanged && I.phase gone == I.Discarded && null (I.findings gone) && I.cleanup gone == I.cleanup historical && [s | I.Saved s <- after, I.key s == \"interrupted\"] == [gone]"
