{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

-- | Model-proposed inputs, authored runners, actor-issued verdicts.
module Project.ExperimentLedger
  ( Program (..), RunnerSpec (..), Comparison (..), Probe (..)
  , Evidence (..), Progress (evidence), Response, Results, Ticket, Ledger (records)
  , ledger, ticket, measure, snapshot, Handle, DifferentialReceipt, CounterexampleReceipt
  , Finding (..), answer, verify, negatives, render, display, falseLead, checks
  , replayChecks
  ) where

import Tidepool.Abort (Abort)
import Control.Monad.Freer (Eff, Member)
import Data.Either (isLeft, isRight)
import Data.List (nub)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import qualified Project.Sandbox as Box
import qualified Tidepool.Actor as Actor
import Tidepool.Actor.Record ((:-), Call, State)
import qualified Tidepool.Actor.Record as R
import Tidepool.Actors.Exomonad (Actor, AgentRef, GitOid (..), Replies, Watches, agentIdentity, renderGitOid)
import Tidepool.Aeson.FromJSON (FromJSON, Result (..), fromJSON)
import Tidepool.Aeson.Value (ToJSON (..), Value, encodeValue)
import Tidepool.Agent.Contract (JsonSchema)
import Tidepool.Command.Types (Job (..))
import Tidepool.Effects.Core (Commands, Notifications)
import Tidepool.Effects.Row (knownEffects)
import Tidepool.Inspection.Display (WorkbenchDisplay (..))

-- Programs are installed by the author. No argv, path or revision is
-- decoded from the worker. The two implementations can use different OIDs,
-- flags, source files and observation formats.
data Program input obs = Program
  { revision :: GitOid, sources :: [Text]
  , arguments :: input -> [Text], observe :: Text -> Either Text obs }

data Comparison = Equivalent | Diverged deriving (Eq, Show)

data RunnerSpec input obs = RunnerSpec
  { control :: Program input obs, witness :: Program input obs
  , visibleFiles :: [Text], instructions :: Text
  , normalize :: input -> Either Text input
  , controlValid :: input -> obs -> Either Text ()
  , compareObs :: obs -> obs -> Comparison }

data Probe input = Probe { hypothesis :: Text, sample :: input } deriving Generic
instance FromJSON input => FromJSON (Probe input)
instance JsonSchema input => JsonSchema (Probe input)

-- A decodable projection for the worker's display and for context folding.
-- None of the terminal handles or verdicts can be decoded from this value.
data Evidence = Evidence
  { ordinal :: Int, subject :: Text, tested :: Value
  , baseline :: Value, candidate :: Value, differs :: Bool, jobs :: [Text] }
  deriving (Eq, Show, Generic)
instance FromJSON Evidence
instance ToJSON Evidence
instance JsonSchema Evidence

data Progress = Progress { evidence :: Evidence, firstPair :: Bool }
  deriving (Eq, Show, Generic)
instance FromJSON Progress
instance ToJSON Progress
instance JsonSchema Progress
type Response = Either Text Progress

type Identity = (Int,Int)
data Handle = Handle Identity GitOid GitOid Value Evidence deriving (Eq, Show)
type Results = [Handle]

-- An admitted experiment can fail before four jobs complete. Report it
-- to the lead without giving a failed run any settlement authority.
data Failed = Failed Text Value Text
data Audit = Audit { successes :: Results, failed :: [Failed] }
newtype DifferentialReceipt = Different Handle deriving (Eq, Show)
data CounterexampleReceipt = Matched Handle Handle [Handle] deriving (Eq, Show)
data Finding = ConfirmedDivergence DifferentialReceipt | Falsified CounterexampleReceipt
             | EnvironmentBlocker Text deriving (Eq, Show)
instance WorkbenchDisplay Finding where
  workbenchDisplay finding = (render finding,False)

-- The request boundary requires a closed type. Preserve the typed tool
-- schema and decode the projection again inside the issuing actor.
data Ticket = Ticket (R.Request (Probe Value) Response) (R.Request () Audit)
data Ledger mode = Ledger
  { issued :: mode :- State Audit
  , experiment :: mode :- Call (Probe Value) (R.Reply Response)
  , records :: mode :- Call () (R.Reply Audit)
  } deriving Generic

ticket :: Ledger R.Client -> Ticket
ticket api = Ticket (experiment api) (records api)

measure :: (Member Actor e, ToJSON input) => Ticket -> Probe input -> Eff e Response
measure (Ticket route _) (Probe label value) = R.call route (Probe label (toJSON value))

snapshot :: Member Actor e => Ticket -> Eff e Results
snapshot (Ticket _ readAll) = successes <$> R.call readAll ()

type Execution = R.LocalEffects Ledger '[Replies, Watches, Actor, Notifications, Commands, Abort]
type Runner input obs = (ToJSON input, ToJSON obs, Eq obs)

ledger :: (FromJSON input, Runner input obs)
       => RunnerSpec input obs -> AgentRef -> R.ActorSpec Ledger Execution
ledger plan owner = R.definition "differential-ledger" (Actor.Selected knownEffects) Ledger
  { issued = Audit [] []
  , experiment = \probe -> do
      origin <- R.sender @Ledger
      audit <- R.get
      let previous = successes audit
      case unpack probe >>= admit plan who origin previous of
        Left why -> pure (Left why)
        Right selected@(Admitted label input _) -> do
          result <- run plan who previous selected
          case result of
            Left why -> do
              R.put audit {failed = Failed label (toJSON input) why : failed audit}
              pure (Left why)
            Right handle -> do
              let updated = handle : previous
              R.put audit {successes = updated}
              pure (Right (progress handle updated))
  , records = \() -> R.get
  }
  where
    who = agentIdentity owner
    unpack (Probe name value) = case fromJSON value of
      Error issue -> Left (T.pack issue)
      Success decoded -> Right (Probe name decoded)

view :: Handle -> Evidence
view (Handle _ _ _ _ fact) = fact

key :: Handle -> Value
key (Handle _ _ _ normalized _) = normalized

data Admitted input = Admitted Text input Value

-- Normalize only the distinctness key. The programs and the report must
-- see the original order even when permutations count as one probe.
admit :: ToJSON input => RunnerSpec input obs -> Identity -> R.ActorInputOrigin
      -> Results -> Probe input -> Either Text (Admitted input)
admit plan who origin prior (Probe raw value)
  | origin /= R.ActorMessageFrom who = Left "Only the assigned worker may run a case."
  | T.null label || T.any (`elem` ['\n','\r']) label = Left "Name the hypothesis on one line."
  | otherwise = do
      normalized <- normalize plan value
      let repeated handle = subject (view handle) == label && key handle == toJSON normalized
      if any repeated prior then Left "Already tested. Choose a distinct input."
        else Right (Admitted label value (toJSON normalized))
  where label = T.strip raw

type Runs e = (Member Commands e, Member Abort e, Member Watches e)
type Pair obs = (Job, Job, obs)

twice :: (Runs e, Eq obs) => Text -> Program input obs -> input -> Eff e (Either Text (Pair obs))
twice label program value = do
  first <- once
  case first of
    Left why -> pure (Left (label <> " failed. " <> why))
    Right a -> do
      next <- once
      pure (next >>= repeatable label a)
  where
    once = do
      raw <- Box.runAt (revision program) (sources program) (arguments program value)
      pure $ do
        (job, out) <- raw
        result <- observe program out
        Right (job,result)

repeatable :: Eq obs => Text -> (Job,obs) -> (Job,obs) -> Either Text (Pair obs)
repeatable label (a,x) (b,y)
  | a /= b && x == y = Right (a,b,x)
  | otherwise = Left (label <> " did not reproduce in distinct jobs. " <> T.pack (show (a,b)))

run :: (Runs e, Runner input obs) => RunnerSpec input obs -> Identity -> Results
    -> Admitted input -> Eff e (Either Text Handle)
run plan who prior selected@(Admitted _ input _) = do
  first <- twice "Control" (control plan) input
  case first of
    Left why -> pure (Left why)
    Right a -> do
      second <- twice "Witness" (witness plan) input
      pure (second >>= certify plan who prior selected a)

certify :: (ToJSON input, ToJSON obs) => RunnerSpec input obs -> Identity -> Results
        -> Admitted input -> Pair obs -> Pair obs -> Either Text Handle
certify plan who prior (Admitted label input normalized) (a,b,x) (c,d,y) = do
  controlValid plan input x
  let ids = [j | Job j <- [a,b,c,d]]
      left = revision (control plan)
      right = revision (witness plan)
      consistent (Handle owner rev other _ _) = owner == who && rev == left && other == right
      complete = all (not . T.null) ids && length (nub ids) == 4
      seen = concatMap (jobs . view) prior
  if not (complete && all (`notElem` seen) ids && all consistent prior)
    then Left "Expected four new jobs from the same owner and source pair."
    else Right (Handle who left right normalized (Evidence (length prior + 1) label (toJSON input)
      (toJSON x) (toJSON y) (compareObs plan x y == Diverged) ids))

-- Receipt order is newest first. Every observation for a falsified
-- hypothesis must agree. A contrary result keeps its entire branch visible.
matching :: Text -> Results -> Maybe CounterexampleReceipt
matching name history =
  case [h | h <- history, subject (view h) == name] of
    rows@(a:b:rest)
      | all (not . differs . view) rows
      , length (nub (map key rows)) == length rows -> Just (Matched a b rest)
    _ -> Nothing

negatives :: Text -> Results -> Either Text [Evidence]
negatives name history = case matching (T.strip name) history of
  Just (Matched a b rest) -> Right (reverse (map view (a:b:rest)))
  _ -> Left "Fold only a hypothesis with at least two distinct matches and no divergence."

progress :: Handle -> Results -> Progress
progress handle history = Progress fact pair
  where
    fact = view handle
    pair = case matching (subject fact) history of
      Just (Matched _ _ []) -> True
      _ -> False

falsified :: Results -> [CounterexampleReceipt]
falsified history = mapMaybe (`matching` history) (nub (map (subject . view) history))

-- The strongest executed outcome owns settlement. A blocker can only
-- explain a run with neither a divergent case nor a completed negative pair.
answer :: Results -> Maybe Text -> Either Text Finding
answer history problem
  | Just positive <- listToMaybe (filter (differs . view) history) =
      Right (ConfirmedDivergence (Different positive))
  | pair:_ <- falsified history = Right (Falsified pair)
  | Just why <- problem, not (T.null (T.strip why)) = Right (EnvironmentBlocker why)
  | otherwise = Left "Run a divergence or two distinct matching inputs for one hypothesis before responding."

verify :: Audit -> Finding -> Either Text Text
verify (Audit history failures) received
  | answer history problem /= Right received = Left "Verdict did not match the execution ledger."
  | otherwise = Right (T.unlines (overview : decision : ruledOut ++ map (describe . view) chronological ++ problems))
  where
    problem = case received of
      EnvironmentBlocker reason -> Just reason
      _ -> Nothing
    -- The strongest receipt settles the request. It is not an inventory.
    -- Keep every run visible to the lead, including single matches and
    -- divergences discovered before the last one.
    chronological = reverse history
    count = length history
    differences = length (filter (differs . view) history)
    problems = ["Failed experiment · " <> label <> " · " <> encodeValue input <> " · " <> issue
      | Failed label input issue <- reverse failures]
    overview = T.pack (show count) <> " certified probes, " <> T.pack (show differences)
      <> " divergent, " <> T.pack (show (count - differences)) <> " matched. "
      <> T.pack (show (length failures)) <> " failed experiments." <>
      case history of
        Handle _ left right _ _:_ -> " Control " <> renderGitOid left <> ", witness " <> renderGitOid right
        [] -> ""
    decision = case received of
      ConfirmedDivergence _ -> "ConfirmedDivergence"
      Falsified _ -> "Falsified on tested inputs only"
      EnvironmentBlocker why -> "EnvironmentBlocker " <> why
    ruledOut =
      [ "Falsified on probes " <> T.intercalate ", " (map (T.pack . show . ordinal . view) (reverse (a:b:rest)))
        <> " only · " <> subject (view a)
      | Matched a b rest <- reverse (falsified history) ]

falseLead :: Value -> Maybe Text
falseLead value = case fromJSON value of
  Success (Right result :: Response) | firstPair result -> Just "negative"
  _ -> Nothing

display :: Response -> Text
display = either id (describe . evidence)

describe :: Evidence -> Text
describe fact = T.unlines
  [ "Probe " <> T.pack (show (ordinal fact)) <> " · " <> subject fact <> " · " <> encodeValue (tested fact)
  , "Control " <> encodeValue (baseline fact)
  , "Witness " <> encodeValue (candidate fact)
  , (if differs fact then "Divergence reproduced." else "Matched on this input.")
    <> " Four independent jobs " <> T.intercalate ", " (jobs fact) ]

render :: Finding -> Text
render (ConfirmedDivergence (Different handle)) = "ConfirmedDivergence\n" <> report handle
render (Falsified (Matched a b rest)) =
  "Falsified on the following inputs only\n" <> T.concat (map report (reverse (a:b:rest)))
render (EnvironmentBlocker why) = "EnvironmentBlocker " <> why

report :: Handle -> Text
report (Handle _ left right _ fact) =
  "Revisions " <> renderGitOid left <> " / " <> renderGitOid right <> "\n" <> describe fact

-- A second adapter compares two arbitrary revisions of a data file. Its
-- baseline is simply a successful execution with a nonempty observation.
replayChecks :: Runs e => GitOid -> GitOid -> Eff e (Either Text Bool)
replayChecks left right = do
  let program rev = Program rev ["sample.txt"]
        (const (Box.python ++ ["-c", "print(open('sample.txt').read().strip())"])) (Right . T.strip)
      valid _ text = if T.null text then Left "Empty baseline." else Right ()
      compareText a b = if a == b then Equivalent else Diverged
      plan = RunnerSpec (program left) (program right) ["sample.txt"] "Compare values." Right valid compareText
  result <- either (pure . Left) (run plan (1,1) []) $
    admit plan (1,1) (R.ActorMessageFrom (1,1)) [] (Probe "revision" (1 :: Int))
  pure $ do
    handle <- result
    outcome <- answer [handle] (Just "blocked")
    _ <- verify (Audit [handle] []) outcome
    Right (case outcome of
      ConfirmedDivergence _ -> length (nub (jobs (view handle))) == 4
      _ -> False)

checks :: [(Text, Bool)]
checks =
  [ ("any admissible case", isRight (accept caller [] "unplanned" 81))
  , ("invalid input", isLeft (accept caller [] "first" 0))
  , ("old incarnation", isLeft (accept (R.ActorMessageFrom (2,2)) [] "first" 1))
  , ("blank hypothesis", isLeft (accept caller [] " " 1))
  , ("normalized duplicate", isLeft (accept caller [a] "  first " (-1)))
  , ("execute the proposed input", case accept caller [] "negative" (-7) of
       Right (Admitted _ original canonical) -> original == -7 && canonical == toJSON (7 :: Int)
       _ -> False)
  , ("retain the proposed input", case grant [] "negative" (-7) "p" 1 1 of
       Right h -> tested (view h) == toJSON (-7 :: Int) && key h == toJSON (7 :: Int)
       _ -> False)
  , ("second case", isRight (accept caller [a] "first" 3))
  , ("another hypothesis", isRight (accept caller [a] "second" 1))
  , ("same job", isLeft (repeatable "x" (job "a",True) (job "a",True)))
  , ("inconsistent outcomes", isLeft (repeatable "x" (job "a",True) (job "b",False)))
  , ("repeatable", isRight (repeatable "x" (job "a",True) (job "b",True)))
  , ("baseline invariant", isLeft (grant [] "new" 1 "j" 0 1))
  , ("reused job", isLeft (grant [a] "new" 3 "a" 2 1))
  , ("distinct jobs per side", isLeft (certify plan who [] (Admitted "h" 1 (toJSON (1 :: Int))) (pair "p" 1) (pair "p" 1)))
  , ("source drift", isLeft (grant [other] "new" 3 "j" 2 1))
  , ("empty ledger", isLeft (answer [] Nothing))
  , ("no single negative", isLeft (answer [a] Nothing))
  , ("different hypotheses", isLeft (answer [d,a] Nothing))
  , ("duplicate cannot fold", isLeft (negatives "first" [a,a]))
  , ("two negatives", answer [b,a] Nothing == Right negative)
  , ("more than two", negatives "first" [e,b,a] == Right (map view [a,b,e]))
  , ("unrelated cases retained", negatives "first" [c,b,a] == Right (map view [a,b]))
  , ("contrary result keeps the branch", isLeft (negatives "first" [counter,b,a]))
  , ("a completed pair beats blocker", answer [b,a] (Just "why") == Right negative)
  , ("confirmed beats blocker and earlier pair", answer [c,b,a] (Just "why") == Right positive)
  , ("order of discovery is open", answer [b,a,c] Nothing == Right positive)
  , ("no forced false lead", answer [c] Nothing == Right positive)
  , ("stale evidence", isLeft (verify (Audit [c,b,a] []) negative))
  , ("another investigation", isLeft (verify (Audit [other] []) positive))
  , ("verified", isRight (verify (Audit [c,b,a] []) positive))
  , ("account for every probe", case verify (Audit [counter,c,b,a] []) (ConfirmedDivergence (Different counter)) of
       Right summary -> "4 certified probes, 2 divergent, 2 matched." `T.isPrefixOf` summary
         && T.count "Four independent jobs " summary == 4 && T.count "Divergence reproduced." summary == 2
       Left _ -> False)
  , ("single matches retained without a false verdict", case verify (Audit [c,a] []) positive of
       Right summary -> T.count "Four independent jobs " summary == 2 && not ("Falsified" `T.isInfixOf` summary)
       Left _ -> False)
  , ("partial investigation can block", isRight (verify (Audit [a] []) (EnvironmentBlocker "setup failed")))
  , ("empty blocker", isLeft (verify (Audit [] []) (EnvironmentBlocker "   ")))
  , ("no false alarm", not (firstPair (progress a [a])))
  , ("two matches signal", firstPair (progress b [b,a]))
  , ("no stale fold signal", not (firstPair (progress e [e,b,a])))
  , ("failed experiment counted separately", case verify (Audit [a,b] [invalid]) (Falsified (Matched a b [])) of
       Right summary -> "2 certified probes, 0 divergent, 2 matched. 1 failed" `T.isPrefixOf` summary
         && "invalid baseline" `T.isInfixOf` summary && T.count "Four independent jobs" summary == 2
       Left _ -> False)
  , ("failed attempt cannot certify", isLeft (verify (Audit [] [invalid]) positive))
  , ("no signal after divergence", not (firstPair (progress c [c,b,a])))
  ]
  where
    invalid = Failed "broken" (toJSON (3 :: Int)) "invalid baseline"
    who = (2,1)
    caller = R.ActorMessageFrom who
    source = GitOid (T.replicate 40 "a")
    scenario = Program source ["x"] (const []) (const (Left "pure check"))
    plan :: RunnerSpec Int Int
    plan = RunnerSpec scenario scenario ["x"] "testing"
      (\n -> if n == 0 then Left "zero" else Right (abs n))
      (\_ n -> if n > 0 then Right () else Left "invalid control")
      (\x y -> if x == y then Equivalent else Diverged)
    accept from prior label n = admit plan who from prior (Probe label n)
    job = Job
    pair label value = (job (label <> "1"),job (label <> "2"),value)
    grant prior label n ref x y = do
      selected <- accept caller prior label n
      certify plan who prior selected (pair ref x) (pair (ref <> "w") y)
    ok = either (error . T.unpack) id
    a = ok (grant [] "first" 1 "a" 4 4)
    b = ok (grant [a] "first" 2 "b" 5 5)
    c = ok (grant [b,a] "second" 3 "c" 8 9)
    d = ok (grant [a] "second" 4 "d" 5 5)
    e = ok (grant [b,a] "first" 3 "e" 6 6)
    counter = ok (grant [c,b,a] "first" 3 "f" 8 9)
    other = Handle who source (GitOid (T.replicate 40 "b")) (key c) (view c)
    positive = ConfirmedDivergence (Different c)
    negative = Falsified (Matched b a [])
