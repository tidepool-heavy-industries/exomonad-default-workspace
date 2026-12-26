import qualified Project.Jig as Jig
import qualified Tidepool.Agent.Contract as A
import Tidepool.Agent.Reply (currentRequest)
import Tidepool.Aeson (FromJSON)
import GHC.Generics (Generic)
data Trial = Trial { candidateRoot :: Int } deriving (Eq, Show, Generic, FromJSON, A.JsonSchema)
data Trials mode = Trials
  { attempts :: mode :- State [Trial]
  , recordTrial :: mode :- Call Trial (R.Reply (Either Text ()))
  , readTrials :: mode :- Call () (R.Reply [Trial]) }
type TrialRoute = R.Request Trial (Either Text ())
data RootTools mode = RootTools
  { square :: mode A.:- Jig.Slotted Trial Int
  , logTrial :: mode A.:- Jig.ProgressTool Trial
  , submitRoot :: mode A.:- Jig.SettlementTool Trial }
let book :: R.ActorSpec Trials (LocalEffects Trials '[Replies, Actor])
    book = R.definition "trials" (Actor.Selected knownEffects) Trials
      { attempts = [], readTrials = \() -> gets reverse
      , recordTrial = \t -> modify' (t :) >> pure (Right ()) }
let testRoot (Trial n) = pure $ if 0 <= n && n <= 100
      then Right (Jig.Observation "last" (T.pack (show n)) (n*n) (T.pack (show (n*n))))
      else Left "Try 0 through 100."
let solver = Jig.mathSpec (RootTools
      (Jig.slottedTool "squares" "Square candidateRoot from 0 through 100." testRoot)
      (Jig.progressTool "Record a trial." (currentRequest @TrialRoute @Trial) id)
      (Jig.settlementTool "Submit the positive root of 169." (currentRequest @TrialRoute @Trial)
        (\_ t@(Trial n) -> pure (if n > 0 && n <= 100 && n*n == 169 then Right t else Left "Try again."))))
trials <- R.start book
Right solverAgent <- spawnSubagent (FreshCtx "Use square and log_trial, then submit_root for 169.")
  SameDir (defaultSpawnOptions Jig.flashHigh solver)
Right trialRequest <- request @Trial solverAgent (recordTrial (R.client trials)) defaultRequestOptions
-- Collect in a later cell
trialResult <- await (settledResponse trialRequest)
observedTrials <- R.call (readTrials (R.client trials)) ()
solverStop <- stopAgent solverAgent
trialExit <- R.finish trials
display (trialResult, observedTrials, solverStop, trialExit)
