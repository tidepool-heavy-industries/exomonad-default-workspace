{-# LANGUAGE DataKinds, DeriveAnyClass, DeriveGeneric, TypeOperators, TypeApplications, FlexibleContexts, OverloadedStrings #-}
module Project.JigDeliveryEvidence (examples, worker, invoke, Trial(..)) where

import Control.Monad (void)
import Control.Monad.Freer (Eff, Member)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import qualified Project.Jig as Jig
import qualified Tidepool.Actor.Record as R
import Tidepool.Aeson (FromJSON, ToJSON, toJSON)
import qualified Tidepool.Agent.Contract as A
import Tidepool.Agent.Reply (currentRequest)
import qualified Tidepool.Check as Check

-- Instrument the same handler row with a sync test driver.
data Trial = Trial { candidateRoot :: Int } deriving (Eq,Show,Generic,FromJSON,ToJSON,A.JsonSchema)
type Route = R.Request Trial (Either Text ())
data Actions mode = Actions
  { haskell :: mode A.:- A.Sync (A.HaskellCell Jig.MathEffects)
  , logTrial :: mode A.:- Jig.ProgressTool Trial
  , submitRoot :: mode A.:- Jig.SettlementTool Trial } deriving Generic

worker :: A.AgentSpec (Jig.MathTools Actions) Jig.MathEffects
worker = Jig.mathSpec Actions
  { haskell = A.haskellSync (A.haskellTools @Jig.MathEffects)
  , logTrial = Jig.progressTool "Record a trial." (currentRequest @Route @Int) id
  , submitRoot = Jig.settlementTool "Submit the root." (currentRequest @Route @Int)
      (\_ (Trial n) -> pure (if n == 13 then Right n else Left "Try again.")) }

invoke :: Text -> Int -> Eff (A.ContextOrderedEffects Jig.MathEffects) Text
invoke name n = case A.compileInstalledTools (A.specTools worker) of
  Left issue -> error (show issue)
  Right tools -> do
    dispatched <- A.dispatch tools name (toJSON (Trial n))
    case dispatched of
      Left issue -> error (show issue)
      Right (A.ToolDispatchSuccess _ shown) -> pure shown

examples :: Member Check.RecipeCheck e => Eff e ()
examples = do
  owner <- Check.root
  void $ Check.turn owner $ T.unlines
    [ "import qualified Project.JigDeliveryEvidence as Driver"
    , "import qualified Project.Jig as Jig"
    , "data Trials mode = Trials { attempts :: mode :- State [Driver.Trial], recordTrial :: mode :- Call Driver.Trial (R.Reply (Either Text ())), readTrials :: mode :- Call () (R.Reply [Driver.Trial]) }"
    , "let book :: R.ActorSpec Trials (LocalEffects Trials '[Replies, Actor])"
    , "    book = R.definition \"trials\" (Actor.Selected knownEffects) Trials { attempts = [], readTrials = \\() -> gets reverse, recordTrial = \\t -> modify' (t :) >> pure (Right ()) }"
    , "trials <- R.start book"
    , "started <- spawnSubagent (FreshCtx \"Use the checked trial tools.\") SameDir (defaultSpawnOptions Jig.flashHigh Driver.worker)"
    , "let who = either (error . T.pack . show) id started"
    , "Right pending <- request @Int who (recordTrial (R.client trials)) defaultRequestOptions"
    ]
  child <- Check.checkActor <$> Check.activation
  void $ Check.turn child $ T.unlines
    [ "import qualified Project.JigDeliveryEvidence as Driver"
    , "sent <- Driver.invoke \"log_trial\" 5"
    , "refused <- Driver.invoke \"submit_root\" 12"
    ]
  Check.assertCell child "child progress acknowledged before retry" "sent == \"Recorded.\" && refused == \"Try again.\""
  void $ Check.turn owner "seen <- R.call (readTrials (R.client trials)) ()"
  Check.assertCell owner "progress arrived before accepted reply" "seen == [Driver.Trial 5]"
  void $ Check.turn child "Driver.invoke \"submit_root\" 13"
  void $ Check.turn owner $ T.unlines
    [ "ResponseReady done <- pollResponse pending"
    , "stopped <- stopAgent who"
    , "finished <- R.finish trials"
    ]
  Check.assertCell owner "only valid answer settled the original request" "responseValue done == 13 && executionRequest (responseExecution done) == requestId pending"
