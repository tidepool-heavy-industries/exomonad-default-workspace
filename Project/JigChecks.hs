{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Project.JigChecks (examples, installed, retainedColleague) where

import Control.Monad (void)
import Control.Monad.Freer (Eff, Member)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import qualified Data.Text as T
import Exomonad.Workspace (workspaceRoot)
import qualified Tidepool.Agent.Contract as A
import Tidepool.Agent.ToolEffects (toolEffectNames)
import qualified Tidepool.Check as C

-- Inspect the same notebook-authored spec that reached spawn admission.
installed :: forall tools e. (A.HasInstalledAgentApi tools e, A.KnownToolEffects e)
          => [Text] -> [Text] -> A.AgentSpec tools e -> Bool
installed names effects spec = case A.compileInstalledTools (A.specTools spec) of
  Left _ -> False
  Right tools -> map A.dtdName declared == names && all ordered declared
                 && toolEffectNames (Proxy :: Proxy e) == effects
    where declared = A.declarations tools
          ordered d = A.dtdSchedule d == A.ContextOrdered && A.dtdImplementation d == A.ResidentHandler

-- The copies in checks/ are live cells. A model-free recipe stops the
-- activated worker and observes its typed failure in the collection cell.
examples :: Member C.RecipeCheck e => Eff e ()
examples = do
  owner <- C.root
  void $ C.turn owner "import qualified Project.JigChecks as TestJig\nimport qualified Tidepool.Model as Model"
  let run name = do
        source <- C.readFile owner (T.pack workspaceRoot <> "/checks/jig-" <> name <> ".hs")
        let (start, collect) = T.breakOn "-- Collect in a later cell" source
        void $ C.turn owner start
        active <- C.activation
        C.check (name <> " activated Luna") (C.checkModel active == Just "gpt-6-luna")
        pure (void (C.turn owner collect))
  collectLead <- run "nested"
  C.assertCell owner "nested authority is limited to fresh Luna spawns"
    "spawnPermissions (Jig.nestedOptions Jig.lunaHigh leader) == Model.modelPermissions [Model.allowSpawnAgent Jig.lunaHigh]"
  void $ C.turn owner "stopAgent leadAgent"
  collectLead
  C.assertCell owner "lead stop is observable" "case leadResult of { Right (Left _) -> True; _ -> False }"
  collectMath <- run "math"
  C.assertCell owner "math installs only ordered domain handlers with no filesystem effects"
    "TestJig.installed [\"recall_page\",\"square\",\"log_trial\",\"submit_root\"] [\"Replies\",\"Actor\",\"Reflect\",\"Abort\"] solver"
  void $ C.turn owner "Right () <- R.call (recordTrial (R.client trials)) (Trial 5)\nstopAgent solverAgent"
  collectMath
  C.assertCell owner "typed trials remain visible after worker retirement" "observedTrials == [Trial 5]"
  C.assertCell owner "worker stop is observable" "case trialResult of { Right (Left _) -> True; _ -> False }"
  collectFile <- run "citation"
  C.assertCell owner "read-only investigator has no notebook or command effect"
    "TestJig.installed [\"browse\",\"recall_page\",\"submit_line\"] [\"Replies\",\"Actor\",\"Reflect\",\"FsRead\",\"Abort\"] reader"
  void $ C.turn owner "stopAgent readerAgent"
  collectFile
  C.assertCell owner "file worker stop is observable" "case lineResult of { Right (Left _) -> True; _ -> False }"

-- One dialogue, two distinct requests and one notebook. The simulated
-- colleague's second reply needs a binding from its first activation.
retainedColleague :: Member C.RecipeCheck e => Eff e ()
retainedColleague = do
  owner <- C.root
  source <- C.readFile owner (T.pack workspaceRoot <> "/checks/retained-colleague.hs")
  case T.splitOn "\n\n" source of
    [launch, progress, readProgress, ask, pause, clarify, solve, collect] -> do
      let cell actor = void . C.turn actor
      void $ C.turn owner launch
      worker <- C.checkActor <$> C.activation
      cell worker progress
      cell owner readProgress
      C.assertCell owner "typed finding before settlement"
        "case finding of { ProgressUpdate _ msg -> msg == \"Five choices for the first digit.\"; _ -> False }"
      cell worker ask
      cell owner pause
      C.assertCell owner "the question settles while the colleague stays live"
        "case question of { Right (Right (Left msg)) -> msg == \"Can a digit repeat?\" && observedState between == AgentRunning; _ -> False }"
      cell owner clarify
      again <- C.checkActor <$> C.activation
      C.check "the follow-up activates the same incarnation" (again == worker)
      cell again solve
      cell owner collect
      C.assertCell owner "fresh request, retained notebook, confirmed retirement"
        "requestId first /= requestId followUp && retirement == StoppedNow && case counted of { Right (Right (Right 60)) -> True; _ -> False }"
    _ -> error "Expected eight retained colleague cells"
