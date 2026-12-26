{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Project.JigChecks (examples, installed) where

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
        C.check (name <> " activated Flash") (C.checkModel active == Just "deepseek-flash")
        pure (void (C.turn owner collect))
  collectLead <- run "nested"
  C.assertCell owner "nested authority is limited to fresh Flash spawns"
    "spawnPermissions (Jig.nestedOptions Jig.flashHigh leader) == Model.modelPermissions [Model.allowSpawnAgent Jig.flashHigh]"
  void $ C.turn owner "stopAgent leadAgent"
  collectLead
  C.assertCell owner "lead stop is observable" "case leadResult of { Right (Left _) -> True; _ -> False }"
  collectMath <- run "math"
  C.assertCell owner "math installs only ordered domain handlers with no filesystem effects"
    "TestJig.installed [\"recall_page\",\"square\",\"log_trial\",\"submit_root\"] [\"Replies\",\"Actor\",\"Reflect\"] solver"
  void $ C.turn owner "Right () <- R.call (recordTrial (R.client trials)) (Trial 5)\nstopAgent solverAgent"
  collectMath
  C.assertCell owner "typed trials remain visible after worker retirement" "observedTrials == [Trial 5]"
  C.assertCell owner "worker stop is observable" "case trialResult of { Right (Left _) -> True; _ -> False }"
  collectFile <- run "citation"
  C.assertCell owner "read-only investigator has no notebook or command effect"
    "TestJig.installed [\"browse\",\"recall_page\",\"submit_line\"] [\"Replies\",\"Actor\",\"Reflect\",\"FsRead\"] reader"
  void $ C.turn owner "stopAgent readerAgent"
  collectFile
  C.assertCell owner "file worker stop is observable" "case lineResult of { Right (Left _) -> True; _ -> False }"
