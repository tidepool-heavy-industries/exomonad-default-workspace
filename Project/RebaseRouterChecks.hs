{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE MonoLocalBinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Project.RebaseRouterChecks (agentRef, facts) where

import Prelude hiding (readFile)
import Control.Monad (void)
import Control.Monad.Freer (Eff, Member)
import qualified Data.Set as Set
import qualified Data.Text as Text
import Tidepool.Check
import Project.Checks (checkSource)
import Project.RebaseRouter

facts :: Member RecipeCheck effects => Eff effects ()
facts = do
  let name = " café\tline\nend "
  check "Git output compares exactly with commit events"
    (case decodePaths (name <> "\0other\0") of
      Right paths -> factsOverlap (exactFacts True paths (Set.singleton name)) == Set.singleton name
      Left _ -> False)
  check "only complete path records establish overlap or disjointness"
    (decodePaths "" == Right [] && all (either (const True) (const False) . decodePaths)
      ["partial", "ok\0partial", "ok\0\0"])
  let advance = ["src/shared.hs", "README.md"]
      overlap = exactFacts True advance (Set.fromList ["src/shared.hs", "src/child.hs"])
      disjoint = exactFacts True advance (Set.fromList ["src/child.hs"])
      current = exactFacts False advance (Set.fromList ["src/shared.hs"])
  check "exact path facts isolate overlap with the integration advance"
    (factsBehind overlap && factsOverlap overlap == Set.singleton "src/shared.hs"
      && factsBehind disjoint && Set.null (factsOverlap disjoint))
  check "the router sends on exact overlap, defers the ambiguous middle, and stays quiet when current"
    (adviceFor overlap 0.1 == SendNudge
      && adviceFor disjoint 0.5 == DeferJudgment
      && adviceFor disjoint 0.1 == RecordOnly
      && adviceFor current 0.99 == RecordOnly)

agentRef :: Member RecipeCheck effects => Eff effects ()
agentRef = do
  owner <- root
  source <- readFile owner (checkSource "rebase-router-agentref")
  void $ turn owner ("admissionResult <- do\n" <> Text.unlines (map ("  " <>) (Text.lines source)))
  assertCell owner "a spawned AgentRef supports typed requests and messages"
    "case admissionResult of { Right _ -> True; Left _ -> False }"
