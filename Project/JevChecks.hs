{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

-- The failure reader and classifier also run without a model backend.
module Project.JevChecks (investigation, reflex) where

import Control.Monad (void)
import Control.Monad.Freer (Eff, Member)
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import qualified Data.Text as Text
import Examples.JevComposedWorkflow (assessEvidence)
import qualified Jev.Operators as J
import Project.EvidencePattern (Evidence (..), EvidenceSelection (..))
import qualified Project.Search as Search
import Tidepool.Aeson.Value (Value, object, (.=))
import Tidepool.Check

import Project.Checks (script)
import Project.Investigate
import Project.Reflex

investigation :: Member RecipeCheck effects => Eff effects ()
investigation = do
  checkAssessments
  let nonExhaustive = Text.unlines
        [ "error[E0004]: non-exhaustive patterns: `None` not covered"
        , " --> src/main.rs:136:67"
        , "  |"
        , "error[E0004]: non-exhaustive patterns: `None` not covered"
        , " --> src/main.rs:148:31"
        , "  |"
        , "error[E0004]: non-exhaustive patterns: `None` not covered"
        , " --> src/app.rs:72:9"
        , "  |"
        , "error[E0004]: non-exhaustive patterns: `None` not covered"
        , " --> src/app.rs:96:17"
        , "  |"
        , "error[E0004]: non-exhaustive patterns: `None` not covered"
        , " --> src/app.rs:121:13"
        ]
      groups = groupDiagnostics (splitDiagnostics nonExhaustive)
      arity = splitDiagnostics (Text.unlines
        [ "error[E0061]: this function takes 2 arguments but 1 argument was supplied"
        , " --> src/main.rs:83:9"
        , "  |"
        , "note: function defined here"
        , " --> src/store.rs:59:1"
        ])
      lint = splitDiagnostics (Text.unlines
        [ "error: field assignment outside of initializer for an instance created with Default::default()"
        , " --> src/widget.rs:14:9"
        , "  |"
        , "note: this diagnostic is in a test body"
        , " --> src/widget.rs:31:1"
        ])
  check "five repeated non-exhaustive diagnostics group under one cause"
    (case groups of
      [group] -> groupSize group == 5 && groupCode group == "E0004"
      _ -> False)
  check "wrong-arity input retains the definition as a labeled secondary site"
    (case arity of
      [diagnostic] ->
        diagCode diagnostic == "E0061"
          && ("note: function defined here", "src/store.rs:59:1") `elem` diagSites diagnostic
      _ -> False)
  check "lint input retains the test-body note instead of requiring a symbol"
    (case lint of
      [diagnostic] ->
        diagCode diagnostic == ""
          && ("note: this diagnostic is in a test body", "src/widget.rs:31:1") `elem` diagSites diagnostic
      _ -> False)
  check "file and directory ownership respects complete path components"
    (scopeOf ["src/lib.rs"] "src/lib.rs" == InScope
      && scopeOf ["src/lib.rs"] "src/lib.rs.bak" == OutsideScope
      && scopeOf ["src/"] "src/lib.rs" == InScope
      && scopeOf ["src/"] "src2/lib.rs" == OutsideScope)
  check "missing ownership and unsafe diagnostic paths remain unassessed"
    (scopeOf [] "src/lib.rs" == Unassessed
      && all ((== Unassessed) . scopeOf ["src/"])
        ["src/../test.rs", "/abs.rs", "src//x.rs", "src/./x.rs"])
  check "GHC locations survive a diagnostic without a Rust arrow"
    (case splitDiagnostics "src/A.hs:12:9: error: [GHC-88464] Variable not in scope" of
      [d] -> diagSites d == [("primary", "src/A.hs:12:9")]
      _ -> False)
  check "only real diagnostic markers supply locations"
    (null (diagnosticSites ["  | -- \"--> src/foo.rs:1:2\"", "  --> src/lib.rs:abc:2"]))
  owner <- root
  void $ checkpoint owner "test_triage.rs"
    "fn test_trigger() { triage_fixture_symbol() }\n" "retained diagnostic fixture"
  script owner "investigate"
  assertCell owner "retained failure reports its own session, outcome and named streams"
    "all (\\s -> s `T.isInfixOf` report) [failedKey, \"CommandExited 7\", \"CommandClean\", \"Stderr\", \"Stdout\", \"test fixture::fails\"]"
  assertCell owner "diagnostics distinguish owned and adjacent files and locate a related test"
    "all (\\s -> s `T.isInfixOf` report) [\"src/core.rs:1:2 [in scope]\", \"src2/lib.rs:3:4 [outside scope]\", \"test_triage.rs:1 [outside scope] [test candidate]\", \"git grep\"]"
  assertCell owner "a missing job cannot become an empty successful search"
    "\"unavailable\" `T.isInfixOf` missingReport && not (\"git grep\" `T.isInfixOf` missingReport)"
  assertCell owner "clean exit skips search even for diagnostic-looking output"
    "\"CommandExited 0\" `T.isInfixOf` cleanReport && not (\"git grep\" `T.isInfixOf` cleanReport)"
  assertCell owner "large retained stream reports its recovery offset and preserves the other stream"
    "all (\\s -> s `T.isInfixOf` clippedReport) [\"StreamBudgetReached\", \"offset=65536\", \"retained-other-stream\"]"

-- Use the actual wire decoder with answers deliberately supplied in reverse.
-- Equal evidence can carry different local payloads even within one request.
checkAssessments :: Member RecipeCheck effects => Eff effects ()
checkAssessments = do
  let passage = Search.Passage "file" 8 "same excerpt"
      intent = "locate the declaration"
      groups query = J.queryGroups <$> J.prepareQuery J.jevLatest query
      rows = Map.fromList [(n, Evidence "passage" "file:8" "same excerpt" n) | n <- [9, 5, 2 :: Int]]
      response = object
        [ "model" .= ("fixture" :: Text.Text)
        , "answers" .= object
          [ "2.useful" .= choice "passage" 0.90 0.05 0.05
          , "1.useful" .= choice "insufficient" 0.05 0.05 0.90
          , "0.useful" .= choice "passage" 0.56 0.43 0.01 ] ]
  check "overlapping searches keep both occurrences of one address"
    (case groups (Search.passagesQuery intent [passage, passage]) of
      Right [group] -> map J.occurrenceIndex (J.groupOccurrences group) == [0, 1]
      _ -> False)
  check "an empty passage list needs no Jev request"
    (case groups (Search.passagesQuery intent []) of Right [] -> True; _ -> False)
  let replay = do
        ready <- either (Left . show) Right (J.prepareQuery J.jevLatest (assessEvidence J.careful intent rows))
        case J.queryGroups ready of
          [group] -> either (Left . show) Right (J.result (J.replayQuery ready
            [J.Recording (J.groupRequest group) (J.groupOccurrences group) (Right response)]))
          _ -> Left "expected one shared-state question group"
      follow row _ = ([evidenceValue row], evidenceValue row)
  check "only policy doubts reach the referee, and keys and confident insufficiency survive"
    (case replay of
      Left _ -> False
      Right assessed ->
        let (visited, revised) = J.traverseDoubts follow assessed
        in visited == [2] && case Map.toAscList revised of
          [(2, (_, Left (J.Doubt (J.NearTie _ _) _, 2))), (5, (_, Right short)), (9, (_, Right hit))] ->
            J.settledValue short == InsufficientEvidence &&
            J.settledValue hit == Selected (Evidence "passage" "file:8" "same excerpt" 9)
          _ -> False)
  check "a second query with no doubts sends nothing"
    (case replay of
      Right assessed -> case groups (J.traverseDoubts
        (\_ _ -> Search.passagesQuery intent [passage]) (Map.delete 2 assessed)) of
        Right [] -> True
        _ -> False
      Left _ -> False)
  where
    choice :: Text.Text -> Double -> Double -> Double -> Value
    choice winner yes no short = object
      [ "type" .= ("choice" :: Text.Text), "choice" .= winner, "confidence" .= (0.95 :: Double)
      , "probabilities" .= object ["passage" .= yes, "none" .= no, "insufficient" .= short] ]

reflex :: Member RecipeCheck effects => Eff effects ()
reflex = do
  let compilerFailure = "error[E0004]: non-exhaustive patterns: `None` not covered"
      known = reflexFor 101 compilerFailure
      successful = reflexFor 0 compilerFailure
      unknown = reflexFor 101 "a captured command failed without a known marker"
  check "known E0004 failure selects the non-exhaustive repair path"
    (fmap (\entry -> (reflexClass entry, reflexNext entry)) known
      == Just ("non_exhaustive_match", LlmPatch))
  check "exit zero wins over diagnostic-looking output"
    (fmap (\entry -> (reflexClass entry, reflexNext entry)) successful
      == Just ("green", Proceed))
  check "unknown failure remains unclassified for the Jev fallback"
    (isNothing unknown)
