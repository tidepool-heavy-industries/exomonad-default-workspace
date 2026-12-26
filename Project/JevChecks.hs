{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

-- The failure reader and classifier also run without a model backend.
module Project.JevChecks (investigation, reflex) where

import Control.Monad (void)
import Control.Monad.Freer (Eff, Member)
import Data.Maybe (isNothing)
import qualified Data.Text as Text
import Tidepool.Check

import Project.Checks (script)
import Project.Investigate
import Project.Reflex

investigation :: Member RecipeCheck effects => Eff effects ()
investigation = do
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
