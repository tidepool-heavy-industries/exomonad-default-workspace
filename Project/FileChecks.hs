{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Pure checks run in the same notebook as the installed coding spec.
module Project.FileChecks (checks, hostedChecks, envelope, item) where

import qualified Project.WorkspaceSpec as Installed
import Data.Either (isLeft)
import Data.Text (Text)
import qualified Data.Text as T
import Exomonad.Contrib.ReviewFlow (ReviewerEffects)
import qualified Project.Browse as B
import qualified Project.Edit as E
import qualified Project.Slots as S
import Project.Tools (WorkspaceTools)
import Project.Work (CodingEffects, coderSpec, workspaceAgentSpec)
import Tidepool.Agent.Contract
  ( AgentSpec, specTools, compileInstalledTools, declarations, ToolDeclaration (..)
  , ToolSchedule (..), ToolImplementation (..), renderToolCompileError )
import Tidepool.Aeson.FromJSON (Result(..), fromJSON)
import Tidepool.Aeson.Value (Value(..), ToJSON(..), object, encodeValue, (.=))
import Tidepool.Effects.Core (ResultReference(..))
import qualified Tidepool.File as F

reference :: Text -> Text -> F.FileReference
reference file digit =
  case fromJSON (object ["path" .= file, "version" .= T.replicate 64 digit]) of
    Success ref -> ref
    Error problem -> error problem

-- Model a canonical one-item receipt, including presentation status.
envelope :: Text -> Text -> [Value] -> Value
envelope key publication items = object ["nativeResult" .= object
  [ "version" .= (1 :: Int), "kind" .= String "workbench"
  , "operation" .= object
    [ "origin" .= object ["kind" .= String "embedded", "run" .= String "r"
       , "actor" .= String "/root", "incarnation" .= String "1"]
    , "request_id" .= String "request", "call_id" .= key]
  , "body" .= object ["status" .= String "committed"
    , "publication" .= object ["status" .= publication], "items" .= items]]]

item :: ToJSON a => Text -> Text -> a -> Value
item status output value = object
  [ "status" .= String "committed", "value" .= value
  , "presentation" .= object ["status" .= status], "output" .= output ]

published :: forall a. ToJSON a => S.Page a -> Value
published page = item "published" (S.present page) (Right page :: Either Text (S.Page a))

issued :: ToJSON a => Text -> S.Page a -> Value
issued key result = envelope key "published" [published result]

-- Inspect the declarations built by the same generic traversal as dispatch.
-- The review flow deliberately uses a smaller row without journal or file access.
surfaceChecks :: [(Text, Bool)]
surfaceChecks =
  [ ("single_ordered_coder_notebook", case notebooks coder of
      [cell] -> dtdName cell == "haskell" && dtdSchedule cell == ContextOrdered
             && maybe False (\keys -> all (`elem` keys) fileEffects) (dtdEffectKeys cell)
      _ -> False)
  , ("ordered_file_handlers", all ordered fileNames)
  , ("base_tools_retained", actions coder == actions workspace)
  , ("workspace_omits_files", noFiles workspace)
  , ("reviewer_omits_files", noFiles reviewer)
  ]
  where
    surface result = either (error . T.unpack . renderToolCompileError) declarations result
    coder = surface (compileInstalledTools (specTools (coderSpec @CodingEffects)))
    workspace = surface (compileInstalledTools (specTools workspaceAgentSpec))
    reviewSpec = Installed.agentSpec :: AgentSpec (WorkspaceTools ReviewerEffects) ReviewerEffects
    reviewer = surface (compileInstalledTools (specTools reviewSpec))
    fileEffects = ["FsRead", "FsWrite"]
    fileNames = ["browse", "recall_page", "edit", "write"]
    notebooks = filter ((== NativeHaskellCell) . dtdImplementation)
    actions ds = [(dtdName d, dtdSchedule d) | d <- ds, dtdImplementation d == ResidentHandler,
                   dtdName d `notElem` fileNames]
    ordered name = [(dtdSchedule d, dtdImplementation d) | d <- coder, dtdName d == name]
                == [(ContextOrdered, ResidentHandler)]
    noFiles ds = all ((`notElem` fileNames) . dtdName) ds && not (null (notebooks ds))
      && all (maybe False (all (`notElem` fileEffects)) . dtdEffectKeys) (notebooks ds)

checks :: [(Text, Bool)]
checks = surfaceChecks ++
  [ ("path_only", case fromJSON (object ["path" .= String "f"]) of
       Success req -> B.resolve req == Right (B.Input "source" "f" 1 240)
       _ -> False)
  , ("window_75_314", openAt 75 == Right (B.Input "source" "f" 75 314))
  , ("explicit_window", B.resolve (B.Request "f" (Just "x") (Just 9) (Just 10) Nothing)
        == Right (B.Input "x" "f" 9 10))
  , ("refuse_bad_range", all isLeft [openAt 0, openAt maxBound,
         B.resolve (B.Request "f" Nothing (Just 75) (Just 74) Nothing)])
  , ("refuse_blank_slot", isLeft (B.resolve (B.Request "f" (Just " ") Nothing Nothing Nothing)))
  , ("completed_page", map S.shown (visible [original raw]) == ["first\n","second\n"])
  , ("other_slot", S.replacement (at "code" "f") op page == Nothing)
  , ("unmatched_pages", all (null . visible . (:[]) . original) rejected)
  , ("exact_slot_whitespace", S.replacement (at " tests " "f") op page == Nothing)
  , ("slot_identity_across_paths", S.replacement (at "tests" "g") op page == Just empty)
  , ("batch_optional_ranges", case fromJSON (object ["path" .= String "x",
        "also" .= [object ["path" .= String "y", "firstLine" .= (7 :: Int)]]]) of
       Success (B.Request "x" Nothing Nothing Nothing (Just [B.Range "y" (Just 7) Nothing])) -> True
       _ -> False)
  , ("window_clamps_eof", fmap S.shown (B.selectPage 512 (B.Input "s" "f" 2 241) v1 "a\nβ\r\nz")
         == Right "f:2-3 [s]\n2 β\r\n3 z\n")
  , ("window_past_eof", isLeft (B.selectPage 512 (B.Input "s" "f" 3 4) v1 "a\nb"))
  , ("empty_file_observable", case B.selectPage 512 (B.Input "s" "f" 1 240) v1 "" of
       Right entry -> S.resource entry == "/f" && "(empty)" `T.isInfixOf` S.shown entry
       _ -> False)
  , ("window_resumes_full_line", fmap S.shown (B.selectPage 4 (B.Input "s" "f" 1 240) v1 "a\nb\n")
         == Right "f:1-1 [s]\n1 a\nMore available from firstLine 2.\n")
  , ("preflight_rejects_excessive_headers", isLeft (B.batchBudget [B.Input "a" (T.replicate S.pageBudget "x") 1 1]))
  , ("recall_batch_entry", S.historical op (Just 2) canonical
         == Right "Historical page (source may have changed)\nsecond\n")
  , ("recall_outside_batch", all (\i -> isLeft (S.historical op (Just i) canonical)) [-1,0,3])
  , ("recall_wrong_reference", isLeft (S.historical otherOp Nothing canonical))
  , ("recall_does_not_supply_an_edit_base", null (visible [original recallResult]))
  , ("partial_retirement_keeps_b", partial == empty <> "second\n")
  , ("partial_retirement_allows_b_edit", current "g" other afterA == Right other)
  , ("partial_retirement_accepts_a_preview", current "f" v2 afterA == Right v2)
  , ("fresh_alias_uses_resolved_identity", current "./f" v2 afterA == Right v2)
  , ("retargeted_alias_refused", isLeft (current "f" other [original raw]))
  , ("all_aliases_retire", S.replacement changed op aliases == Just partial)
  , ("unrelated_slots_survive_write", S.replacement changed op (at "other" "g") == Nothing)
  , ("edit_b_after_a_retires_remaining_entry", S.replacement changedB op remaining == Just empty)
  , ("browse_a_b_edit_a_edit_b_check_edit_a", current "f" v2 afterB == Right v2
         && current "g" other2 afterB == Right other2 && current "f" v3 afterA2 == Right v3)
  , ("published_write_advances_edit_base", current "f" v2 [original (revised v2)] == Right v2)
  , ("create_supplies_edit_base", current "f" v2 [original created] == Right v2)
  , ("unconfirmed_publication_is_visible", current "f" v2 [original raw, original uncertain] == Right v2)
  , ("newer_conflicting_version_blocks_fallback", isLeft (current "f" v1 [original raw, original uncertain]))
  , ("conflict_cannot_supply_new_base", null (visible [original conflict]))
  , ("read_retires_matching_preview", S.replacement page op changed == Just empty
        && S.replacement (at "tests" "g") op changed == Nothing)
  , ("edit_retires_matching_preview", S.replacement changed op changed == Just empty)
  , ("altered_entry_cannot_authorize_edit", isLeft (current "g" other
         [projected raw (partial <> "forged"),original (revised v2)]))
  , ("copied_receipt_refused", null (visible [projected raw "different receipt"]))
  , ("forged_partial_without_mutation", null (visible [projected raw partial]))
  , ("forged_full_marker_refused", null (visible [projected raw (empty <> "first\nsecond\n")]))
  , ("resurrected_entry_not_active", map S.shown (visible [original raw,original (revised v2)]) == ["second\n","post"])
  , ("mismatched_resource_refused", isLeft (B.expectedFile "f" v1 [first {S.resource = "/g"}]))
  , ("forged_recall_refused", isLeft (current "g" other
         [projected raw (T.replace "recall_page" "forged" partial),original (revised v2)]))
  , ("superseded_preview_still_explains_partial", current "g" other
         [projected raw partial,projected (revised v2) retiredA,original (revised v3)] == Right other)
  , ("slot_name_scoped_to_domain", S.replacement web op page == Nothing
         && null (visible [original (issued "web" web)]))
  , ("present_no_change_is_clean", S.present web == "web page")
  , ("domain_independent_recall", S.historical op Nothing
         (envelope "call" "published" [published web]) == Right "Historical page (source may have changed)\nweb page")
  , ("overlapping_anchor", F.applyEditsWithRanges [F.Replace "aa" "x"] "aaa" == Left (F.AmbiguousAnchor 1))
  , ("later_failure_no_proposal", F.applyEditsWithRanges [F.Replace "a" "b", F.Replace "c" "d"] "a"
        == Left (F.MissingAnchor 2))
  , ("preview_offsets_are_final", F.applyEditsWithRanges [F.Replace "b" "β", F.Replace "a" "α\nλ"] "ab"
        == Right ("α\nλβ", [(3,4),(0,3)]))
  , ("preview_deletion_point", F.applyEditsWithRanges [F.Replace "bc" ""] "abcd" == Right ("ad",[(1,1)]))
  , ("preview_context", E.preview lines20 [(18,19)] == rows 4 16)
  , ("preview_overlapping_context_once", E.preview lines20 [(18,19),(22,23)] == rows 4 18)
  , ("preview_disjoint_context", E.preview lines20 [(0,1),(37,38)] == rows 1 7 <> "…\n" <> rows 13 20)
  , ("preview_whole_write", E.replacementRange "a\nb\nc\n" "a\nnew\nc\n" == (2,5))
  , ("preview_changed_multibyte_character", E.replacementRange "aαz" "aβz" == (1,2))
  , ("write_distinguishes_modes", case fromJSON (object ["mode" .= String "create","path" .= String "f","contents" .= String "ok"]) of
      Success (E.Write "f" E.Create "ok") -> True
      _ -> False)
  , ("edit_hunks", case fromJSON (object ["path" .= String "f","edits" .= [object ["old" .= String "a","new" .= String "b"]]]) of
      Success (E.Input "f" [E.Hunk "a" "b"]) -> True
      _ -> False)
  ]
  where
    openAt n = B.resolve (B.Request "f" Nothing (Just n) Nothing Nothing)
    op = ResultReference "r" "/root" "1" "request" "call"
    v1 = reference "/f" "a"
    v2 = reference "/f" "b"
    v3 = reference "/f" "c"
    other = reference "/g" "d"
    other2 = reference "/g" "e"
    otherOp = ResultReference "r" "/root" "1" "request" "other"
    web = S.Page "web" (Just "tests") [S.Entry "/f" ("web ref" :: Text) "web page"] S.NoChange
    readEntry name file ref text = S.Entry (F.referencePath ref) (B.Read (B.Input name file 1 10) ref) text
    at name file = S.Page B.fileDomain (Just name)
          [readEntry name file (reference ("/" <> file) "a") "first\n"] S.NoChange
    first = readEntry "tests" "f" v1 "first\n"
    second = readEntry "tests" "g" other "second\n"
    page = S.Page B.fileDomain (Just "tests") [first,second] S.NoChange
    aliases = page {S.entries = [first,second,readEntry "tests" "alias" v1 "alias\n"]}
    remaining = page {S.entries = [second]}
    success = published page
    canonical = envelope "call" "published" [success]
    raw = canonical
    rejected = String "malformed" :
      [envelope "call" "recoveryRequired" [success], envelope "call" "published" [success,success],
       envelope "call" "published" [item "published" "read failed" (Left "read failed" :: Either Text B.Page)],
       envelope "call" "published" [item "published" "wrong display" (Right page :: Either Text B.Page)],
       envelope "call" "published" [item "failed" (S.present page) (Right page :: Either Text B.Page)]]
    recallResult = envelope "recall" "published"
      [item "published" "first\n" (Right "first\n" :: Either Text Text)]
    write file ref status retired = S.Page B.fileDomain Nothing
      [S.Entry (F.referencePath ref) (B.Written file ref status) "post"] retired
    changed = write "f" v2 F.Durable (S.Staged "transaction")
    changedB = write "g" other2 F.Durable (S.Staged "next")
    revised ref = issued (if ref == v2 then "other" else "again") (write "f" ref F.Durable (S.Staged "transaction"))
    created = issued "create" (write "f" v2 F.Durable S.NoChange)
    uncertain = issued "uncertain" (write "f" v2 (F.VisibleDurabilityUnconfirmed "fsync") (S.Refused "busy"))
    rejectedWrite = Left (E.Conflict "f" (F.Conflict "/f" Nothing (Just (F.referenceVersion v2)))) :: Either E.Failure E.Receipt
    conflict = envelope "conflict" "published"
      [item "published" (E.render rejectedWrite) rejectedWrite]
    marker ref = "[Trimmed: superseded page]\nrecall_page " <> encodeValue (toJSON ref) <> "\n"
    empty = marker op
    retiredA = marker otherOp
    partial = case S.replacement changed op page of Just body -> body; _ -> error "expected retirement"
    original body = ((),S.Original body)
    projected body display = ((),S.Projected body display)
    afterA = [projected raw partial, original (revised v2)]
    afterB = [projected raw empty, original (revised v2), original (issued "editB" changedB), original (String "check passed")]
    afterA2 = [projected raw empty, projected (revised v2) retiredA, original (issued "editB" changedB),
               original (String "check passed"),original (revised v3)]
    visible :: [((),S.Candidate)] -> [S.Entry B.Observation]
    visible = S.observations . S.verified B.fileDomain
    current file actual history = B.expectedFile file actual (visible history)
    lines20 = T.replicate 20 "x\n"
    rows :: Int -> Int -> Text
    rows a b = T.concat [T.pack (show n) <> " x\n" | n <- [a..b]]


-- The JSON text intrinsics execute in Tidepool. Exercise the exact original
-- and projected text paths separately from the structural GHC checks.
hostedChecks :: [(Text, Bool)]
hostedChecks =
  [ ("decode_original_history", S.decode raw raw == Just (S.Original canonical))
  , ("malformed_history_rejected", all (\t -> S.decode t t == Nothing) ["malformed", "printed " <> raw])
  , ("encoded_partial_edit_history", visible partial == [b, change])
  , ("forged_raw_receipt_rejected", visible updated == [change])
  , ("forged_marker_reference_rejected", visible (T.replace "call-key" "other-key" partial) == [change])
  ]
  where
    op = ResultReference "r" "/root" "1" "request" "call-key"
    entry name digit = S.Entry name (B.Read (B.Input "test" name 1 1) (reference name digit)) (name <> "\n")
    a = entry "/f" "a"
    b = entry "/g" "b"
    change = S.Entry "/f" (B.Written "f" (reference "/f" "c") F.Durable) "saved"
    page = S.Page B.fileDomain (Just "test") [a,b] S.NoChange
    changed = S.Page B.fileDomain Nothing [change] (S.Staged "one")
    canonical = issued "call-key" page
    raw = encodeValue canonical
    updated = encodeValue (issued "edit" changed)
    partial = case S.replacement changed op page of Just body -> body; _ -> error "expected retirement"
    visible body = S.observations (S.verified B.fileDomain
      [((),candidate) | (original,current) <- [(raw,body),(updated,updated)],
                       Just candidate <- [S.decode original current]])
