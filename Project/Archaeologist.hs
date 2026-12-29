{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module Project.Archaeologist (Research, Tools, archaeologistSpec, compareSiblings) where

import Control.Monad.Freer (Eff, Member)
import Data.Text (Text)
import qualified Data.Text as T
import Exomonad.Contrib.Types (Candidate (..), reviewCandidateAtSubmission)
import GHC.Generics (Generic)
import qualified Project.Browse as B
import qualified Project.Slots as S
import qualified Project.HistoryLenses as H
import Project.Inspect (Inspecting, InspectionEffects)
import qualified Project.Lenses as L
import Project.Variants
import qualified Project.Watchdog as W
import Tidepool.Actors.Exomonad
  ( tryAs, RequestError, SpawnError
  , AgentLaunch, GitOid(GitOid), Workspace(ForkWorktree), atRef, Replies,
    ResponseResult(responseWorktree, responseValue), defaultRequestOptions, settledResponse,
    await, request, SpawnOptions(spawnLabel), SpawnContext(FreshCtx), defaultSpawnOptions,
    spawnSubagent )
import Tidepool.Aeson.FromJSON (FromJSON)
import Tidepool.Agent.Contract
  ( AgentSpec (..), type (:-), Call, JsonSchema, Sync, defaultSpec, presentWith
  , raiseContextOrdered, syncTool )
import Tidepool.Effects.Core (GitRef (..))
import Tidepool.Model (KnownFamily, Model, SpawnAgent)

type Research f e =
  (KnownFamily f, Inspecting e, Member AgentLaunch e, Member Replies e, Member (SpawnAgent f) e)

data Sweep = Sweep { contract :: ChangedContract, siblings :: [SiblingSite] } deriving Generic
instance FromJSON Sweep
instance JsonSchema Sweep

data Tools mode = Tools
  { inspection :: L.Inspection mode
  , history :: H.History mode
  , compare_siblings :: mode :- Sync (Call Sweep Text) } deriving Generic

data Reviewer mode = Reviewer
  { browse :: mode :- Sync (Call Selection (Either Text B.Page))
  , recall_page :: mode :- Sync (Call S.Recall (Either Text Text))
  , line_history :: mode :- Sync (Call H.Range (Either Text (S.Page [Text])))
  , blame :: mode :- Sync (Call H.Origin (Either Text (S.Page [Text])))
  , report_variant :: mode :- Sync (Call Decision Refusal) } deriving Generic

archaeologistSpec :: Research f e => Model f -> AgentSpec Tools e
archaeologistSpec model = defaultSpec
  { specTools = Tools L.comparingFiles H.history $ presentWith id $ syncTool
      "Fan out a contract (owner path, anchorLine near the rule, changedBy full commit, rule, preconditions copied from the assignment) to siblings (path, revision full commit, target function). State the decision shared across sites in rule. Each fresh reader sees only its assignment and checkout."
      (\(Sweep basis sites) -> raiseContextOrdered (render <$> compareSiblings model basis sites))
  , afterTurn = Just (W.watchWith dispatch) }
  where
    render = T.unlines . map (either ("Unresolved " <>) (T.pack . show))
    dispatch = W.exactRule "compare_sites" W.Third $ \sample -> case W.signal sample of
      W.Inspecting -> Just (W.Advise "If the readers have filed, cite their paired evidence and finish. To start a sweep, send the rule, premises and revisions to compare_siblings.")
      _ -> Nothing

reviewer :: ChangedContract -> SiblingSite -> AgentSpec Reviewer InspectionEffects
reviewer basis site = defaultSpec
  { specTools = Reviewer
      (presentWith (either id S.present) $ syncTool
        "Open the two assigned definitions with {}. For an additional 80-line detail use ownerStart or siblingStart. The first pair stays visible."
        (paired basis site))
      L.recallPage (H.line_history H.history) (H.blame H.history) $ presentWith explanation $ syncTool
      ("Compare the outcomes under the supplied premises. Cite ownerLine in " <> owner basis <> " and siblingLine in " <> path site <> ". Explain how they relate.")
      submit
  , afterTurn = Just (W.watchResults [("report_variant", speculate)] (W.openRequest <> sourceFirst <> decide)) }
  where
    decide = W.exactRule "cite_pair" W.Third $ \sample -> case W.signal sample of
      W.Inspecting -> Just (W.Advise "Use the supplied premises and report_variant with the two source lines. The lead owns the history search.")
      _ -> Nothing
    sourceFirst = W.exactRule "history_without_source" W.First $ \sample -> case W.signal sample of
      W.Authored "history_without_source" ->
        Just (W.Advise "A commit message suggests intent. Browse the sibling at its assigned revision and cite the actual caller.")
      _ -> Nothing

-- Retain the source and failure of each request in the original assignment
-- order. Only typed, checked reports can appear on the right.
compareSiblings :: Research f e
                => Model f -> ChangedContract -> [SiblingSite] -> Eff e [Either Text VariantReport]
compareSiblings model contractInput proposed = case prepareSweep contractInput proposed of
  Left problem -> pure [Left problem]
  Right (basis, sites) -> do
    pending <- mapM (launch basis) sites
    mapM (either (pure . Left) collect) pending
  where
    launch basis site = do
      actor <- tryAs @SpawnError $ spawnSubagent (FreshCtx (brief basis site)) (ForkWorktree (atRef (GitRef (revision site))))
        ((defaultSpawnOptions model (reviewer basis site)) {spawnLabel = Just "variant"})
      case actor of
        Left err -> pure (Left (T.pack (show err)))
        Right child -> do
          admitted <- tryAs @RequestError $ request @VariantReport child (Assignment basis site) defaultRequestOptions
          pure (either (Left . T.pack . show) (Right . (,) site) admitted)
    collect (site, pending) = do
      settled <- await (settledResponse pending)
      pure $ case settled of
        Right (Right receipt)
          | VariantReport reported _ _ _ _ <- responseValue receipt, reported == site ->
              responseValue receipt <$ reviewCandidateAtSubmission
                (Candidate (GitOid (revision site)) [] []) (responseWorktree receipt)
        problem -> Left (T.pack (show problem))
    brief basis site = T.unlines
      [ "Classify just " <> target site <> " in " <> path site <> " at " <> revision site <> "."
      , contractBrief basis
      , "Change " <> changedBy basis <> ". Inspect this checkout, which may predate the change."
      , "Open both definitions with browse {}. Compare what each site chooses in this checkout. The lead handles history."
      , "Call report_variant with the two deciding lines (branch, call or binding). Open another range only for a specific missing fact."
      , "Use Consistent for the same outcome, MismatchedAssumption for conflicting choices even in separate APIs. Use Unrelated when the sibling makes no such decision." ]
