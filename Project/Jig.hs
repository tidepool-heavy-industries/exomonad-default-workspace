{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}

-- | Assemble a child from a notebook-defined tool record. Keep request types
-- concrete at currentRequest, request, R.start and R.settlement in the cell.
module Project.Jig
  ( lunaHigh, flashHigh, flashHighAt, nestedOptions
  , Text, Generic, FromJSON, ToJSON, JsonSchema
  , MathEffects, MathTools, mathSpec, InvestigatorEffects, InvestigatorTools, investigatorSpec
  , ProgressTool, progressTool, SettlementTool, settlementTool
  , Slotted, Observation (..), slottedTool, foldBranch
  ) where

import Tidepool.Abort (Abort)
import Control.Monad.Freer (Eff, Member)
import Data.Text (Text)
import qualified Data.Text as T
import Exomonad.Models (catalogIdentity)
import GHC.Generics (Generic)
import qualified Project.BranchFold as Branch
import qualified Project.Browse as Browse
import qualified Project.Inspect as Inspect
import qualified Project.Lenses as Lenses
import qualified Project.Slots as Slots
import qualified Tidepool.Actor.Record as R
import Tidepool.Actors.Exomonad
  ( Actor, AgentLaunch, SpawnOptions, defaultSpawnOptions, spawnPermissions )
import Tidepool.Aeson (ToJSON)
import Tidepool.Aeson.FromJSON (FromJSON, Result (..), fromJSON)
import Tidepool.Agent.Contract
  ( AgentSpec (..), AsServerT, type (:-), Sync, Call, ContextOrderedEffects, JsonSchema
  , defaultSpec, presentWith, syncTool )
import Tidepool.Agent.Reply (Replies, RequestScope (..))
import Tidepool.Effects.Authored (FsRead)
import Tidepool.Effects.Core (ContextReadWrite, Reflect)
import Tidepool.Inspection.Display (WorkbenchDisplay)
import Tidepool.Model.Selection
  ( Model, DeepSeek, deepSeek, DeepSeekOptions (..), DeepSeekReasoning (DeepSeekHigh)
  , OpenAI, openAI, OpenAIOptions (..), OpenAIReasoning (OpenAIHigh)
  , allowSpawnAgent, modelPermissions )
import Tidepool.Model (SpawnAgent)

-- | The Persona helper preset. Check spawnModels for the keys and efforts
-- admitted by the current actor and notebook.
lunaHigh :: Model OpenAI
lunaHigh = openAI catalogIdentity "luna" (OpenAIOptions OpenAIHigh)

-- | The Flash preset for workspaces with a DeepSeek grant.
flashHigh :: Model DeepSeek
flashHigh = flashHighAt "flash"

flashHighAt :: Text -> Model DeepSeek
flashHighAt key = deepSeek catalogIdentity key (DeepSeekOptions DeepSeekHigh)

-- | Grant one nested operation on the same model and effort. Leaf workers
-- use defaultSpawnOptions, which delegates no model operations.
nestedOptions :: (Member AgentLaunch e, Member (SpawnAgent modelFamily) e)
              => Model modelFamily -> AgentSpec tools e -> SpawnOptions modelFamily tools e
nestedOptions model spec = (defaultSpawnOptions model spec)
  { spawnPermissions = modelPermissions [allowSpawnAgent model] }

type MathEffects = '[Replies, Actor, Reflect, Abort]
type InvestigatorEffects = '[Replies, Actor, Reflect, FsRead, Abort]

data MathTools extra mode = MathTools
  { recall_page :: mode :- Sync (Call Slots.Recall (Either Text Text))
  , domain :: extra mode
  } deriving Generic

data InvestigatorTools extra mode = InvestigatorTools
  { browse :: mode :- Sync (Call Browse.Request (Either Text Browse.Page))
  , operations :: MathTools extra mode
  } deriving Generic

mathSpec :: extra (AsServerT (Eff MathEffects)) -> AgentSpec (MathTools extra) MathEffects
mathSpec tools = defaultSpec {specTools = MathTools Lenses.recallPage tools}

-- | Use a ForkWorktree at the selected commit. Different file ranges stay
-- open together so a submission can cite both via Project.ProofOfRead.
investigatorSpec :: extra (AsServerT (Eff InvestigatorEffects))
                 -> AgentSpec (InvestigatorTools extra) InvestigatorEffects
investigatorSpec tools = defaultSpec
  { specTools = InvestigatorTools
      (presentWith (either id Slots.present) $ syncTool
        "Browse numbered lines of path. Optional firstLine, lastLine, also and slot. Keep cited ranges open."
        (Browse.readPage . Lenses.byRange))
      (MathTools Lenses.recallPage tools) }

-- | The input holds the request owner's narrow record-actor route. Its reply
-- acknowledges this update independently of the final request settlement.
type ProgressTool update = Sync (Call update (Either Text ()))

progressTool :: Member Actor e => Text
             -> Eff (ContextOrderedEffects e) (RequestScope job result)
             -> (job -> R.Request update (Either Text ()))
             -> AsServerT (Eff e) :- ProgressTool update
progressTool description current route = presentWith (either id (const "Recorded.")) $
  syncTool description $ \update -> do
    scope <- current
    case scope of
      RequestUnavailable why -> pure (Left (T.pack (show why)))
      RequestActive _ job -> R.call (route job) update

type SettlementTool input = Sync (Call input Text)

-- | Validate in the child's live context, then settle the same typed request.
-- A refusal leaves it open for correction. Only the input needs a JSON schema.
settlementTool :: (Member Abort e, Member Replies e, WorkbenchDisplay result) => Text
               -> Eff (ContextOrderedEffects e) (RequestScope job result)
               -> (job -> input -> Eff (ContextOrderedEffects e) (Either Text result))
               -> AsServerT (Eff e) :- SettlementTool input
settlementTool description current verify = presentWith id $ syncTool description $ \input -> do
  scope <- current
  case scope of
    RequestUnavailable why -> pure (T.pack (show why))
    RequestActive _ job -> do
      checked <- verify job input
      Inspect.settle (pure scope) (const checked)

type Slotted input a = Sync (Call input (Either Text (Slots.Page a)))

-- | A slot names the view to replace. The resource identifies the observed
-- object independently of that view. A refusal leaves existing pages intact.
data Observation a = Observation
  { slot :: Text, resource :: Text, observation :: a, shown :: Text }

-- Keep user-selected names separate from the file domain used by ProofOfRead.
domainName :: Text -> Text
domainName name = "jig/" <> name

slottedTool :: Text -> Text
            -> (input -> Eff (ContextOrderedEffects e) (Either Text (Observation a)))
            -> AsServerT (Eff e) :- Slotted input a
slottedTool name description observe = presentWith (either id Slots.present) $
  syncTool description $ \input ->
    if blank name then pure (Left "Supply a domain name.") else do
      answer <- observe input
      case answer of
        Left why -> pure (Left why)
        Right (Observation view key value body)
          | blank view || blank key -> pure (Left "Supply a slot and resource key.")
          | otherwise -> Right <$> Slots.single (domainName name) view key value body
  where blank = T.null . T.strip

-- | Select distinct, still-open tool results for replacement. BranchFold
-- checks publication and original text. Reasoning and sibling calls stay put.
foldBranch :: forall e a. (Member ContextReadWrite e, FromJSON a, Eq a)
           => Text -> ([a] -> Either Text [(a, Text)]) -> Eff e (Either Text Int)
foldBranch name = Branch.retire decode
  where
    decode value = case fromJSON value :: Result (Either Text (Slots.Page a)) of
      Success (Right (Slots.Page source (Just _) [item] _))
        | source == domainName name -> Just (Slots.payload item)
      _ -> Nothing
