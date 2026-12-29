import qualified Project.Jig as Jig
import qualified Tidepool.Agent.Contract as A
import qualified Tidepool.Actors.Exomonad as Actors
import Tidepool.Agent.Reply (currentRequest)
import Tidepool.Aeson (FromJSON)
import GHC.Generics (Generic)
data Tally = Tally { total :: Int } deriving (Show, Generic, FromJSON, A.JsonSchema)
data Method = Method { approach :: Text } deriving (Generic, FromJSON, A.JsonSchema)
data ChildReport = LaunchFailed SpawnError | RequestFailed RequestError
  | Finished (Either AwaitError (Either ResponseFailure (ResponseResult Tally))) deriving Show
type LeadEffects = '[Replies, Actor, Reflect, Watches, ResourceScopes, AgentLaunch, SpawnAgent OpenAI, Abort]
data LeadTools mode = LeadTools { crossCheck :: mode A.:- Jig.SettlementTool Method }
let cross :: Text -> Method -> Eff (A.ContextOrderedEffects LeadEffects) (ScopeOutcome ChildReport)
    cross question (Method idea) = withScope $ \scope -> do
      let leaf = defaultSpawnOptions Jig.lunaHigh (Jig.mathSpec A.NoTools)
      started <- tryAs @SpawnError $ spawnSubagent (FreshCtx ("Count independently using " <> idea <> ". Use the reply tool."))
        SameDir (leaf {spawnLifetime = Actors.InScope scope})
      case started of
        Left issue -> pure (LaunchFailed issue)
        Right child -> do
          asked <- tryAs @RequestError $ requestWithReplyTool @Tally child question (defaultRequestOptions {requestLifetime = Actors.InScope scope})
          case asked of
            Left issue -> pure (RequestFailed issue)
            Right pending -> Finished <$> await (settledResponse pending)
let leader :: A.AgentSpec LeadTools LeadEffects
    leader = A.defaultSpec {A.specTools = LeadTools (Jig.settlementTool
      "Call cross_check once with an independent counting approach."
      (currentRequest @Text @(ScopeOutcome ChildReport)) (\q m -> Right <$> cross q m))}
leadAgent <- spawnSubagent (FreshCtx "Use cross_check to delegate a second count.")
  SameDir (Jig.nestedOptions Jig.lunaHigh leader)
leadRequest <- request @(ScopeOutcome ChildReport) leadAgent
  ("How many pairs of distinct numbers from 1 through 10 sum to 11?" :: Text) defaultRequestOptions
-- Collect in a later cell
leadResult <- await (settledResponse leadRequest)
leadStop <- stopAgent leadAgent
display (show (leadResult, leadStop))
