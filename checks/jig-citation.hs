import qualified Project.Jig as Jig
import qualified Project.ProofOfRead as Proof
import qualified Tidepool.Agent.Contract as A
import Tidepool.Agent.Reply (currentRequest)
import Tidepool.Aeson (FromJSON)
import GHC.Generics (Generic)
data CitedLine = CitedLine { sourceLine :: Int } deriving (Generic, FromJSON, A.JsonSchema)
data CiteTools mode = CiteTools { submitLine :: mode A.:- Jig.SettlementTool CitedLine }
let reader = Jig.investigatorSpec (CiteTools
      (Jig.settlementTool "Submit the open line defining the default model."
        (currentRequest @Text @Proof.Citation)
        (\file (CitedLine n) -> Proof.cite file n)))
Right readerAgent <- spawnSubagent
  (FreshCtx "Browse .exomonad/config.toml and submit_line for the default model.")
  (ForkWorktree projectHead) (defaultSpawnOptions Jig.flashHigh reader)
Right lineRequest <- request @Proof.Citation readerAgent (".exomonad/config.toml" :: Text) defaultRequestOptions
-- Collect in a later cell
lineResult <- await (settledResponse lineRequest)
readerStop <- stopAgent readerAgent
display (fmap (fmap (fmap (\c -> (Proof.path c, Proof.number c, Proof.source c)))) lineResult, readerStop)
