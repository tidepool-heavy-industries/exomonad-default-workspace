import qualified Tidepool.File as File
import qualified Tidepool.Effects.Authored as Files
import qualified Data.Text as Text
import Tidepool.Records (WriteOutcome(..))
let target = ".exomonad/state/notes/file-snapshot-example.md"
require $ Files.writeFile target "original λ\n"
observed <- File.readSnapshot target
snapshotDisplay <- display observed
written <- File.writeSnapshot observed (File.snapshotText observed <> "new\n")
conflict <- File.writeSnapshot observed "stale"
actual <- File.readText target
display (case (written, conflict) of
  (Written {}, WriteConflict {}) -> actual == "original λ\nnew\n" && Text.isPrefixOf "/" (File.snapshotPath observed)
  _ -> False)
