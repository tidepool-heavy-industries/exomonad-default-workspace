import Tidepool.Abort (tryAs)
import qualified Project.Investigate as Inv
import qualified Data.Text as T
import qualified Tidepool.Command as Cmd
import Tidepool.Command.Types (Job (..))
failedCheck <- Cmd.quiet (Cmd.run (Cmd.argv ["sh", "-c", "printf 'test fixture::fails ... FAILED\\n'; printf 'error[E0425]: cannot find `triage_fixture_symbol`\\n --> src/core.rs:1:2\\nnote: called here\\n --> src2/lib.rs:3:4\\n' >&2; exit 7"]))
let Job failedKey = Cmd.job failedCheck
report <- Inv.investigate failedKey ["src/"]
missingReport <- Inv.investigate "no-such-retained-job" []
cleanCheck <- Cmd.quiet (Cmd.run (Cmd.argv ["printf", "error[E0425]: cannot find `triage_fixture_symbol`"]))
let Job cleanKey = Cmd.job cleanCheck
cleanReport <- Inv.investigate cleanKey []
clippedJob <- Cmd.start (Cmd.argv ["sh", "-c", "printf '%070000d' 0; printf retained-other-stream >&2; exit 2"])
clippedStatus <- tryAs @Cmd.ObservationError $ Cmd.waitFor Cmd.UntilFinished clippedJob
let Job clippedKey = clippedJob
clippedReport <- Inv.investigate clippedKey []
