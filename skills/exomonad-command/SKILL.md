---
name: exomonad-command
description: Use when composing commands as Haskell values, recovering retained output, controlling PTY/stdin, or routing command completion. Ordinary shell calls use the direct tool schemas without loading this skill.
---

Use hosted `bash` for direct repository commands. Its structured `cmd` field
contains literal Bash, including multiline scripts and heredocs; optional fields
select workdir, environment, memory, PTY, and stdin. Haskell `Cmd` composes the same
command owner when results feed a program.

Call `bash` with:

```json
{"cmd":"git status --short"}
```

For a build, test run, log or diff that may be large or failing, say what you
are looking for with `focus`; the result keeps the relevant sections and names
what it omitted, so there is no need to rerun with `sed` ranges:

```json
{"cmd":"cargo test -p my_crate --lib","memory_mib":4096,"focus":"the failing test, its assertion and panic message"}
```

For an expected long check, prefer the project's compiled Haskell focused-check
composition: start once, route completion and retain source/count evidence. For
a direct command, give an explicit memory limit and let it manage completion:

```json
{"cmd":"cargo test -p my_crate --lib","memory_mib":4096}
```

Use the returned `session_id` verbatim. `write_stdin` with omitted `chars` polls;
with `chars` it sends input. For piped stdin, `close_stdin: true` sends any final
chars before EOF. PTYs reject this flag; use explicit terminal input there.
Known rejection explicitly reports that neither chars nor EOF was submitted; correct
the request. If a write is acknowledged but EOF fails, retry close-only, without chars.
Acknowledgment means the backend accepted the write, not that the child consumed it.
An uncertain write must not be replayed automatically.
`cancel_command` requests cancellation of the same job, regardless of stdin mode;
its receipt distinguishes the request from terminal outcome and cleanup. Repeated
close/cancel is safe; cancellation preserves an already-finished outcome.
`read_output` with that ID and `stream: "Stderr"`
reads diagnostics from the beginning; continue at the returned `next_offset`.
An inherited job can be inspected with `Cmd.status`, `Cmd.await`, `Cmd.output`,
and positioned reads without moving the owner's display cursor. Input, EOF,
resize, and cancellation remain with the owner. A fresh command constructed
from an inherited helper runs in the calling actor's checkout; an explicit
directory stays fixed.
Recovery reads are contiguous, with an 8 KiB default display budget;
`max_output_bytes` clamps into 1024..32768 bytes including metadata; any positive
value is accepted. They never use a
head/tail preview. Positions are original bytes, even for lossy UTF-8.
None of these operations reruns the command. A finished nonzero exit is a command
result; inspect its diagnostics. Terminal receipts always show cleanup separately.
For one wait over a command and an agent request, use
`await (eitherOf (result pending) (Cmd.completion job))`. The first terminal
branch wins, including failure. The loser keeps its lifetime. If you may return
while a job is running, transfer it with `Cmd.detach` first or choose
`Cmd.background` for a completion notice. A record actor subscribes to
`R.command job` for ongoing handling.

The updated workspace package includes this compiled staged background example
at `.exomonad/workspace/checks/background-command-example.hs` (template source:
`exomonad/examples/workspace/.exomonad/checks/background-command-example.hs`):
start one invocation-owned command, suspend with `awaitCommandEvidence`, and
retain its exact completion receipt and capture. `completionProjection` supplies
a compact view. Its owning checks cover nonzero exit and unavailable capture;
an unavailable read remains an explicit issue. For ongoing observers use a
record actor and an explicit actor-owned job instead. Routine waits need no
model polling or forwarding actor.

Starting with no output is ordinary progress. Readable-but-empty output has byte
positions; an unavailable-output error is different and keeps the same job.

Direct execution defaults to 1024 MiB and waits until terminal completion,
preserving the invocation and presenting output once. Explicit `yield_time_ms`
(0..300000) requests bounded observation without automatic notification; if the
job is still live, the tool detaches it to actor-owned lifetime before returning.
`background: true` starts actor-owned work and returns immediately with completion
delivery; focus, yield and output-budget presentation options do not apply there.
In Haskell, `Cmd.observe` and `Cmd.observeCompletion`
return bounded status normally and never detach. Explicit ownership transfer is
required before returning unfinished owned work. Use ordinary `Cmd.await` for a
dependent continuation, or completion events for ongoing observers. Waiting alone
does not collect test evidence.
`max_output_bytes` bounds the native display, including status and recovery
instructions (1024..32768 bytes, default 32 KiB). Large streams are shown as
bounded UTF-8 prefixes with their original byte positions and frozen endpoints.
Use the issued `session_id` and `read_output` to inspect retained output; do not
rerun a command to obtain hidden text. Retention loss and incomplete output are
reported separately from process outcome and cleanup.

`focus` and `intent` are available to the workspace's optional `afterTool` hook.
`Project.Shell.afterTool` can select relevant chunks from the bounded display when
the call has an authoritative retained result handle. It does not read or score
the complete command streams. Explicit frozen snapshots and section inspection
remain available for a later semantic question. A display selection does not
give the cell a typed Jev answer; ask explicitly with `J.ask` when later program
behavior depends on a semantic classification.

Use Haskell for reusable command values, data-dependent follow-ups, or typed
completion routing. `Cmd` is `Tidepool.Command`; `bash`, `withMemory`, `MiB`,
`GiB` and qualified Text as `T` are loaded:

```haskell
statusReport <- Cmd.run [bash|git status --short|]
```

Bind the command result to retain its observation across cells. Use
`display statusReport` for bounded structured output or display a projection.
Displaying or reading it again does not execute the command. The display
handle lets you expand omitted fields. Inside an effectful block, explicit
output appears in execution order, including before a later failure.
Use `Cmd.quiet action` when an unbound command's observation is unnecessary, or
when suppressing routine presentation inside a larger effectful computation.
Quiet is scoped to that action and does not hide a stopped computation or its
recovery receipt. Nonzero process exits remain in the retained result.

```haskell
let changed = T.lines <$> Cmd.stdout statusReport
display changed
```

`Cmd.stdout` purely extracts complete stdout from exit zero, or an explicit issue.
It never waits, reads more, reruns, or substitutes empty text. Stderr completeness
and cleanup are separate. `Cmd.decodeWith (Cmd.asJSON @Value) (Cmd.stdout statusReport)`
decodes JSON; ordinary Text supports `T.lines`, filtering and other composition.
If capture is incomplete, `Cmd.readStdout (Cmd.job statusReport)` explicitly reads
complete retained stdout, or reports why it is unavailable. Repeated `await`
is not a way to enlarge capture.

`Cmd.run command` starts and suspends until terminal completion; `Cmd.await job`
suspends on the existing job. The same Haskell continuation resumes, including
later statements, and both return completed results including nonzero exits.
This contract also applies to tool bodies and record-actor handlers. A handler
remains serialized while suspended: do not wait for its own mailbox to advance.
`Cmd.waitFor` takes a `Wait` and a job and returns status alone.
`Cmd.observe` also presents output within the supplied budget. Use `Cmd.For`
for a bounded observation or `Cmd.UntilFinished` for completion. Observation
leaves ownership unchanged.

`Cmd.start` creates invocation-owned work. Scope exit cancels unfinished owned
jobs and retains outcome and cleanup. Await them in the same invocation or
use `Cmd.detach job` before returning. `Cmd.background command` starts
actor-owned work and installs completion delivery. Returning or capturing a job
handle does not change its lifetime. Borrowed handles permit observation while
available; cancelling a borrowed waiter releases that wait and cannot cancel
the owner's command.

Commands are reusable values. Quotations preserve literal Bash, including
multiline scripts, heredocs and indentation. Haskell does not interpolate shell
variables or backticks. Bash retains ordinary exit/pipeline semantics; choose
`set -euo pipefail` when appropriate. Pass dynamic values as arguments:

```haskell
let preview path = Cmd.withArguments [path] [bash|sed -n '1,20p' -- "$1"|]
display (Cmd.describe (preview "a path; not shell syntax"))
```

`Cmd.argv [program,arg1,arg2]` bypasses Bash. `Cmd.inDirectory` and
`Cmd.withEnvironment` customize intent. An omitted directory means the actor's
own workspace, and relative paths start there. For an actor with an agent
process of its own that workspace is its sandbox; an actor started with
`R.start` has no process and no sandbox, so its commands run in whatever
worktree for which it holds an owned handle, or in the source checkout when it holds none —
which is why such an actor can write in the worktree it was given
(`git reset --hard` in its own checkout works) and nowhere else. Constructing
a command does not snapshot inherited environment or location. `Cmd.describe`
inspects intent without executing. Use `pwd` in a command when location is evidence.

A `git` call that would take committed work off a ref — `reset --hard` to a
commit that lacks `HEAD`, `rebase --onto` or `--skip` that drops commits,
`branch -D` of a branch's last ref, a force push over published commits — is
held until the command names the ref's actual tip:
`withDiscardIntent (DiscardIntent expectedTip target reason)` on the command, or
`EXOMONAD_DISCARD_EXPECTED_TIP=<tip>` in a `bash` call's environment. The
refusal names the actual tip and the commits that would lose the ref; a clean
worktree does not waive it.

An actor with no process of its own also has no terminal: run its commands
with piped or closed input, never `TerminalInput`.

The direct `bash` tool defaults to 1024 MiB. Haskell `Cmd.argv`,
`Cmd.bashCommand` and Bash quotations default to 256 MiB. Set a limit for builds and tests,
e.g. `job <- Cmd.start (withMemory (GiB 8) [bash|cargo build|])`.
`start` returns immediately; admission queues automatically. Memory is a hard
limit and admission weight. `traverse Cmd.run commands` runs sequentially to
terminal completion. To start all first, retain `jobs <- traverse Cmd.start commands`,
then use `await (traverse Cmd.completion jobs)` for one wait returning
`CommandCompletion` values in input order. Each includes the job ID, command,
source when requested, outcome and cleanup. For bounded output captures,
`traverse Cmd.await jobs` observes each job in turn. A nonzero exit does
not cancel siblings. For work across
invocations use `Cmd.background` or explicit `Cmd.detach`; cancellation of an
owned invocation stops its unfinished commands.
`Cmd.cancel job` requests cancellation; status/await reports outcome and cleanup.
Live handles do not promise recovery after host restart.

Completed results capture up to 1 MiB per stream. Display limits preserve
captured data. `inspectFull` also has a display allowance; use pages or Haskell projections
for larger values. Foreground observations skip fully displayed pages; shortened captures remain
available for explicit navigation. Explicit reads do not consume output. Read without executing again:

```haskell
page <- Cmd.output (Cmd.job statusReport)
let relevant = filter (T.isInfixOf "error") (T.lines (Cmd.pageText page))
display relevant
next <- Cmd.next page
```

`output` begins stdout at byte zero; `next` advances the page.
`Cmd.readOutput Cmd.Stderr job` and `Cmd.tailOutput Cmd.Stderr job` explicitly
select stderr or a diagnostic tail. Pages are immutable, non-consuming 64 KiB
windows. `Cmd.pageDetails` reports byte positions, gaps and fragments. Current
end while running differs from terminal EOF. Valid UTF-8 is preserved across
forward page boundaries; invalid or lost boundary bytes have replacement text
and explicit lossiness. Complete-stdout extraction rejects lossy content.

Retention keeps a 16 MiB prefix plus 256 KiB tail per stream, subject to a
128 MiB owner budget and the latest 32 completed jobs. Completed logs can be
evicted; active streams continue draining when retention fills. A reported gap
cannot be repaired by expanding display. Choose a workspace log file for larger
or longer-lived evidence. Partial text is diagnostic data, not complete JSON.

`Cmd.withStdin` provides a pipe; `Cmd.withTerminal` provides a PTY initially sized
to the owning TUI. Retain the job for `Cmd.sendInput`, `Cmd.closeInput` and
`Cmd.resize`. PTYs use terminal EOF input instead of `closeInput`.
`R.command job :: R.EventSource Cmd.CommandResult` supplies one retained
terminal event, including attachment after completion. To continue automatically:

1. Capture the original job in the handler; the event contains outcome and
   cleanup, not the job or captured output.
2. Include `Commands` and `Abort` in the handler's available effects.
   `Cmd.readStdout job` returns complete successful stdout. It aborts with
   `Cmd.OutputIssue` on failure. Use `tryAs` to handle that issue locally.
   The pure `Cmd.stdout` projection accepts a `Cmd.RunResult`.
3. For diagnostics on any exit, use `Cmd.readCommand job` to obtain a
   `Cmd.Capture` with separate stream coverage, or `Cmd.readStderr job` for
   stderr alone. `Cmd.readStdoutWithExit` retains a normal nonzero exit.
4. Interpret the available evidence and execute the prepared follow-up in that
   handler. Preserve outcome and cleanup separately from a semantic judgment;
   stdout alone is not a complete diagnostic bundle for commands using stderr.
5. Retain the result and finish the collector when its obligations are settled.

Use `exomonad-define-actors` for handler construction. Captured jobs permit
inspection while available; they do not transfer command control.

For project-authored direct tools, see [Defining compiled tools](references/hosted-tools.md).
