# From a failing check to a verified change

## Follow a failing assertion

For a range test reporting one extra line, compare the expected endpoints
with the code that calculates the last line. Reproduce the error at the
boundary and one line either side. Keep those cases for the repair.

Use the tools installed for your actor. The shared Project modules support
these ways to recover evidence.

- For a long `bash` check, set `focus` to the assertion, expected value and
  actual value. The Project shell hook selects relevant parts of the bounded
  result. Keep the job's `session_id`, source revision, command, exit status,
  matched count and cleanup.
- For a failed job, use `Project.Investigate.investigate` in the actor that
  ran it. Pass that session ID and a list of owned files or directories.
  A trailing slash marks a directory. An empty list leaves scope unassessed.
  The report reads both retained streams. A quoted identifier can trigger
  one search of the current checkout. Check its hits against the failed
  revision. See `.exomonad/workspace/Project/INVESTIGATE.md`.
- When an excerpt ends before the decisive line, use `read_output` with
  the reported stream and offset. Mark retention gaps and decoding loss.
  For a block of text already in hand, give `Project.Sift.sift` a focus,
  byte budget and text. It keeps short inputs whole and ranks sections of
  longer inputs.

## Decide which excerpts need a second opinion

For one question per passage, start with `Project.Search.passagesQuery`.
Overlapping hits can name the same line. `J.assessEach` keeps the original
row beside each answer and Jev numbers the occurrences. Use `J.prepareQuery`
and inspect `J.queryGroups` to see which questions share a request.

For independent reviewers, use `Examples.JevComposedWorkflow.assessEvidence`
with a policy, your intent and a `Map` from assignment keys to
`Project.EvidencePattern.Evidence AgentRef`. Each row carries a candidate
key, source address, excerpt and an idle reviewer. Only the first three
fields enter the question. Keep the `J.runQuery` evaluation for its
recordings, including any failed attempt.

On a successful `J.result`, widen the slice for a settled
`InsufficientEvidence`. Pass the intent and assessed map to
`Project.Search.referDoubts` to send the same excerpts to reviewers only
where the policy was uncertain. For another follow-up use
`J.traverseDoubts` directly. With no doubts it runs no follow-up effects.

Bind the returned admissions before waiting. In a later cell, pass them
to `Project.Search.refereeReceipts` and `await` the resulting plan.
An admission refusal retains the idle reviewer for a targeted retry.
On an observation failure use `pollResponse` on the accepted handles.
Each successful reply keeps its execution and worktree evidence. Stop
the reviewers when finished, including those that received no question.

## Edit from a source page

With the coding tools, give `browse` the test's `path`. Include related files
or ranges in `also`. A range starting at `firstLine` 75 runs through line
314 by default, subject to file and output limits. Use `lastLine` for a
specific inclusive end. Reuse the default `source` slot to page forward
or choose a second slot to keep both batches visible.

For a replacement, give `edit` the file path and ordered pairs in `edits`.
Use an exact, unique `old` anchor. To insert text, repeat the anchor in
`new` with the inserted material. Each pair sees earlier replacements.
The file changes in a single version-checked write. For a whole file, pass
`contents` to `write` and select mode `create` for a new path or `replace`
for an open file.

The committed preview supplies the next edit's base. The context update
retires older versions of this file across slots, preserving other files
in each batch. Check the update receipt if an older page remains visible.
On conflict, browse the current source. Use `recall_page` with a marker's
reference and optional one-based `entry` to recover historical evidence.
Verify the diff and run the original failing case and its neighbors.

## Keep a new tool's output current

Use `Project.Slots.single` inside a synchronous tool. Give it a domain,
a slot name, a stable resource key, the observation and the display text.
Return the page on the success side of `Either` and render that side with
`Slots.present`. Install `Slots.recall` as `recall_page` once for every
tool set that uses slots. The persona's `Persona.WebSlots.retain` stores
a web page by URL this way.

For several resources in one slot use `Slots.batch`. For a mutation, call
`Slots.open` first. Use `Slots.active` to compare the live observation with
the expected version. After publication pass the issued new version and
its preview to `Slots.publish` in the same call. Follow `Project.Edit` for
the conflict and durability cases.

## Divide independent changes

Give each worker a source revision, owned paths, acceptance checks and the
decision that would require help. For each bounded task, choose a worktree
from the task's own commit. In `Project.WorkflowExamples`, give
`admitFreshCandidates` a model and workspace/task pairs. Observe the batch
with `awaitCandidates`. Use the captured variant `admitCandidates` when
workers need the lead's notebook state. Keep `candidateAdmissions` alongside
`candidateCheckpointRelease` for that variant.

Inspect failed admissions, response failures and authored blockers
individually. Compare each candidate with the checkout observed at reply
time. Review the changes against the assigned base, check the evidence
and integrate accepted commits. Run checks again on the integrated revision.

## Give timely advice

Compose `Project.Watchdog` rules with `<>` and install the set once with
`watchWith` in `afterTurn`. Give each rule a distinct lower-case name.
For `exactRule`, choose the timing (`First`, `Repeated` or `Third`) and give
a detector that selects an action from the current sample. For `fuzzyRule`,
choose `Repeated` or `Third`, then supply the evidence mode (`CommandPair` or
`WithExplanation`), detector and one recognition question.

For example, Haskell admits a pair of failures. Jev recognizes guessing at
an API. Use `browse` for the definition or `Tidepool.Introspection.info` for a workbench binding.
Keep diagnosis and repair in a model turn. Use `Advise` for a local hint.
Give `Escalate` both a supervisor note and standalone advice.

Route the hook's notifications through that single policy. It polls the
previous matching turn's receipt for the intended recipient. Confirmed
delivery suppresses a repeat. After abstention the next pair can still
qualify. An uncertain send holds the retry.
