# Reading a failed check

Use `Project.Investigate` from a notebook in the actor that ran the check.
Pass the original Bash `session_id` and the files or directories assigned to
you. The shared workspace fixture `checks/investigate.hs` binds `failedKey`
from a failed job and runs this cell.

```haskell
import qualified Project.Investigate as Inv
report <- Inv.investigate failedKey ["src/"]
```

Read `report` for the job outcome, cleanup and stream coverage. The check
never runs again. A live job needs observation with `write_stdin`. A missing
or inaccessible job needs the original actor and identifier.

## Finding the evidence

- Each stream gets a separate 65,536-byte page so long stdout cannot displace
  diagnostics on stderr. The report names each stream and shows the byte
  range and available end. Use `read_output` with that job, stream and offset
  for the next page, or offset zero for the original context. A retention gap
  or decoding loss means evidence is incomplete.
- The preview groups repeated Rust and GHC diagnostics, lists failing test
  names and shows literal classifier matches. It examines up to 24 diagnostics
  per stream and displays up to four groups, four sites per group and four
  failed tests. Omission counts refer to the captured page. An ellipsis marks
  shortened text.
- When a diagnostic headline names a backtick-quoted identifier, the helper
  can issue one literal `git grep` in the current checkout. It searches tracked
  Rust, Haskell and Python source for the first usable identifier, preferring
  stderr. It shows up to eight matches and the search job's own `session_id`.
  The search gets ten seconds of observation to keep the notebook responsive.
  A timed-out, refused or incomplete search cannot establish absence.

## Interpreting the map

Paths are relative to the repository root. Use a trailing slash for a
directory, a complete path for a file, or `[]` to leave scope unassessed.
A match against `src/` covers `src/main.rs` and excludes `src2/main.rs`.
Check the path base yourself for diagnostics from a different working
directory. Scope labels grant no authority to edit.

The failed job supplies the reported locations. The checkout may have changed
since then. Treat current matches and conventional test filenames as leads.
Inspect the relevant definition, callers and assertions before deciding
whether to change the caller or the definition. Ask the owner before
expanding scope. No model call runs inside this helper.
