# Companion React Doctor audit

React Doctor 0.9.23 reported 250 findings in the working tree based on
`9dcdade5c`. The [review ledger](companion-react-doctor.csv) records each
finding. The final full scan of the code in this change reported 92.
Both scans used the existing rule configuration.

| Initial assessment | Before | Cleared | Still reported |
| --- | ---: | ---: | ---: |
| Risk to behavior | 30 | 29 | 1 |
| Maintenance or performance debt | 173 | 95 | 78 |
| Noise or intentional behavior | 47 | 34 | 13 |
| Total | 250 | 158 | 92 |

A risk is a plausible failure. Several rules can flag one operation.
A cleared finding means the scanner stopped reporting it. The counts
measure diagnostics. They do not measure unique bugs or time saved.

## Reading the ledger

Paths start at `apps/vis-companion`. Original line numbers include local
work on dictation and the team preview. The remaining line points into
the checked-in version. An empty cell means the finding cleared.
The review matched file, rule and function or call site. Source hashes
change when the body of a function changes. The ledger has no role in lint.

## What the tests showed

- Reordering directory results moved the open state to another directory.
  The disclosure now follows its section.
- Removing one of two identical settings rows replaced the surviving
  input. Row keys now survive edits and deletion.
- Replacing the voice activity callback cancelled a pending connection.
  The panel now tracks the gateway and session separately from the callback.
  It reports activity changes without following every microphone update.
  This is the one original risk still flagged. The rule detects a callback
  in an effect even after the test for the interrupted start passes.

## What remains

49 findings concern control flow and 14 concern component size.
These groups overlap. Start with transcript paging and search in
`SessionScreen`, then gateway recovery in `App` and row selection in
`ProjectGroup`. Keep tests for scroll position, focus, cancellation
and unchanged row renders alongside each extraction.

Review the remaining effect and timing rules against the behavior they
protect. Stream events must be consumed in order. A disclosure changes
the position of adjacent rows as it opens. A transform alone would leave
the surrounding layout unchanged.

Keep the baseline until the full scan is empty. Then remove its reader,
update command and JSON file together. Keep the checks for partial scans
and fail lint on any diagnostic.
