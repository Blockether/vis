# Companion React Doctor audit

React Doctor 0.9.23 reported 250 findings in the working tree based on
`9dcdade5c`. The [review ledger](companion-react-doctor.csv) records each
finding. The first pass left 92 findings at `78578c91a`. After the
component splits, the full scan covered 543 files and reported zero.
All three scans used the same rule configuration.

| Initial assessment | Before | Cleared in first pass | Cleared in second pass |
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
`78578c91a`. An empty cell means the first pass cleared the finding.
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
  The voice owner now publishes activity transitions directly.
- A speech frame can hold a snapshot that needs another request followed
  by the final result. A test checks that the snapshot lands first.

## How to use the rules

React Doctor is gone since 2026-12-26. Its full scan took 11 s and 160
packages. From 2026-12-20 on it reported 95 places: 47 were complexity
counts, and React Compiler or the Fast Refresh check also saw 24. Seven
of its rules find real bugs. Oxlint runs them now from
`oxlint-plugin-react-doctor`. Fast Refresh runs without a baseline.

## Fast Refresh audit

The former list covered 144 exports in 39 TSX files. It held 109 helpers,
14 hooks, 10 contexts, 9 data values and 2 re-exports. These are potential
breaks in hot updates. A full reload depends on the import chain.
The TypeScript check also caught the `CommandRegistry` class and a
`ToneMark` re-export. The latter was a component. Its only consumer now
imports it directly from `ViewTone`.

To check an update in Chromium, advance the calendar one month. Edit
the next-month button label in `Calendar.tsx`. The new label should
appear without replacing the document or resetting the month.

Size and complexity flagged 14 and 49 sites in the second pass. These
counts overlap. Use them to find responsibilities that can move together.
For example, the session screen now delegates paging, following the
transcript and voice capture. The app shell separates gateway connections
from navigation. Project groups separate page reads from selection and
commands. Check focus, scroll position, subscriptions and request order
when moving code between hooks.

Timing warnings need a test of the browser behavior. A diff must mount
the selected rows before native copy. Prose needs the original line boxes
before it can justify them. Both still use synchronous React commits.
A fold animates its block size so adjacent rows move with it. This still
costs layout. A clean scan does not measure frame time.

## Design checks

React Doctor cannot tell which spacing and type roles Vis uses. The same
lint command runs the layout, typography, color, icon control and theme
surface tests. They check source patterns, including unknown tokens, local
sizes, state-dependent weights and nested gutters. They cannot infer every
computed class or measured dimension. Run `npm run test:spacing` for the
rendered transcript at phone, tablet and desktop widths.

## Removing old suppressions

At `17eb91feb`, 25 overrides covered 43 file and rule pairs. Fifteen
pairs no longer matched anything. The other 28 covered 33 findings.
Two global switches hid 10 dialog findings and three export findings.
The scan also caught two unrelated changes, in ActivityPanel and
digest-caption. Adding gallery sources, tests and scripts exposed two,
four and 30 more findings respectively. These scans ran during edits.

Some warnings pointed to behavior. The Safari keyboard fix cancels a
pending blur timer on unmount. Keyboard users can open a row menu with
Shift+F10. Other warnings reflected ownership the scanner could not
follow. The gateway cache must keep a preview URL alive until eviction.
The owner now disposes the URL explicitly. A shared dialog uses native markup
and keeps the app's focus stack so adjacent panes can stay interactive.
Browser probes still visit a shared viewport in order. Store clients
still read error bodies to report failures and decide when to retry.

The lint command checks for inline suppressions and compiler opt-outs.
The five explicit memoization opt-outs and the empty compiler skip file
are gone. React Doctor scans tests and scripts as well as the app.
Native wrappers and build outputs remain outside its scope. The lint
command does not audit dependencies. The separate Fast Refresh check
targets TSX loaded by the app. Design checks read tokens from their
catalogs and check their use in screens, controls and gallery code.

TypeScript checks dependency declarations in both projects. The app
passed without changes. The Node tooling needed Babel's type package
for the Rolldown plugin and React Compiler.

Two Clippy attributes lived in the desktop host templates. The shell
encoder now builds for Windows and tests. The browser command receives
one typed options object with the same fields as the phone plugin.
