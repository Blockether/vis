# vis-tui guidance

- A gateway client over HTTP and SSE. Wire keys and vocabulary come from `contract/`, never a copy.
- Tests check behavior and invariants across terminal sizes and themes (`docs/GRID.md`). Keep few inline
  text snapshots. Change one only with a reason in the commit.
- Tests: `cargo test --locked -j2 -p vis-tui` from the repo root. Replay: `apps/vis-tui/e2e/candidate.sh`
  (`docs/TUIDIFF.md`).
