# Remove Lanterna review

The cutover retired the loopback server and static HTML export. The Rust
[PNG command](CAPTURE.md) replaces them for review. It does not expose a
listener, process browser input, or export HTML. Keep the engine's
`internal/activity/shell_gallery_test.clj` and `activity-shell.json`.

The cutover removed these files with `apps/vis-tui`:

- `build/vis_tui/review.clj` and `build/vis_tui/review_test.clj`.
- `test/com/blockether/vis/tui/html_backend_test.clj`.
- `test/com/blockether/vis/tui/capture.clj` and `raster.clj`.
- `test/com/blockether/vis/tui/docs_screenshots_test.clj` and `shell_gallery_test.clj`.

The cutover removed `:html-review` in `apps/vis-tui/deps.edn`. This alias was the only
launcher for `vis-tui.review`. Its Lanterna classpath override points to a
sibling build. No root alias or CI job calls it. There are no owned copies
of `HtmlTerminal`, `HtmlTerminalPreview`, or `HtmlTerminalView` in this
repository. Their classes come from the old Lanterna dependency.

The full `apps/vis-tui` deletion also removed the old HTML transport and
preview references in these files:

- `src/com/blockether/vis/tui/{frame,header,screen,terminal_image}.clj`.
- `test/com/blockether/vis/tui/{active_live_test,agent_team_test,live_card_test,live_primitives_test,projects_test}.clj`.

Do not remove the root `com.blockether/imaging` dependency or the shared
Activity wire data. Check removed test names and fixtures for the
`Drops-Test:` commit trailer. The [pinned reference](REFERENCE.md) retains
the old export code for comparisons.
