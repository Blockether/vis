# Vis

Answer in the user's language, short and technical. The user decides: give one recommendation and its cost.
Name the checks that you ran and skipped. Code, commits and docs: English, short sentences.

Before you touch it, read it:
- Rust, contract, runtimes, checks -> `docs/dev/RUST.md`
- Companion or any UI -> `docs/dev/COMPANION.md`
- prompts, agents, tools -> `docs/dev/PROMPTS.md`
- dev gateway, dev web, restart, runtime package -> `docs/dev/DEV.md`
- commit, push, CI, release -> `docs/dev/COMMIT.md`
- manual in `resources/vis-docs/` -> skill `vis-docs`

Always:
- Work in ~/vis on `main`. No worktree, clone or second gateway. Never undo edits of others.
- Rust -> plain `cargo` of the rustup toolchain `vis-dev`. Never Homebrew Cargo, never `rustup run <version> cargo`.
- User-visible bug -> failing test first.
- Types first. Known shape, word or name (status, header, query key, environment variable) -> struct or enum.
  Never `row["status"]`, never `json!({...})` for a known answer, never a bare string for a known name.
  Companion and SDK too: generated types, never `dict[str, Any]`, `Record<string, unknown>` or `as unknown as`.
- Shared types live only in `vis-contract`, generated from `contract/schema/`. Code that uses them lives in its own crate.
- Replace the old way in the same change. No shims, no versions in names.
- Wire change -> gateway, Companion and SDK together, then `cargo run --bin vis-gen`.
- UI -> square corners, colours only from tokens, icon buttons without a box.
- For every UI change, inspect the rendered result on desktop and mobile in light and dark themes.
  Check alignment, spacing, hierarchy, clipping and interactive states. Fix visible issues and inspect again before pushing.
- Checks of each touched crate pass -> commit your own paths -> push -> say that CI is pending.
- Commit: `type(scope): summary`, `Vis-Session:`, `Changelog:`. No Claude trailer.
- Release or deploy only when asked.
