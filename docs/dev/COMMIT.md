# Commits, pushes and CI

## Rules
- Sessions share `main` in ~/vis tracking `origin/main`. `HEAD` moves. Preserve others' edits even in the same file.
  Undo only your own changes with `git restore <your paths>`.
- Work only in ~/vis. Never create a Git worktree, clone or other copy of the repo, not even for checks, rebases or conflicts.
- After checks pass, run `git add <your new files>`, then `git commit -o <your paths>` on local `main`.
  `-o` requires tracked paths.
- Use `type(scope): summary` under 72 characters. No Claude or Anthropic trailers.
  - Always: `Vis-Session: <full session uuid>`.
  - Deleted test naming an issue or fixture: `Drops-Test:`.
  - `feat`, `fix`, `perf`: `Changelog: <one sentence a user understands>` or `Changelog: none`.
    If users must act, add `Breaking: <what to do>`.
- `git push` every finished change. If rejected, `git pull --rebase --autostash`, rerun affected checks and push again.
- If your push moves or deletes a file another session edits, use `council.publish` with the path and
  required step. Include `ping=[session_id]` if known.
- After push, end the turn saying CI is pending. Fix CI failures in your crate.
- Release or deploy only when asked (`docs/RELEASE.md`).
