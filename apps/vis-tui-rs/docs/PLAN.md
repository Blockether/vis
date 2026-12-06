# Plan

Goal: a Rust TUI that looks the same as `apps/vis-tui/` in every cell and uses much less memory, start time
and disk. Lead session: fc8245e6-f132-457b-8f2e-344fcb9714f6.

## Branches
- `tuirs/main` is the integration branch (worktree `/private/tmp/tuirs-main`). The lead merges slices into
  it and pushes green waves to `main`.
- Each slice works in `/private/tmp/tuirs-<slice>` on branch `tuirs/<slice>`, made from `tuirs/main`.

## Wave 0 - foundation (parallel)
| Slice | Output |
|---|---|
| inventory | `docs/INVENTORY.md` (screens, dialogs, keys, settings, terminal features), `docs/WIRE.md` (routes, events) |
| golden | `vis-tui-grid` crate, Clojure grid exporter, goldens of the existing gallery fixtures |
| tuidiff | `tuidiff` pty harness, deterministic gateway world, first end-to-end goldens of both TUIs |
| skeleton | `vis-tui` program, `vis-tui-wire`, `vis-tui-theme`, terminal loop, CLI flags |
| syntax | `vis-tui-syntax`: port of `packages/vis-presentation` lexers, token goldens from Java |
| mermaid | `vis-tui-mermaid`: port of `mermaid/*`, goldens from Clojure |
| text | `vis-tui-text`: width, wrap, ANSI, format, markdown layout, tables, columns, goldens from Clojure |

## Wave 1 and later
Cut from `docs/INVENTORY.md`: transcript and Activity, composer and input, dialogs, live views and apps,
agent team, sidebar and navigator, settings and providers, images and media, voice. Then end-to-end parity
on `tuidiff` scenarios, performance numbers, native packaging and cutover.
