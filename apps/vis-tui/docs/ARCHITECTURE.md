# Terminal client modules

The terminal client uses HTTP and SSE. The gateway owns the engine and session store.

## Program modules

| Module in `crates/vis-tui/src` | Area |
|---|---|
| `main` | Launch, event loop and signal handling |
| `cli` | Command line options and new-session preferences |
| `terminal` | Terminal input modes, output and restore |
| `state` | `App`, messages and the state update function |
| `view` | Screen layout and composition |
| `shell` | Session screen: transcript, composer, footer and docks |
| `network` | Gateway requests and translation to app messages |
| `navigator` | Session picker, sidebar and project list |
| `transcript` | Session messages, Activity cards and scroll state |
| `composer` | Drafts, editor keys, line layout and paste |
| `dialogs` | Dialog stack and transient bands |
| `live_views` | Live panels and app views |
| `apps` | Session and global apps |
| `agent_team` | Team tree and agent selection |
| `settings` | Client preferences, settings and provider controls |
| `media` | Images, inline media and terminal image protocols |
| `voice` | Audio diagnostics, capture and playback |

| Owner | Area |
|---|---|
| `vis-tui-wire` | HTTP client, gateway selection, generated startup models and event ingestion |
| `vis-tui-wire::events` | Owns the SSE endpoint and resume rules. Update it when the gateway changes the event wire. |
| `vis-tui-theme` | Palette lookup and system scheme. Views use `Palette`. |

## Messages and screens

The foreground loop passes input and task messages to `App::update`, which
updates state and flags visible changes. The loop draws on change or resize.
Views only read state and paint a `ratatui::Frame`. The loop sends network
requests over a channel and gets replies as messages. The terminal surface
guard restores modes before the program waits for the lease to end.

For a new screen, add a view module, state in `App`, and messages to update it.
Dispatch it from `view::draw`. Keep I/O in the effect task and screen behavior
in its own module.

## Screen tests

Load a case from `fixtures/`. Create
`ratatui::Terminal::new(ratatui::backend::TestBackend::new(cols, rows))`.
Call `terminal.draw(|frame| view::draw(frame, &app))` and check
`terminal.backend().buffer()`. [Render test checks](GRID.md)

## Limits

| Area | Behavior |
|---|---|
| Audio diagnostics | Native device lists are unavailable. |
| Terminal scheme | Unix reads the startup report or falls back to system checks. Live DSR/OSC updates and Windows reports need an input reader that forwards them to the scheme handler. |
| Version | Set `VIS_TUI_RELEASE` to the release version at build time. The default is `dev`. |
| Default gateway | `vis-agent gateway tui` starts or finds the local daemon and holds the parent lease. Without the launcher, a development checkout can connect to an existing daemon at the default loopback address. |
| Explicit gateway address | Connects directly without starting a daemon. |
