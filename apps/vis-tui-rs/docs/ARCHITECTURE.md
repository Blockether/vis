# Terminal client modules

The terminal client uses HTTP and SSE. It does not own the engine or the session store.

## Program modules

| Module in `crates/vis-tui/src` | Area |
|---|---|
| `main` | Launch, event loop and signal handling |
| `cli` | Command line options and new-session preferences |
| `terminal` | Terminal input modes, output and restore |
| `state` | `App`, messages and the state update function |
| `view` | Screen layout and composition |
| `network` | Gateway requests and translation to app messages |
| `navigator` | Session picker; later, the sidebar and project list |
| `transcript` | Session messages and scroll state |
| `activity` | Tool cards and Activity history (planned) |
| `composer` | Drafts, editor keys, line layout and paste (planned) |
| `dialogs` | Dialog stack and transient bands (planned) |
| `live_views` | Live panels and app views (planned) |
| `agent_team` | Team tree and agent selection (planned) |
| `settings` | Client preferences, settings and provider controls (planned) |
| `media` | Images, inline media and terminal image protocols (planned) |
| `voice` | Audio diagnostics; later, capture and playback |

`vis-tui-wire` owns the HTTP client, gateway selection, the generated startup
models and event ingestion. Only `vis-tui-wire::events` knows the SSE endpoint
and resume rules. Replace that module when the gateway changes the event wire.
`vis-tui-theme` owns palette lookup and the system scheme. A view can use
`Palette` instead of depending on how a theme is selected.

## Messages and screens

Terminal input and background tasks send messages to the foreground loop.
The loop calls `App::update`. The update function changes model state and tells
the loop if the visible state changed. The loop draws only after a change or
resize. Views read state and render into a `ratatui::Frame`; they do not call
the network or read the terminal. The foreground sends network requests on a
channel. The network task sends the result back as a message. The terminal
surface guard restores modes before the program waits for the lease release.

To add a screen, add its view module and its state to `App`. Add messages to
change that state, put I/O in the effect task, and dispatch the screen from
`view::draw`. Do not put unrelated screen behavior in a shared module.

## Screen tests

Use `ratatui::Terminal::new(ratatui::backend::TestBackend::new(cols, rows))`.
Build the same app input that the golden exporter used. Call
`terminal.draw(|frame| view::draw(frame, &app))`, then get the rendered cells
with `terminal.backend().buffer()`. Compare them with `vis_tui_grid::assert_grid`
and the Clojure golden from `golden/<slice>/`. The first smoke test in `view.rs`
marks the call site for the grid crate once the start screen has a reference
golden. A smoke test does not prove visual parity.

## Current limits

The first screen lists saved sessions and can open a summary. It does not
create a session on launch, apply session tool or source options, or render the
reference transcript. Audio diagnostics do not enumerate native sound devices.
Unix reads the terminal scheme at startup; terminals without a report use the
system checks. Live DSR/OSC updates and Windows terminal reports need an input
reader that can pass those reports to the scheme handler.

For a release, set `VIS_TUI_RELEASE` at build time to the value in the root
`VIS_VERSION` file. A checkout without that value reports `dev`.

With no explicit address, the program uses `vis-agent gateway tui` to start or
find the local daemon and keep the parent lease. This is the same command that
the installed Clojure TUI launcher uses. A development checkout without the
launcher can connect to the default loopback address but cannot start a daemon.
Explicit addresses are used directly and never start a daemon.
