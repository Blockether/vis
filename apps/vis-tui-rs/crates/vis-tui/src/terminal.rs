//! Own terminal modes and restore them on every exit path.

use crossterm::{
    cursor::{Hide, Show},
    event::{
        DisableBracketedPaste, DisableFocusChange, DisableMouseCapture, EnableBracketedPaste,
        EnableFocusChange, EnableMouseCapture, KeyboardEnhancementFlags,
        PopKeyboardEnhancementFlags, PushKeyboardEnhancementFlags,
    },
    execute,
    terminal::{
        BeginSynchronizedUpdate, EndSynchronizedUpdate, EnterAlternateScreen, LeaveAlternateScreen,
        disable_raw_mode, enable_raw_mode,
    },
};
use ratatui::{Terminal, backend::CrosstermBackend};
use std::{
    io::{self, Write},
    panic,
    sync::{
        Once,
        atomic::{AtomicU8, Ordering},
    },
};
use vis_tui_theme::{Theme, system};

static ACTIVE: AtomicU8 = AtomicU8::new(0);
static INSTALL_HOOK: Once = Once::new();
const KITTY: u8 = 1;
const WIN32: u8 = 2;

pub struct Surface;

#[cfg(unix)]
type Out = std::fs::File;
#[cfg(not(unix))]
type Out = io::Stdout;
pub type Tui = Terminal<CrosstermBackend<Out>>;

#[cfg(unix)]
fn output() -> io::Result<Out> {
    std::fs::OpenOptions::new().write(true).open("/dev/tty")
}
#[cfg(not(unix))]
fn output() -> io::Result<Out> {
    Ok(io::stdout())
}

fn clean() {
    let modes = ACTIVE.swap(0, Ordering::AcqRel);
    if modes == 0 {
        return;
    }
    if let Ok(mut out) = output() {
        let _ = out.write_all(system::DISABLE_REPORTS.as_bytes());
        let _ = system::reset_colors(&mut out);
        let _ = out.write_all(b"\x1b[>4m");
        if modes == KITTY {
            let _ = execute!(out, PopKeyboardEnhancementFlags);
        } else {
            let _ = out.write_all(b"\x1b[?9001l");
        }
        let _ = execute!(
            out,
            EndSynchronizedUpdate,
            DisableFocusChange,
            DisableBracketedPaste,
            DisableMouseCapture,
            LeaveAlternateScreen,
            Show
        );
    }
    let _ = disable_raw_mode();
}

impl Drop for Surface {
    fn drop(&mut self) {
        clean();
    }
}

impl Surface {
    pub fn enter() -> io::Result<(Self, Tui)> {
        INSTALL_HOOK.call_once(|| {
            let prior = panic::take_hook();
            // Release uses panic=abort, so Drop alone is not sufficient here.
            panic::set_hook(Box::new(move |info| {
                clean();
                prior(info);
            }));
        });
        let mut out = output()?;
        enable_raw_mode()?;
        let windows = std::env::var_os("WT_SESSION").is_some_and(|s| !s.is_empty());
        ACTIVE.store(if windows { WIN32 } else { KITTY }, Ordering::Release);
        let guard = Self;
        execute!(
            out,
            EnterAlternateScreen,
            EnableMouseCapture,
            EnableBracketedPaste,
            EnableFocusChange,
            Hide
        )?;
        out.write_all(b"\x1b[>4;1m")?;
        if windows {
            out.write_all(b"\x1b[?9001h")?;
        } else {
            execute!(
                out,
                PushKeyboardEnhancementFlags(
                    KeyboardEnhancementFlags::DISAMBIGUATE_ESCAPE_CODES
                        | KeyboardEnhancementFlags::REPORT_ALTERNATE_KEYS
                )
            )?;
        }
        out.flush()?;
        Ok((guard, Terminal::new(CrosstermBackend::new(out))?))
    }
}

pub fn paint(terminal: &mut Tui, paint: impl FnOnce(&mut ratatui::Frame<'_>)) -> io::Result<()> {
    execute!(terminal.backend_mut(), BeginSynchronizedUpdate)?;
    let painted = terminal.draw(paint).map(|_| ());
    let end = execute!(terminal.backend_mut(), EndSynchronizedUpdate);
    painted.and(end)
}

pub fn set_theme(
    terminal: &mut Tui,
    theme: &Theme,
    follows_system: bool,
    polled: bool,
) -> io::Result<()> {
    let tmux = std::env::var_os("TMUX").is_some_and(|s| !s.is_empty());
    system::sync_colors(terminal.backend_mut(), theme, follows_system, tmux, polled)
}

/// Query before the event reader owns the input. Crossterm does not expose OSC
/// replies; on Unix, a bounded poll reads the startup capability response.
#[cfg(unix)]
pub fn probe_theme(terminal: &mut Tui) -> io::Result<Option<system::Report>> {
    use rustix::{
        event::{PollFd, PollFlags, Timespec, poll},
        fs::{Mode, OFlags, open},
    };
    use std::{
        io::Read,
        time::{Duration, Instant},
    };
    let mut input = std::fs::File::from(open(
        "/dev/tty",
        OFlags::RDONLY | OFlags::NONBLOCK | OFlags::CLOEXEC,
        Mode::empty(),
    )?);
    terminal.backend_mut().write_all(system::QUERY.as_bytes())?;
    terminal.backend_mut().flush()?;
    let deadline = Instant::now() + Duration::from_millis(150);
    let mut bytes = Vec::new();
    while bytes.len() < 4096 {
        let remaining = deadline.saturating_duration_since(Instant::now());
        if remaining.is_zero() {
            break;
        }
        let timespec = Timespec {
            tv_sec: 0,
            tv_nsec: remaining.subsec_nanos().into(),
        };
        if poll(&mut [PollFd::new(&input, PollFlags::IN)], Some(&timespec))? == 0 {
            break;
        }
        let mut buffer = [0; 128];
        let count = match input.read(&mut buffer) {
            Ok(count) => count,
            Err(err) if err.kind() == io::ErrorKind::WouldBlock => continue,
            Err(err) => return Err(err),
        };
        if count == 0 {
            break;
        }
        bytes.extend_from_slice(&buffer[..count]);
        if let Some(report @ system::Report::Dsr(_)) =
            system::terminal_report(&String::from_utf8_lossy(&bytes))
        {
            return Ok(Some(report));
        }
    }
    Ok(system::terminal_report(&String::from_utf8_lossy(&bytes)))
}

#[cfg(not(unix))]
pub fn probe_theme(_terminal: &mut Tui) -> io::Result<Option<system::Report>> {
    Ok(None)
}
