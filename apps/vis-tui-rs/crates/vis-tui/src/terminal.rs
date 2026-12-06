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
type RawOut = std::fs::File;
#[cfg(not(unix))]
type RawOut = io::Stdout;
type Out = io::BufWriter<RawOut>;
pub type Tui = Terminal<CrosstermBackend<Out>>;

#[cfg(unix)]
fn output() -> io::Result<RawOut> {
    std::fs::OpenOptions::new().write(true).open("/dev/tty")
}
#[cfg(not(unix))]
fn output() -> io::Result<RawOut> {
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
        Ok((
            guard,
            Terminal::new(CrosstermBackend::new(io::BufWriter::with_capacity(
                65_536, out,
            )))?,
        ))
    }
}

pub fn paint(terminal: &mut Tui, paint: impl FnOnce(&mut ratatui::Frame<'_>)) -> io::Result<()> {
    use crossterm::queue;
    queue!(terminal.backend_mut(), BeginSynchronizedUpdate, Hide)?;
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

mod input;
pub use input::{Input, InputEvent};

/// The reference gives every key consumer the same Escape for Ctrl+G.
pub fn normalize_abort(mut event: crossterm::event::Event) -> crossterm::event::Event {
    use crossterm::event::{Event, KeyCode, KeyModifiers};
    if let Event::Key(key) = &mut event
        && matches!(key.code, KeyCode::Char('g' | 'G'))
        && key.modifiers.contains(KeyModifiers::CONTROL)
    {
        key.code = KeyCode::Esc;
        key.modifiers = KeyModifiers::NONE;
    }
    event
}

#[cfg(test)]
mod tests {
    use super::*;
    use crossterm::event::{Event, KeyCode, KeyEvent, KeyModifiers};

    #[test]
    fn normalizes_abort_without_treating_paste_as_keys() {
        assert_eq!(
            normalize_abort(Event::Key(KeyEvent::new(
                KeyCode::Char('G'),
                KeyModifiers::CONTROL | KeyModifiers::ALT
            ))),
            Event::Key(KeyEvent::new(KeyCode::Esc, KeyModifiers::NONE))
        );
        let paste = Event::Paste("\x07".into());
        assert_eq!(normalize_abort(paste.clone()), paste);
    }
}

/// Query on the same reader as the event loop so input typed at startup stays queued.
pub async fn probe_theme(
    terminal: &mut Tui,
    input: &mut Input,
) -> io::Result<Option<system::Report>> {
    use std::{collections::VecDeque, time::Duration};
    use tokio::time::{Instant, timeout_at};
    terminal.backend_mut().write_all(system::QUERY.as_bytes())?;
    terminal.backend_mut().flush()?;
    let deadline = Instant::now() + Duration::from_millis(150);
    let mut queued = VecDeque::new();
    let mut report = None;
    while let Ok(event) = timeout_at(deadline, input.next()).await {
        match event? {
            Some(InputEvent::Scheme(dsr @ system::Report::Dsr(_))) => {
                report = Some(dsr);
                break;
            }
            Some(InputEvent::Scheme(background)) => report = Some(background),
            Some(event) if queued.len() < 1024 => queued.push_back(event),
            _ => break,
        }
    }
    input.prepend(queued);
    Ok(report)
}

pub fn set_report_mode(terminal: &mut Tui, auto: bool) -> io::Result<()> {
    let bytes = if auto {
        system::ENABLE_REPORTS
    } else {
        system::DISABLE_REPORTS
    };
    terminal.backend_mut().write_all(bytes.as_bytes())?;
    terminal.backend_mut().flush()
}

pub fn query_background(terminal: &mut Tui) -> io::Result<()> {
    terminal.backend_mut().write_all(b"\x1b]11;?\x1b\\")?;
    terminal.backend_mut().flush()
}
