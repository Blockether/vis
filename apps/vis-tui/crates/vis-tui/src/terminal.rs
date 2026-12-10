//! Own terminal modes and restore them on every exit path.

use crossterm::{
    cursor::{Hide, Show},
    event::{
        DisableBracketedPaste, DisableMouseCapture, EnableBracketedPaste, EnableMouseCapture,
        KeyboardEnhancementFlags, PopKeyboardEnhancementFlags, PushKeyboardEnhancementFlags,
    },
    execute,
    terminal::{
        BeginSynchronizedUpdate, EndSynchronizedUpdate, EnterAlternateScreen, LeaveAlternateScreen,
        disable_raw_mode, enable_raw_mode,
    },
};
use ratatui::Terminal;
mod width;
use std::{
    io::{self, Write},
    panic,
    sync::{
        Once,
        atomic::{AtomicU8, Ordering},
    },
};
use vis_tui_theme::{Theme, system};
use width::{Policy, TerminalBackend};

static ACTIVE: AtomicU8 = AtomicU8::new(0);
static INSTALL_HOOK: Once = Once::new();
const KITTY: u8 = 1;
const WIN32: u8 = 2;
const UNICODE: u8 = 4;

pub struct Surface;

#[cfg(unix)]
type RawOut = std::fs::File;
#[cfg(not(unix))]
type RawOut = io::Stdout;
type Out = FrameOut<io::BufWriter<RawOut>>;
pub type Tui = Terminal<TerminalBackend<Out>>;

/// Terminal output that keeps the bytes of a frame while the hold is set.
pub struct FrameOut<W: Write> {
    out: W,
    hold: width::Hold,
}

impl<W: Write> Write for FrameOut<W> {
    fn write(&mut self, buf: &[u8]) -> io::Result<usize> {
        if let Ok(mut hold) = self.hold.lock()
            && let Some(frame) = hold.as_mut()
        {
            frame.extend_from_slice(buf);
            return Ok(buf.len());
        }
        self.out.write(buf)
    }
    fn flush(&mut self) -> io::Result<()> {
        if self.hold.lock().is_ok_and(|hold| hold.is_some()) {
            return Ok(());
        }
        self.out.flush()
    }
}

/// Start to keep frame bytes.
fn hold(terminal: &mut Tui) {
    if let Ok(mut hold) = terminal.backend().hold().lock() {
        *hold = Some(Vec::with_capacity(16_384));
    }
}

/// Stop keeping frame bytes. Send them when `send` is true.
fn release(terminal: &mut Tui, send: bool) -> io::Result<()> {
    let bytes = terminal
        .backend()
        .hold()
        .lock()
        .ok()
        .and_then(|mut hold| hold.take());
    if send && let Some(bytes) = bytes {
        terminal.backend_mut().write_all(&bytes)?;
    }
    terminal.backend_mut().flush()
}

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
        if modes & UNICODE != 0 {
            let _ = out.write_all(b"\x1b[?2027l");
        }
        if modes & KITTY != 0 {
            let _ = execute!(out, PopKeyboardEnhancementFlags);
        } else {
            let _ = out.write_all(b"\x1b[?9001l");
        }
        let _ = execute!(
            out,
            EndSynchronizedUpdate,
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

/// The key report mode. Crossterm refuses the kitty flags on a native Windows
/// console, so Windows always uses the win32 input mode, also outside Windows
/// Terminal. Windows Terminal also gives the win32 mode to a WSL client.
fn keyboard_mode(native_windows: bool, windows_terminal: bool) -> u8 {
    if native_windows || windows_terminal {
        WIN32
    } else {
        KITTY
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
        let windows = keyboard_mode(
            cfg!(windows),
            std::env::var_os("WT_SESSION").is_some_and(|s| !s.is_empty()),
        ) == WIN32;
        ACTIVE.store(if windows { WIN32 } else { KITTY }, Ordering::Release);
        let guard = Self;
        execute!(
            out,
            EnterAlternateScreen,
            EnableMouseCapture,
            EnableBracketedPaste,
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
        Ok((guard, {
            let hold = width::Hold::default();
            let out = FrameOut {
                out: io::BufWriter::with_capacity(65_536, out),
                hold: hold.clone(),
            };
            Terminal::new(TerminalBackend::new(out).with_hold(hold))?
        }))
    }
}

/// Send a frame only if its geometry still matches the terminal.
/// `false` means neither attempt reached the terminal; retry on the next loop.
pub fn paint(
    terminal: &mut Tui,
    full: bool,
    mut paint: impl FnMut(&mut ratatui::Frame<'_>),
) -> io::Result<bool> {
    for _ in 0..2 {
        let full = full || terminal.backend().discarded;
        if paint_frame(terminal, full, &mut paint)? {
            return Ok(true);
        }
    }
    Ok(false)
}

fn paint_frame(
    terminal: &mut Tui,
    full: bool,
    paint: impl FnOnce(&mut ratatui::Frame<'_>),
) -> io::Result<bool> {
    use crossterm::queue;
    use ratatui::backend::Backend;
    let before = terminal.backend_mut().begin_frame();
    hold(terminal);
    let painted = (|| {
        queue!(terminal.backend_mut(), BeginSynchronizedUpdate, Hide)?;
        if full {
            use crossterm::terminal::{Clear, ClearType};
            // Ratatui's clear reads the cursor with a second terminal reader.
            // Our input task owns replies. Clear and invalidate the diff here.
            queue!(terminal.backend_mut(), Clear(ClearType::All))?;
            terminal.swap_buffers();
        }
        let other_widths = terminal.backend_mut().uses_other_widths();
        let frame = terminal.draw(|frame| {
            paint(frame);
            if other_widths {
                width::mark_widths(frame.buffer_mut());
            }
        })?;
        let drawn = frame.area.as_size();
        Ok::<_, io::Error>(drawn == terminal.backend().size()?)
    })();
    let Ok(true) = painted else {
        // Ratatui advanced its diff buffer, but not a byte reached the PTY.
        terminal.backend_mut().discarded = true;
        release(terminal, false)?;
        return painted;
    };
    let end = queue!(terminal.backend_mut(), EndSynchronizedUpdate);
    let after = terminal.backend_mut().frame();
    // Do not hide and show the cursor for a frame that does not change it or any cell.
    let changed = full || after.cells > 0 || after.erased || after.cursor != before.cursor;
    terminal.backend_mut().discarded = false;
    release(terminal, changed)?;
    end.map(|_| true)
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

use crate::media::terminal_image::{self, Pixels, Protocol};

const CELL_QUERY: &[u8] = b"\x1b[16t\x1b[14t\x1b[18t";

#[derive(Default)]
pub struct CellReports {
    direct: Option<Pixels>,
    area: Option<Pixels>,
    grid: Option<Pixels>,
}

impl CellReports {
    pub fn report(&mut self, kind: u8, value: Pixels) -> Option<Pixels> {
        match kind {
            4 => self.area = Some(value),
            6 => self.direct = Some(value),
            8 => self.grid = Some(value),
            _ => return None,
        }
        self.direct.or_else(|| {
            let (area, grid) = (self.area?, self.grid?);
            let (width, height) = (area.width / grid.width, area.height / grid.height);
            (width != 0 && height != 0).then_some(Pixels { width, height })
        })
    }
}

pub fn image_protocol() -> Protocol {
    terminal_image::detect(|key| std::env::var(key).ok())
}

pub fn query_cell_size(terminal: &mut Tui) -> io::Result<()> {
    terminal.backend_mut().write_all(CELL_QUERY)?;
    terminal.backend_mut().flush()
}

pub fn force_full_frame() -> bool {
    std::env::var_os("VIS_FORCE_FULL_FRAME").is_some()
}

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

/// Query on the same reader as the event loop so input typed at startup stays queued.
pub async fn probe_theme(
    terminal: &mut Tui,
    input: &mut Input,
    graphics: bool,
    cells: &mut CellReports,
    size: &mut Pixels,
) -> io::Result<Option<system::Report>> {
    use std::{collections::VecDeque, time::Duration};
    use tokio::time::{Instant, timeout_at};
    let mut width = Policy::from_env();
    terminal.backend_mut().write_all(system::QUERY.as_bytes())?;
    input.width_reports(true);
    width.query(terminal.backend_mut())?;
    if graphics {
        query_cell_size(terminal)?;
    } else {
        terminal.backend_mut().flush()?;
    }
    let deadline = Instant::now() + Duration::from_millis(150);
    let mut queued = VecDeque::new();
    let mut report = None;
    while let Ok(event) = timeout_at(deadline, input.next()).await {
        match event? {
            Some(InputEvent::Scheme(dsr @ system::Report::Dsr(_))) => {
                report = Some(dsr);
                if !graphics && width.complete() {
                    break;
                }
            }
            Some(InputEvent::Scheme(background))
                if !matches!(report, Some(system::Report::Dsr(_))) =>
            {
                report = Some(background)
            }
            Some(InputEvent::Scheme(_)) => {}
            Some(InputEvent::Width(reply)) => {
                width.report(reply);
                if !graphics && width.complete() && matches!(report, Some(system::Report::Dsr(_))) {
                    break;
                }
            }
            Some(InputEvent::Window(kind, value)) => {
                if let Some(new) = cells.report(kind, value) {
                    *size = new;
                }
            }
            Some(event) if queued.len() < 1024 => queued.push_back(event),
            _ => break,
        }
    }
    input.width_reports(false);
    input.prepend(queued);
    if width.apply(terminal.backend_mut())? {
        ACTIVE.fetch_or(UNICODE, Ordering::AcqRel);
    }
    terminal.backend_mut().flush()?;
    Ok(report)
}

/// Keys and pastes that arrive before the requested session opens.
///
/// With `--session-id` or `--continue`, the first screen has no composer until the
/// gateway opens the session. Text typed in that time belongs to that session, so
/// it waits here. Ctrl+C and Escape still work at once, so a slow or failed
/// gateway can always be left.
#[derive(Default)]
pub struct StartupInput(Option<std::collections::VecDeque<InputEvent>>);

impl StartupInput {
    const LIMIT: usize = 4096;

    /// Hold input only when the startup opens one known session.
    pub fn new(opens_session: bool) -> Self {
        Self(opens_session.then(std::collections::VecDeque::new))
    }

    /// Keep `event` for later and return `None`, or give it back to use now.
    pub fn hold(&mut self, event: crossterm::event::Event) -> Option<crossterm::event::Event> {
        use crossterm::event::{Event, KeyCode, KeyEventKind, KeyModifiers};
        let Some(held) = self.0.as_mut() else {
            return Some(event);
        };
        let keep = match &event {
            Event::Paste(_) => true,
            Event::Key(key) => {
                key.kind != KeyEventKind::Release
                    && key.code != KeyCode::Esc
                    && !(key.modifiers.contains(KeyModifiers::CONTROL)
                        && matches!(key.code, KeyCode::Char('c' | 'C')))
            }
            _ => false,
        };
        if !keep || held.len() >= Self::LIMIT {
            return Some(event);
        }
        held.push_back(InputEvent::Terminal(event));
        None
    }

    /// Stop holding when the session opened or the startup failed. Then give the
    /// held input to `input` in the order it was typed.
    pub fn release(&mut self, ready: bool, input: &mut Input) {
        if ready && let Some(held) = self.0.take() {
            input.prepend(held);
        }
    }

    pub fn holding(&self) -> bool {
        self.0.is_some()
    }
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
    terminal.backend_mut().write_all(system::QUERY.as_bytes())?;
    terminal.backend_mut().flush()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crossterm::event::{Event, KeyCode, KeyEvent, KeyModifiers};

    #[test]
    fn a_windows_console_outside_windows_terminal_uses_the_win32_mode() {
        assert_eq!(keyboard_mode(true, false), WIN32);
        assert_eq!(keyboard_mode(true, true), WIN32);
        assert_eq!(keyboard_mode(false, true), WIN32);
        assert_eq!(keyboard_mode(false, false), KITTY);
    }

    #[test]
    fn cell_reports_prefer_direct_measurements_and_pair_fallback_in_any_order() {
        let mut reports = CellReports::default();
        let grid = Pixels {
            width: 120,
            height: 40,
        };
        let area = Pixels {
            width: 1200,
            height: 800,
        };
        let direct = Pixels {
            width: 12,
            height: 24,
        };
        assert_eq!(reports.report(8, grid), None);
        assert_eq!(
            reports.report(4, area),
            Some(Pixels {
                width: 10,
                height: 20
            })
        );
        assert_eq!(reports.report(6, direct), Some(direct));
        assert_eq!(reports.report(8, grid), Some(direct));
        let mut reports = CellReports::default();
        assert_eq!(reports.report(4, area), None);
        assert_eq!(
            reports.report(8, grid),
            Some(Pixels {
                width: 10,
                height: 20
            })
        );
    }

    #[test]
    fn startup_input_holds_text_until_the_session_opens() {
        let key = |code, modifiers| Event::Key(KeyEvent::new(code, modifiers));
        let mut startup = StartupInput::new(true);
        assert!(
            startup
                .hold(key(KeyCode::Char('h'), KeyModifiers::NONE))
                .is_none()
        );
        assert!(startup.hold(Event::Paste("i".into())).is_none());
        assert!(
            startup
                .hold(key(KeyCode::Enter, KeyModifiers::NONE))
                .is_none()
        );
        let stop = key(KeyCode::Char('c'), KeyModifiers::CONTROL);
        assert_eq!(startup.hold(stop.clone()), Some(stop));
        let escape = key(KeyCode::Esc, KeyModifiers::NONE);
        assert_eq!(startup.hold(escape.clone()), Some(escape));
        assert!(startup.holding());
        let mut open = StartupInput::new(false);
        let typed = key(KeyCode::Char('x'), KeyModifiers::NONE);
        assert_eq!(open.hold(typed.clone()), Some(typed));
    }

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
