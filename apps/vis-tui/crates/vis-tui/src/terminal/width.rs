//! Terminal grapheme width negotiation and output.

use ratatui::{
    backend::{self, Backend, CrosstermBackend, WindowSize},
    buffer::{Buffer, Cell, CellDiffOption},
    layout::{Position, Size},
};
use std::io::{self, Write};
use vis_tui_width::{WidthMode, cell_width};

const QUERY: &[u8] = b"\x1b[>0q\x1b[s\x1b[6n\x1b[?2027$p";
const SIZE_PROBES: &[u8] = b"\x1b[H\x1b]66;w=1; \x1b\\\x1b[6n\x1b[H\x1b]66;s=2; \x1b\\\x1b[6n";

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Report {
    Cursor { row: u16, col: u16 },
    Mode(u8),
    Identity(Identity),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Identity {
    Kitty,
    Tmux,
    Alacritty,
}

#[cfg(unix)]
pub fn identity_report(s: &str) -> Option<Report> {
    let body = s.strip_prefix("\x1bP>|")?.strip_suffix("\x1b\\")?;
    let name = body.trim_start().split(['(', ' ']).next()?;
    let identity = if name.eq_ignore_ascii_case("kitty") {
        Identity::Kitty
    } else if name == "tmux" {
        Identity::Tmux
    } else if name.eq_ignore_ascii_case("alacritty") {
        Identity::Alacritty
    } else {
        return None;
    };
    Some(Report::Identity(identity))
}

#[cfg(unix)]
pub fn width_report(s: &str) -> Option<Report> {
    let body = s.strip_prefix("\x1b[")?;
    if let Some(mode) = body
        .strip_prefix("?2027;")
        .and_then(|mode| mode.strip_suffix("$y"))
    {
        return mode.parse().ok().map(Report::Mode);
    }
    let (row, col) = body.strip_suffix('R')?.split_once(';')?;
    let (row, col) = (row.parse().ok()?, col.parse().ok()?);
    (row > 0 && col > 0).then_some(Report::Cursor { row, col })
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
enum Mode {
    #[default]
    Unicode,
    Wcwidth,
    NoZwj,
    Wide,
}

#[derive(Clone, Copy, Debug, Default)]
pub(super) struct Policy {
    mode: Mode,
    cursor: bool,
    explicit: bool,
    force_explicit: Option<bool>,
    force_mode: Option<Mode>,
    reports: u8,
    unicode_enabled: bool,
}

impl Policy {
    pub fn from_env() -> Self {
        let env = |name| std::env::var_os(name).is_some();
        let string = |name| std::env::var(name).unwrap_or_default();
        let program = string("TERM_PROGRAM");
        let term = string("TERM");
        let remote = ["SSH_CLIENT", "SSH_TTY", "SSH_CONNECTION", "MOSH_CONNECTION"]
            .into_iter()
            .any(env);
        let zellij = ["ZELLIJ", "ZELLIJ_SESSION_NAME", "ZELLIJ_PANE_ID"]
            .into_iter()
            .any(env);
        let tmux = env("TMUX")
            || !zellij
                && (env("STY")
                    || term.starts_with("tmux")
                    || term.starts_with("screen")
                    || program == "tmux");
        let mut policy = Self::default();
        if !remote {
            policy.cursor = tmux
                || term.contains("alacritty")
                || program == "Alacritty"
                || env("ALACRITTY_LOG")
                || env("ALACRITTY_SOCKET");
            if env("TERMUX_VERSION")
                || env("VHS_RECORD")
                || program == "Apple_Terminal"
                || (tmux && program != "vscode")
            {
                policy.mode = Mode::Wcwidth;
            } else if !zellij
                && program.eq_ignore_ascii_case("ghostty")
                && ghostty_wide(&string("TERM_PROGRAM_VERSION"))
            {
                policy.mode = Mode::Wide;
            }
            for (name, mode) in [
                ("OPENTUI_FORCE_WCWIDTH", Mode::Wcwidth),
                ("OPENTUI_FORCE_UNICODE", Mode::Unicode),
                ("OPENTUI_FORCE_NOZWJ", Mode::NoZwj),
            ] {
                if env(name) {
                    policy.force_mode = Some(mode);
                }
            }
            policy.mode = policy.force_mode.unwrap_or(policy.mode);
            policy.force_explicit = match string("OPENTUI_FORCE_EXPLICIT_WIDTH").as_str() {
                "true" | "1" => Some(true),
                "false" | "0" => Some(false),
                _ => None,
            };
            policy.explicit = policy.force_explicit.unwrap_or(false);
        }
        policy
    }

    pub fn query(&self, out: &mut impl Write) -> io::Result<()> {
        out.write_all(QUERY)?;
        if self.force_explicit != Some(false) {
            out.write_all(SIZE_PROBES)?;
        }
        out.write_all(b"\x1b[u")
    }

    pub fn report(&mut self, report: Report) {
        match report {
            Report::Cursor { row, col } => {
                self.explicit |= self.force_explicit.is_none()
                    && row == 1
                    && matches!((self.reports, col), (1, 2) | (2, 3));
                self.reports = self.reports.saturating_add(1);
            }
            Report::Mode(status) => {
                self.unicode_enabled = matches!(status, 1 | 3);
                if status == 2 && self.mode != Mode::Wide {
                    self.mode = self.force_mode.unwrap_or(Mode::Unicode);
                }
            }
            Report::Identity(identity) => match identity {
                Identity::Kitty if self.mode != Mode::Wide => {
                    self.mode = self.force_mode.unwrap_or(Mode::Unicode);
                }
                Identity::Tmux => {
                    self.cursor = true;
                    if self.mode != Mode::Wide {
                        self.mode = self.force_mode.unwrap_or(Mode::Wcwidth);
                    }
                }
                Identity::Alacritty => self.cursor = true,
                _ => {}
            },
        }
    }

    pub fn complete(&self) -> bool {
        self.reports
            >= if self.force_explicit == Some(false) {
                1
            } else {
                3
            }
    }

    pub fn apply<W: Write>(self, backend: &mut TerminalBackend<W>) -> io::Result<bool> {
        let unicode = !self.explicit && matches!(self.mode, Mode::Unicode | Mode::Wide);
        if unicode {
            backend.write_all(b"\x1b[?2027h")?;
        }
        vis_tui_width::set_width_mode(match self.mode {
            Mode::Wcwidth => WidthMode::Wcwidth,
            Mode::Wide => WidthMode::Wide,
            Mode::Unicode | Mode::NoZwj => WidthMode::Unicode,
        });
        backend.policy = self;
        Ok(unicode && !self.unicode_enabled)
    }
}

fn ghostty_wide(version: &str) -> bool {
    if let Some((date, _)) = version
        .strip_prefix("0.0.0-")
        .and_then(|value| value.split_once('.'))
    {
        return date.len() == 8 && date.parse::<u32>().is_ok_and(|date| date >= 20260224);
    }
    let release = version.split('-').next().unwrap_or_default();
    let mut parts = release.split('.').map(|part| part.parse::<u64>().ok());
    matches!((parts.next(), parts.next(), parts.next(), parts.next()),
        (Some(Some(major)), Some(Some(minor)), Some(Some(_)), None) if (major, minor) >= (1, 3))
}

pub struct TerminalBackend<W: Write> {
    inner: CrosstermBackend<W>,
    policy: Policy,
    cols: u16,
    frame: FrameLog,
    hold: Hold,
    pub(super) discarded: bool,
}

/// The bytes of a frame that is not sent yet. `None` sends output at once.
pub(super) type Hold = std::sync::Arc<std::sync::Mutex<Option<Vec<u8>>>>;

/// What one frame sends to the terminal, apart from its bytes.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(super) struct FrameLog {
    /// Cells that the diff wrote.
    pub cells: usize,
    /// The frame erased part of the screen.
    pub erased: bool,
    /// The cursor after the frame: `None` when hidden.
    pub cursor: Option<Position>,
}

impl<W: Write> TerminalBackend<W> {
    pub fn new(out: W) -> Self {
        Self {
            inner: CrosstermBackend::new(out),
            policy: Policy::default(),
            cols: 0,
            frame: FrameLog::default(),
            hold: Hold::default(),
            discarded: false,
        }
    }

    /// Share the frame hold with the writer that reads it.
    pub(super) fn with_hold(mut self, hold: Hold) -> Self {
        self.hold = hold;
        self
    }

    pub(super) fn hold(&self) -> &Hold {
        &self.hold
    }

    /// Start a new frame log. The cursor state continues from the last frame.
    pub(super) fn begin_frame(&mut self) -> FrameLog {
        self.frame.cells = 0;
        self.frame.erased = false;
        self.frame
    }

    pub(super) fn frame(&self) -> FrameLog {
        self.frame
    }

    pub(super) fn uses_other_widths(&self) -> bool {
        matches!(self.policy.mode, Mode::Wcwidth | Mode::Wide)
    }

    fn draw_cells<'a>(
        &mut self,
        cells: impl Iterator<Item = (u16, u16, &'a Cell)>,
    ) -> io::Result<()> {
        if !self.policy.explicit && !self.policy.cursor {
            return self.inner.draw(cells);
        }
        let mut extras = String::new();
        let cells = cells
            .map(|(x, y, cell)| {
                let symbol = cell.symbol();
                let replacement = if symbol.is_ascii() || symbol.chars().any(char::is_control) {
                    None
                } else {
                    use std::fmt::Write as _;
                    let w = cell_width(symbol);
                    extras.clear();
                    if self.policy.explicit {
                        let _ = write!(extras, "\x1b]66;w={w};{symbol}\x1b\\");
                    } else if usize::from(x) + w < usize::from(self.cols) {
                        let _ =
                            write!(extras, "{symbol}\x1b[{};{}H", y + 1, usize::from(x) + w + 1);
                    }
                    if extras.is_empty() {
                        None
                    } else {
                        let mut cell = cell.clone();
                        cell.set_symbol(&extras);
                        Some(cell)
                    }
                };
                (x, y, cell, replacement)
            })
            .collect::<Vec<_>>();
        self.inner.draw(
            cells
                .iter()
                .map(|(x, y, orig, repl)| (*x, *y, repl.as_ref().unwrap_or(orig))),
        )
    }
}

impl<W: Write> Write for TerminalBackend<W> {
    fn write(&mut self, buf: &[u8]) -> io::Result<usize> {
        self.inner.write(buf)
    }
    fn flush(&mut self) -> io::Result<()> {
        Write::flush(&mut self.inner)
    }
}

impl<W: Write> Backend for TerminalBackend<W> {
    type Error = io::Error;

    fn draw<'a, I>(&mut self, content: I) -> io::Result<()>
    where
        I: Iterator<Item = (u16, u16, &'a Cell)>,
    {
        if self.policy.cursor {
            self.cols = self.size()?.width;
        }
        let mut cells = 0;
        let result = self.draw_cells(content.inspect(|_| cells += 1));
        self.frame.cells += cells;
        result
    }

    fn hide_cursor(&mut self) -> io::Result<()> {
        self.frame.cursor = None;
        self.inner.hide_cursor()
    }
    fn show_cursor(&mut self) -> io::Result<()> {
        self.inner.show_cursor()
    }
    fn get_cursor_position(&mut self) -> io::Result<Position> {
        self.inner.get_cursor_position()
    }
    fn set_cursor_position<P: Into<Position>>(&mut self, position: P) -> io::Result<()> {
        let position = position.into();
        self.frame.cursor = Some(position);
        self.inner.set_cursor_position(position)
    }
    fn clear(&mut self) -> io::Result<()> {
        self.clear_region(backend::ClearType::All)
    }
    fn clear_region(&mut self, region: backend::ClearType) -> io::Result<()> {
        self.frame.erased = true;
        self.inner.clear_region(region)
    }
    fn size(&self) -> io::Result<Size> {
        self.inner.size()
    }
    fn window_size(&mut self) -> io::Result<WindowSize> {
        self.inner.window_size()
    }
    fn flush(&mut self) -> io::Result<()> {
        Write::flush(self)
    }
}

/// Keep Ratatui's diff in the same width mode as the painted buffer.
pub(super) fn mark_widths(buffer: &mut Buffer) {
    for cell in &mut buffer.content {
        if cell.diff_option == CellDiffOption::None && !cell.symbol().is_ascii() {
            let width = cell_width(cell.symbol()) as u16;
            if let Some(width) = std::num::NonZeroU16::new(width) {
                cell.set_diff_option(CellDiffOption::ForcedWidth(width));
            }
        }
    }
}
