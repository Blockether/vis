use alacritty_terminal::Term;
use alacritty_terminal::event::{Event, EventListener, WindowSize};
use alacritty_terminal::grid::Dimensions;
use alacritty_terminal::index::{Column, Line};
use alacritty_terminal::term::{Config, TermMode, cell::Cell, cell::Flags};
use alacritty_terminal::vte::ansi::{Processor, Rgb};
use anyhow::{Context, Result, bail, ensure};
use portable_pty::{Child, CommandBuilder, MasterPty, PtySize, native_pty_system};
use std::{
    io::{self, Read, Write},
    path::{Path, PathBuf},
    str::FromStr,
    sync::mpsc::{self, Receiver, RecvTimeoutError, Sender},
    thread,
    time::{Duration, Instant},
};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Theme {
    Dark,
    Light,
}

impl Theme {
    pub fn name(self) -> &'static str {
        match self {
            Self::Dark => "dark",
            Self::Light => "light",
        }
    }

    fn color(self, index: usize) -> Option<Rgb> {
        let level = match (self, index) {
            (Self::Dark, 256 | 258) | (Self::Light, 257) => 0xff,
            (Self::Dark, 257) | (Self::Light, 256 | 258) => 0,
            _ => return None,
        };
        Some(Rgb {
            r: level,
            g: level,
            b: level,
        })
    }
}

impl FromStr for Theme {
    type Err = anyhow::Error;
    fn from_str(s: &str) -> Result<Self> {
        match s {
            "dark" => Ok(Self::Dark),
            "light" => Ok(Self::Light),
            _ => bail!("theme must be dark or light"),
        }
    }
}

#[derive(Clone, Copy)]
struct Size {
    cols: u16,
    rows: u16,
    cell_width: u16,
    cell_height: u16,
}

impl Size {
    fn new(cols: u16, rows: u16) -> Result<Self> {
        // Alacritty requires two columns for wide cells. Bound allocation for script errors.
        ensure!(
            (2..=1024).contains(&cols) && (1..=1024).contains(&rows),
            "size must be 2..1024 columns and 1..1024 rows"
        );
        Ok(Self {
            cols,
            rows,
            cell_width: 8,
            cell_height: 16,
        })
    }

    fn cell_pixels(mut self, width: u16, height: u16) -> Result<Self> {
        ensure!(
            (1..=63).contains(&width) && (1..=63).contains(&height),
            "cell size must be 1..63 pixels"
        );
        self.cell_width = width;
        self.cell_height = height;
        Ok(self)
    }

    fn pty(self) -> PtySize {
        PtySize {
            rows: self.rows,
            cols: self.cols,
            pixel_width: self.cell_width * self.cols,
            pixel_height: self.cell_height * self.rows,
        }
    }
}

impl Dimensions for Size {
    fn total_lines(&self) -> usize {
        self.screen_lines()
    }
    fn screen_lines(&self) -> usize {
        self.rows.into()
    }
    fn columns(&self) -> usize {
        self.cols.into()
    }
}

struct Events(Sender<Event>);

impl EventListener for Events {
    fn send_event(&self, event: Event) {
        let _ = self.0.send(event);
    }
}

struct Screen {
    term: Term<Events>,
    parser: Processor,
    events: Receiver<Event>,
    size: Size,
    theme: Theme,
    default_colors: bool,
}

impl Screen {
    fn new(size: Size, theme: Theme) -> Self {
        let (tx, events) = mpsc::channel();
        let term = Term::new(
            Config {
                scrolling_history: 0,
                ..Config::default()
            },
            &size,
            Events(tx),
        );
        Self {
            term,
            parser: Processor::new(),
            events,
            size,
            theme,
            default_colors: true,
        }
    }

    fn process(&mut self, data: &[u8]) -> Vec<String> {
        self.parser.advance(&mut self.term, data);
        let mut replies = Vec::new();
        while let Ok(event) = self.events.try_recv() {
            let reply = match event {
                Event::PtyWrite(reply) => Some(reply),
                Event::ColorRequest(index, reply) if self.default_colors => self.term.colors()
                    [index]
                    .or_else(|| self.theme.color(index))
                    .map(|rgb| reply(rgb)),
                Event::TextAreaSizeRequest(reply) => Some(reply(WindowSize {
                    num_lines: self.size.rows,
                    num_cols: self.size.cols,
                    cell_width: self.size.cell_width,
                    cell_height: self.size.cell_height,
                })),
                _ => None,
            };
            replies.extend(reply);
        }
        replies
    }
}

/// The visible text after each synchronized frame in a raw capture, from a blank screen.
/// The capture must not contain a resize.
pub fn frame_screens(bytes: &[u8], cols: u16, rows: u16) -> Result<Vec<String>> {
    const END: &[u8] = b"\x1b[?2026l";
    let size = Size::new(cols, rows)?;
    let mut screen = Screen::new(size, Theme::Dark);
    let mut screens = Vec::new();
    let mut rest = bytes;
    while let Some(at) = rest.windows(END.len()).position(|w| w == END) {
        let (frame, tail) = rest.split_at(at + END.len());
        screen.process(frame);
        let grid = screen.term.grid();
        let mut text = String::new();
        for row in 0..rows {
            let mut line = String::new();
            for col in 0..cols {
                let cell = &grid[Line(i32::from(row))][Column(col.into())];
                if !cell.flags.contains(Flags::WIDE_CHAR_SPACER) {
                    line.push(cell.c);
                    if let Some(extra) = cell.zerowidth() {
                        line.extend(extra);
                    }
                }
            }
            text.push_str(line.trim_end());
            text.push('\n');
        }
        screens.push(text);
        rest = tail;
    }
    Ok(screens)
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Mark {
    pub row: i16,
    pub col: u16,
    pub text: String,
}

const FRAME_END: &[u8] = b"\x1b[?2026l";

#[derive(Default)]
struct FrameBoundary(usize);

impl FrameBoundary {
    // The marker can span any number of PTY reads. Do not treat a read as a frame.
    fn advance(&mut self, data: &[u8]) -> Option<usize> {
        for (index, &byte) in data.iter().enumerate() {
            if byte == FRAME_END[self.0] {
                self.0 += 1;
                if self.0 == FRAME_END.len() {
                    self.0 = 0;
                    return Some(index + 1);
                }
            } else {
                self.0 = usize::from(byte == FRAME_END[0]);
            }
        }
        None
    }
}

struct FrameGuard {
    text: String,
    anchor: Option<Mark>,
    seen: usize,
}

pub struct Terminal {
    screen: Screen,
    pty: Box<dyn MasterPty + Send>,
    input: Box<dyn Write + Send>,
    output: Receiver<io::Result<Vec<u8>>>,
    child: Box<dyn Child + Send + Sync>,
    raw: Option<io::BufWriter<std::fs::File>>,
    boundary: FrameBoundary,
    guard: Option<FrameGuard>,
    capture_grids: Option<PathBuf>,
    frame_index: usize,
    closed: bool,
    last_output: Instant,
}

impl Terminal {
    pub fn spawn(
        cols: u16,
        rows: u16,
        theme: Theme,
        command: &[String],
        vars: &[(&str, &str)],
        cwd: Option<&Path>,
    ) -> Result<Self> {
        let mut size = Size::new(cols, rows)?;
        if let Ok(pixels) = std::env::var("TUIDIFF_CELL_PIXELS") {
            let (width, height) = pixels.split_once('x').context("expected cell pixels WxH")?;
            size = size.cell_pixels(width.parse()?, height.parse()?)?;
        }
        let pair = native_pty_system().openpty(size.pty())?;
        let mut cmd = CommandBuilder::new(&command[0]);
        cmd.args(&command[1..]);
        if let Some(cwd) = cwd {
            cmd.cwd(cwd);
        }
        cmd.env("TERM", "xterm-256color");
        cmd.env("COLORTERM", "truecolor");
        for (k, v) in vars {
            cmd.env(k, v);
        }
        let input = pair.master.take_writer()?;
        let mut reader = pair.master.try_clone_reader()?;
        let child = pair.slave.spawn_command(cmd).context("start PTY command")?;
        drop(pair.slave);
        let (tx, output) = mpsc::sync_channel(32);
        thread::spawn(move || {
            let mut buf = [0; 8192];
            loop {
                let result = match reader.read(&mut buf) {
                    Ok(0) => break,
                    Ok(size) => Ok(buf[..size].to_vec()),
                    Err(error) if error.kind() == io::ErrorKind::Interrupted => continue,
                    Err(error) => {
                        let _ = tx.send(Err(error));
                        break;
                    }
                };
                if tx.send(result).is_err() {
                    break;
                }
            }
        });
        let mut screen = Screen::new(size, theme);
        screen.default_colors = std::env::var_os("TUIDIFF_NO_COLOR_REPLY").is_none();
        Ok(Self {
            screen,
            pty: pair.master,
            input,
            output,
            child,
            raw: None,
            boundary: FrameBoundary::default(),
            guard: None,
            capture_grids: std::env::var_os("TUIDIFF_FRAME_GRID_DIR").map(PathBuf::from),
            frame_index: 0,
            closed: false,
            last_output: Instant::now(),
        })
    }

    pub fn capture_raw(&mut self, path: &Path) -> Result<()> {
        let mut options = std::fs::OpenOptions::new();
        options.write(true).create_new(true);
        #[cfg(unix)]
        {
            use std::os::unix::fs::OpenOptionsExt;
            options.mode(0o600);
        }
        self.raw = Some(io::BufWriter::new(options.open(path)?));
        Ok(())
    }

    pub fn flush_raw(&mut self) -> Result<()> {
        if let Some(raw) = &mut self.raw {
            raw.flush().context("flush raw PTY capture")?;
        }
        Ok(())
    }

    pub fn theme(&self) -> Theme {
        self.screen.theme
    }
    pub fn cols(&self) -> u16 {
        self.screen.size.cols
    }
    pub fn rows(&self) -> u16 {
        self.screen.size.rows
    }
    /// The one-based cursor row and column, and whether the cursor shows.
    pub fn cursor(&self) -> (u16, u16, bool) {
        let point = self.screen.term.grid().cursor.point;
        let row = u16::try_from(point.line.0.max(0)).unwrap_or(u16::MAX);
        let col = u16::try_from(point.column.0).unwrap_or(u16::MAX);
        let visible = self.screen.term.mode().contains(TermMode::SHOW_CURSOR);
        (row.saturating_add(1), col.saturating_add(1), visible)
    }
    pub fn cell(&self, row: u16, col: u16) -> &Cell {
        &self.screen.term.grid()[Line(i32::from(row))][Column(col.into())]
    }

    pub(crate) fn send(&mut self, bytes: &[u8]) -> Result<()> {
        self.input.write_all(bytes).context("write to PTY")?;
        self.input.flush().context("flush PTY")
    }

    fn recv(&mut self, until: Instant) -> Result<bool> {
        let received = self.read_output(until)?;
        ensure!(
            !self.closed,
            "PTY closed (child status: {:?})",
            self.child.try_wait()?
        );
        Ok(received)
    }

    fn read_output(&mut self, until: Instant) -> Result<bool> {
        match self
            .output
            .recv_timeout(until.saturating_duration_since(Instant::now()))
        {
            Ok(Ok(bytes)) => {
                self.last_output = Instant::now();
                if let Some(raw) = &mut self.raw {
                    raw.write_all(&bytes).context("write raw PTY capture")?;
                }
                self.process_output(&bytes)?;
                Ok(true)
            }
            Err(RecvTimeoutError::Timeout) => Ok(false),
            Ok(Err(err)) if err.raw_os_error() != Some(5) => Err(err).context("read PTY"),
            _ => {
                self.closed = true;
                Ok(false)
            }
        }
    }

    pub fn guard_frames(&mut self, text: &str) -> Result<()> {
        ensure!(self.guard.is_none(), "frame guard already active");
        self.guard = Some(FrameGuard {
            text: text.to_owned(),
            anchor: None,
            seen: 0,
        });
        Ok(())
    }

    pub fn guard_anchor(&mut self, anchor: Option<Mark>) -> Result<()> {
        self.guard
            .as_mut()
            .context("start a frame guard first")?
            .anchor = anchor;
        Ok(())
    }

    pub fn guard_reading_row(&mut self, prefix: &str) -> Result<()> {
        let anchor = self
            .plain()
            .lines()
            .enumerate()
            .find_map(|(row, line)| {
                let first = line.find(prefix)?;
                let suffix = line[first + prefix.len()..].split_whitespace().next()?;
                Some(Mark {
                    row: i16::try_from(row + 1).ok()?,
                    col: 0,
                    text: format!("{prefix}{suffix}"),
                })
            })
            .context("no reading row on screen")?;
        eprintln!("Guarding reading row {anchor:?}");
        self.guard_anchor(Some(anchor))
    }

    pub fn end_guard(&mut self) -> Result<()> {
        let guard = self.guard.take().context("no frame guard")?;
        ensure!(guard.seen > 0, "frame guard saw no synchronized frames");
        eprintln!("Guarded {} terminal frames", guard.seen);
        Ok(())
    }

    fn process_output(&mut self, mut bytes: &[u8]) -> Result<()> {
        if self.guard.is_some() || self.capture_grids.is_some() {
            while let Some(end) = self.boundary.advance(bytes) {
                let (frame, tail) = bytes.split_at(end);
                self.process_bytes(frame)?;
                if let Some(dir) = &self.capture_grids {
                    self.frame_index += 1;
                    crate::grid::snapshot(
                        self,
                        Path::new("frame"),
                        &format!("{:05}", self.frame_index),
                        dir,
                    )?;
                }
                self.check_frame()?;
                bytes = tail;
            }
        }
        self.process_bytes(bytes)
    }

    fn process_bytes(&mut self, bytes: &[u8]) -> Result<()> {
        for reply in self.screen.process(bytes) {
            self.send(reply.as_bytes())?;
        }
        Ok(())
    }

    fn check_frame(&mut self) -> Result<()> {
        let Some(guard) = &mut self.guard else {
            return Ok(());
        };
        guard.seen += 1;
        let guard = self.guard.as_ref().context("no frame guard")?;
        ensure!(
            self.plain().matches(&guard.text).count() >= 2,
            "frame {} lost transcript text {:?}",
            guard.seen,
            guard.text
        );
        if let Some(mark) = &guard.anchor {
            let row = if mark.row < 0 {
                i32::from(self.rows()) + i32::from(mark.row)
            } else {
                i32::from(mark.row) - 1
            };
            ensure!(
                (0..i32::from(self.rows())).contains(&row) && mark.col <= self.cols(),
                "anchor outside screen: {mark:?}"
            );
            let mut line = String::new();
            self.append_cells(&mut line, row as u16, mark.col.saturating_sub(1));
            let matches = if mark.col == 0 {
                line.contains(&mark.text)
            } else {
                line.starts_with(&mark.text)
            };
            ensure!(
                matches,
                "frame {} moved reading row {mark:?}; found {line:?}",
                guard.seen
            );
        }
        Ok(())
    }

    pub fn check_child(&mut self) -> Result<()> {
        self.pump_for(Duration::ZERO)?;
        if let Some(status) = self.child.try_wait()? {
            ensure!(status.success(), "child failed: {status}");
        }
        Ok(())
    }

    pub fn wait_exit(&mut self, code: u32, timeout: Duration) -> Result<()> {
        let until = Instant::now() + timeout;
        loop {
            if self.closed {
                if let Some(status) = self.child.try_wait()? {
                    ensure!(
                        status.exit_code() == code && status.signal().is_none(),
                        "expected exit {code}, got {status}"
                    );
                    return Ok(());
                }
                thread::sleep(Duration::from_millis(5));
            } else {
                self.read_output(until)?;
            }
            ensure!(Instant::now() < until, "child did not exit in {timeout:?}");
        }
    }

    pub fn pump_for(&mut self, duration: Duration) -> Result<()> {
        let until = Instant::now() + duration;
        while self.recv(until)? {
            if !duration.is_zero() && Instant::now() >= until {
                break;
            }
        }
        Ok(())
    }

    fn append_cells(&self, text: &mut String, row: u16, from: u16) {
        for col in from..self.cols() {
            let cell = self.cell(row, col);
            if !cell.flags.contains(Flags::WIDE_CHAR_SPACER) {
                text.push(if cell.flags.contains(Flags::HIDDEN) {
                    ' '
                } else {
                    cell.c
                });
                if let Some(extra) = cell.zerowidth() {
                    text.extend(extra);
                }
            }
        }
    }

    pub fn plain(&self) -> String {
        let mut text = String::new();
        for row in 0..self.rows() {
            self.append_cells(&mut text, row, 0);
            text.push('\n');
        }
        text
    }

    fn wait_for(&mut self, timeout: Duration, matches: impl Fn(&Self) -> bool) -> Result<()> {
        let until = Instant::now() + timeout;
        loop {
            if matches(self) {
                return Ok(());
            }
            if Instant::now() >= until || !self.recv(until)? {
                bail!("screen did not match in {timeout:?}");
            }
        }
    }

    pub fn wait_text(&mut self, text: &str, present: bool, timeout: Duration) -> Result<()> {
        self.wait_for(timeout, |term| term.plain().contains(text) == present)
            .with_context(|| {
                if present {
                    format!("wait for {text:?}")
                } else {
                    format!("wait for {text:?} to disappear")
                }
            })
    }

    pub fn wait_marks(&mut self, marks: &[Mark], timeout: Duration) -> Result<()> {
        let cells = marks
            .iter()
            .map(|mark| {
                let row = if mark.row < 0 {
                    i32::from(self.rows()) + i32::from(mark.row)
                } else {
                    i32::from(mark.row) - 1
                };
                ensure!(
                    (0..i32::from(self.rows())).contains(&row)
                        && (1..=self.cols()).contains(&mark.col),
                    "position is outside the viewport: {mark:?}"
                );
                Ok((row as u16, mark.col - 1, &mark.text))
            })
            .collect::<Result<Vec<_>>>()?;
        self.wait_for(timeout, |term| {
            let mut line = String::new();
            cells.iter().all(|&(row, col, text)| {
                if term.cell(row, col).flags.contains(Flags::WIDE_CHAR_SPACER) {
                    return false;
                }
                line.clear();
                term.append_cells(&mut line, row, col);
                line.starts_with(text)
            })
        })
        .with_context(|| format!("wait for {marks:?}"))
    }

    pub fn wait_idle(&mut self, quiet: Duration) -> Result<()> {
        let start = Instant::now();
        let end = start + quiet + Duration::from_secs(30);
        loop {
            let idle = self.last_output.max(start) + quiet;
            if !self.recv(idle.min(end))? {
                ensure!(
                    Instant::now() >= idle,
                    "PTY did not become idle for {quiet:?}"
                );
                return Ok(());
            }
            ensure!(
                Instant::now() < end,
                "PTY did not become idle for {quiet:?}"
            );
        }
    }

    pub fn keys(&mut self, keys: &[String]) -> Result<()> {
        self.pump_for(Duration::ZERO)?;
        let application = self.screen.term.mode().contains(TermMode::APP_CURSOR);
        let bytes = keys
            .iter()
            .map(|key| key_bytes(key, application))
            .collect::<Result<Vec<_>>>()?
            .concat();
        self.send(&bytes)
    }

    pub fn paste(&mut self, text: &str) -> Result<()> {
        self.pump_for(Duration::ZERO)?;
        if self.screen.term.mode().contains(TermMode::BRACKETED_PASTE) {
            let text = text.replace('\x1b', "");
            self.send(format!("\x1b[200~{text}\x1b[201~").as_bytes())
        } else {
            self.send(text.replace('\n', "\r").as_bytes())
        }
    }

    fn marker_position(&self, marker: char) -> Option<(u16, u16)> {
        let mut positions = (0..self.rows()).flat_map(|row| {
            (0..self.cols()).filter_map(move |col| {
                let cell = self.cell(row, col);
                (cell.c == marker && !cell.flags.contains(Flags::HIDDEN))
                    .then_some((row + 1, col + 1))
            })
        });
        let first = positions.next()?;
        positions.next().is_none().then_some(first)
    }

    pub fn click_marker(&mut self, marker: char) -> Result<()> {
        self.wait_for(Duration::from_secs(60), |term| {
            term.marker_position(marker).is_some()
        })
        .with_context(|| format!("wait for one {marker:?} marker"))?;
        let (row, col) = self.marker_position(marker).context("missing marker")?;
        self.mouse("click", row, col)
    }

    pub fn mouse(&mut self, op: &str, row: u16, col: u16) -> Result<()> {
        ensure!(
            (1..=self.rows()).contains(&row) && (1..=self.cols()).contains(&col),
            "mouse coordinate is outside the viewport"
        );
        self.pump_for(Duration::ZERO)?;
        let mode = *self.screen.term.mode();
        ensure!(
            mode.intersects(TermMode::MOUSE_MODE),
            "mouse reporting is disabled"
        );
        let button = match op {
            "click" | "press" | "release" => 0,
            "drag" => 32,
            "move" => 35,
            "wheel-up" => 64,
            _ => 65,
        };
        self.send(&mouse_bytes(mode, button, row, col, op == "release")?)?;
        if op == "click" {
            self.send(&mouse_bytes(mode, button, row, col, true)?)?;
        }
        Ok(())
    }

    pub fn resize(&mut self, cols: u16, rows: u16) -> Result<()> {
        let size = Size::new(cols, rows)?
            .cell_pixels(self.screen.size.cell_width, self.screen.size.cell_height)?;
        self.pty.resize(size.pty())?;
        self.screen.term.resize(size);
        self.screen.size = size;
        Ok(())
    }
}

impl Drop for Terminal {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

fn key_bytes(key: &str, application: bool) -> Result<Vec<u8>> {
    if let Some(text) = key.strip_prefix('\0') {
        return Ok(text.as_bytes().to_vec());
    }
    if let Some(control) = key.strip_prefix("C-") {
        let bytes = control.as_bytes();
        ensure!(bytes.len() == 1, "invalid control key {key}");
        let c = bytes[0].to_ascii_uppercase();
        return match c {
            b'@'..=b'_' | b' ' => Ok(vec![c & 31]),
            b'?' => Ok(vec![127]),
            _ => bail!("invalid control key {key}"),
        };
    }
    // Shift+Meta arrows use the xterm modifier parameter (1 + Shift + Meta).
    if let Some((direction, modifier)) = key
        .strip_prefix("M-S-")
        .map(|key| (key, 4))
        .or_else(|| key.strip_prefix("S-").map(|key| (key, 2)))
    {
        let last = match direction {
            "Up" => 'A',
            "Down" => 'B',
            "Right" => 'C',
            "Left" => 'D',
            _ => bail!("invalid modified arrow {key}"),
        };
        return Ok(format!("\x1b[1;{modifier}{last}").into_bytes());
    }
    if let Some(meta) = key.strip_prefix("M-") {
        let mut out = vec![27];
        out.extend(key_bytes(meta, application)?);
        return Ok(out);
    }
    let mode = if application { 'O' } else { '[' };
    Ok(match key {
        "Up" | "Down" | "Right" | "Left" | "Home" | "End" => {
            let last = match key {
                "Up" => 'A',
                "Down" => 'B',
                "Right" => 'C',
                "Left" => 'D',
                "Home" => 'H',
                _ => 'F',
            };
            format!("\x1b{mode}{last}").into_bytes()
        }
        _ => match key {
            "Enter" => "\r",
            "Esc" => "\x1b",
            "Tab" => "\t",
            "BackTab" => "\x1b[Z",
            "Backspace" => "\x7f",
            "Delete" => "\x1b[3~",
            "Insert" => "\x1b[2~",
            "PageUp" => "\x1b[5~",
            "PageDown" => "\x1b[6~",
            "F1" => "\x1bOP",
            "F2" => "\x1bOQ",
            "F3" => "\x1bOR",
            "F4" => "\x1bOS",
            "F5" => "\x1b[15~",
            "F6" => "\x1b[17~",
            "F7" => "\x1b[18~",
            "F8" => "\x1b[19~",
            "F9" => "\x1b[20~",
            "F10" => "\x1b[21~",
            "F11" => "\x1b[23~",
            "F12" => "\x1b[24~",
            _ => key,
        }
        .as_bytes()
        .to_vec(),
    })
}

fn mouse_bytes(mode: TermMode, button: u8, row: u16, col: u16, release: bool) -> Result<Vec<u8>> {
    if mode.contains(TermMode::SGR_MOUSE) {
        let suffix = if release { 'm' } else { 'M' };
        return Ok(format!("\x1b[<{button};{col};{row}{suffix}").into_bytes());
    }
    let button = if release { 3 } else { button };
    let mut result = b"\x1b[M".to_vec();
    result.push(button + 32);
    for pos in [col, row] {
        if mode.contains(TermMode::UTF8_MOUSE) {
            let ch =
                char::from_u32(u32::from(pos) + 32).context("invalid UTF-8 mouse coordinate")?;
            result.extend(ch.encode_utf8(&mut [0; 4]).as_bytes());
        } else {
            result.push(u8::try_from(pos + 32).context("coordinate exceeds classic mouse range")?);
        }
    }
    Ok(result)
}

#[cfg(test)]
mod tests {
    use super::*;
    use alacritty_terminal::vte::ansi::Color;

    #[test]
    fn synchronized_frame_marker_survives_split_reads() {
        for offset in 0..FRAME_END.len() {
            let mut boundary = FrameBoundary::default();
            assert_eq!(boundary.advance(&FRAME_END[..offset]), None);
            assert_eq!(
                boundary.advance(&FRAME_END[offset..]),
                Some(FRAME_END.len() - offset)
            );
        }
        let mut boundary = FrameBoundary::default();
        assert_eq!(
            boundary.advance(b"\x1b[?2026h\x1b[?2026l\x1b[?2026l"),
            Some(16)
        );
    }

    #[test]
    fn terminal_queries_survive_split_reads() {
        let mut screen = Screen::new(Size::new(120, 40).unwrap(), Theme::Light);
        assert!(screen.process(b"\x1b[3;4H\x1b[").is_empty());
        assert_eq!(screen.process(b"6n"), ["\x1b[3;4R"]);
        assert!(screen.process(b"\x1b]11;").is_empty());
        let results = screen.process(b"?\x07\x1b]10;?\x1b\\\x1b[c\x1b[>c");
        assert!(results[0].starts_with("\x1b]11;rgb:ffff/ffff/ffff"));
        assert!(results[1].starts_with("\x1b]10;rgb:0000/0000/0000"));
        assert!(results[2].starts_with("\x1b[?"));
        assert!(results[3].starts_with("\x1b[>"));
    }

    #[test]
    fn terminal_lays_out_wide_cells_and_keeps_color_and_strike() {
        let mut screen = Screen::new(Size::new(120, 40).unwrap(), Theme::Dark);
        screen.process(b"A\x1b[?1049h\x1b[H\x1b[38;2;12;34;56;48;5;217;9m");
        screen.process("界e\u{301}🙂─".as_bytes());
        let row = &screen.term.grid()[Line(0)];
        assert_eq!(row[Column(0)].c, '界');
        assert!(row[Column(1)].flags.contains(Flags::WIDE_CHAR_SPACER));
        assert_eq!(row[Column(2)].zerowidth(), Some(&['\u{301}'][..]));
        assert!(row[Column(4)].flags.contains(Flags::WIDE_CHAR_SPACER));
        assert_eq!(row[Column(5)].c, '─');
        assert_eq!(
            row[Column(0)].fg,
            Color::Spec(Rgb {
                r: 12,
                g: 34,
                b: 56
            })
        );
        assert_eq!(row[Column(0)].bg, Color::Indexed(217));
        assert!(row[Column(0)].flags.contains(Flags::STRIKEOUT));
        screen.process(b"\x1b[?1049l");
        assert_eq!(screen.term.grid()[Line(0)][Column(0)].c, 'A');
    }

    #[test]
    fn encodes_keys_and_mouse_modes() {
        assert_eq!(key_bytes("Up", true).unwrap(), b"\x1bOA");
        assert_eq!(key_bytes("C-x", false).unwrap(), b"\x18");
        assert_eq!(key_bytes("M-x", false).unwrap(), b"\x1bx");
        assert_eq!(key_bytes("M-S-Down", false).unwrap(), b"\x1b[1;4B");
        assert_eq!(key_bytes("\0Enter", false).unwrap(), b"Enter");
        assert_eq!(
            mouse_bytes(TermMode::SGR_MOUSE, 0, 3, 5, true).unwrap(),
            b"\x1b[<0;5;3m"
        );
    }
}
