//! One tty reader for keys, pointer events, paste, and color reports.

use crossterm::event::{Event, MouseEvent};
use std::{collections::VecDeque, io};
use vis_tui_theme::system::Report;

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum InputEvent {
    Terminal(Event),
    Wheel(MouseEvent, i32),
    Scheme(Report),
    Width(super::width::Report),
    Window(u8, crate::media::terminal_image::Pixels),
}

#[cfg(unix)]
mod unix {
    use super::*;
    use crossterm::event::{
        KeyCode, KeyEvent, KeyEventKind, KeyModifiers, MouseButton, MouseEventKind,
    };
    use std::{fs::File, io::Read, os::unix::net::UnixStream, thread, time::Duration};
    use tokio::{
        signal::unix::{Signal, SignalKind, signal},
        sync::mpsc,
        time::sleep,
    };
    use vis_tui_theme::system;

    const ESCAPE_WAIT: Duration = Duration::from_millis(28);
    const PASTE_START: &[u8] = b"\x1b[200~";
    const PASTE_END: &[u8] = b"\x1b[201~";
    // Do not keep an unbounded allocation if a terminal drops the end of paste.
    const PASTE_LIMIT: usize = 8 * 1024 * 1024;
    const SEQUENCE_LIMIT: usize = 4096;

    pub struct Input {
        bytes: mpsc::Receiver<io::Result<Vec<u8>>>,
        stop: Option<UnixStream>,
        worker: Option<thread::JoinHandle<()>>,
        resize: Signal,
        decoder: Decoder,
        pending: VecDeque<InputEvent>,
        failed: Option<io::Error>,
    }

    impl Input {
        pub fn new() -> io::Result<Self> {
            use rustix::fs::{Mode, OFlags, open};
            let file = File::from(open(
                "/dev/tty",
                OFlags::RDONLY | OFlags::NONBLOCK | OFlags::CLOEXEC,
                Mode::empty(),
            )?);
            let resize = signal(SignalKind::window_change())?;
            let (send, bytes) = mpsc::channel(16);
            let (stop, closed) = UnixStream::pair()?;
            let worker = thread::Builder::new()
                .name("vis-tty".into())
                .spawn(move || read(file, &send, &closed))?;
            Ok(Self {
                bytes,
                stop: Some(stop),
                worker: Some(worker),
                resize,
                decoder: Decoder::default(),
                pending: VecDeque::new(),
                failed: None,
            })
        }

        pub fn width_reports(&mut self, enabled: bool) {
            self.decoder.width_reports = enabled;
        }

        pub fn prepend(&mut self, mut events: VecDeque<InputEvent>) {
            events.append(&mut self.pending);
            self.pending = events;
        }

        /// True when a key or a paste can be read now without a wait. The caller can then
        /// read it before it paints, so one frame shows a burst of typed keys. Terminal
        /// reports and pointer events do not hold back a frame.
        pub fn ready(&mut self) -> bool {
            let typed = |event: Option<&InputEvent>| {
                matches!(
                    event,
                    Some(InputEvent::Terminal(Event::Key(_) | Event::Paste(_)))
                )
            };
            if !self.pending.is_empty() {
                return typed(self.pending.front());
            }
            while self.failed.is_none() {
                match self.bytes.try_recv() {
                    Ok(Ok(bytes)) => self.decoder.bytes.extend(bytes),
                    Ok(Err(error)) => self.failed = Some(error),
                    Err(_) => break,
                }
            }
            self.decoder.parse(false);
            typed(self.decoder.output.front())
        }

        pub async fn next(&mut self) -> io::Result<Option<InputEvent>> {
            if let Some(event) = self.pending.pop_front() {
                return Ok(Some(event));
            }
            if let Some(error) = self.failed.take() {
                return Err(error);
            }
            loop {
                self.decoder.parse(false);
                if let Some(event) = coalesce_wheel(&mut self.decoder.output) {
                    return Ok(Some(event));
                }
                let escaping = self.decoder.bytes.as_slice() == b"\x1b";
                tokio::select! {
                    _ = self.resize.recv() => {
                        let (w,h) = crossterm::terminal::size()?;
                        return Ok(Some(InputEvent::Terminal(Event::Resize(w,h))));
                    }
                    _ = sleep(ESCAPE_WAIT), if escaping => self.decoder.parse(true),
                    received = self.bytes.recv() => match received {
                        Some(Ok(bytes)) => self.decoder.bytes.extend(bytes),
                        Some(Err(error)) => return Err(error),
                        None => return Ok(None),
                    },
                }
            }
        }
    }

    fn wheel_step(kind: MouseEventKind) -> Option<(bool, i32)> {
        Some(match kind {
            MouseEventKind::ScrollUp => (true, -1),
            MouseEventKind::ScrollDown => (true, 1),
            MouseEventKind::ScrollLeft => (false, -1),
            MouseEventKind::ScrollRight => (false, 1),
            _ => return None,
        })
    }

    /// Keep a queued wheel burst on one axis, with one set of modifiers.
    /// A balanced burst emits no event. All surviving steps use the last point.
    fn coalesce_wheel(events: &mut VecDeque<InputEvent>) -> Option<InputEvent> {
        loop {
            let first = events.pop_front()?;
            let InputEvent::Terminal(Event::Mouse(mut latest)) = first else {
                return Some(first);
            };
            let Some((vertical, mut steps)) = wheel_step(latest.kind) else {
                return Some(first);
            };
            while let Some(InputEvent::Terminal(Event::Mouse(next))) = events.front()
                && next.modifiers == latest.modifiers
                && let Some((axis, step)) = wheel_step(next.kind)
                && axis == vertical
            {
                latest = *next;
                steps += step;
                events.pop_front();
            }
            if steps != 0 {
                latest.kind = match (vertical, steps < 0) {
                    (true, true) => MouseEventKind::ScrollUp,
                    (true, false) => MouseEventKind::ScrollDown,
                    (false, true) => MouseEventKind::ScrollLeft,
                    (false, false) => MouseEventKind::ScrollRight,
                };
                return Some(InputEvent::Wheel(latest, steps.abs()));
            }
        }
    }

    impl Drop for Input {
        fn drop(&mut self) {
            self.stop.take();
            self.bytes.close();
            if let Some(worker) = self.worker.take() {
                let _ = worker.join();
            }
        }
    }

    #[cfg(target_vendor = "apple")]
    fn wait_readable(file: &File, closed: &UnixStream) -> io::Result<bool> {
        use nix::sys::select::{FD_SETSIZE, FdSet, select};
        use std::os::fd::{AsFd, AsRawFd};

        // Darwin poll reports POLLNVAL on /dev/tty, even when read works.
        // Use select on the controlling tty, not on redirected standard input.
        if [file.as_raw_fd(), closed.as_raw_fd()]
            .into_iter()
            .any(|fd| fd >= FD_SETSIZE as i32)
        {
            return Err(io::Error::other("TTY descriptor is too large for select"));
        }
        let mut fds = FdSet::new();
        fds.insert(file.as_fd());
        fds.insert(closed.as_fd());
        select(None, &mut fds, None, None, None).map_err(io::Error::from)?;
        Ok(!fds.contains(closed.as_fd()))
    }

    #[cfg(not(target_vendor = "apple"))]
    fn wait_readable(file: &File, closed: &UnixStream) -> io::Result<bool> {
        use rustix::event::{PollFd, PollFlags, poll};
        let mut fds = [
            PollFd::new(file, PollFlags::IN),
            PollFd::new(closed, PollFlags::IN),
        ];
        poll(&mut fds, None)?;
        if fds[0].revents().contains(PollFlags::NVAL) {
            return Err(rustix::io::Errno::BADF.into());
        }
        Ok(fds[1].revents().is_empty())
    }

    fn read(mut file: File, output: &mpsc::Sender<io::Result<Vec<u8>>>, closed: &UnixStream) {
        let mut bytes = [0; 4096];
        loop {
            // Closing the peer wakes the reader, even with no tty input.
            match wait_readable(&file, closed) {
                Ok(false) => break,
                Ok(true) => {}
                Err(error) if error.kind() == io::ErrorKind::Interrupted => continue,
                Err(error) => {
                    let _ = output.blocking_send(Err(error));
                    break;
                }
            }
            match file.read(&mut bytes) {
                Ok(0) => break,
                Ok(n) => {
                    if output.blocking_send(Ok(bytes[..n].to_vec())).is_err() {
                        break;
                    }
                }
                Err(e)
                    if matches!(
                        e.kind(),
                        io::ErrorKind::Interrupted | io::ErrorKind::WouldBlock
                    ) => {}
                Err(error) => {
                    let _ = output.blocking_send(Err(error));
                    break;
                }
            }
        }
    }

    #[derive(Default)]
    struct Decoder {
        bytes: Vec<u8>,
        output: VecDeque<InputEvent>,
        paste: bool,
        discard_paste: bool,
        width_reports: bool,
        mouse_button: Option<MouseButton>,
    }

    impl Decoder {
        fn parse(&mut self, flush_escape: bool) {
            let mut used = 0;
            while used < self.bytes.len() {
                let buf = &self.bytes[used..];
                let n = if self.paste {
                    if let Some(end) = buf.windows(PASTE_END.len()).position(|s| s == PASTE_END) {
                        if !self.discard_paste && end <= PASTE_LIMIT {
                            let text = String::from_utf8_lossy(&buf[..end]).into_owned();
                            self.output
                                .push_back(InputEvent::Terminal(Event::Paste(text)));
                        }
                        self.paste = false;
                        self.discard_paste = false;
                        end + PASTE_END.len()
                    } else if buf.len() > PASTE_LIMIT || self.discard_paste {
                        self.discard_paste = true;
                        buf.len().saturating_sub(PASTE_END.len() - 1)
                    } else {
                        0
                    }
                } else if buf.starts_with(PASTE_START) {
                    self.paste = true;
                    PASTE_START.len()
                } else {
                    let (n, event) = decode(
                        buf,
                        flush_escape,
                        self.width_reports,
                        &mut self.mouse_button,
                    );
                    if let Some(event) = event {
                        self.output.push_back(event);
                    }
                    n
                };
                if n == 0 {
                    break;
                }
                used += n;
            }
            self.bytes.drain(..used);
        }
    }

    fn decode(
        b: &[u8],
        flush_escape: bool,
        width_reports: bool,
        mouse: &mut Option<MouseButton>,
    ) -> (usize, Option<InputEvent>) {
        let event = |e| Some(InputEvent::Terminal(e));
        if b[0] != 0x1b {
            let (n, e) = character(b, KeyModifiers::NONE);
            return (n, e.and_then(event));
        }
        if b.len() == 1 {
            return if flush_escape {
                (1, event(key(KeyCode::Esc, KeyModifiers::NONE)))
            } else {
                (0, None)
            };
        }
        match b[1] {
            // The first Escape is a key. The second can start a key or a report.
            0x1b => (1, event(key(KeyCode::Esc, KeyModifiers::NONE))),
            b']' | b'P' | b'_' | b'^' | b'X' => {
                let end = b[2..].iter().enumerate().find_map(|(i, &v)| {
                    if v == 0x07 && b[1] == b']' {
                        Some(i + 3)
                    } else if v == 0x1b && b.get(i + 3) == Some(&b'\\') {
                        Some(i + 4)
                    } else {
                        None
                    }
                });
                let Some(end) = end else {
                    return (if b.len() > SEQUENCE_LIMIT { b.len() } else { 0 }, None);
                };
                let sequence = std::str::from_utf8(&b[..end]).unwrap_or_default();
                let report = system::terminal_report(sequence)
                    .map(InputEvent::Scheme)
                    .or_else(|| {
                        width_reports
                            .then(|| super::super::width::identity_report(sequence))
                            .flatten()
                            .map(InputEvent::Width)
                    });
                (end, report)
            }
            b'[' | b'O' => {
                let Some(end) = b[2..]
                    .iter()
                    .position(|v| (0x40..=0x7e).contains(v))
                    .map(|i| i + 2)
                else {
                    return (if b.len() > SEQUENCE_LIMIT { b.len() } else { 0 }, None);
                };
                let sequence = std::str::from_utf8(&b[..=end]).unwrap_or_default();
                let e = system::terminal_report(sequence)
                    .map(InputEvent::Scheme)
                    .or_else(|| window_report(sequence))
                    .or_else(|| {
                        width_reports
                            .then(|| super::super::width::width_report(sequence))
                            .flatten()
                            .map(InputEvent::Width)
                    })
                    .or_else(|| {
                        if sequence == "\x1bOM" {
                            // Konsole reports Shift+Enter as application keypad Enter.
                            event(key(KeyCode::Enter, KeyModifiers::SHIFT))
                        } else {
                            csi(&sequence[2..], mouse).and_then(event)
                        }
                    });
                (end + 1, e)
            }
            _ => {
                let (n, e) = character(&b[1..], KeyModifiers::ALT);
                if n == 0 {
                    (0, None)
                } else {
                    (n + 1, e.and_then(event))
                }
            }
        }
    }

    fn window_report(s: &str) -> Option<InputEvent> {
        use crate::media::terminal_image::Pixels;
        let mut fields = s.strip_prefix("\x1b[")?.strip_suffix('t')?.split(';');
        let kind = fields.next()?.parse().ok()?;
        let height = fields.next()?.parse::<i32>().ok()?;
        let width = fields.next()?.parse::<i32>().ok()?;
        (matches!(kind, 4 | 6 | 8) && width > 0 && height > 0 && fields.next().is_none()).then_some(
            InputEvent::Window(
                kind,
                Pixels {
                    width: width as u32,
                    height: height as u32,
                },
            ),
        )
    }

    fn character(b: &[u8], mods: KeyModifiers) -> (usize, Option<Event>) {
        let (code, mods) = match b[0] {
            0 => (KeyCode::Char(' '), mods | KeyModifiers::CONTROL),
            // The reference uses DEL for Backspace and keeps BS as C-h.
            127 => (KeyCode::Backspace, mods),
            9 => (KeyCode::Tab, mods),
            10 | 13 => (KeyCode::Enter, mods),
            27 => (KeyCode::Esc, mods),
            1..=26 => (
                KeyCode::Char(char::from(b'a' + b[0] - 1)),
                mods | KeyModifiers::CONTROL,
            ),
            28..=31 => (
                KeyCode::Char(char::from(b'\\' + b[0] - 28)),
                mods | KeyModifiers::CONTROL,
            ),
            byte if byte.is_ascii() => (KeyCode::Char(char::from(byte)), mods),
            byte => {
                let n = match byte {
                    0xc2..=0xdf => 2,
                    0xe0..=0xef => 3,
                    0xf0..=0xf4 => 4,
                    _ => return (1, None),
                };
                if b.len() < n {
                    return (0, None);
                }
                let Some(ch) = std::str::from_utf8(&b[..n])
                    .ok()
                    .and_then(|s| s.chars().next())
                else {
                    return (1, None);
                };
                return (n, Some(key(KeyCode::Char(ch), mods)));
            }
        };
        (1, Some(key(code, mods)))
    }

    fn key(code: KeyCode, mods: KeyModifiers) -> Event {
        Event::Key(KeyEvent::new(code, mods))
    }

    fn modifiers(value: u32) -> KeyModifiers {
        let bits = value.saturating_sub(1);
        let mut mods = KeyModifiers::NONE;
        mods.set(KeyModifiers::SHIFT, bits & 1 != 0);
        mods.set(KeyModifiers::ALT, bits & (2 | 32) != 0);
        mods.set(KeyModifiers::CONTROL, bits & 4 != 0);
        mods
    }

    fn number(s: &str) -> Option<u32> {
        s.split(':').next()?.parse().ok()
    }

    fn csi(sequence: &str, last_mouse: &mut Option<MouseButton>) -> Option<Event> {
        let (head, end) = sequence.split_at(sequence.len().checked_sub(1)?);
        if head.starts_with('<') && matches!(end, "M" | "m") {
            return mouse(head, end, last_mouse);
        }
        let mut parts = head.split(';');
        let first = parts.next().unwrap_or_default();
        let second = parts.next().unwrap_or_default();
        let mods = modifiers(number(second).unwrap_or(1));
        let code = match end {
            "A" => KeyCode::Up,
            "B" => KeyCode::Down,
            "C" => KeyCode::Right,
            "D" => KeyCode::Left,
            "H" => KeyCode::Home,
            "F" => KeyCode::End,
            "P" => KeyCode::F(1),
            "Q" => KeyCode::F(2),
            "R" => KeyCode::F(3),
            "S" => KeyCode::F(4),
            "Z" => return Some(key(KeyCode::BackTab, mods | KeyModifiers::SHIFT)),
            "~" => match number(first)? {
                1 | 7 => KeyCode::Home,
                2 => KeyCode::Insert,
                3 => KeyCode::Delete,
                4 | 8 => KeyCode::End,
                5 => KeyCode::PageUp,
                6 => KeyCode::PageDown,
                n @ (11..=15) => KeyCode::F((n - 10) as u8),
                n @ (17..=21) => KeyCode::F((n - 11) as u8),
                n @ (23..=24) => KeyCode::F((n - 12) as u8),
                27 => {
                    return extended_key(
                        parts.next()?.parse().ok()?,
                        None,
                        mods,
                        KeyEventKind::Press,
                    );
                }
                n => kitty_code(n)?,
            },
            "u" => {
                let kind = match second.split(':').nth(1) {
                    Some("2") => KeyEventKind::Repeat,
                    Some("3") => KeyEventKind::Release,
                    _ => KeyEventKind::Press,
                };
                let shifted = first.split(':').nth(1).and_then(|code| code.parse().ok());
                return extended_key(number(first)?, shifted, mods, kind);
            }
            // Win32 input mode: virtual key; scan code; unicode; key-down; flags; repeat.
            "_" => {
                let field = |s: Option<&str>| match s.unwrap_or_default() {
                    "" => Some(0),
                    digits => digits.parse::<u32>().ok(),
                };
                let vk = field(Some(first))?;
                let unicode = u16::try_from(field(parts.next())?).ok()?;
                let down = field(parts.next())? != 0;
                let flags = field(parts.next())?;
                return win32_key(vk, unicode, down, flags);
            }
            _ => return None,
        };
        Some(key(code, mods))
    }

    // The Win32 stream carries the typed Unicode value and the physical modifier flags.
    fn win32_key(vk: u32, unicode: u16, down: bool, flags: u32) -> Option<Event> {
        let event = |code, mods| extended_key(code, None, mods, KeyEventKind::Press);
        if !down {
            return if vk == 18 && unicode != 0 {
                event(unicode.into(), KeyModifiers::NONE)
            } else {
                None
            };
        }
        let ctrl_bits = flags & 0x0c;
        let alt_bits = flags & 0x03;
        let alt_gr = ctrl_bits != 0 && alt_bits != 0 && unicode > 32 && unicode != 127;
        let mut mods = KeyModifiers::NONE;
        mods.set(
            KeyModifiers::CONTROL,
            ctrl_bits == 0x0c || (ctrl_bits != 0 && !alt_gr),
        );
        mods.set(
            KeyModifiers::ALT,
            alt_bits == 0x03 || (alt_bits != 0 && !alt_gr),
        );
        let shift = flags & 0x10 != 0;
        mods.set(KeyModifiers::SHIFT, shift);
        let code = match vk {
            8 | 9 | 13 | 27 => return event(vk, mods),
            33 => KeyCode::PageUp,
            34 => KeyCode::PageDown,
            35 => KeyCode::End,
            36 => KeyCode::Home,
            37 => KeyCode::Left,
            38 => KeyCode::Up,
            39 => KeyCode::Right,
            40 => KeyCode::Down,
            45 => KeyCode::Insert,
            46 => KeyCode::Delete,
            n @ 112..=130 => KeyCode::F((n - 111) as u8),
            _ => {
                let ctrl = mods.contains(KeyModifiers::CONTROL);
                let alt = mods.contains(KeyModifiers::ALT);
                if alt && !ctrl && (96..=105).contains(&vk) {
                    return None;
                }
                let mut ch = if unicode != 0 && !(ctrl && vk == 32) {
                    u32::from(unicode)
                } else if (ctrl || alt) && matches!(vk, 32 | 48..=57 | 65..=90) {
                    u32::from((vk as u8).to_ascii_lowercase())
                } else {
                    return None;
                };
                if ctrl {
                    ch = match ch {
                        64..=126 => ch & 31,
                        32 => 0,
                        47 => 31,
                        63 => 127,
                        50..=56 => [0, 27, 28, 29, 30, 31, 127][(ch - 50) as usize],
                        _ => ch,
                    };
                }
                let legacy = mods & KeyModifiers::ALT;
                if let Ok(byte) = u8::try_from(ch)
                    && byte.is_ascii()
                {
                    return character(&[byte], legacy).1;
                }
                return Some(key(kitty_code(ch)?, legacy));
            }
        };
        Some(key(code, mods))
    }

    fn extended_key(
        code: u32,
        shifted: Option<u32>,
        mut mods: KeyModifiers,
        kind: KeyEventKind,
    ) -> Option<Event> {
        let shift = mods.contains(KeyModifiers::SHIFT);
        let code = match kitty_code(code)? {
            KeyCode::Tab if shift => KeyCode::BackTab,
            KeyCode::Char(mut ch) => {
                let shifted = shifted.and_then(kitty_code).and_then(|code| match code {
                    KeyCode::Char(ch) => Some(ch),
                    _ => None,
                });
                let mut upper = ch.to_uppercase();
                let single = upper
                    .next()
                    .filter(|_| upper.next().is_none() && ch.is_lowercase());
                if shift && let Some(value) = shifted.or(single) {
                    mods.remove(KeyModifiers::SHIFT);
                    ch = value;
                }
                if mods.contains(KeyModifiers::CONTROL) && !mods.contains(KeyModifiers::SHIFT) {
                    let legacy = match ch {
                        '[' => Some(KeyCode::Esc),
                        'i' => Some(KeyCode::Tab),
                        'j' | 'm' => Some(KeyCode::Enter),
                        _ => None,
                    };
                    if let Some(code) = legacy {
                        mods.remove(KeyModifiers::CONTROL);
                        return Some(Event::Key(KeyEvent::new_with_kind(code, mods, kind)));
                    }
                }
                KeyCode::Char(ch)
            }
            code => code,
        };
        Some(Event::Key(KeyEvent::new_with_kind(code, mods, kind)))
    }

    fn kitty_code(n: u32) -> Option<KeyCode> {
        Some(match n {
            27 => KeyCode::Esc,
            13 => KeyCode::Enter,
            9 => KeyCode::Tab,
            8 | 127 => KeyCode::Backspace,
            57348 => KeyCode::Insert,
            57349 => KeyCode::Delete,
            57350 => KeyCode::Left,
            57351 => KeyCode::Right,
            57352 => KeyCode::Up,
            57353 => KeyCode::Down,
            57354 => KeyCode::PageUp,
            57355 => KeyCode::PageDown,
            57356 => KeyCode::Home,
            57357 => KeyCode::End,
            n @ 57364..=57398 => KeyCode::F((n - 57363) as u8),
            n @ 57399..=57413 => {
                KeyCode::Char(char::from(b"0123456789./*-+"[(n - 57399) as usize]))
            }
            57414 => KeyCode::Enter,
            57415 => KeyCode::Char('='),
            57416 => KeyCode::Char(','),
            n @ 57417..=57426 => [
                KeyCode::Left,
                KeyCode::Right,
                KeyCode::Up,
                KeyCode::Down,
                KeyCode::PageUp,
                KeyCode::PageDown,
                KeyCode::Home,
                KeyCode::End,
                KeyCode::Insert,
                KeyCode::Delete,
            ][(n - 57417) as usize],
            n if (32..57344).contains(&n) || n > 63743 => {
                KeyCode::Char(char::from_u32(n).filter(|ch| !ch.is_control())?)
            }
            _ => return None,
        })
    }

    fn mouse(head: &str, end: &str, last: &mut Option<MouseButton>) -> Option<Event> {
        let mut parts = head[1..].split(';');
        let bits: u16 = parts.next()?.parse().ok()?;
        let col: u16 = parts.next()?.parse().ok()?;
        let row: u16 = parts.next()?.parse().ok()?;
        let button = match bits & 3 {
            0 => Some(MouseButton::Left),
            1 => Some(MouseButton::Middle),
            2 => Some(MouseButton::Right),
            _ => None,
        };
        let kind = if bits & 64 != 0 {
            [
                MouseEventKind::ScrollUp,
                MouseEventKind::ScrollDown,
                MouseEventKind::ScrollLeft,
                MouseEventKind::ScrollRight,
            ][usize::from(bits & 3)]
        } else if end == "m" {
            MouseEventKind::Up(last.take().or(button)?)
        } else if bits & 32 != 0 {
            button.map_or(MouseEventKind::Moved, MouseEventKind::Drag)
        } else {
            *last = button;
            MouseEventKind::Down(button?)
        };
        let mut modifiers = KeyModifiers::NONE;
        if bits & 4 != 0 {
            modifiers |= KeyModifiers::SHIFT;
        }
        if bits & 8 != 0 {
            modifiers |= KeyModifiers::ALT;
        }
        if bits & 16 != 0 {
            modifiers |= KeyModifiers::CONTROL;
        }
        Some(Event::Mouse(MouseEvent {
            kind,
            column: col.saturating_sub(1),
            row: row.saturating_sub(1),
            modifiers,
        }))
    }

    #[cfg(test)]
    mod tests {
        use super::*;
        use vis_tui_theme::Scheme;

        #[test]
        fn interleaves_theme_reports_mouse_and_text_without_losing_partial_input() {
            let mut d = Decoder::default();
            for b in [
                b"a\x1b]11;rgb:f/f".as_slice(),
                b"/f\x1b",
                b"\\\x1b[?997;1n\x1b[<64;5;4M",
                "中".as_bytes(),
            ] {
                d.bytes.extend(b);
                d.parse(false);
            }
            assert_eq!(
                d.output.into_iter().collect::<Vec<_>>(),
                [
                    InputEvent::Terminal(key(KeyCode::Char('a'), KeyModifiers::NONE)),
                    InputEvent::Scheme(Report::Background(Scheme::Light)),
                    InputEvent::Scheme(Report::Dsr(Scheme::Dark)),
                    InputEvent::Terminal(Event::Mouse(MouseEvent {
                        kind: MouseEventKind::ScrollUp,
                        column: 4,
                        row: 3,
                        modifiers: KeyModifiers::NONE
                    })),
                    InputEvent::Terminal(key(KeyCode::Char('中'), KeyModifiers::NONE)),
                ]
            );
        }

        #[test]
        fn escape_before_a_terminal_report_does_not_type_the_report() {
            let mut d = Decoder::default();
            for b in [b"\x1b\x1b".as_slice(), b"]11;rgb:0000/0000/0000\x1b\\"] {
                d.bytes.extend(b);
                d.parse(false);
            }
            assert_eq!(
                d.output.into_iter().collect::<Vec<_>>(),
                [
                    InputEvent::Terminal(key(KeyCode::Esc, KeyModifiers::NONE)),
                    InputEvent::Scheme(Report::Background(Scheme::Dark)),
                ]
            );
        }

        #[test]
        fn raw_ctrl_h_is_distinct_from_backspace() {
            let mut d = Decoder::default();
            d.bytes.extend(b"\x08\x7f");
            d.parse(false);
            let events = [
                key(KeyCode::Char('h'), KeyModifiers::CONTROL),
                key(KeyCode::Backspace, KeyModifiers::NONE),
            ];
            assert_eq!(
                d.output.into_iter().collect::<Vec<_>>(),
                events.map(InputEvent::Terminal)
            );
        }

        #[test]
        fn decodes_shifted_csi_u_and_win32_altgr_as_the_reference() {
            let mut d = Decoder::default();
            d.bytes.extend(b"\x1b[122:90;2u\x1b[46:62;4u\x1b[9;2u\x1b[57414;2u\x1b[65;30;261;1;9;1_\x1b[88;45;24;1;8;1_\x1b[38;72;0;1;16;1_\x1b[88;45;24;0;8;1_");
            d.parse(false);
            let events = [
                key(KeyCode::Char('Z'), KeyModifiers::NONE),
                key(KeyCode::Char('>'), KeyModifiers::ALT),
                key(KeyCode::BackTab, KeyModifiers::SHIFT),
                key(KeyCode::Enter, KeyModifiers::SHIFT),
                key(KeyCode::Char('ą'), KeyModifiers::NONE),
                key(KeyCode::Char('x'), KeyModifiers::CONTROL),
                key(KeyCode::Up, KeyModifiers::SHIFT),
            ];
            assert_eq!(
                d.output.into_iter().collect::<Vec<_>>(),
                events.map(InputEvent::Terminal)
            );
        }

        #[test]
        fn paste_is_not_a_source_of_theme_reports_or_keys() {
            let mut d = Decoder::default();
            d.bytes.extend(b"\x1b[200~a\x1b[?997;1n\x1b[20");
            d.parse(false);
            assert!(d.output.is_empty());
            d.bytes.extend(b"1~\x1b");
            d.parse(false);
            assert_eq!(
                d.output.pop_front(),
                Some(InputEvent::Terminal(Event::Paste("a\x1b[?997;1n".into())))
            );
            assert!(d.output.is_empty());
            d.parse(true);
            assert_eq!(
                d.output.pop_front(),
                Some(InputEvent::Terminal(key(KeyCode::Esc, KeyModifiers::NONE)))
            );
        }
    }
}

#[cfg(unix)]
pub use unix::Input;

#[cfg(not(unix))]
pub struct Input(crossterm::event::EventStream, VecDeque<InputEvent>);

#[cfg(not(unix))]
impl Input {
    pub fn new() -> io::Result<Self> {
        Ok(Self(crossterm::event::EventStream::new(), VecDeque::new()))
    }
    pub fn width_reports(&mut self, _enabled: bool) {}
    pub fn ready(&mut self) -> bool {
        matches!(
            self.1.front(),
            Some(InputEvent::Terminal(Event::Key(_) | Event::Paste(_)))
        )
    }
    pub fn prepend(&mut self, mut queued: VecDeque<InputEvent>) {
        queued.append(&mut self.1);
        self.1 = queued;
    }
    pub async fn next(&mut self) -> io::Result<Option<InputEvent>> {
        use futures::StreamExt;
        if let Some(event) = self.1.pop_front() {
            return Ok(Some(event));
        }
        self.0
            .next()
            .await
            .transpose()
            .map(|event| event.map(InputEvent::Terminal))
    }
}
