//! Frame statistics for a raw PTY capture.
//!
//! A frame is the bytes between `ESC[?2026h` and `ESC[?2026l` (synchronized
//! update). The report finds the terminal writes that can show a partial or
//! blank screen: screen clears, cell text outside a frame, and frames that
//! change nothing.

use anyhow::{Context, Result, ensure};
use serde::Serialize;
use std::{fs, path::Path};

const BEGIN: &[u8] = b"\x1b[?2026h";
const END: &[u8] = b"\x1b[?2026l";

#[derive(Debug, Default, PartialEq, Eq, Serialize)]
pub struct Report {
    /// All bytes in the capture.
    pub bytes: usize,
    /// Synchronized-update frames.
    pub frames: usize,
    /// Bytes inside frames.
    pub frame_bytes: usize,
    /// The largest frame.
    pub max_frame: usize,
    /// The median frame size.
    pub median_frame: usize,
    /// Frames with no cell text, no erase, and no cursor change.
    pub empty_frames: usize,
    /// `ESC[2J` or `ESC[3J` after the first frame.
    pub clears: usize,
    /// Frames that write at least 90% of the screen cells.
    pub full_repaints: usize,
    /// Cell text outside a frame after the first frame. Text there can show a partial screen.
    pub unsynced_text: usize,
    /// Screen clears outside a frame after the first frame. They show a blank screen.
    pub unsynced_clears: usize,
    /// A frame that starts and does not end.
    pub open_frame: bool,
    /// `ESC[?25l` count.
    pub cursor_hides: usize,
    /// `ESC[?25h` count.
    pub cursor_shows: usize,
}

#[derive(Debug, Default, Clone, Copy, PartialEq, Eq)]
struct Cursor {
    visible: bool,
    at: Option<(u32, u32)>,
}

#[derive(Debug, Default)]
struct Scan {
    text: usize,
    erase: bool,
    clears: usize,
    hides: usize,
    shows: usize,
}

/// Read the escape sequence at `i`. Return its length and the CSI body when it is a CSI.
fn sequence(bytes: &[u8], i: usize) -> (usize, Option<&[u8]>) {
    let Some(&kind) = bytes.get(i + 1) else {
        return (1, None);
    };
    let rest = bytes.get(i + 2..).unwrap_or_default();
    match kind {
        b'[' => {
            let end = rest.iter().position(|b| (0x40..=0x7e).contains(b));
            match end {
                Some(n) => (n + 3, rest.get(..=n)),
                None => (bytes.len() - i, None),
            }
        }
        // OSC, DCS, APC, PM and SOS end with BEL (OSC only) or ST.
        b']' | b'P' | b'_' | b'^' | b'X' => {
            let mut n = 0;
            while n < rest.len() {
                if kind == b']' && rest.get(n) == Some(&0x07) {
                    return (n + 3, None);
                }
                if rest.get(n) == Some(&0x1b) && rest.get(n + 1) == Some(&b'\\') {
                    return (n + 4, None);
                }
                n += 1;
            }
            (bytes.len() - i, None)
        }
        b'(' | b')' | b'*' | b'+' | b'#' | b'%' => (3, None),
        _ => (2, None),
    }
}

fn scan(bytes: &[u8], cursor: &mut Cursor) -> Scan {
    let mut out = Scan::default();
    let mut i = 0;
    while let Some(&byte) = bytes.get(i) {
        if byte == 0x1b {
            let (len, csi) = sequence(bytes, i);
            if let Some(body) = csi {
                match body {
                    b"?25l" => {
                        out.hides += 1;
                        cursor.visible = false;
                    }
                    b"?25h" => {
                        out.shows += 1;
                        cursor.visible = true;
                    }
                    b"2J" | b"3J" => {
                        out.clears += 1;
                        out.erase = true;
                    }
                    _ => {
                        let (params, last) = body.split_at(body.len().saturating_sub(1));
                        match last {
                            b"H" | b"f" => {
                                let text = String::from_utf8_lossy(params);
                                let mut parts = text.split(';').map(|p| p.parse().unwrap_or(1));
                                let row = parts.next().unwrap_or(1);
                                let col = parts.next().unwrap_or(1);
                                cursor.at = Some((row, col));
                            }
                            b"J" | b"K" | b"X" | b"L" | b"M" | b"P" | b"@" | b"S" | b"T" => {
                                out.erase = true;
                                cursor.at = None;
                            }
                            _ => {}
                        }
                    }
                }
            }
            i += len;
        } else if byte < 0x20 || byte == 0x7f {
            if byte == b'\r' || byte == b'\n' || byte == 0x08 {
                cursor.at = None;
            }
            i += 1;
        } else {
            // Count a UTF-8 lead byte as one character. A continuation byte is not counted.
            if byte & 0xc0 != 0x80 {
                out.text += 1;
                cursor.at = None;
            }
            i += 1;
        }
    }
    out
}

fn find(haystack: &[u8], needle: &[u8], from: usize) -> Option<usize> {
    haystack
        .get(from..)?
        .windows(needle.len())
        .position(|w| w == needle)
        .map(|p| p + from)
}

/// Make a report. `cells` is the screen size (columns times rows) for the full repaint count.
pub fn analyze(bytes: &[u8], cells: usize) -> Report {
    let mut report = Report {
        bytes: bytes.len(),
        ..Report::default()
    };
    let mut cursor = Cursor::default();
    let mut sizes = Vec::new();
    let mut at = 0;
    let mut first = true;
    loop {
        let begin = find(bytes, BEGIN, at);
        let gap = bytes
            .get(at..begin.unwrap_or(bytes.len()))
            .unwrap_or_default();
        let outside = scan(gap, &mut cursor);
        report.cursor_hides += outside.hides;
        report.cursor_shows += outside.shows;
        if !first {
            report.unsynced_text += outside.text;
            report.unsynced_clears += outside.clears;
            report.clears += outside.clears;
        }
        let Some(begin) = begin else { break };
        let start = begin + BEGIN.len();
        let Some(end) = find(bytes, END, start) else {
            report.open_frame = true;
            break;
        };
        let body = bytes.get(start..end).unwrap_or_default();
        let before = cursor;
        let inside = scan(body, &mut cursor);
        report.cursor_hides += inside.hides;
        report.cursor_shows += inside.shows;
        if !first {
            report.clears += inside.clears;
        }
        if inside.text == 0 && !inside.erase && before == cursor {
            report.empty_frames += 1;
        }
        if cells > 0 && inside.text * 10 >= cells * 9 {
            report.full_repaints += 1;
        }
        sizes.push(body.len());
        first = false;
        at = end + END.len();
    }
    report.frames = sizes.len();
    report.frame_bytes = sizes.iter().sum();
    report.max_frame = sizes.iter().copied().max().unwrap_or(0);
    sizes.sort_unstable();
    report.median_frame = sizes.get(sizes.len() / 2).copied().unwrap_or(0);
    report
}

/// The size of each frame in bytes and cell text, in order.
pub fn list(bytes: &[u8]) -> Vec<(usize, usize)> {
    let mut cursor = Cursor::default();
    let mut out = Vec::new();
    let mut at = 0;
    while let Some(begin) = find(bytes, BEGIN, at) {
        let start = begin + BEGIN.len();
        let Some(end) = find(bytes, END, start) else {
            break;
        };
        let body = bytes.get(start..end).unwrap_or_default();
        out.push((body.len(), scan(body, &mut cursor).text));
        at = end + END.len();
    }
    out
}

/// How `command` judges a report.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Check {
    /// Print the report only.
    None,
    /// Fail on a frame that can show a blank, partial or unchanged screen.
    Steady,
    /// As `Steady`, but allow screen clears inside frames, as a resize needs.
    Resize,
}

/// The problems that `check` finds in a report.
pub fn problems(report: &Report, check: Check) -> Vec<String> {
    let mut out = Vec::new();
    if check == Check::None {
        return out;
    }
    if report.frames == 0 {
        out.push("no synchronized frame".to_owned());
    }
    if report.open_frame {
        out.push("a frame does not end".to_owned());
    }
    if report.empty_frames > 0 {
        out.push(format!("{} frames change nothing", report.empty_frames));
    }
    if report.unsynced_text > 0 {
        out.push(format!(
            "{} cells written outside a frame",
            report.unsynced_text
        ));
    }
    if report.unsynced_clears > 0 {
        out.push(format!("{} clears outside a frame", report.unsynced_clears));
    }
    if check == Check::Steady && report.clears > 0 {
        out.push(format!(
            "{} screen clears after the first frame",
            report.clears
        ));
    }
    out
}

pub fn command(path: &Path, cells: usize, frames: bool, check: Check) -> Result<()> {
    let bytes = fs::read(path).with_context(|| format!("read {}", path.display()))?;
    ensure!(!bytes.is_empty(), "{} is empty", path.display());
    if frames {
        for (n, (size, text)) in list(&bytes).into_iter().enumerate() {
            println!("{n}\t{size}\t{text}");
        }
    }
    let report = analyze(&bytes, cells);
    println!("{}", serde_json::to_string(&report)?);
    let problems = problems(&report, check);
    ensure!(problems.is_empty(), "{}", problems.join("; "));
    Ok(())
}

/// Print each frame that changes the visible text.
pub fn screens(path: &Path, cols: u16, rows: u16) -> Result<()> {
    let bytes = fs::read(path).with_context(|| format!("read {}", path.display()))?;
    let mut last = String::new();
    for (n, screen) in crate::terminal::frame_screens(&bytes, cols, rows)?
        .into_iter()
        .enumerate()
    {
        if screen != last {
            println!("=== frame {n}");
            print!("{screen}");
            last = screen;
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn frame(body: &str) -> String {
        format!("\x1b[?2026h{body}\x1b[?2026l")
    }

    #[test]
    fn counts_frames_text_and_cursor_churn() {
        let raw = format!(
            "\x1b[?1049h{}{}{}",
            frame("\x1b[?25l\x1b[1;1Hab\x1b[?25h\x1b[3;3H"),
            frame("\x1b[?25l\x1b[0m\x1b[?25h\x1b[3;3H"),
            frame("\x1b[?25l\x1b[2;1H界\x1b[?25h\x1b[3;3H"),
        );
        let report = analyze(raw.as_bytes(), 0);
        assert_eq!(report.frames, 3);
        assert_eq!(report.empty_frames, 1);
        assert_eq!(report.cursor_hides, 3);
        assert_eq!(report.cursor_shows, 3);
        assert_eq!(report.clears, 0);
        assert_eq!(report.unsynced_text, 0);
        assert_eq!(list(raw.as_bytes())[2].1, 1);
    }

    #[test]
    fn flags_clears_unsynced_text_and_full_repaints() {
        let raw = format!(
            "{}{}x{}",
            frame("\x1b[2Jabcd"),
            frame("\x1b[2Jabcd"),
            frame("\x1b[1;1Hab"),
        );
        let report = analyze(raw.as_bytes(), 4);
        // The first frame may clear the new screen.
        assert_eq!(report.clears, 1);
        assert_eq!(report.unsynced_clears, 0);
        assert_eq!(report.unsynced_text, 1);
        assert_eq!(report.full_repaints, 2);
        assert_eq!(report.empty_frames, 0);
        assert_eq!(
            problems(&report, Check::Steady),
            [
                "1 cells written outside a frame",
                "1 screen clears after the first frame"
            ]
        );
        assert_eq!(
            problems(&report, Check::Resize),
            ["1 cells written outside a frame"]
        );
        assert!(problems(&report, Check::None).is_empty());
    }

    #[test]
    fn skips_string_payloads_and_reports_an_open_frame() {
        let raw = format!(
            "{}\x1b[?2026h\x1b_Gq=2;AAAA\x1b\\",
            frame("\x1b]11;?\x07\x1b[1;1Hz")
        );
        let report = analyze(raw.as_bytes(), 0);
        assert_eq!(report.frames, 1);
        assert!(report.open_frame);
        assert_eq!(report.unsynced_text, 0);
        assert_eq!(list(raw.as_bytes()), [(14, 1)]);
    }
}
