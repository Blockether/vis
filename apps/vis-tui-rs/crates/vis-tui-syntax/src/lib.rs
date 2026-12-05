//! Syntax colors for code fences and Python tool calls.
//!
//! The output uses the same SGR sequences as the Java highlighters. The
//! terminal paints these codes with its active theme, not with ANSI defaults.

use std::borrow::Cow;
use std::ops::Range;

mod clojure;
mod python;
mod unicode;

pub mod cache;
pub mod raster;

pub use python::{PythonKind, PythonToken, python_tokens};

const KEYWORD: u8 = 36;
const STRING: u8 = 31;
const ESCAPE: u8 = 35;
const NUMBER: u8 = 34;
const CONSTANT: u8 = 35;
const COMMENT: u8 = 90;
const FUNCTION: u8 = 33;
const TYPE: u8 = 32;
const PROPERTY: u8 = 35;

#[derive(Clone, Copy, PartialEq, Eq)]
enum Language {
    Clojure,
    Python,
}

fn language(name: &str) -> Option<Language> {
    // Clojure's `name` takes the last part of a keyword, but leaves strings whole.
    if ["py", "python", "python3"]
        .iter()
        .any(|id| name.eq_ignore_ascii_case(id))
    {
        Some(Language::Python)
    } else if ["clojure", "clj", "cljs", "cljc", "edn"]
        .iter()
        .any(|id| name.eq_ignore_ascii_case(id))
    {
        Some(Language::Clojure)
    } else {
        None
    }
}

/// The UTF-16 range and SGR foreground code of a colored run. A run never
/// crosses a CR or LF. Plain spans are the gaps between runs.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PaintSpan {
    pub range: Range<usize>,
    pub sgr: u8,
}

/// Return the colored runs before a theme maps SGR codes to colors.
/// Unknown languages and precolored source have no syntax runs.
pub fn paint_spans(source: &str, name: &str) -> Vec<PaintSpan> {
    let Some(lang) = language(name) else {
        return Vec::new();
    };
    if source.is_empty() || source.contains('\x1b') {
        return Vec::new();
    }
    spans(&Units::new(source), lang)
}

/// Insert syntax SGR without changing plain text. Unknown languages and
/// source that already contains ESC stay unchanged.
///
/// For the Java behavior on a surrogate pair split by an SGR, use
/// [`highlight_utf16`]. This UTF-8 API replaces each lone surrogate with U+FFFD.
pub fn highlight<'a>(source: &'a str, name: &str) -> Cow<'a, str> {
    let Some(lang) = language(name) else {
        return Cow::Borrowed(source);
    };
    if source.is_empty() || source.contains('\x1b') {
        return Cow::Borrowed(source);
    }
    let units = Units::new(source);
    let paints = spans(&units, lang);
    if paints.is_empty() {
        return Cow::Borrowed(source);
    }
    if let Units::Ascii(_) = units {
        let mut out = String::with_capacity(source.len() + paints.len() * 5);
        emit(units.len(), &paints, lang, |part| match part {
            Part::Text(range) => out.push_str(&source[range]),
            Part::Control(control) => out.push_str(control),
        });
        Cow::Owned(out)
    } else {
        Cow::Owned(String::from_utf16_lossy(&render_wide(
            &units, &paints, lang,
        )))
    }
}

/// Insert the exact Java UTF-16 SGR output, even for an escaped surrogate pair.
pub fn highlight_utf16(source: &str, name: &str) -> Vec<u16> {
    let Some(lang) = language(name) else {
        return source.encode_utf16().collect();
    };
    if source.is_empty() || source.contains('\x1b') {
        return source.encode_utf16().collect();
    }
    let units = Units::new(source);
    render_wide(&units, &spans(&units, lang), lang)
}

fn render_wide(units: &Units<'_>, paints: &[PaintSpan], lang: Language) -> Vec<u16> {
    let mut out = Vec::with_capacity(units.len() + paints.len() * 5);
    emit(units.len(), paints, lang, |part| match part {
        Part::Text(range) => match units {
            Units::Ascii(ascii) => out.extend(ascii[range].iter().map(|&b| u16::from(b))),
            Units::Wide(wide) => out.extend_from_slice(&wide[range]),
        },
        Part::Control(control) => out.extend(control.bytes().map(u16::from)),
    });
    out
}

fn spans(units: &Units<'_>, lang: Language) -> Vec<PaintSpan> {
    match lang {
        Language::Clojure => clojure::spans(units),
        Language::Python => python::spans(units),
    }
}

fn push_span(out: &mut Vec<PaintSpan>, s: &Units<'_>, sgr: u8, mut a: usize, b: usize, join: bool) {
    if sgr == 0 {
        return;
    }
    while a < b {
        let mut end = a;
        while end < b && !line_break(s.at(end)) {
            end += 1
        }
        if a < end {
            if join
                && let Some(last) = out.last_mut()
                && last.sgr == sgr
                && last.range.end == a
            {
                last.range.end = end;
            } else {
                out.push(PaintSpan { range: a..end, sgr });
            }
        }
        a = end;
        while a < b && line_break(s.at(a)) {
            a += 1
        }
    }
}

enum Part {
    Text(Range<usize>),
    Control(&'static str),
}

fn emit(len: usize, paints: &[PaintSpan], lang: Language, mut write: impl FnMut(Part)) {
    const RESET: &str = "\x1b[0m";
    let mut pos = 0;
    for (i, span) in paints.iter().enumerate() {
        if span.range.start > pos {
            write(Part::Text(pos..span.range.start));
        }
        write(Part::Control(match span.sgr {
            31 => "\x1b[31m",
            32 => "\x1b[32m",
            33 => "\x1b[33m",
            34 => "\x1b[34m",
            35 => "\x1b[35m",
            36 => "\x1b[36m",
            90 => "\x1b[90m",
            _ => unreachable!("syntax SGR"),
        }));
        write(Part::Text(span.range.clone()));
        pos = span.range.end;
        if lang == Language::Clojure || paints.get(i + 1).is_none_or(|next| next.range.start != pos)
        {
            write(Part::Control(RESET));
        }
    }
    if pos < len {
        write(Part::Text(pos..len));
    }
}

// Java lexes in UTF-16. Keep that indexing, but do not allocate to widen ASCII.
enum Units<'a> {
    Ascii(&'a [u8]),
    Wide(Vec<u16>),
}

impl<'a> Units<'a> {
    fn new(source: &'a str) -> Self {
        if source.is_ascii() {
            Self::Ascii(source.as_bytes())
        } else {
            Self::Wide(source.encode_utf16().collect())
        }
    }

    fn len(&self) -> usize {
        match self {
            Self::Ascii(s) => s.len(),
            Self::Wide(s) => s.len(),
        }
    }

    #[inline]
    fn at(&self, i: usize) -> u32 {
        match self {
            Self::Ascii(s) => s.get(i).copied().map_or(0, u32::from),
            Self::Wide(s) => s.get(i).copied().map_or(0, u32::from),
        }
    }

    #[inline]
    fn byte(&self, i: usize) -> u8 {
        self.at(i).min(128) as u8
    }

    fn point(&self, i: usize) -> (u32, usize) {
        let a = self.at(i);
        if (0xd800..=0xdbff).contains(&a) {
            let b = self.at(i + 1);
            if (0xdc00..=0xdfff).contains(&b) {
                return (((a - 0xd800) << 10) + b - 0xdc00 + 0x10000, 2);
            }
        }
        (a, 1)
    }

    fn eq(&self, a: usize, b: usize, word: &str) -> bool {
        b - a == word.len() && self.starts(a, word)
    }

    fn starts(&self, a: usize, word: &str) -> bool {
        match self {
            Self::Ascii(s) => s.get(a..).is_some_and(|s| s.starts_with(word.as_bytes())),
            Self::Wide(s) => {
                s.len() >= a + word.len()
                    && s[a..a + word.len()]
                        .iter()
                        .copied()
                        .eq(word.bytes().map(u16::from))
            }
        }
    }

    fn ascii<'b>(&'b self, a: usize, b: usize, buf: &'b mut [u8]) -> Option<&'b str> {
        match self {
            Self::Ascii(s) => std::str::from_utf8(&s[a..b]).ok(),
            Self::Wide(s) => {
                let out = buf.get_mut(..b - a)?;
                for (dst, &src) in out.iter_mut().zip(&s[a..b]) {
                    if src >= 128 {
                        return None;
                    }
                    *dst = src as u8;
                }
                std::str::from_utf8(out).ok()
            }
        }
    }
}

#[inline]
fn line_break(c: u32) -> bool {
    c == 10 || c == 13
}
