//! Scan Python delimiters without importing or executing the source.
//!
//! Ported from clj-parinferish. The scan finds lexical problems, open
//! delimiters and statement starts; it does not validate Python grammar.

use std::fmt;

/// One lexical problem the scan found.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Kind {
    UnterminatedString,
    UnterminatedTriple,
    Unclosed,
    Unmatched,
    Mismatched,
    StrayBackslash,
    TypographicQuote,
    FStringBrace,
    Semicolon,
    Marker,
    CompoundAfterSemicolon,
    LostNewline,
    FStringField,
    InvalidEscape,
    TextAfterString,
}

/// One problem with the place it was found and the opener it belongs to.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Problem {
    pub kind: Kind,
    /// Offset of the problem in the source, in characters.
    pub pos: usize,
    /// Offset the problem points at, such as the end of an unterminated string.
    pub at: Option<usize>,
    /// Openers the problem belongs to: the delimiter window at that moment.
    pub opened: Vec<usize>,
}

/// The frames of a format string: the string itself, one of its fields, and
/// the format spec that follows a colon inside a field.
const F_STRING: u8 = 0;
const F_FIELD: u8 = 1;
const F_SPEC: u8 = 2;

const FORMAT: u8 = 1;
const RAW: u8 = 2;
const BYTES: u8 = 4;

fn closer(open: char) -> Option<char> {
    match open {
        '(' => Some(')'),
        '[' => Some(']'),
        '{' => Some('}'),
        _ => None,
    }
}

const COMPOUND: [&str; 8] = ["def", "class", "with", "for", "while", "if", "try", "async"];

const STATEMENTS: [&str; 21] = [
    "def", "class", "return", "import", "from", "with", "try", "except", "finally", "elif",
    "while", "raise", "pass", "break", "continue", "del", "global", "nonlocal", "assert", "async",
    "await",
];

const EXPRESSIONS: [&str; 10] = [
    "not", "and", "or", "in", "is", "lambda", "yield", "None", "True", "False",
];

/// Python's keywords, so an identifier that is one never continues a string.
const KEYWORDS: [&str; 35] = [
    "False", "None", "True", "and", "as", "assert", "async", "await", "break", "class", "continue",
    "def", "del", "elif", "else", "except", "finally", "for", "from", "global", "if", "import",
    "in", "is", "lambda", "nonlocal", "not", "or", "pass", "raise", "return", "try", "while",
    "with", "yield",
];

pub(crate) fn ident_start(char: char) -> bool {
    char == '_' || (char.is_alphabetic() && (char as u32) <= 0xFFFF)
}

pub(crate) fn ident_part(char: char) -> bool {
    ident_start(char) || (char.is_numeric() && (char as u32) <= 0xFFFF)
}

/// The flags of a string prefix such as `rf`, or -1 when the text is no prefix.
fn prefix(text: &str) -> i32 {
    let value = text.to_lowercase();
    if !matches!(
        value.as_str(),
        "r" | "u" | "f" | "t" | "b" | "rf" | "fr" | "rt" | "tr" | "rb" | "br"
    ) {
        return -1;
    }
    let mut flags = 0_u8;
    if value.contains('f') || value.contains('t') {
        flags |= FORMAT;
    }
    if value.contains('r') {
        flags |= RAW;
    }
    if value.contains('b') {
        flags |= BYTES;
    }
    i32::from(flags)
}

fn is_keyword(word: &str) -> bool {
    KEYWORDS.contains(&word)
}

/// One open format string or field.
#[derive(Clone, Copy, Debug)]
struct Frame {
    kind: u8,
    start: usize,
    base: usize,
    quote: usize,
    triple: bool,
    raw: bool,
    bad: bool,
}

/// The lexical state of one source.
#[derive(Clone)]
pub struct Scanner {
    s: Vec<char>,
    n: usize,
    line_start: Vec<usize>,
    lines: usize,
    line_depth: Vec<i64>,
    line_cont: Vec<bool>,
    line_comment: Vec<i64>,
    problems: Vec<Problem>,
    suspects: Vec<(usize, Vec<usize>)>,
    ends_in_code: bool,
    stack: Vec<usize>,
    frames: Vec<Frame>,
    stmt_indent: usize,
}

impl fmt::Debug for Scanner {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("Scanner")
            .field("problems", &self.problems)
            .finish_non_exhaustive()
    }
}

impl Scanner {
    /// A scanner for `source`, ready for [`Scanner::scan`].
    #[must_use]
    pub fn new(source: &str) -> Self {
        let s: Vec<char> = source.chars().collect();
        let n = s.len();
        let mut line_start = vec![0];
        line_start.extend(
            s.iter()
                .enumerate()
                .filter(|(_, char)| **char == '\n')
                .map(|(at, _)| at + 1),
        );
        let lines = line_start.len();
        Self {
            s,
            n,
            line_start,
            lines,
            line_depth: vec![-1; lines],
            line_cont: vec![false; lines],
            line_comment: vec![-1; lines],
            problems: Vec::new(),
            suspects: Vec::new(),
            ends_in_code: true,
            stack: Vec::new(),
            frames: Vec::new(),
            stmt_indent: 0,
        }
    }

    /// Scan the whole source.
    pub fn scan(mut self) -> Self {
        self.line(0, false);
        let lead = self
            .s
            .iter()
            .take_while(|char| char.is_whitespace())
            .count();
        if lead < self.n && self.at(lead) == '>' {
            self.add(Kind::Marker, lead, None, Vec::new());
        }
        let mut i = 0;
        while i < self.n {
            i = match self.frames.last() {
                None => self.code(i, 0),
                Some(frame) if frame.kind == F_STRING => self.literal(i),
                Some(frame) if frame.kind == F_FIELD => self.code(i, frame.base),
                Some(_) => self.spec(i),
            };
        }
        if let Some(frame) = self.frames.first().copied() {
            self.add(
                if frame.triple {
                    Kind::UnterminatedTriple
                } else {
                    Kind::UnterminatedString
                },
                frame.start,
                Some(self.n),
                Vec::new(),
            );
            self.stack.truncate(frame.base);
            self.frames.clear();
            self.ends_in_code = false;
        }
        for pos in self.stack.clone() {
            self.add(Kind::Unclosed, pos, None, Vec::new());
        }
        self
    }

    /// The problems in the order the scan found them.
    #[must_use]
    pub fn problems(&self) -> &[Problem] {
        &self.problems
    }

    /// Whether the source ends inside code rather than inside a string.
    #[must_use]
    pub fn ends_in_code(&self) -> bool {
        self.ends_in_code
    }

    /// Lines that start a statement at or inside the statement indent.
    #[must_use]
    pub fn suspects(&self) -> &[(usize, Vec<usize>)] {
        &self.suspects
    }

    /// The line that holds character offset `pos`.
    #[must_use]
    pub fn line_of(&self, pos: usize) -> usize {
        match self.line_start.binary_search(&pos) {
            Ok(at) => at,
            Err(at) => at.saturating_sub(1),
        }
    }

    /// The 1-based column of `pos`, counted in UTF-16 units as the language server does.
    #[must_use]
    pub fn column(&self, pos: usize) -> usize {
        let start = self.line_start(self.line_of(pos));
        let units: usize = self
            .part(start, pos)
            .iter()
            .map(|char| char.len_utf16())
            .sum();
        units + 1
    }

    /// The offset of the newline that ends `line`, or the end of the source.
    #[must_use]
    pub fn line_end(&self, line: usize) -> usize {
        if line + 1 < self.lines {
            self.line_start(line + 1).saturating_sub(1)
        } else {
            self.n
        }
    }

    /// The characters of this source, for tools that read it directly.
    #[must_use]
    pub fn text(&self) -> &[char] {
        &self.s
    }

    /// The number of characters in this source.
    #[must_use]
    pub fn len(&self) -> usize {
        self.n
    }

    /// Whether there are no source characters.
    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.n == 0
    }

    /// The offset where `line` starts.
    #[must_use]
    pub fn line_start(&self, line: usize) -> usize {
        self.line_start.get(line).copied().unwrap_or(self.n)
    }

    /// The bracket depth that `line` starts with.
    #[must_use]
    pub fn line_depth(&self, line: usize) -> i64 {
        self.line_depth.get(line).copied().unwrap_or(-1)
    }

    /// Whether `line` continues the one before it.
    #[must_use]
    pub fn line_cont(&self, line: usize) -> bool {
        self.line_cont.get(line).copied().unwrap_or(false)
    }

    /// The offset of the comment that ends `line`, or -1 when it has none.
    #[must_use]
    pub fn line_comment(&self, line: usize) -> i64 {
        self.line_comment.get(line).copied().unwrap_or(-1)
    }

    /// The number of lines.
    #[must_use]
    pub fn lines(&self) -> usize {
        self.lines
    }

    fn add(&mut self, kind: Kind, pos: usize, at: Option<usize>, opened: Vec<usize>) {
        self.problems.push(Problem {
            kind,
            pos,
            at,
            opened,
        });
    }

    /// The last openers, so a problem can name the bracket it belongs to.
    fn window(&self) -> Vec<usize> {
        let from = self.stack.len().saturating_sub(32);
        self.stack.iter().skip(from).copied().collect()
    }

    fn code(&mut self, i: usize, base: usize) -> usize {
        let char = self.at(i);
        if matches!(char, ' ' | '\t' | '\u{c}' | '\r') {
            return i + 1;
        }
        if char == '\n' {
            if self.frames.is_empty() {
                self.line(i + 1, false);
            }
            return i + 1;
        }
        if char == '#' {
            if self.frames.is_empty() {
                let line = self.line_of(i);
                if let Some(comment) = self.line_comment.get_mut(line) {
                    *comment = i as i64;
                }
            }
            return self
                .part(i, self.n)
                .iter()
                .position(|char| *char == '\n')
                .map_or(self.n, |at| i + at);
        }
        if char == '\\' {
            let mut j = i + 1;
            if j < self.n && self.at(j) == '\r' {
                j += 1;
            }
            if j < self.n && self.at(j) == '\n' {
                if self.frames.is_empty() {
                    self.line(j + 1, true);
                }
                return j + 1;
            }
            self.add(Kind::StrayBackslash, i, None, Vec::new());
            return i + 1;
        }
        if matches!(char, '\'' | '"') {
            let end = self.string(i, i, 0);
            return self.touching(i, end);
        }
        if closer(char).is_some() {
            self.stack.push(i);
            return i + 1;
        }
        if matches!(char, ')' | ']' | '}') {
            return self.close(i, char, base);
        }
        if char == ':' {
            if !self.frames.is_empty() && self.stack.len() == base {
                self.frames.push(Frame {
                    kind: F_SPEC,
                    start: i,
                    base: self.stack.len(),
                    quote: 0,
                    triple: false,
                    raw: false,
                    bad: false,
                });
            }
            return i + 1;
        }
        if char == ';' {
            if !self.frames.is_empty() {
                self.bad_field();
            } else if let Some(at) = self.stack.last().copied() {
                let opened = self.window();
                self.add(Kind::Semicolon, i, Some(at), opened);
                self.stack.clear();
            } else if self.compound(i + 1) {
                self.add(Kind::CompoundAfterSemicolon, i, None, Vec::new());
            }
            return i + 1;
        }
        if matches!(char, '$' | '?' | '`') {
            if !self.frames.is_empty() && (char != '$' || i == 0 || !ident_part(self.at(i - 1))) {
                self.bad_field();
            }
            return i + 1;
        }
        if matches!(char, '\u{2018}' | '\u{2019}' | '\u{201c}' | '\u{201d}') {
            self.add(Kind::TypographicQuote, i, None, Vec::new());
            return i + 1;
        }
        if matches!(char, '\u{ab}' | '\u{bb}') {
            self.add(Kind::Marker, i, None, Vec::new());
            return i + 1;
        }
        if ident_start(char) {
            let mut j = i + 1;
            while j < self.n && ident_part(self.at(j)) {
                j += 1;
            }
            let word = self.slice_text(i, j);
            if char == 'n'
                && self.frames.is_empty()
                && self.stack.is_empty()
                && i > 0
                && matches!(self.at(i - 1), ')' | ']' | '}' | '\'' | '"')
                && word != "not"
            {
                self.add(Kind::LostNewline, i, None, Vec::new());
            }
            if j < self.n && j - i <= 2 && matches!(self.at(j), '\'' | '"') {
                let flags = prefix(&word);
                if flags >= 0 {
                    let end = self.string(i, j, flags);
                    return if flags & i32::from(FORMAT) != 0 {
                        end
                    } else {
                        self.touching(j, end)
                    };
                }
            }
            return j;
        }
        if char.is_ascii_digit() {
            let mut j = i + 1;
            while j < self.n && (ident_part(self.at(j)) || self.at(j) == '.') {
                j += 1;
            }
            return j;
        }
        i + 1
    }

    /// The character at `pos`. Past the end it is NUL, which matches no Python token.
    fn at(&self, pos: usize) -> char {
        self.s.get(pos).copied().unwrap_or('\0')
    }

    /// The characters of `from..to` that the source has.
    fn part(&self, from: usize, to: usize) -> &[char] {
        self.s.get(from..to.min(self.n)).unwrap_or_default()
    }

    fn starts_with(&self, text: &str, at: usize) -> bool {
        let chars: Vec<char> = text.chars().collect();
        self.s.get(at..at + chars.len()) == Some(chars.as_slice())
    }

    fn slice_text(&self, from: usize, to: usize) -> String {
        self.part(from, to).iter().collect()
    }

    fn compound(&self, mut pos: usize) -> bool {
        while pos < self.n && matches!(self.at(pos), ' ' | '\t') {
            pos += 1;
        }
        COMPOUND.iter().any(|word| {
            let end = pos + word.len();
            end < self.n
                && self.slice_text(pos, end) == *word
                && (end >= self.n || !ident_part(self.at(end)))
        })
    }

    fn string(&mut self, start: usize, qp: usize, flags: i32) -> usize {
        let quote = self.at(qp);
        let triple = self.starts_with(&quote.to_string().repeat(3), qp);
        let mut j = qp + if triple { 3 } else { 1 };
        if flags & i32::from(FORMAT) != 0 {
            self.frames.push(Frame {
                kind: F_STRING,
                start,
                base: self.stack.len(),
                quote: qp,
                triple,
                raw: flags & i32::from(RAW) != 0,
                bad: false,
            });
            return j;
        }
        let triple_quote = quote.to_string().repeat(3);
        while j < self.n {
            let char = self.at(j);
            if char == '\\' {
                let raw = flags & i32::from(RAW) != 0;
                if !raw && j + 1 < self.n && self.escape_end(j, flags & i32::from(BYTES) != 0) < 0 {
                    self.add(Kind::InvalidEscape, j, None, Vec::new());
                }
                j += if self.starts_with("\r\n", j + 1) {
                    3
                } else {
                    2
                };
                continue;
            }
            if char == quote {
                if !triple {
                    return j + 1;
                }
                if self.starts_with(&triple_quote, j) {
                    return j + 3;
                }
            } else if char == '\n' && !triple {
                self.add(Kind::UnterminatedString, start, Some(j), Vec::new());
                return j;
            }
            j += 1;
        }
        self.add(
            if triple {
                Kind::UnterminatedTriple
            } else {
                Kind::UnterminatedString
            },
            start,
            Some(self.n),
            Vec::new(),
        );
        self.ends_in_code = false;
        self.n
    }

    fn literal(&mut self, i: usize) -> usize {
        let Some(frame) = self.frames.last().copied() else {
            return i + 1;
        };
        let char = self.at(i);
        let quote = self.at(frame.quote);
        if char == '\\' {
            return self.escape(i, frame.raw);
        }
        if char == quote {
            if !frame.triple {
                let index = self.frames.len() - 1;
                return self.end(index, i + 1);
            }
            if self.starts_with(&quote.to_string().repeat(3), i) {
                let index = self.frames.len() - 1;
                return self.end(index, i + 3);
            }
            return i + 1;
        }
        if char == '\n' && !frame.triple {
            let index = self.frames.len() - 1;
            self.abandon(index, i);
            return i;
        }
        if char == '{' {
            if self.starts_with("{{", i) {
                return i + 2;
            }
            self.frames.push(Frame {
                kind: F_FIELD,
                start: i,
                base: self.stack.len(),
                quote: 0,
                triple: false,
                raw: false,
                bad: false,
            });
            if !self.expression_start(i + 1) {
                self.bad_field();
            }
            return i + 1;
        }
        if char == '}' {
            if self.starts_with("}}", i) {
                return i + 2;
            }
            self.add(Kind::FStringBrace, i, None, Vec::new());
        }
        i + 1
    }

    fn spec(&mut self, i: usize) -> usize {
        let Some(g) = self.frames.iter().rposition(|frame| frame.kind == F_STRING) else {
            return i + 1;
        };
        let Some(frame) = self.frames.get(g).copied() else {
            return i + 1;
        };
        let char = self.at(i);
        let quote = self.at(frame.quote);
        if char == '{' {
            self.frames.push(Frame {
                kind: F_FIELD,
                start: i,
                base: self.stack.len(),
                quote: 0,
                triple: false,
                raw: false,
                bad: false,
            });
            return i + 1;
        }
        if char == '}' {
            self.frames.truncate(self.frames.len().saturating_sub(2));
            return i + 1;
        }
        if char == '\\' {
            return self.escape(i, frame.raw);
        }
        if char == quote {
            if !frame.triple {
                return self.end(g, i + 1);
            }
            if self.starts_with(&quote.to_string().repeat(3), i) {
                return self.end(g, i + 3);
            }
            return i + 1;
        }
        if char == '\n' && !frame.triple {
            self.abandon(g, i);
            return i;
        }
        i + 1
    }

    fn escape(&mut self, i: usize, raw: bool) -> usize {
        let mut j = i + 1;
        if j < self.n && matches!(self.at(j), '{' | '}') {
            return j;
        }
        if self.starts_with("\r\n", j) {
            return j + 2;
        }
        if !raw && j < self.n {
            let end = self.escape_end(i, false);
            if end < 0 {
                self.add(Kind::InvalidEscape, i, None, Vec::new());
            } else if self.at(j) == 'N' {
                return end as usize;
            }
        }
        j += 1;
        j.min(self.n)
    }

    /// The offset after the escape sequence at `i`, or -1 when it is invalid.
    fn escape_end(&self, i: usize, is_bytes: bool) -> i64 {
        if i + 1 >= self.n {
            return -1;
        }
        let char = self.at(i + 1);
        let digits = if char == 'x' {
            2
        } else if is_bytes {
            0
        } else if char == 'u' {
            4
        } else if char == 'U' {
            8
        } else {
            0
        };
        if digits > 0 {
            let from = i + 2;
            if from + digits > self.n {
                return -1;
            }
            let text = self.slice_text(from, from + digits);
            let valid = text.chars().all(|char| char.is_ascii_hexdigit())
                && u32::from_str_radix(&text, 16).is_ok_and(|value| value <= 0x10_FFFF);
            return if valid { (from + digits) as i64 } else { -1 };
        }
        if char != 'N' || is_bytes {
            return (i + 2) as i64;
        }
        if !self.starts_with("{", i + 2) {
            return -1;
        }
        let mut k = i + 3;
        while k < self.n
            && k < i + 131
            && (matches!(self.at(k), ' ' | '-') || self.at(k).is_ascii_alphanumeric())
        {
            k += 1;
        }
        if k < self.n && self.at(k) == '}' && k > i + 3 {
            (k + 1) as i64
        } else {
            -1
        }
    }

    fn expression_start(&self, mut pos: usize) -> bool {
        while pos < self.n && matches!(self.at(pos), ' ' | '\t') {
            pos += 1;
        }
        if pos >= self.n {
            return true;
        }
        if self.at(pos) == '.' {
            return pos + 1 < self.n
                && (self.at(pos + 1).is_ascii_digit() || self.starts_with("...", pos));
        }
        !matches!(
            self.at(pos),
            '}' | ':'
                | '!'
                | '='
                | ')'
                | ']'
                | ','
                | ';'
                | '$'
                | '?'
                | '`'
                | '/'
                | '%'
                | '&'
                | '|'
                | '^'
                | '>'
                | '<'
                | '@'
        )
    }

    fn bad_field(&mut self) {
        let [.., parent, frame] = self.frames.as_mut_slice() else {
            return;
        };
        if frame.kind != F_FIELD || parent.kind != F_STRING || frame.bad {
            return;
        }
        frame.bad = true;
        let (start, quote) = (frame.start, parent.quote);
        self.add(Kind::FStringField, start, Some(quote), Vec::new());
    }

    fn end(&mut self, index: usize, next_pos: usize) -> usize {
        let Some(frame) = self.frames.get(index).copied() else {
            return next_pos;
        };
        self.stack.truncate(frame.base);
        self.frames.truncate(index);
        self.touching(frame.quote, next_pos)
    }

    fn abandon(&mut self, index: usize, newline: usize) {
        let Some(frame) = self.frames.get(index).copied() else {
            return;
        };
        self.add(
            Kind::UnterminatedString,
            frame.start,
            Some(newline),
            Vec::new(),
        );
        self.stack.truncate(frame.base);
        self.frames.truncate(index);
    }

    fn close(&mut self, i: usize, char: char, base: usize) -> usize {
        let depth = self.stack.len();
        let Some(at) = self.stack.last().copied().filter(|_| depth != base) else {
            if !self.frames.is_empty() && char == '}' {
                self.frames.pop();
            } else {
                self.add(Kind::Unmatched, i, None, Vec::new());
            }
            return i + 1;
        };
        if closer(self.at(at)) == Some(char) {
            self.stack.pop();
            return i + 1;
        }
        let opened = self.window();
        self.add(Kind::Mismatched, i, Some(at), opened);
        let floor = base.max(depth.saturating_sub(33));
        let matching = (floor..depth - 1).rev().find(|j| {
            let open = self.stack.get(*j).map_or('\0', |pos| self.at(*pos));
            closer(open) == Some(char)
        });
        if let Some(j) = matching {
            self.stack.truncate(j);
        } else if !self.frames.is_empty() && char == '}' {
            self.stack.truncate(base);
            self.frames.pop();
        }
        i + 1
    }

    fn line(&mut self, pos: usize, continuation: bool) {
        let line = self.line_of(pos);
        if let Some(depth) = self.line_depth.get_mut(line) {
            *depth = self.stack.len() as i64;
        }
        if let Some(cont) = self.line_cont.get_mut(line) {
            *cont = continuation;
        }
        if continuation {
            return;
        }
        let mut first = pos;
        let mut width = 0;
        while first < self.n && matches!(self.at(first), ' ' | '\t' | '\u{c}') {
            width = if self.at(first) == '\t' {
                (width / 8 + 1) * 8
            } else {
                width + 1
            };
            first += 1;
        }
        if first >= self.n || matches!(self.at(first), '\n' | '\r' | '#') {
            return;
        }
        if self.stack.is_empty() {
            self.stmt_indent = width;
        } else if width <= self.stmt_indent && self.starts_statement(first) {
            let opened = self.window();
            self.suspects.push((line, opened));
        }
    }

    fn touching(&mut self, qp: usize, next_pos: usize) -> usize {
        if self.touches(next_pos) {
            self.add(Kind::TextAfterString, next_pos, Some(qp), Vec::new());
        }
        next_pos
    }

    pub(crate) fn touches(&self, pos: usize) -> bool {
        if pos >= self.n {
            return false;
        }
        let char = self.at(pos);
        if char.is_ascii_digit() {
            return true;
        }
        if !ident_start(char) {
            return false;
        }
        let mut end = pos + 1;
        while end < self.n && ident_part(self.at(end)) {
            end += 1;
        }
        if end < self.n
            && end - pos <= 2
            && matches!(self.at(end), '\'' | '"')
            && prefix(&self.slice_text(pos, end)) >= 0
        {
            return false;
        }
        !is_keyword(&self.slice_text(pos, end))
    }

    fn starts_statement(&self, pos: usize) -> bool {
        if self.at(pos) == '@' {
            return true;
        }
        if !ident_start(self.at(pos)) {
            return false;
        }
        let mut end = pos + 1;
        while end < self.n && ident_part(self.at(end)) {
            end += 1;
        }
        if end < self.n && matches!(self.at(end), '\'' | '"') {
            return false;
        }
        let word = self.slice_text(pos, end);
        if STATEMENTS.contains(&word.as_str()) {
            return true;
        }
        if matches!(word.as_str(), "if" | "for" | "else") {
            let mut stop = end;
            while stop < self.n && !matches!(self.at(stop), '\n' | '#') {
                stop += 1;
            }
            return self
                .slice_text(end, stop)
                .trim_end_matches([' ', '\t', '\r'])
                .ends_with(':');
        }
        if EXPRESSIONS.contains(&word.as_str()) {
            return false;
        }
        while end < self.n && matches!(self.at(end), ' ' | '\t') {
            end += 1;
        }
        if end >= self.n {
            return false;
        }
        let char = self.at(end);
        if matches!(char, '(' | '.' | '[') {
            return true;
        }
        if char == '=' {
            return end + 1 >= self.n || self.at(end + 1) != '=';
        }
        end + 1 < self.n
            && self.at(end + 1) == '='
            && matches!(char, '+' | '-' | '*' | '/' | '%' | '&' | '|' | '^' | '@')
    }
}
