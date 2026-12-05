use super::{
    COMMENT, CONSTANT, ESCAPE, FUNCTION, KEYWORD, NUMBER, PROPERTY, PaintSpan, STRING, TYPE, Units,
    push_span, unicode,
};
use std::ops::Range;

/// The uncolored lexical kind. IDs match the reference token numbers.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[repr(u8)]
pub enum PythonKind {
    Name = 1,
    Number,
    String,
    Escape,
    Comment,
    Operator,
    Newline,
    ContinuedNewline,
    FieldOpen,
    FieldClose,
    Other,
}
use PythonKind as K;

/// A Python token in UTF-16 offsets, with its classified SGR foreground code.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PythonToken {
    pub kind: PythonKind,
    pub range: Range<usize>,
    /// Zero means plain.
    pub sgr: u8,
}

/// Lex and classify source. Whitespace outside literals does not make tokens.
/// Source with ESC, or beyond the nested string limit, returns no tokens.
pub fn python_tokens(source: &str) -> Vec<PythonToken> {
    if source.contains('\x1b') {
        return Vec::new();
    }
    tokens(&Units::new(source))
}

pub(super) fn spans(s: &Units<'_>) -> Vec<PaintSpan> {
    let mut out = Vec::new();
    for t in tokens(s) {
        push_span(&mut out, s, t.sgr, t.range.start, t.range.end, true);
    }
    out
}

fn tokens(s: &Units<'_>) -> Vec<PythonToken> {
    let mut lexer = Lexer {
        s,
        tokens: Vec::new(),
    };
    if lexer.code(0, false, false, 0) != Ok(s.len()) {
        return Vec::new();
    }
    lexer.classify();
    lexer.tokens
}

struct Lexer<'a, 's> {
    s: &'a Units<'s>,
    tokens: Vec<PythonToken>,
}

// Java returns the source on stack overflow; the exact Java threshold depends
// on VM stack size and compilation. Keep Rust's fallback independent of stack.
const NESTED_STRING_LIMIT: usize = 256;
type End = Result<usize, ()>;

#[inline]
fn line_break(c: u8) -> bool {
    c == b'\n' || c == b'\r'
}

impl Lexer<'_, '_> {
    fn add(&mut self, kind: K, a: usize, b: usize) {
        let sgr = match kind {
            K::String => STRING,
            K::Escape => ESCAPE,
            K::Number => NUMBER,
            K::Comment => COMMENT,
            _ => 0,
        };
        self.tokens.push(PythonToken {
            kind,
            range: a..b,
            sgr,
        });
    }

    fn code(&mut self, mut i: usize, field: bool, single_line: bool, levels: usize) -> End {
        let mut depth = 0_usize;
        while i < self.s.len() {
            let c = self.s.byte(i);
            i = match c {
                b' ' | b'\t' | 12 => i + 1,
                b'\r' | b'\n' => {
                    if field && single_line {
                        return Ok(i);
                    }
                    let j = if c == b'\r' && self.s.byte(i + 1) == b'\n' {
                        i + 2
                    } else {
                        i + 1
                    };
                    self.add(
                        if !field && depth == 0 {
                            K::Newline
                        } else {
                            K::ContinuedNewline
                        },
                        i,
                        j,
                    );
                    j
                }
                b'#' => {
                    let mut j = i + 1;
                    while j < self.s.len() && !line_break(self.s.byte(j)) {
                        j += 1
                    }
                    self.add(K::Comment, i, j);
                    j
                }
                b'\\' => {
                    let mut j = i + 1;
                    if self.s.byte(j) == b'\r' {
                        j += 1
                    }
                    if self.s.byte(j) == b'\n' {
                        j += 1
                    }
                    if field && single_line { i + 1 } else { j }
                }
                c if c.is_ascii_digit() || (c == b'.' && self.s.byte(i + 1).is_ascii_digit()) => {
                    let j = self.number(i);
                    self.add(K::Number, i, j);
                    j
                }
                b'"' | b'\'' => self.string(i, i, levels)?,
                _ => {
                    let (cp, width) = self.s.point(i);
                    if unicode::id_start(cp) {
                        let mut j = i + width;
                        while j < self.s.len() {
                            let (d, w) = self.s.point(j);
                            if !unicode::id_part(d) {
                                break;
                            }
                            j += w;
                        }
                        if matches!(self.s.byte(j), b'"' | b'\'') && self.string_prefix(i, j) {
                            i = self.string(i, j, levels)?;
                        } else {
                            self.add(K::Name, i, j);
                            i = j;
                        }
                        continue;
                    }
                    if field
                        && depth == 0
                        && (matches!(c, b'}' | b':') || (c == b'!' && self.s.byte(i + 1) != b'='))
                    {
                        return Ok(i);
                    }
                    match c {
                        b'(' | b'[' | b'{' => {
                            depth += 1;
                            self.add(K::Operator, i, i + 1);
                            i + 1
                        }
                        b')' | b']' | b'}' => {
                            depth = depth.saturating_sub(1);
                            self.add(K::Operator, i, i + 1);
                            i + 1
                        }
                        _ => {
                            let len = self.operator_length(i, c);
                            if len > 0 {
                                self.add(K::Operator, i, i + len);
                                i + len
                            } else {
                                self.add(K::Other, i, i + width);
                                i + width
                            }
                        }
                    }
                }
            };
        }
        Ok(i)
    }

    fn operator_length(&self, i: usize, c: u8) -> usize {
        let d = self.s.byte(i + 1);
        match c {
            b'*' | b'/' | b'<' | b'>' if d == c => 2 + usize::from(self.s.byte(i + 2) == b'='),
            b'.' => {
                if d == b'.' && self.s.byte(i + 2) == b'.' {
                    3
                } else {
                    1
                }
            }
            b'-' => 1 + usize::from(d == b'>' || d == b'='),
            b'*' | b'/' | b'<' | b'>' | b'=' | b'!' | b'+' | b'%' | b'&' | b'|' | b'^' | b'@'
            | b':' => 1 + usize::from(d == b'='),
            b',' | b';' | b'~' => 1,
            _ => 0,
        }
    }

    fn number(&self, i: usize) -> usize {
        if self.s.byte(i) == b'0'
            && matches!(self.s.byte(i + 1), b'x' | b'X' | b'o' | b'O' | b'b' | b'B')
        {
            let mut j = i + 2;
            while j < self.s.len() && (unicode::hex_digit(self.s.at(j)) || self.s.byte(j) == b'_') {
                j += 1
            }
            return j;
        }
        let mut j = self.digits(i);
        if self.s.byte(j) == b'.' {
            j = self.digits(j + 1)
        }
        if matches!(self.s.byte(j), b'e' | b'E') {
            let mut k = j + 1;
            if matches!(self.s.byte(k), b'+' | b'-') {
                k += 1
            }
            if self.s.byte(k).is_ascii_digit() {
                j = self.digits(k)
            }
        }
        j + usize::from(matches!(self.s.byte(j), b'j' | b'J'))
    }

    fn digits(&self, mut j: usize) -> usize {
        while j < self.s.len() && (self.s.byte(j).is_ascii_digit() || self.s.byte(j) == b'_') {
            j += 1
        }
        j
    }

    fn string_prefix(&self, a: usize, b: usize) -> bool {
        let x = self.s.byte(a).to_ascii_lowercase();
        match b - a {
            1 => matches!(x, b'r' | b'u' | b'b' | b'f' | b't'),
            2 => {
                let y = self.s.byte(a + 1).to_ascii_lowercase();
                (x == b'r' && matches!(y, b'b' | b'f' | b't'))
                    || (y == b'r' && matches!(x, b'b' | b'f' | b't'))
            }
            _ => false,
        }
    }

    fn string(&mut self, p: usize, q: usize, levels: usize) -> End {
        let mut raw = false;
        let mut fmt = false;
        let mut bytes = false;
        for k in p..q {
            let c = self.s.byte(k).to_ascii_lowercase();
            raw |= c == b'r';
            fmt |= c == b'f' || c == b't';
            bytes |= c == b'b';
        }
        let quote = self.s.byte(q);
        let triple = self.s.byte(q + 1) == quote && self.s.byte(q + 2) == quote;
        let qlen = if triple { 3 } else { 1 };
        let mut i = q + qlen;
        let mut run = p;
        while i < self.s.len() {
            let c = self.s.byte(i);
            if c == quote
                && (!triple || (self.s.byte(i + 1) == quote && self.s.byte(i + 2) == quote))
            {
                self.add(K::String, run, i + qlen);
                return Ok(i + qlen);
            }
            if c == b'\\' {
                if let Some(e) = (!raw).then(|| self.escape_end(i, bytes)).flatten() {
                    if i > run {
                        self.add(K::String, run, i)
                    }
                    self.add(K::Escape, i, e);
                    run = e;
                    i = e;
                } else if fmt && matches!(self.s.byte(i + 1), b'{' | b'}') {
                    i += 1;
                } else if self.s.byte(i + 1) == b'\r' && self.s.byte(i + 2) == b'\n' {
                    i += 3;
                } else {
                    i = self.s.len().min(i + 2);
                }
            } else if line_break(c) && !triple {
                break;
            } else if fmt && matches!(c, b'{' | b'}') {
                if self.s.byte(i + 1) == c {
                    if i > run {
                        self.add(K::String, run, i)
                    }
                    self.add(K::Escape, i, i + 2);
                    run = i + 2;
                    i += 2;
                } else if c == b'{' {
                    if i > run {
                        self.add(K::String, run, i)
                    }
                    i = self.field(i, triple, quote, levels + 1)?;
                    run = i;
                } else {
                    i += 1
                }
            } else {
                i += 1
            }
        }
        if i > run {
            self.add(K::String, run, i)
        }
        Ok(i)
    }

    fn escape_end(&self, i: usize, bytes: bool) -> Option<usize> {
        let d = self.s.byte(i + 1);
        match d {
            b'\n' | b'\\' | b'\'' | b'"' | b'a' | b'b' | b'f' | b'n' | b'r' | b't' | b'v' => {
                Some(i + 2)
            }
            b'\r' => Some(i + 2 + usize::from(self.s.byte(i + 2) == b'\n')),
            b'x' => self.hex(i + 2, 2),
            b'u' if !bytes => self.hex(i + 2, 4),
            b'U' if !bytes => self.hex(i + 2, 8),
            b'N' if !bytes && self.s.byte(i + 2) == b'{' => {
                let start = i + 3;
                for j in start..self.s.len() {
                    match self.s.byte(j) {
                        b'\r' | b'\n' => break,
                        b'}' => return (j > start).then_some(j + 1),
                        _ => (),
                    }
                }
                None
            }
            b'0'..=b'7' => {
                let mut j = i + 2;
                while j < i + 4 && matches!(self.s.byte(j), b'0'..=b'7') {
                    j += 1
                }
                Some(j)
            }
            _ => None,
        }
    }

    fn hex(&self, j: usize, digits: usize) -> Option<usize> {
        (j..j + digits)
            .all(|k| unicode::hex_digit(self.s.at(k)))
            .then_some(j + digits)
    }

    fn field(&mut self, i: usize, triple: bool, quote: u8, levels: usize) -> End {
        if levels > NESTED_STRING_LIMIT {
            return Err(());
        }
        self.add(K::FieldOpen, i, i + 1);
        let mut j = self.code(i + 1, true, !triple, levels)?;
        if self.s.byte(j) == b'!' {
            let mut k = j + 1;
            while k < self.s.len() && unicode::id_part(self.s.at(k)) {
                k += 1
            }
            self.add(K::Operator, j, k);
            j = k;
        }
        if self.s.byte(j) == b':' {
            j = self.spec(j, triple, quote, levels)?
        }
        if self.s.byte(j) == b'}' {
            self.add(K::FieldClose, j, j + 1);
            return Ok(j + 1);
        }
        Ok(j)
    }

    fn spec(&mut self, j: usize, triple: bool, quote: u8, levels: usize) -> End {
        let mut run = j;
        let mut i = j + 1;
        while i < self.s.len() {
            let c = self.s.byte(i);
            if c == b'}'
                || (!triple && (line_break(c) || c == quote))
                || (triple
                    && c == quote
                    && self.s.byte(i + 1) == quote
                    && self.s.byte(i + 2) == quote)
            {
                break;
            }
            if c == b'{' {
                if i > run {
                    self.add(K::String, run, i)
                }
                i = self.field(i, triple, quote, levels + 1)?;
                run = i;
            } else {
                i += 1
            }
        }
        if i > run {
            self.add(K::String, run, i)
        }
        Ok(i)
    }
}

#[inline]
fn keyword(w: &str) -> bool {
    matches!(
        w,
        "and"
            | "as"
            | "assert"
            | "async"
            | "await"
            | "break"
            | "class"
            | "continue"
            | "def"
            | "del"
            | "elif"
            | "else"
            | "except"
            | "finally"
            | "for"
            | "from"
            | "global"
            | "if"
            | "import"
            | "in"
            | "is"
            | "lambda"
            | "nonlocal"
            | "not"
            | "or"
            | "pass"
            | "raise"
            | "return"
            | "try"
            | "while"
            | "with"
            | "yield"
    )
}

const PLAIN: u8 = 1;
const ANNOTATION: u8 = 2;

impl Lexer<'_, '_> {
    fn op(&self, t: usize, op: u8) -> bool {
        self.tokens.get(t).is_some_and(|x| {
            x.kind == K::Operator && x.range.len() == 1 && self.s.byte(x.range.start) == op
        })
    }

    fn word(&self, t: usize, kind: K, word: &str) -> bool {
        self.tokens
            .get(t)
            .is_some_and(|x| x.kind == kind && self.s.eq(x.range.start, x.range.end, word))
    }

    fn ascii_word<'b>(&'b self, t: usize, buf: &'b mut [u8]) -> &'b str {
        let r = &self.tokens[t].range;
        self.s.ascii(r.start, r.end, buf).unwrap_or("")
    }

    fn convention(&self, t: usize, other: u8) -> u8 {
        let r = &self.tokens[t].range;
        let mut i = r.start;
        while i < r.end && self.s.byte(i) == b'_' {
            i += 1
        }
        if i == r.end || !unicode::upper(self.s.at(i)) {
            return other;
        }
        if (i + 1..r.end).any(|j| unicode::lower(self.s.at(j))) {
            TYPE
        } else {
            CONSTANT
        }
    }

    fn classify(&mut self) {
        let sig: Vec<_> = (0..self.tokens.len())
            .filter(|&t| !matches!(self.tokens[t].kind, K::Comment | K::ContinuedNewline))
            .collect();
        let mut context = vec![0; self.tokens.len()];
        let mut a = 0;
        while a < sig.len() {
            let b = self.statement_end(&sig, a);
            self.statement(&sig, a, b, &mut context);
            a = b + 1;
        }
        for (j, &t) in sig.iter().enumerate() {
            if self.tokens[t].kind == K::Name && self.tokens[t].sgr == 0 {
                self.tokens[t].sgr = self.name_color(&sig, j, context[t]);
            }
        }
    }

    fn statement_end(&self, sig: &[usize], a: usize) -> usize {
        let mut depth = 0;
        for (j, &t) in sig.iter().enumerate().skip(a) {
            if self.tokens[t].kind == K::Newline || (depth == 0 && self.op(t, b';')) {
                return j;
            }
            depth = self.nest(t, depth);
        }
        sig.len()
    }

    fn statement(&mut self, sig: &[usize], a: usize, b: usize, context: &mut [u8]) {
        if a >= b {
            return;
        }
        let first = sig[a];
        if self.word(first, K::Name, "import") || self.word(first, K::Name, "from") {
            for &t in &sig[a..b] {
                context[t] = PLAIN
            }
            return;
        }
        if self.op(first, b'@') {
            self.tokens[first].sgr = FUNCTION;
            let mut j = a + 1;
            while j < b && self.tokens[sig[j]].kind == K::Name {
                self.tokens[sig[j]].sgr = FUNCTION;
                if j + 2 < b && self.op(sig[j + 1], b'.') && self.tokens[sig[j + 2]].kind == K::Name
                {
                    self.tokens[sig[j + 1]].sgr = FUNCTION;
                    j += 2;
                } else {
                    break;
                }
            }
            return;
        }
        let d = a + usize::from(self.word(first, K::Name, "async"));
        if d < b && self.word(sig[d], K::Name, "def") {
            self.definition(sig, d + 1, b, context);
            return;
        }
        let mut buf = [0; 8];
        if self.tokens[first].kind == K::Name && !keyword(self.ascii_word(first, &mut buf)) {
            let mut j = a + 1;
            while j + 1 < b && self.op(sig[j], b'.') && self.tokens[sig[j + 1]].kind == K::Name {
                j += 2
            }
            if j < b && self.op(sig[j], b':') {
                let mut depth = 0;
                for (k, &t) in sig.iter().enumerate().take(b).skip(j + 1) {
                    if depth == 0 && self.op(t, b'=') {
                        break;
                    }
                    depth = self.nest(t, depth);
                    if depth == 0 || !self.keyword_argument(sig, k, b) {
                        context[t] = ANNOTATION
                    }
                }
            }
        }
    }

    fn definition(&self, sig: &[usize], mut j: usize, b: usize, context: &mut [u8]) {
        j += 1;
        if j < b && self.op(sig[j], b'[') {
            j = self.closing(sig, j, b) + 1
        }
        if j >= b || !self.op(sig[j], b'(') {
            return;
        }
        let close = self.closing(sig, j, b);
        let mut depth = 0;
        let mut param_start = true;
        let mut in_annotation = false;
        let mut k = j + 1;
        while k < close {
            let t = sig[k];
            k += 1;
            if depth == 0 {
                if self.op(t, b',') {
                    param_start = true;
                    in_annotation = false;
                    continue;
                }
                if self.op(t, b'=') {
                    in_annotation = false;
                    param_start = false;
                    continue;
                }
                if param_start && (self.op(t, b'*') || self.word(t, K::Operator, "**")) {
                    continue;
                }
                if param_start && self.tokens[t].kind == K::Name {
                    param_start = false;
                    if k < close && self.op(sig[k], b':') {
                        in_annotation = true;
                        k += 1;
                    }
                    continue;
                }
                param_start = false;
            }
            if in_annotation && (depth == 0 || !self.keyword_argument(sig, k - 1, close)) {
                context[t] = ANNOTATION
            }
            depth = self.nest(t, depth);
        }
        if close + 1 < b && self.word(sig[close + 1], K::Operator, "->") {
            let mut depth = 0;
            for (k, &t) in sig.iter().enumerate().take(b).skip(close + 2) {
                if depth == 0 && self.op(t, b':') {
                    break;
                }
                depth = self.nest(t, depth);
                if depth == 0 || !self.keyword_argument(sig, k, b) {
                    context[t] = ANNOTATION
                }
            }
        }
    }

    fn keyword_argument(&self, sig: &[usize], k: usize, b: usize) -> bool {
        self.tokens[sig[k]].kind == K::Name && k + 1 < b && self.op(sig[k + 1], b'=')
    }

    fn nest(&self, t: usize, depth: usize) -> usize {
        let tok = &self.tokens[t];
        if tok.kind == K::FieldOpen {
            return depth + 1;
        }
        if tok.kind == K::FieldClose {
            return depth.saturating_sub(1);
        }
        if tok.kind == K::Operator && tok.range.len() == 1 {
            match self.s.byte(tok.range.start) {
                b'(' | b'[' | b'{' => return depth + 1,
                b')' | b']' | b'}' => return depth.saturating_sub(1),
                _ => (),
            }
        }
        depth
    }

    fn closing(&self, sig: &[usize], j: usize, b: usize) -> usize {
        let mut depth = 0;
        for (k, &t) in sig.iter().enumerate().take(b).skip(j) {
            let before = depth;
            depth = self.nest(t, depth);
            if depth == 0 && before > 0 {
                return k;
            }
        }
        b
    }

    fn name_color(&self, sig: &[usize], j: usize, context: u8) -> u8 {
        let t = sig[j];
        let mut buf = [0; 8];
        let w = self.ascii_word(t, &mut buf);
        let prev = j.checked_sub(1).map_or(usize::MAX, |p| sig[p]);
        let next = sig.get(j + 1).copied().unwrap_or(usize::MAX);
        if matches!(w, "True" | "False" | "None") {
            return CONSTANT;
        }
        if keyword(w) {
            return KEYWORD;
        }
        let dot = self.op(prev, b'.');
        if !dot {
            let initial =
                prev == usize::MAX || self.tokens[prev].kind == K::Newline || self.op(prev, b';');
            if initial && self.soft_keyword(sig, j, w) {
                return KEYWORD;
            }
            if self.word(prev, K::Name, "def") {
                return FUNCTION;
            }
            if self.word(prev, K::Name, "class") {
                return TYPE;
            }
        }
        if context == ANNOTATION {
            return TYPE;
        }
        let fallback = if context == PLAIN {
            0
        } else if self.op(next, b'(') {
            FUNCTION
        } else if dot {
            PROPERTY
        } else {
            0
        };
        self.convention(t, fallback)
    }

    fn soft_keyword(&self, sig: &[usize], j: usize, w: &str) -> bool {
        let Some(&next) = sig.get(j + 1) else {
            return false;
        };
        if self.tokens[next].kind == K::Newline {
            return false;
        }
        match w {
            "match" | "case" => {
                let tok = &self.tokens[next];
                if tok.kind == K::Operator
                    && !(tok.range.len() == 1
                        && matches!(
                            self.s.byte(tok.range.start),
                            b'(' | b'[' | b'{' | b'-' | b'*' | b'~'
                        ))
                {
                    return false;
                }
                let mut depth = 0;
                let mut last = usize::MAX;
                for &t in &sig[j + 1..] {
                    if self.tokens[t].kind == K::Newline || (depth == 0 && self.op(t, b';')) {
                        break;
                    }
                    depth = self.nest(t, depth);
                    last = t;
                }
                self.op(last, b':')
            }
            "type" => {
                self.tokens[next].kind == K::Name
                    && sig
                        .get(j + 2)
                        .is_some_and(|&t| self.op(t, b'=') || self.op(t, b'['))
            }
            _ => false,
        }
    }
}
