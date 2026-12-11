//! A small anchored pattern matcher for the provider rules.
//!
//! It reads the regex subset that the Gitleaks rules use: literals, classes with ranges
//! and POSIX names, `\d \w \s \b \z`, groups with alternation, the `i` and `s` flags,
//! greedy and lazy quantifiers and one capture group. It only matches at a given
//! position and backtracks; unbounded quantifiers stop at [`MAX_REPEAT`] bytes, so one
//! attempt costs at most a constant times the pattern size.

#![expect(
    clippy::arithmetic_side_effects,
    reason = "repeat counts stop at MAX_REPEAT and offsets at the text length, so their sums cannot overflow"
)]
#![expect(
    clippy::excessive_nesting,
    reason = "the backtracking matcher nests one level per node kind and quantifier; the depth is fixed by the node set"
)]
#![expect(
    clippy::indexing_slicing,
    reason = "node and byte offsets are checked against the pattern and text lengths before each read"
)]

/// Upper bound for `*`, `+` and `{n,}`.
pub(crate) const MAX_REPEAT: u16 = 4096;

/// A set of bytes.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(crate) struct Set([u64; 4]);

impl Set {
    /// Add `b` to the set.
    pub(crate) fn add(&mut self, b: u8) {
        self.0[usize::from(b >> 6)] |= 1 << (b & 63);
    }

    fn add_range(&mut self, lo: u8, hi: u8) {
        for b in lo..=hi {
            self.add(b);
        }
    }

    fn union(&mut self, o: Set) {
        for (a, b) in self.0.iter_mut().zip(o.0) {
            *a |= b;
        }
    }

    fn negate(&mut self) {
        for a in &mut self.0 {
            *a = !*a;
        }
    }

    /// Whether `b` is in the set.
    #[inline]
    pub(crate) fn has(&self, b: u8) -> bool {
        self.0[usize::from(b >> 6)] & (1 << (b & 63)) != 0
    }

    fn fold_case(&mut self) {
        for b in b'a'..=b'z' {
            if self.has(b) || self.has(b.to_ascii_uppercase()) {
                self.add(b);
                self.add(b.to_ascii_uppercase());
            }
        }
    }

    fn single(&self) -> Option<u8> {
        let mut found = None;
        for b in 0..=255u8 {
            if self.has(b) {
                if found.is_some() {
                    return None;
                }
                found = Some(b);
            }
        }
        found
    }

    /// Number of bytes in the set.
    pub(crate) fn count(&self) -> u32 {
        self.0.iter().map(|w| w.count_ones()).sum()
    }
}

fn word_set() -> Set {
    let mut s = Set::default();
    s.add_range(b'a', b'z');
    s.add_range(b'A', b'Z');
    s.add_range(b'0', b'9');
    s.add(b'_');
    s
}

fn space_set() -> Set {
    let mut s = Set::default();
    for b in [b' ', b'\t', b'\n', b'\r', 0x0b, 0x0c] {
        s.add(b);
    }
    s
}

fn digit_set() -> Set {
    let mut s = Set::default();
    s.add_range(b'0', b'9');
    s
}

fn is_word(b: u8) -> bool {
    b.is_ascii_alphanumeric() || b == b'_'
}

#[derive(Clone, Debug)]
enum Node {
    /// `set{min,max}`; a plain byte has min = max = 1.
    Rep {
        set: Set,
        min: u16,
        max: u16,
        lazy: bool,
    },
    Group {
        alts: Vec<Vec<Node>>,
        min: u16,
        max: u16,
        lazy: bool,
        capture: bool,
    },
    WordBoundary,
    Start,
    /// `$`: the end of the text or of a line.
    LineEnd,
    /// `\z`: the end of the text.
    End,
}

/// A compiled pattern.
#[derive(Clone, Debug)]
pub(crate) struct Pattern {
    nodes: Vec<Node>,
    /// Lowercase literal bytes that every match starts with, for dispatch.
    pub prefix: Vec<u8>,
}

impl Pattern {
    /// A pattern that matches nothing: its one byte test has an empty set.
    pub(crate) fn never() -> Self {
        Self {
            nodes: vec![Node::Rep {
                set: Set::default(),
                min: 1,
                max: 1,
                lazy: false,
            }],
            prefix: Vec::new(),
        }
    }
}

struct Parser<'a> {
    src: &'a [u8],
    at: usize,
    captures: u32,
}

/// A pattern the parser does not understand.
#[derive(Debug)]
pub(crate) struct PatternError(pub String);

impl std::fmt::Display for PatternError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.0)
    }
}

impl Pattern {
    /// Compile `src`.
    ///
    /// # Errors
    /// When `src` uses syntax outside the supported subset.
    pub(crate) fn new(src: &str) -> Result<Self, PatternError> {
        let mut p = Parser {
            src: src.as_bytes(),
            at: 0,
            captures: 0,
        };
        let mut alts = p.alternation(false, false)?;
        if p.at != p.src.len() {
            return Err(PatternError(format!("unexpected ')' at {} in {src}", p.at)));
        }
        let nodes = if alts.len() == 1 {
            alts.pop().unwrap_or_default()
        } else {
            vec![Node::Group {
                alts,
                min: 1,
                max: 1,
                lazy: false,
                capture: false,
            }]
        };
        let prefix = literal_prefix(&nodes);
        Ok(Self { nodes, prefix })
    }

    /// Match at `pos`; returns the end of the match and the span of the first capture
    /// group, or of the whole match when the pattern has none.
    pub(crate) fn match_at(&self, text: &[u8], pos: usize) -> Option<(usize, (usize, usize))> {
        let mut caps = [usize::MAX; 2];
        let mut end = 0;
        let ok = run(&self.nodes, text, pos, &mut caps, &mut |e, _| {
            end = e;
            true
        });
        if !ok {
            return None;
        }
        let span = if caps[0] == usize::MAX || caps[1] == usize::MAX {
            (pos, end)
        } else {
            (caps[0], caps[1])
        };
        Some((end, span))
    }

    /// Bytes that a match can start with.
    pub(crate) fn first_set(&self) -> Set {
        first_set(&self.nodes).unwrap_or_else(|| {
            let mut all = Set::default();
            all.negate();
            all
        })
    }

    /// The byte sets of the first two positions of every match, as a list of
    /// alternatives: a pair `(b0, b1)` can start a match only when some entry has
    /// `b0` in its first set and `b1` in its second.
    pub(crate) fn head_pairs(&self) -> Vec<(Set, Set)> {
        let mut out = Vec::new();
        let mut budget = 10_000;
        heads(&self.nodes, Vec::new(), &mut out, &mut budget);
        out
    }

    /// A byte test at a fixed offset after the start that every match passes: a cheap
    /// filter for rules whose first byte is a broad class.
    pub(crate) fn probe(&self) -> Option<(usize, Set)> {
        let mut offset = 0;
        probe(&self.nodes, &mut offset).ok().flatten()
    }

    /// The shortest match length counted up to the first node that can match a byte of
    /// `stop`; a run of other bytes shorter than this cannot hold a match.
    pub(crate) fn solid_len(&self, stop: Set) -> usize {
        solid_len(&self.nodes, stop).0
    }

    /// Whether `text` at `pos` starts with the literal prefix, ignoring ASCII case.
    #[inline]
    pub(crate) fn prefix_at(&self, text: &[u8], pos: usize) -> bool {
        text.get(pos..pos + self.prefix.len())
            .is_some_and(|t| t.eq_ignore_ascii_case(&self.prefix))
    }

    /// Whether the whole of `text` matches.
    #[cfg(test)]
    pub fn full_match(&self, text: &[u8]) -> bool {
        let mut caps = [usize::MAX; 2];
        run(&self.nodes, text, 0, &mut caps, &mut |e, _| e == text.len())
    }
}

/// Collect into `out` the sets of the first two bytes along each path through `seq`,
/// after the sets in `acc`. A path that ends early, or a walk past `budget` steps,
/// allows any byte.
fn heads(seq: &[Node], acc: Vec<Set>, out: &mut Vec<(Set, Set)>, budget: &mut u32) {
    let mut any = Set::default();
    any.negate();
    let emit = |acc: &[Set], out: &mut Vec<(Set, Set)>| {
        let first = acc.first().copied().unwrap_or(any);
        let second = acc.get(1).copied().unwrap_or(any);
        out.push((first, second));
    };
    *budget = budget.saturating_sub(1);
    if acc.len() >= 2 || seq.is_empty() || *budget == 0 {
        emit(&acc, out);
        return;
    }
    let rest = seq[1..].to_vec();
    match &seq[0] {
        Node::WordBoundary | Node::Start => heads(&rest, acc, out, budget),
        Node::LineEnd | Node::End => emit(&acc, out),
        Node::Rep { set, min, max, .. } => {
            let need = 2 - acc.len();
            for c in 0..=usize::from(*max).min(need) {
                let mut a = acc.clone();
                a.extend(std::iter::repeat_n(*set, c));
                if c == need {
                    emit(&a, out);
                } else if c >= usize::from(*min) {
                    heads(&rest, a, out, budget);
                }
            }
        }
        Node::Group {
            alts,
            min,
            max,
            lazy,
            capture,
        } => {
            if *min == 0 {
                heads(&rest, acc.clone(), out, budget);
            }
            if *max == 0 {
                return;
            }
            for alt in alts {
                let mut s = alt.clone();
                if *max > 1 {
                    s.push(Node::Group {
                        alts: alts.clone(),
                        min: min.saturating_sub(1),
                        max: max - 1,
                        lazy: *lazy,
                        capture: *capture,
                    });
                }
                s.extend(rest.iter().cloned());
                heads(&s, acc.clone(), out, budget);
            }
        }
    }
}

/// Walk fixed-width nodes from `offset`: `Ok(Some(_))` is a narrow byte test at a fixed
/// offset, `Ok(None)` means the nodes ended without one, `Err(())` that the width varies.
fn probe(nodes: &[Node], offset: &mut usize) -> Result<Option<(usize, Set)>, ()> {
    for n in nodes {
        match n {
            Node::WordBoundary | Node::Start => {}
            Node::Rep { set, min, max, .. } if min == max => {
                if *offset > 0 && *min >= 1 && set.count() <= 2 {
                    return Ok(Some((*offset, *set)));
                }
                *offset += usize::from(*min);
            }
            Node::Rep { set, min, .. } if *offset > 0 && *min >= 1 && set.count() <= 2 => {
                return Ok(Some((*offset, *set)));
            }
            Node::Group {
                alts,
                min: 1,
                max: 1,
                ..
            } if alts.len() == 1 => {
                if let Some(found) = probe(&alts[0], offset)? {
                    return Ok(Some(found));
                }
            }
            Node::Rep { .. } | Node::Group { .. } | Node::LineEnd | Node::End => return Err(()),
        }
    }
    Ok(None)
}

/// Minimum length of `nodes` before a node that touches `stop`; the flag says whether
/// counting stopped there.
fn solid_len(nodes: &[Node], stop: Set) -> (usize, bool) {
    let mut acc = 0;
    for n in nodes {
        match n {
            Node::Rep { set, min, .. } => {
                if set.0.iter().zip(stop.0).any(|(a, b)| a & b != 0) {
                    return (acc, true);
                }
                acc += usize::from(*min);
            }
            Node::Group { alts, min, .. } => {
                let mut best = usize::MAX;
                let mut stopped = false;
                for alt in alts {
                    let (l, s) = solid_len(alt, stop);
                    best = best.min(l);
                    stopped |= s;
                }
                if *min == 0 {
                    // An optional group adds nothing, and what follows may be cut short.
                    if stopped {
                        return (acc, true);
                    }
                    continue;
                }
                if stopped {
                    return (acc + best, true);
                }
                acc += best * usize::from(*min);
            }
            Node::WordBoundary | Node::Start | Node::LineEnd | Node::End => {}
        }
    }
    (acc, false)
}

/// First bytes of `nodes`, or `None` when the sequence can match the empty string.
fn first_set(nodes: &[Node]) -> Option<Set> {
    let mut acc = Set::default();
    for n in nodes {
        match n {
            Node::WordBoundary | Node::Start | Node::LineEnd | Node::End => {}
            Node::Rep { set, min, .. } => {
                acc.union(*set);
                if *min > 0 {
                    return Some(acc);
                }
            }
            Node::Group { alts, min, .. } => {
                let mut nullable = *min == 0;
                for alt in alts {
                    match first_set(alt) {
                        Some(s) => acc.union(s),
                        None => nullable = true,
                    }
                }
                if !nullable {
                    return Some(acc);
                }
            }
        }
    }
    None
}

fn literal_prefix(nodes: &[Node]) -> Vec<u8> {
    let mut out = Vec::new();
    for n in nodes {
        match n {
            Node::WordBoundary | Node::Start if out.is_empty() => {}
            Node::Rep { set, min, max, .. } if *min == *max && *min >= 1 => {
                let mut one = *set;
                let low = if let Some(b) = one.single() {
                    b
                } else {
                    // A letter in both cases is still a literal for dispatch.
                    if one.count() != 2 {
                        return out;
                    }
                    match (b'a'..=b'z').find(|&b| one.has(b)) {
                        Some(b) if one.has(b.to_ascii_uppercase()) => b,
                        _ => return out,
                    }
                };
                one.fold_case();
                for _ in 0..*min {
                    out.push(low.to_ascii_lowercase());
                }
                if *min != 1 {
                    return out;
                }
            }
            Node::Group {
                alts,
                min: 1,
                max: 1,
                ..
            } if alts.len() == 1 => {
                let inner = literal_prefix(&alts[0]);
                let whole = inner.len() == alts[0].len();
                out.extend(inner);
                if !whole {
                    return out;
                }
            }
            Node::WordBoundary
            | Node::Start
            | Node::Rep { .. }
            | Node::Group { .. }
            | Node::LineEnd
            | Node::End => return out,
        }
    }
    out
}

type Cont<'c> = dyn FnMut(usize, &mut [usize; 2]) -> bool + 'c;

fn run(nodes: &[Node], text: &[u8], pos: usize, caps: &mut [usize; 2], k: &mut Cont<'_>) -> bool {
    let Some((first, rest)) = nodes.split_first() else {
        return k(pos, caps);
    };
    match first {
        Node::Rep {
            set,
            min,
            max,
            lazy,
        } => {
            let n = repeat_len(*set, usize::from(*max), text, pos);
            let min = usize::from(*min);
            if n < min {
                return false;
            }
            if *lazy {
                (min..=n).any(|c| run(rest, text, pos + c, caps, k))
            } else {
                (min..=n).rev().any(|c| run(rest, text, pos + c, caps, k))
            }
        }
        Node::Group {
            alts,
            min,
            max,
            lazy,
            capture,
        } => {
            let saved = *caps;
            if *capture {
                caps[0] = pos;
            }
            let ok = group(
                alts,
                (*min, *max, *lazy, *capture),
                0,
                text,
                pos,
                caps,
                &mut |e, c| {
                    if *capture {
                        c[1] = e;
                    }
                    run(rest, text, e, c, k)
                },
            );
            if !ok {
                *caps = saved;
            }
            ok
        }
        Node::WordBoundary => at_word_boundary(text, pos) && run(rest, text, pos, caps, k),
        Node::Start => (pos == 0 || text[pos - 1] == b'\n') && run(rest, text, pos, caps, k),
        Node::LineEnd => at_line_end(text, pos) && run(rest, text, pos, caps, k),
        Node::End => pos == text.len() && run(rest, text, pos, caps, k),
    }
}

/// `\b`: a word byte on exactly one side of `pos`.
fn at_word_boundary(text: &[u8], pos: usize) -> bool {
    let before = pos > 0 && is_word(text[pos - 1]);
    let after = pos < text.len() && is_word(text[pos]);
    before != after
}

/// `$`: the end of the text or of a line.
fn at_line_end(text: &[u8], pos: usize) -> bool {
    pos == text.len() || matches!(text[pos], b'\n' | b'\r')
}

/// How many bytes of `set` follow `pos`, at most `max`.
#[inline]
fn repeat_len(set: Set, max: usize, text: &[u8], pos: usize) -> usize {
    let limit = max.min(text.len().saturating_sub(pos));
    let mut n = 0;
    while n < limit && set.has(text[pos + n]) {
        n += 1;
    }
    n
}

fn group(
    alts: &[Vec<Node>],
    shape: (u16, u16, bool, bool),
    count: u16,
    text: &[u8],
    pos: usize,
    caps: &mut [usize; 2],
    k: &mut Cont<'_>,
) -> bool {
    let (min, max, lazy, _) = shape;
    let done_ok = count >= min;
    if lazy && done_ok && k(pos, caps) {
        return true;
    }
    if count < max {
        for alt in alts {
            let ok = run(alt, text, pos, caps, &mut |e, c| {
                // An empty iteration makes no progress: it may only end the repetition.
                if e == pos {
                    return count + 1 >= min && k(e, c);
                }
                group(alts, shape, count + 1, text, e, c, k)
            });
            if ok {
                return true;
            }
        }
    }
    !lazy && done_ok && k(pos, caps)
}

impl Parser<'_> {
    fn peek(&self) -> Option<u8> {
        self.src.get(self.at).copied()
    }

    fn eat(&mut self, s: &str) -> bool {
        if self.src[self.at..].starts_with(s.as_bytes()) {
            self.at += s.len();
            true
        } else {
            false
        }
    }

    fn err<T>(&self, what: &str) -> Result<T, PatternError> {
        Err(PatternError(format!(
            "{what} at {} in {}",
            self.at,
            String::from_utf8_lossy(self.src)
        )))
    }

    fn alternation(
        &mut self,
        mut ci: bool,
        mut dot_nl: bool,
    ) -> Result<Vec<Vec<Node>>, PatternError> {
        let mut alts = vec![Vec::new()];
        while let Some(b) = self.peek() {
            match b {
                b')' => break,
                b'|' => {
                    self.at += 1;
                    alts.push(Vec::new());
                }
                _ => {
                    if self.eat("(?i)") {
                        ci = true;
                        continue;
                    }
                    if self.eat("(?-i)") {
                        ci = false;
                        continue;
                    }
                    if self.eat("(?s)") {
                        dot_nl = true;
                        continue;
                    }
                    let atom = self.atom(ci, dot_nl)?;
                    let node = self.quantify(atom)?;
                    if let Some(last) = alts.last_mut() {
                        last.push(node);
                    }
                }
            }
        }
        Ok(alts)
    }

    /// The bounds of a quantifier at the cursor, or `None` when none follows.
    fn bounds(&mut self) -> Result<Option<(u16, u16)>, PatternError> {
        Ok(Some(match self.peek() {
            Some(b'*') => {
                self.at += 1;
                (0, MAX_REPEAT)
            }
            Some(b'+') => {
                self.at += 1;
                (1, MAX_REPEAT)
            }
            Some(b'?') => {
                self.at += 1;
                (0, 1)
            }
            Some(b'{') if self.src.get(self.at + 1).is_some_and(u8::is_ascii_digit) => {
                self.at += 1;
                let lo = self.number()?;
                let hi = if self.eat(",") {
                    if self.peek() == Some(b'}') {
                        MAX_REPEAT
                    } else {
                        self.number()?
                    }
                } else {
                    lo
                };
                if !self.eat("}") {
                    return self.err("expected '}'");
                }
                (lo, hi.min(MAX_REPEAT))
            }
            _ => return Ok(None),
        }))
    }

    fn quantify(&mut self, atom: Node) -> Result<Node, PatternError> {
        let Some((min, max)) = self.bounds()? else {
            return Ok(atom);
        };
        let lazy = self.eat("?");
        Ok(match atom {
            Node::Rep {
                set,
                min: 1,
                max: 1,
                ..
            } => Node::Rep {
                set,
                min,
                max,
                lazy,
            },
            Node::Group {
                alts,
                min: 1,
                max: 1,
                capture,
                ..
            } => Node::Group {
                alts,
                min,
                max,
                lazy,
                capture,
            },
            other @ (Node::Rep { .. }
            | Node::Group { .. }
            | Node::WordBoundary
            | Node::Start
            | Node::LineEnd
            | Node::End) => Node::Group {
                alts: vec![vec![other]],
                min,
                max,
                lazy,
                capture: false,
            },
        })
    }

    fn number(&mut self) -> Result<u16, PatternError> {
        let start = self.at;
        while self.peek().is_some_and(|b| b.is_ascii_digit()) {
            self.at += 1;
        }
        std::str::from_utf8(&self.src[start..self.at])
            .ok()
            .and_then(|s| s.parse().ok())
            .map_or_else(|| self.err("expected a number"), Ok)
    }

    fn atom(&mut self, ci: bool, dot_nl: bool) -> Result<Node, PatternError> {
        let one = |set: Set| Node::Rep {
            set,
            min: 1,
            max: 1,
            lazy: false,
        };
        let Some(b) = self.peek() else {
            return self.err("unexpected end");
        };
        self.at += 1;
        Ok(match b {
            b'(' => return self.group(ci, dot_nl),
            b'[' => {
                let mut set = self.class()?;
                if ci {
                    set.fold_case();
                }
                one(set)
            }
            b'.' => {
                let mut set = Set::default();
                set.negate();
                if !dot_nl {
                    set.0[0] &= !(1 << b'\n');
                }
                one(set)
            }
            b'^' => Node::Start,
            b'$' => Node::LineEnd,
            b'\\' => match self.peek() {
                Some(b'b') => {
                    self.at += 1;
                    Node::WordBoundary
                }
                Some(b'z') => {
                    self.at += 1;
                    Node::End
                }
                Some(b'A') => {
                    self.at += 1;
                    Node::Start
                }
                _ => {
                    let mut set = self.escape()?;
                    if ci {
                        set.fold_case();
                    }
                    one(set)
                }
            },
            _ => {
                let mut set = Set::default();
                set.add(b);
                if ci {
                    set.fold_case();
                }
                one(set)
            }
        })
    }

    fn group(&mut self, ci: bool, dot_nl: bool) -> Result<Node, PatternError> {
        let mut capture = false;
        let (mut gci, mut gnl) = (ci, dot_nl);
        if self.eat("?:") {
        } else if self.eat("?i:") {
            gci = true;
        } else if self.eat("?-i:") {
            gci = false;
        } else if self.eat("?s:") {
            gnl = true;
        } else if self.eat("?P<") {
            while self.peek().is_some_and(|b| b != b'>') {
                self.at += 1;
            }
            self.at += 1;
        } else if self.peek() == Some(b'?') {
            return self.err("unsupported group");
        } else {
            self.captures += 1;
            capture = self.captures == 1;
        }
        let alts = self.alternation(gci, gnl)?;
        if !self.eat(")") {
            return self.err("expected ')'");
        }
        Ok(Node::Group {
            alts,
            min: 1,
            max: 1,
            lazy: false,
            capture,
        })
    }

    fn escape(&mut self) -> Result<Set, PatternError> {
        let Some(b) = self.peek() else {
            return self.err("dangling escape");
        };
        self.at += 1;
        let mut set = Set::default();
        match b {
            b'd' => set = digit_set(),
            b'w' => set = word_set(),
            b's' => set = space_set(),
            b'D' | b'W' | b'S' => {
                set = match b {
                    b'D' => digit_set(),
                    b'W' => word_set(),
                    _ => space_set(),
                };
                set.negate();
            }
            b'n' => set.add(b'\n'),
            b'r' => set.add(b'\r'),
            b't' => set.add(b'\t'),
            b'x' => {
                let hex = self.src.get(self.at..self.at + 2).unwrap_or_default();
                let v = std::str::from_utf8(hex)
                    .ok()
                    .and_then(|h| u8::from_str_radix(h, 16).ok());
                let Some(v) = v else {
                    return self.err("bad \\x escape");
                };
                self.at += 2;
                set.add(v);
            }
            b if b.is_ascii_alphanumeric() => return self.err("unsupported escape"),
            b => set.add(b),
        }
        Ok(set)
    }

    fn class(&mut self) -> Result<Set, PatternError> {
        let negate = self.eat("^");
        let mut set = Set::default();
        let mut first = true;
        loop {
            let Some(b) = self.peek() else {
                return self.err("unterminated class");
            };
            if b == b']' && !first {
                self.at += 1;
                break;
            }
            first = false;
            if self.eat("[:alnum:]") {
                set.add_range(b'a', b'z');
                set.add_range(b'A', b'Z');
                set.add_range(b'0', b'9');
                continue;
            }
            self.at += 1;
            let lo = if b == b'\\' {
                let e = self.escape()?;
                if let Some(v) = e.single() {
                    v
                } else {
                    set.union(e);
                    continue;
                }
            } else {
                b
            };
            if self.peek() == Some(b'-') && self.src.get(self.at + 1).is_some_and(|&c| c != b']') {
                self.at += 1;
                let mut hi = self.peek().unwrap_or(lo);
                self.at += 1;
                if hi == b'\\' {
                    hi = self.escape()?.single().unwrap_or(lo);
                }
                set.add_range(lo, hi);
            } else {
                set.add(lo);
            }
        }
        if negate {
            set.negate();
        }
        Ok(set)
    }
}

#[cfg(test)]
mod tests {
    use super::Pattern;

    fn m(p: &str, t: &str) -> Option<(usize, (usize, usize))> {
        Pattern::new(p).unwrap().match_at(t.as_bytes(), 0)
    }

    #[test]
    fn literals_classes_and_counts() {
        assert_eq!(m("ghp_[0-9a-zA-Z]{4}", "ghp_aB3x!"), Some((8, (0, 8))));
        assert_eq!(m("ghp_[0-9a-zA-Z]{4}", "ghp_aB!"), None);
        assert_eq!(m(r"(?i)ab\d+", "AB123x"), Some((5, (0, 5))));
    }

    #[test]
    fn backtracking_capture_and_boundaries() {
        assert_eq!(
            m(r"\b(sk-[a-z_-]{3,10}AA)(?:[\x60'\s;]|$)", "sk-abc_AA x").map(|r| r.1),
            Some((0, 9))
        );
        assert_eq!(m(r"x[a-z]+?y", "xaaay"), Some((5, (0, 5))));
        assert_eq!(
            m(r"(?:-[0-9]{2}){3}-[a-z]+", "-12-34-56-ab"),
            Some((12, (0, 12)))
        );
        assert_eq!(m(r"a\b", "ab"), None);
        assert!(
            Pattern::new("([a-z]{2}(?-i:AB))")
                .unwrap()
                .full_match(b"xyAB")
        );
        assert!(
            !Pattern::new("([a-z]{2}(?-i:AB))")
                .unwrap()
                .full_match(b"xyab")
        );
    }

    #[test]
    fn prefixes() {
        assert_eq!(
            Pattern::new(r"\b(sk-ant-api03-[a-z]{3})").unwrap().prefix,
            b"sk-ant-api03-"
        );
        assert_eq!(Pattern::new(r"(?i)xoxe-\d").unwrap().prefix, b"xoxe-");
        assert_eq!(Pattern::new(r"(?:ghu|ghs)_x").unwrap().prefix, b"");
    }

    #[test]
    fn long_inputs_stay_bounded() {
        let t = "a".repeat(1_000_000);
        assert!(m("a+b", &t).is_none());
    }
}
