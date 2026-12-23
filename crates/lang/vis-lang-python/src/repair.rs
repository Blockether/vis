//! Bounded structural repairs for source that does not parse.
//!
//! The scanner is not a parser. Every proposal is rescanned and scored, and a
//! caller must parse the repaired text before writing or running it. A repair
//! never executes the source.

use std::collections::{HashMap, HashSet};

use crate::scanner::{Kind, Problem, Scanner, ident_part, ident_start};

/// The slugs of the repairs, by kind number.
pub const FIX_KINDS: [&str; 22] = [
    "triple-quote",
    "close-quote",
    "escape-quote",
    "extend-triple-quote",
    "swap-triple-quote",
    "close-triple-quote",
    "close-brackets",
    "replace-closer",
    "remove-closer",
    "remove-backslash",
    "trim-continuation",
    "newline-escapes",
    "unescape-quotes",
    "straight-quotes",
    "double-brace",
    "remove-brace",
    "remove-marker",
    "split-statement",
    "restore-newline",
    "literal-braces",
    "double-backslash",
    "escape-quotes",
];

/// The slugs of the problems, by scanner kind.
pub const PROBLEM_KINDS: [&str; 15] = [
    "unterminated-string",
    "unterminated-triple-string",
    "unclosed-bracket",
    "unmatched-closer",
    "mismatched-closer",
    "stray-backslash",
    "typographic-quote",
    "single-brace",
    "semicolon-in-brackets",
    "quote-marker",
    "compound-after-semicolon",
    "lost-newline",
    "literal-brace",
    "invalid-escape",
    "text-after-string",
];

pub const TRIPLE_QUOTE: usize = 0;
pub const CLOSE_QUOTE: usize = 1;
pub const ESCAPE_QUOTE: usize = 2;
pub const EXTEND_TRIPLE: usize = 3;
pub const SWAP_TRIPLE: usize = 4;
pub const CLOSE_TRIPLE: usize = 5;
pub const CLOSE_BRACKETS: usize = 6;
pub const REPLACE_CLOSER: usize = 7;
pub const REMOVE_CLOSER: usize = 8;
pub const REMOVE_BACKSLASH: usize = 9;
pub const TRIM_CONTINUATION: usize = 10;
pub const NEWLINE_ESCAPES: usize = 11;
pub const UNESCAPE_QUOTES: usize = 12;
pub const STRAIGHT_QUOTES: usize = 13;
pub const DOUBLE_BRACE: usize = 14;
pub const REMOVE_BRACE: usize = 15;
pub const REMOVE_MARKER: usize = 16;
pub const SPLIT_STATEMENT: usize = 17;
pub const RESTORE_NEWLINE: usize = 18;
pub const LITERAL_BRACES: usize = 19;
pub const DOUBLE_BACKSLASH: usize = 20;
pub const ESCAPE_QUOTES: usize = 21;

/// The kind number a statement-start suspicion carries.
const SUSPECT: usize = 100;
/// How many repairs one call may accept.
pub const MAX_FIXES: usize = 32;
/// How many problems one diagnosis reports.
pub const MAX_PROBLEMS: usize = 8;

/// One repair or one problem, in plain words.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Diagnostic {
    /// The kind slug.
    pub kind: String,
    /// 1-based line.
    pub line: usize,
    /// 1-based column, counted in UTF-16 units.
    pub column: usize,
    /// What was done or what is wrong.
    pub message: String,
}

/// What a repair pass found and did.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct RepairResult {
    /// The repaired source, or the source as given.
    pub source: String,
    /// Whether the source differs from what was given.
    pub changed: bool,
    /// Whether the delimiters are now balanced, which is not Python grammar.
    pub clean: bool,
    /// The repairs, in the order they were accepted.
    pub fixes: Vec<String>,
    /// The problems that were found.
    pub problems: Vec<Diagnostic>,
    /// The 1-based lines each repair touched.
    pub spans: Vec<(usize, usize)>,
}

impl RepairResult {
    /// The repair messages, in order.
    #[must_use]
    pub fn notes(&self) -> Vec<String> {
        self.fixes.clone()
    }
}

/// One proposed edit set, kept until a rescan proves it improves the source.
#[derive(Clone, Debug, Default)]
pub struct Candidate {
    kind: usize,
    ref1: usize,
    ref2: i64,
    edits: Vec<(usize, usize, String)>,
    then: Option<Box<Candidate>>,
    own: i64,
    scanner: Option<Scanner>,
}

impl Candidate {
    fn of(kind: usize, ref1: usize) -> Self {
        Self {
            kind,
            ref1,
            ref2: -1,
            ..Self::default()
        }
    }

    fn edit(mut self, at: usize, delete: usize, insert: impl Into<String>) -> Self {
        self.edits.push((at, delete, insert.into()));
        self
    }

    /// The edits in the order they apply to the source.
    /// Set the size of the text the candidate rewrites in place.
    fn own(mut self, value: usize) -> Self {
        self.own = i64::try_from(value).unwrap_or(0);
        self
    }

    fn ordered(&self) -> Vec<(usize, usize, String)> {
        let mut edits = self.edits.clone();
        edits.sort_by_key(|edit| (edit.0, edit.1));
        edits
    }

    /// `source` with these edits applied.
    fn apply(&self, source: &[char]) -> Vec<char> {
        let mut out = Vec::with_capacity(source.len());
        let mut previous = 0;
        for (at, delete, insert) in self.ordered() {
            let at = at.min(source.len());
            out.extend(source.get(previous.min(at)..at).unwrap_or_default());
            out.extend(insert.chars());
            previous = at + delete;
        }
        out.extend(source.get(previous..).unwrap_or_default());
        out
    }

    /// Where `pos` was before these edits, as seen through them.
    fn back(&self, pos: usize) -> usize {
        let mut shift: isize = 0;
        for (at, delete, insert) in self.ordered() {
            let start = at as isize + shift;
            if (pos as isize) < start {
                break;
            }
            if (pos as isize) < start + insert.chars().count() as isize {
                return at;
            }
            shift += insert.chars().count() as isize - delete as isize;
        }
        (pos as isize - shift).max(0) as usize
    }
}

/// Find a triple delimiter while each candidate end only moves forward.
struct Triple {
    s: Vec<char>,
    start: usize,
    quotes: [Quote; 2],
}

/// How far the search for a triple of one quote char has read.
struct Quote {
    char: char,
    next: usize,
    run: usize,
    tripled: bool,
}

impl Triple {
    fn new(source: &[char], start: usize, quote: char) -> Self {
        Self {
            s: source.to_vec(),
            start,
            quotes: [quote, if quote == '\'' { '"' } else { '\'' }].map(|char| Quote {
                char,
                next: start,
                run: 0,
                tripled: false,
            }),
        }
    }

    /// The quote char that opens a fresh triple, or nothing when none is free.
    fn quote(&mut self, end: usize) -> String {
        for quote in &mut self.quotes {
            if end > self.start && self.s.get(end - 1) == Some(&quote.char) {
                continue;
            }
            while !quote.tripled && quote.next < end {
                let char = self.s.get(quote.next).copied().unwrap_or('\0');
                if char == '\\' {
                    quote.next += 2;
                    quote.run = 0;
                } else {
                    quote.run = if char == quote.char { quote.run + 1 } else { 0 };
                    quote.tripled = quote.run >= 3;
                    quote.next += 1;
                }
            }
            if !quote.tripled {
                return quote.char.to_string();
            }
        }
        String::new()
    }
}

/// A scanner problem, or a statement-start suspicion when `kind` is none.
#[derive(Clone, Debug)]
struct Issue {
    kind: Option<Kind>,
    pos: usize,
    at: usize,
    opened: Vec<usize>,
}

impl Issue {
    fn of(kind: Kind, problem: &crate::scanner::Problem) -> Self {
        Self {
            kind: Some(kind),
            pos: problem.pos,
            at: problem.at.unwrap_or(usize::MAX),
            opened: problem.opened.clone(),
        }
    }

    fn suspect(pos: usize, opened: Vec<usize>) -> Self {
        Self {
            kind: None,
            pos,
            at: usize::MAX,
            opened,
        }
    }
}

fn starts(s: &[char], pat: &[char], at: usize) -> bool {
    s.get(at..at + pat.len()) == Some(pat)
}

/// Item `at` of the open brackets, or the start of the source.
fn nth(opened: &[usize], at: usize) -> usize {
    opened.get(at).copied().unwrap_or(0)
}

/// `a, b and c`.
fn listed(parts: &[String]) -> String {
    match parts {
        [] => String::new(),
        [one] => one.clone(),
        [head @ .., last] => format!("{} and {last}", head.join(", ")),
    }
}

fn triple_at(s: &[char], at: usize, quote: char) -> bool {
    starts(s, &[quote, quote, quote], at)
}

/// A scanner with `candidate` applied, and the work budget that run costs.
fn rescan_into(budget: &mut i64, candidate: &Candidate, scanner: &Scanner) -> Scanner {
    let applied = candidate.apply(scanner.text());
    *budget -= applied.len() as i64;
    Scanner::new(&applied.into_iter().collect::<String>()).scan()
}

/// The rank of one scanned source: fewer problems, then fewer suspicions.
fn first_reported(scanner: &Scanner) -> Option<Problem> {
    scanner
        .problems()
        .iter()
        .min_by_key(|problem| reported(scanner, &Issue::of(problem.kind, problem)))
        .cloned()
}

fn score(scanner: &Scanner) -> (i64, usize, i64) {
    let hard: i64 = scanner
        .problems()
        .iter()
        .map(|problem| {
            if problem.kind == Kind::UnterminatedTriple {
                1 + i64::try_from(scanner.lines() - scanner.line_of(problem.pos)).unwrap_or(0)
            } else {
                1
            }
        })
        .sum();
    (hard, scanner.suspects().len(), 0)
}

fn reported(scanner: &Scanner, issue: &Issue) -> usize {
    if issue.kind == Some(Kind::Unclosed) {
        scanner.len() + issue.pos
    } else {
        issue.pos
    }
}

/// One repair pass over one source, bounded by a work budget.
#[derive(Debug)]
pub struct Work {
    first: Scanner,
    sc: Scanner,
    error_line: usize,
    budget: i64,
    fixes: Vec<String>,
    log: Vec<(usize, usize, usize)>,
    spans: Vec<(usize, usize)>,
    problem: Issue,
    problem_line: isize,
    #[expect(
        dead_code,
        reason = "repair.py keeps the open-quote line cache; the Rust path rebuilds it per call."
    )]
    open_lines: Option<HashMap<char, HashSet<usize>>>,
}

impl Work {
    fn new(first: Scanner, error_line: usize) -> Self {
        let budget = 64 * i64::try_from(first.len().max(4096)).unwrap_or(i64::MAX / 64);
        Self {
            sc: first.clone(),
            first,
            error_line,
            budget,
            fixes: Vec::new(),
            log: Vec::new(),
            spans: Vec::new(),
            problem: Issue::suspect(0, Vec::new()),
            problem_line: -1,
            open_lines: None,
        }
    }

    fn s(&self) -> &[char] {
        self.sc.text()
    }

    fn n(&self) -> usize {
        self.sc.len()
    }

    fn ch(&self, pos: usize) -> char {
        self.s().get(pos).copied().unwrap_or('\0')
    }

    fn run(&mut self) {
        let mut current_score = score(&self.sc);
        let mut skipped: HashSet<(usize, u8)> = HashSet::new();
        let mut fixed = 0;
        while fixed < MAX_FIXES && self.budget > 0 && self.pick(&skipped) {
            self.budget -= i64::try_from(self.sc.problems().len()).unwrap_or(0);
            let mut best: Option<Candidate> = None;
            let mut best_score = (current_score.0, current_score.1, -1_i64);
            for mut candidate in self.candidates() {
                if self.budget <= 0 {
                    break;
                }
                let following = rescan_into(&mut self.budget, &candidate, &self.sc);
                let next_score = if candidate.kind == TRIPLE_QUOTE {
                    self.chained(&mut candidate, &following, 0)
                } else if candidate.kind == EXTEND_TRIPLE {
                    self.extended(&mut candidate, &following, 0)
                } else {
                    score(&following)
                };
                if next_score < best_score {
                    best_score = next_score;
                    candidate.scanner = Some(following);
                    best = Some(candidate);
                }
            }
            let Some(best) = best else {
                skipped.insert((
                    self.to_original(self.problem.pos),
                    issue_code(&self.problem),
                ));
                continue;
            };
            let mut cursor = Some(Box::new(best));
            while let Some(candidate) = cursor {
                cursor = candidate.then.clone();
                self.accept(&candidate);
            }
            current_score = best_score;
            skipped.clear();
            fixed += 1;
        }
    }

    fn chained(
        &mut self,
        candidate: &mut Candidate,
        scanner: &Scanner,
        depth: usize,
    ) -> (i64, usize, i64) {
        let current = score(scanner);
        let mut best = (current.0, current.1, candidate.own);
        let end = candidate.edits.get(1).map_or(0, |edit| edit.0) + 5;
        let problem = first_reported(scanner);
        let Some(problem) = problem else {
            return best;
        };
        if depth >= 4
            || self.budget <= 0
            || problem.kind != Kind::UnterminatedString
            || problem.pos < end
            || scanner.line_of(problem.pos) != scanner.line_of(end.saturating_sub(1))
        {
            return best;
        }
        let mut tried = 0;
        for following in self.follow(scanner, &problem) {
            if following.kind != TRIPLE_QUOTE {
                continue;
            }
            if tried == 3 || self.budget <= 0 {
                break;
            }
            tried += 1;
            let mut following = following;
            let next_scanner = rescan_into(&mut self.budget, &following, scanner);
            let next = self.chained(&mut following, &next_scanner, depth + 1);
            let next = (next.0, next.1, next.2 + candidate.own);
            if next < best {
                best = next;
                following.scanner = Some(next_scanner);
                candidate.then = Some(Box::new(following));
            }
        }
        best
    }

    fn extended(
        &mut self,
        candidate: &mut Candidate,
        scanner: &Scanner,
        depth: usize,
    ) -> (i64, usize, i64) {
        let best = score(scanner);
        let Some(problem) = first_reported(scanner) else {
            return best;
        };
        if depth >= 4 || self.budget <= 0 || problem.kind != Kind::UnterminatedTriple {
            return best;
        }
        let mut best = best;
        let mut tried = 0;
        for following in self.follow(scanner, &problem) {
            if following.kind != EXTEND_TRIPLE {
                continue;
            }
            if tried == 4 || self.budget <= 0 {
                break;
            }
            tried += 1;
            let mut following = following;
            let next_scanner = rescan_into(&mut self.budget, &following, scanner);
            let next = self.extended(&mut following, &next_scanner, depth + 1);
            if next < best {
                best = next;
                following.scanner = Some(next_scanner);
                candidate.then = Some(Box::new(following));
            }
        }
        best
    }

    /// The candidates that answer `problem`, seen as if it were the live one.
    fn follow(&mut self, scanner: &Scanner, problem: &Problem) -> Vec<Candidate> {
        let previous_scanner = std::mem::replace(&mut self.sc, scanner.clone());
        let previous = std::mem::replace(&mut self.problem, Issue::of(problem.kind, problem));
        let mut candidates = Vec::new();
        if problem.kind == Kind::UnterminatedTriple {
            self.unterminated_triple(&mut candidates);
        } else {
            self.unterminated(&mut candidates);
        }
        self.sc = previous_scanner;
        self.problem = previous;
        candidates
    }
}

/// The index of a scanner kind, as `range(15)` numbers it in `repair.py`.
fn kind_index(kind: Kind) -> u8 {
    match kind {
        Kind::UnterminatedString => 0,
        Kind::UnterminatedTriple => 1,
        Kind::Unclosed => 2,
        Kind::Unmatched => 3,
        Kind::Mismatched => 4,
        Kind::StrayBackslash => 5,
        Kind::TypographicQuote => 6,
        Kind::FStringBrace => 7,
        Kind::Semicolon => 8,
        Kind::Marker => 9,
        Kind::CompoundAfterSemicolon => 10,
        Kind::LostNewline => 11,
        Kind::FStringField => 12,
        Kind::InvalidEscape => 13,
        Kind::TextAfterString => 14,
    }
}

/// The number a skipped issue reports under: its kind, or `SUSPECT`.
fn issue_code(issue: &Issue) -> u8 {
    issue.kind.map_or(SUSPECT as u8, kind_index)
}

impl Work {
    /// Take the next issue to repair, or `false` when nothing plausibly is left.
    fn pick(&mut self, skipped: &std::collections::HashSet<(usize, u8)>) -> bool {
        let mut best: Option<Issue> = None;
        for problem in self.sc.problems() {
            let issue = Issue::of(problem.kind, problem);
            if skipped.contains(&(self.to_original(issue.pos), issue_code(&issue))) {
                continue;
            }
            if best
                .as_ref()
                .is_none_or(|kept| reported(&self.sc, &issue) < reported(&self.sc, kept))
            {
                best = Some(issue);
            }
        }
        if let Some(issue) = best {
            self.problem = issue;
            self.problem_line = -1;
            return true;
        }
        if !self.first.problems().is_empty() {
            return false;
        }
        let mut found = false;
        for (line, opened) in self.sc.suspects().to_vec() {
            if skipped.contains(&(self.to_original(self.sc.line_start(line)), SUSPECT as u8)) {
                continue;
            }
            if !near(&self.sc, line, &opened, self.error_line) {
                continue;
            }
            self.problem = Issue::suspect(self.sc.line_start(line), opened);
            self.problem_line = isize::try_from(line).unwrap_or(-1);
            found = true;
            break;
        }
        found
    }

    /// The one-step repairs of the current problem, best first.
    fn candidates(&mut self) -> Vec<Candidate> {
        let mut out: Vec<Candidate> = Vec::new();
        if self.problem.kind.is_some() {
            self.short_triple(&mut out);
        }
        let pos = self.problem.pos;
        match self.problem.kind {
            None => {
                self.move_close(self.problem_line, &self.problem.opened.clone(), &mut out);
            }
            Some(Kind::UnterminatedString) => self.unterminated(&mut out),
            Some(Kind::UnterminatedTriple) => self.unterminated_triple(&mut out),
            Some(Kind::Unclosed) => self.unclosed(&mut out),
            Some(Kind::Unmatched) => out.push(Candidate::of(REMOVE_CLOSER, pos).edit(pos, 1, "")),
            Some(Kind::Mismatched) => self.mismatched(&mut out),
            Some(Kind::StrayBackslash) => self.backslash(&mut out),
            Some(Kind::TypographicQuote) => self.typographic(&mut out),
            Some(Kind::Semicolon) => self.semicolon(&mut out),
            Some(Kind::Marker) => {
                let (mut start, mut end) = (pos, pos);
                while end < self.n() && matches!(self.ch(end), '>' | '\u{ab}' | '\u{bb}') {
                    end += 1;
                }
                if end < self.n() && self.ch(end) == ' ' {
                    end += 1;
                } else if start > 0 && self.ch(start - 1) == ' ' {
                    start -= 1;
                }
                out.push(Candidate::of(REMOVE_MARKER, pos).edit(start, end - start, ""));
            }
            Some(Kind::CompoundAfterSemicolon) => {
                let mut end = pos + 1;
                while end < self.n() && matches!(self.ch(end), ' ' | '\t') {
                    end += 1;
                }
                let indent = self.indent_of(pos);
                out.push(Candidate::of(SPLIT_STATEMENT, pos).edit(
                    pos,
                    end - pos,
                    format!("\n{indent}"),
                ));
            }
            Some(Kind::LostNewline) => {
                let indent = self.indent_of(pos);
                out.push(Candidate::of(RESTORE_NEWLINE, pos).edit(pos, 1, format!("\n{indent}")));
            }
            Some(Kind::FStringBrace) => {
                out.push(Candidate::of(DOUBLE_BRACE, pos).edit(pos, 0, "}"));
                out.push(Candidate::of(REMOVE_BRACE, pos).edit(pos, 1, ""));
            }
            Some(Kind::FStringField) => self.literal_braces(&mut out),
            Some(Kind::InvalidEscape) => {
                out.push(Candidate::of(DOUBLE_BACKSLASH, pos).edit(pos, 0, "\\"));
            }
            Some(Kind::TextAfterString) => self.quoted_text(&mut out),
        }
        out
    }

    /// The position in the first source that `pos` in the current source came from.
    fn to_original(&self, pos: usize) -> usize {
        let mut pos = isize::try_from(pos).unwrap_or(isize::MAX);
        for (at, delete, inserted) in self.log.iter().rev() {
            let (at, delete, inserted) = (
                isize::try_from(*at).unwrap_or(0),
                isize::try_from(*delete).unwrap_or(0),
                isize::try_from(*inserted).unwrap_or(0),
            );
            if pos >= at + inserted {
                pos += delete - inserted;
            } else if pos > at {
                pos = at;
            }
        }
        usize::try_from(pos.max(0)).unwrap_or(0)
    }

    /// The 1-based line of a position in the current source.
    fn line(&self, pos: usize) -> usize {
        self.first.line_of(self.to_original(pos)) + 1
    }

    /// The 1-based column of a position in the current source.
    fn column(&self, pos: usize) -> usize {
        self.first.column(self.to_original(pos))
    }

    /// Where the edits of `candidate` are, in words.
    fn places(&self, candidate: &Candidate) -> String {
        let edits = candidate.ordered();
        let first = edits.first().cloned().unwrap_or((0, 0, String::new()));
        let last = edits.last().cloned().unwrap_or_else(|| first.clone());
        let one = self.line(first.0) == self.line(last.0);
        if edits.len() > 4 {
            return if one {
                format!(
                    "from column {} to column {}",
                    self.column(first.0),
                    self.column(last.0)
                )
            } else {
                format!(
                    "from line {}, column {} to line {}, column {}",
                    self.line(first.0),
                    self.column(first.0),
                    self.line(last.0),
                    self.column(last.0)
                )
            };
        }
        let mut parts: Vec<String> = Vec::new();
        for (at, _, _) in &edits {
            parts.push(if self.line(*at) == self.line(first.0) {
                format!("column {}", self.column(*at))
            } else {
                format!("line {}, column {}", self.line(*at), self.column(*at))
            });
        }
        if parts.len() > 1 {
            let numbers = parts
                .iter()
                .map(|part| part.trim_start_matches("column ").to_owned())
                .collect::<Vec<_>>();
            format!("at columns {}", listed(&numbers))
        } else {
            format!("at {}", listed(&parts))
        }
    }
}

impl Work {
    /// The message of one fix, as the model reads it.
    fn describe(&self, candidate: &Candidate) -> String {
        let s = self.s();
        let edits = candidate.ordered();
        let first = edits.first().cloned().unwrap_or((0, 0, String::new()));
        let ref2 = if candidate.ref2 >= 0 {
            usize::try_from(candidate.ref2).unwrap_or(0)
        } else {
            candidate.ref1
        };
        let at = if matches!(
            candidate.kind,
            ESCAPE_QUOTE | ESCAPE_QUOTES | EXTEND_TRIPLE | SWAP_TRIPLE
        ) {
            ref2
        } else {
            first.0
        };
        let column = self.column(at);
        let line = self.line(at);
        let ch = |pos: usize| s.get(pos).copied().unwrap_or(' ');
        let text = |from: usize, to: usize| {
            s.get(from..to.min(s.len()))
                .unwrap_or_default()
                .iter()
                .collect::<String>()
        };
        let insert = first.2.clone();
        let message = match candidate.kind {
            TRIPLE_QUOTE => format!(
                "made the string at column {column} triple-quoted ({insert}) because its text continues onto the next lines; it now ends on line {}",
                self.line(ref2)
            ),
            CLOSE_QUOTE => format!("added the missing closing {insert} at column {column}"),
            ESCAPE_QUOTE => format!(
                "escaped the {} at column {column} that ended the string early",
                ch(ref2)
            ),
            EXTEND_TRIPLE => format!(
                "completed the closing {} at column {column} of the triple-quoted string from line {}",
                ch(ref2).to_string().repeat(3),
                self.line(candidate.ref1)
            ),
            SWAP_TRIPLE => format!(
                "changed the closing {} at column {column} to {insert} to match the string from line {}",
                text(ref2, ref2 + 3),
                self.line(candidate.ref1)
            ),
            CLOSE_TRIPLE => format!(
                "added the missing closing {insert} at column {column} for the triple-quoted string from line {}",
                self.line(candidate.ref1)
            ),
            CLOSE_BRACKETS => {
                let what = if insert.chars().count() == 1 {
                    format!("'{}'", ch(candidate.ref1))
                } else {
                    "the brackets".to_owned()
                };
                let mut said = format!(
                    "added '{insert}' at column {column} to close {what} from line {}",
                    self.line(candidate.ref1)
                );
                for (index, (at, _, _)) in edits.iter().enumerate().skip(1) {
                    said.push_str(if index == 1 {
                        ", and removed the extra '"
                    } else {
                        ", '"
                    });
                    said.push_str(&format!("{}' on line {}", ch(*at), self.line(*at)));
                }
                said
            }
            REPLACE_CLOSER => format!(
                "replaced '{}' at column {column} with '{insert}' to match '{}' from line {}",
                ch(candidate.ref1),
                ch(ref2),
                self.line(ref2)
            ),
            REMOVE_CLOSER => format!(
                "removed the unmatched '{}' at column {column}",
                ch(candidate.ref1)
            ),
            REMOVE_BACKSLASH => format!("removed the stray backslash at column {column}"),
            TRIM_CONTINUATION => format!(
                "removed the spaces after the line-continuation backslash at column {}",
                column.saturating_sub(1)
            ),
            NEWLINE_ESCAPES => "turned the literal \\n outside strings into line breaks".to_owned(),
            UNESCAPE_QUOTES => format!(
                "removed the backslashes before quotes outside strings, from column {column}"
            ),
            STRAIGHT_QUOTES => {
                format!("replaced the typographic quotes at column {column} with straight quotes")
            }
            DOUBLE_BRACE => format!("doubled the single '}}' at column {column} in the f-string"),
            REMOVE_BRACE => format!("removed the single '}}' at column {column} in the f-string"),
            LITERAL_BRACES => {
                let middle = match edits.len() {
                    0 | 1 => "",
                    2 => " and its closing '}'",
                    _ => ", its closing '}' and the braces between them",
                };
                format!(
                    "doubled the '{{' at column {column}{middle} in the f-string, which held text rather than an expression"
                )
            }
            DOUBLE_BACKSLASH => format!(
                "doubled the backslash at column {column} so the string keeps it as text instead of an invalid escape"
            ),
            ESCAPE_QUOTES => {
                let count = inserts(candidate);
                let amount = if count > 4 {
                    format!("{count} ")
                } else {
                    String::new()
                };
                format!(
                    "escaped the {amount}{} {} so the string keeps them as text",
                    ch(ref2),
                    self.places(candidate)
                )
            }
            REMOVE_MARKER => format!(
                "removed the quote marker {} at column {}",
                ch(candidate.ref1),
                self.column(candidate.ref1)
            ),
            SPLIT_STATEMENT => {
                format!("moved the statement after ';' at column {column} onto its own line")
            }
            _ => format!("turned the 'n' at column {column} back into the line break it stood for"),
        };
        format!("line {line}: {message}")
    }

    /// Record `candidate` as accepted, and move to the source it produces.
    fn accept(&mut self, candidate: &Candidate) {
        self.fixes.push(self.describe(candidate));
        for (at, delete, _) in candidate.ordered() {
            let last = at + delete.saturating_sub(1);
            self.spans.push((self.line(at), self.line(last)));
        }
        for (at, delete, insert) in candidate.ordered().into_iter().rev() {
            self.log.push((at, delete, insert.chars().count()));
        }
        if let Some(scanner) = candidate.scanner.clone() {
            self.sc = scanner;
        }
    }
}

/// How many edits of `candidate` insert the escaped quote.
fn inserts(candidate: &Candidate) -> usize {
    candidate.ordered().len()
}

/// Whether the issue can be the one the reported error is about.
fn near(scanner: &Scanner, line: usize, opened: &[usize], error_line: usize) -> bool {
    if error_line == 0 {
        return true;
    }
    let Some(first) = opened.first() else {
        return true;
    };
    let start = scanner.line_of(*first) + 1;
    start <= error_line && error_line <= line + 1
}

/// The closer that matches `opener`, or a space.
fn closer_of(opener: char) -> char {
    match opener {
        '(' => ')',
        '[' => ']',
        '{' => '}',
        ')' => '(',
        ']' => '[',
        '}' => '{',
        other => other,
    }
}

impl Work {
    /// The position of the `at` of the current problem, or the end of the source.
    fn at(&self) -> usize {
        if self.problem.at == usize::MAX {
            self.n()
        } else {
            self.problem.at
        }
    }

    /// The end of the string that starts at `pos`, escapes and triples included.
    fn skip_string(&self, pos: usize) -> usize {
        let s = self.s();
        let quote = self.ch(pos);
        let triple = triple_at(s, pos, quote);
        let mut end = pos + if triple { 3 } else { 1 };
        while end < self.n() {
            if self.ch(end) == '\\' {
                end += 1;
            } else if self.ch(end) == '\n' && !triple {
                return end;
            } else if self.ch(end) == quote && (!triple || triple_at(s, end, quote)) {
                return end + if triple { 3 } else { 1 };
            }
            end += 1;
        }
        self.n()
    }

    /// The first quote at or after `pos`.
    fn quote_at(&self, pos: usize) -> usize {
        let mut pos = pos;
        while pos < self.n() && self.ch(pos) != '\'' && self.ch(pos) != '"' {
            pos += 1;
        }
        pos.min(self.n().saturating_sub(1))
    }

    /// The leading whitespace of the line that holds `pos`.
    fn indent_of(&self, pos: usize) -> String {
        let start = self.sc.line_start(self.sc.line_of(pos));
        let mut end = start;
        while end < self.n() && matches!(self.ch(end), ' ' | '\t') {
            end += 1;
        }
        self.slice(start, end)
    }

    /// The text of `from..to`.
    fn slice(&self, from: usize, to: usize) -> String {
        let s = self.s();
        s.get(from..to.min(s.len()))
            .unwrap_or_default()
            .iter()
            .collect()
    }

    /// `end` without the whitespace before it.
    fn trim_end(&self, start: usize, end: usize) -> usize {
        let mut end = end;
        while end > start && matches!(self.ch(end - 1), ' ' | '\t' | '\r' | '\x0c' | '\n') {
            end -= 1;
        }
        end
    }

    /// The closers for `opened[start..]`, innermost first.
    fn closers(&self, opened: &[usize], start: usize) -> String {
        opened
            .iter()
            .skip(start)
            .rev()
            .map(|pos| closer_of(self.ch(*pos)))
            .collect()
    }

    /// Whether the text at `pos` may follow a statement.
    fn plausible_end(&self, pos: usize) -> bool {
        let mut pos = pos;
        while pos < self.n() && matches!(self.ch(pos), ' ' | '\t') {
            pos += 1;
        }
        if pos >= self.n() {
            return true;
        }
        let ch = self.ch(pos);
        if ",)]}:;.+%*=#\n\r<>!".contains(ch) {
            return true;
        }
        if !crate::scanner::ident_start(ch) {
            return false;
        }
        let mut end = pos;
        while end < self.n() && crate::scanner::ident_part(self.ch(end)) {
            end += 1;
        }
        let word = self.slice(pos, end);
        matches!(
            word.as_str(),
            "if" | "else" | "for" | "in" | "is" | "and" | "or" | "not"
        )
    }

    /// Where a closer can be inserted before `line`, or -1.
    fn insertion_before(&self, line: usize) -> isize {
        for previous in (0..line).rev() {
            let ends = if previous + 1 < self.sc.lines() {
                self.sc.line_depth(previous + 1) >= 0
            } else {
                self.sc.ends_in_code()
            };
            if !ends {
                return -1;
            }
            let start = self.sc.line_start(previous);
            let comment = self.sc.line_comment(previous);
            let end = if comment >= 0 {
                usize::try_from(comment).unwrap_or(start)
            } else {
                self.sc.line_end(previous)
            };
            let mut end = self.trim_end(start, end);
            let continued = previous + 1 < self.sc.lines() && self.sc.line_cont(previous + 1);
            if continued && end > start && self.ch(end - 1) == '\\' {
                end = self.trim_end(start, end - 1);
            }
            if end > start {
                return isize::try_from(end).unwrap_or(-1);
            }
        }
        -1
    }

    /// Whether the text from `start` to `end` is a value, so a string there ends an expression.
    fn opens_value(&self, start: usize, end: usize) -> bool {
        let mut end = end;
        while end > start && matches!(self.ch(end - 1), ' ' | '\t') {
            end -= 1;
        }
        end > start && ":=,([{".contains(self.ch(end - 1))
    }

    /// The string that is not closed on its line: close it, escape it, or make it triple.
    fn unterminated(&mut self, out: &mut Vec<Candidate>) {
        let pos = self.problem.pos;
        let qp = self.quote_at(pos);
        let quote = self.ch(qp);
        let line_start = self.sc.line_start(self.sc.line_of(qp));
        let (mut end, mut made) = (qp, 0);
        while end >= line_start && made < 2 {
            if self.ch(end) == quote {
                let mut start = end;
                while start > line_start && self.ch(start - 1) == quote {
                    start -= 1;
                }
                if end - start == 3 && (start == 0 || self.ch(start - 1) != '\\') {
                    out.push(
                        Candidate {
                            ref2: start as i64,
                            ..Candidate::of(ESCAPE_QUOTE, pos)
                        }
                        .edit(start, 0, "\\"),
                    );
                    made += 1;
                }
                end = start;
            }
            if end == 0 {
                break;
            }
            end -= 1;
        }
        let mut end = self.trim_end(qp + 1, self.at());
        out.push(Candidate::of(CLOSE_QUOTE, pos).edit(end, 0, quote.to_string()));
        let mut k = end;
        for _ in 0..4 {
            if k <= qp + 1 || !")]},;:".contains(self.ch(k - 1)) {
                break;
            }
            k -= 1;
            while k > qp + 1 && matches!(self.ch(k - 1), ' ' | '\t') {
                k -= 1;
            }
            out.push(Candidate::of(CLOSE_QUOTE, pos).edit(k, 0, quote.to_string()));
        }
        self.earlier_quote(out, qp);
        let mut made = 0;
        end = qp.saturating_sub(1);
        while end > line_start && made < 3 {
            let after = self.ch(end + 1);
            if self.ch(end) == quote && after.is_alphabetic() && self.ch(end - 1).is_alphabetic() {
                out.push(
                    Candidate {
                        ref2: end as i64,
                        ..Candidate::of(ESCAPE_QUOTE, pos)
                    }
                    .edit(end, 0, "\\"),
                );
                made += 1;
            }
            end -= 1;
        }
        let mut triple: Option<Triple> = None;
        let mut end = self.at();
        let mut found = 0;
        while end < self.n() && found < 8 {
            if self.ch(end) == '\\' {
                end += 2;
                continue;
            }
            if self.ch(end) != quote {
                end += 1;
                continue;
            }
            let mut run = 1;
            while end + run < self.n() && self.ch(end + run) == quote {
                run += 1;
            }
            if run == 1 && self.plausible_end(end + 1) {
                let needle = triple.get_or_insert_with(|| Triple::new(self.s(), qp + 1, quote));
                let delimiter = needle.quote(end);
                if !delimiter.is_empty()
                    && let Some(own) = end.checked_sub(qp + 1)
                {
                    out.push(
                        Candidate {
                            ref2: end as i64,
                            ..Candidate::of(TRIPLE_QUOTE, pos)
                        }
                        .edit(qp, 1, delimiter.repeat(3))
                        .edit(end, 1, delimiter.repeat(3))
                        .own(own),
                    );
                    found += 1;
                }
            }
            end += run;
        }
    }

    /// The triple-quoted string that is never closed: extend, swap or close its delimiter.
    /// How many times `quote` repeats starting at `at` (1, 2 or 3).
    fn quote_run(&self, at: usize, quote: char) -> usize {
        let mut run = 0;
        while at + run < self.n() && self.ch(at + run) == quote {
            run += 1;
        }
        run
    }

    fn unterminated_triple(&mut self, out: &mut Vec<Candidate>) {
        let pos = self.problem.pos;
        let qp = self.quote_at(pos);
        let quote = self.ch(qp);
        let other = if quote == '\'' { '"' } else { '\'' };
        let mut ends: Vec<(usize, usize)> = Vec::new();
        let mut end = qp + 3;
        while end < self.n() {
            if self.ch(end) == '\\' {
                end += 1;
            } else if self.ch(end) == quote {
                let mut run = 1;
                while end + run < self.n() && self.ch(end + run) == quote {
                    run += 1;
                }
                if run < 3 && self.plausible_end(end + run) {
                    ends.push((EXTEND_TRIPLE, end));
                }
                end += run - 1;
            } else if self.ch(end) == other && triple_at(self.s(), end, other) {
                if self.plausible_end(end + 3) {
                    ends.push((SWAP_TRIPLE, end));
                }
                end += 2;
            }
            end += 1;
        }
        for (index, &(kind, at)) in ends.iter().enumerate() {
            if index >= 4 && index + 4 < ends.len() {
                continue;
            }
            let candidate = Candidate {
                ref2: at as i64,
                ..Candidate::of(kind, pos)
            };
            out.push(if kind == EXTEND_TRIPLE {
                let run = self.quote_run(at, quote);
                candidate.edit(at + run, 0, quote.to_string().repeat(3 - run))
            } else {
                candidate.edit(at, 3, quote.to_string().repeat(3))
            });
        }
        let end = self.trim_end(qp + 3, self.n());
        out.push(Candidate::of(CLOSE_TRIPLE, pos).edit(end, 0, quote.to_string().repeat(3)));
        let mut k = end;
        for _ in 0..4 {
            if k <= qp + 3 || !")]},;:".contains(self.ch(k - 1)) {
                break;
            }
            k -= 1;
            while k > qp + 3 && matches!(self.ch(k - 1), ' ' | '\t') {
                k -= 1;
            }
            out.push(Candidate::of(CLOSE_TRIPLE, pos).edit(k, 0, quote.to_string().repeat(3)));
        }
    }
}

impl Work {
    /// The `ESCAPE_QUOTES` family: text that closed a quote early was meant as text.
    fn quoted_text(&mut self, out: &mut Vec<Candidate>) {
        let pos = self.problem.pos;
        let at = self.at();
        if at >= self.n() || pos >= self.n() {
            return;
        }
        let quote = self.ch(at);
        if self.ch(pos) == 'n'
            && self
                .sc
                .problems()
                .iter()
                .any(|problem| problem.kind == Kind::LostNewline && problem.pos == pos)
        {
            out.push(Candidate::of(RESTORE_NEWLINE, pos).edit(pos, 1, "\n"));
        }
        let triple = pos.saturating_sub(at) >= 6
            && triple_at(self.s(), at, quote)
            && self.slice(pos - 3, pos - 1) == quote.to_string().repeat(2);
        let width = if triple { 3 } else { 1 };
        let limit = if triple {
            self.n()
        } else {
            self.sc.line_end(self.sc.line_of(pos))
        };
        let mut start = pos - width;
        let pairs = !self.open_on_line(pos, quote);
        let mut candidate = Candidate {
            ref2: start as i64,
            ..Candidate::of(ESCAPE_QUOTES, pos)
        };
        while pairs && candidate.edits.len() < 32 {
            let middle = self.delimiter(start + width, limit, quote, width);
            let end = if middle < 0 {
                -1
            } else {
                self.delimiter(middle as usize + width, limit, quote, width)
            };
            self.budget -=
                (if end < 0 { limit } else { end as usize }).saturating_sub(start) as i64;
            if end < 0 {
                break;
            }
            candidate = candidate
                .edit(start, 0, "\\")
                .edit(middle as usize, 0, "\\");
            if !self.sc.touches(end as usize + width) {
                out.push(candidate);
                break;
            }
            start = end as usize;
        }
        if width == 1 && pos > 1 && self.ch(pos - 2).is_alphabetic() && self.ch(pos).is_alphabetic()
        {
            out.push(
                Candidate {
                    ref2: (pos - 1) as i64,
                    ..Candidate::of(ESCAPE_QUOTE, pos)
                }
                .edit(pos - 1, 0, "\\"),
            );
        }
    }

    /// Whether a string that starts on this line is left open on it.
    fn open_on_line(&self, pos: usize, quote: char) -> bool {
        let line = self.first.line_of(self.to_original(pos));
        let text = self.first.text();
        self.first.problems().iter().any(|problem| {
            if problem.kind != Kind::UnterminatedString || self.first.line_of(problem.pos) != line {
                return false;
            }
            text.iter()
                .skip(problem.pos)
                .find(|found| **found == '\'' || **found == '"')
                .is_some_and(|found| *found == quote)
        })
    }

    /// The next unescaped `quote` from `start` before `limit`, or -1.
    fn delimiter(&self, start: usize, limit: usize, quote: char, width: usize) -> isize {
        let mut pos = start;
        while pos < limit {
            if self.ch(pos) == '\\' {
                pos += 2;
                continue;
            }
            if self.ch(pos) == quote
                && (width == 1 || (pos + 2 < limit && triple_at(self.s(), pos, quote)))
            {
                return isize::try_from(pos).unwrap_or(-1);
            }
            pos += 1;
        }
        -1
    }

    /// An f-string field that holds text: double the braces around it.
    fn literal_braces(&mut self, out: &mut Vec<Candidate>) {
        let start = self.problem.pos;
        let at = self.at();
        let quote = self.ch(at);
        let triple = triple_at(self.s(), at, quote);
        let mut end: isize = -1;
        let mut pos = start + 1;
        let mut depth = 0_i32;
        while pos < self.n() {
            let c = self.ch(pos);
            if c == '\\' {
                if pos + 1 < self.n() && !"{}".contains(self.ch(pos + 1)) {
                    pos += 1;
                }
            } else if (c == quote && (!triple || triple_at(self.s(), pos, quote)))
                || (c == '\n' && !triple)
            {
                break;
            } else if c == '{' {
                depth += 1;
            } else if c == '}' {
                if depth == 0 {
                    end = isize::try_from(pos).unwrap_or(-1);
                    break;
                }
                depth -= 1;
            }
            pos += 1;
        }
        let mut candidate = Candidate::of(LITERAL_BRACES, start).edit(start, 0, "{");
        if end >= 0 {
            candidate = candidate.edit(end as usize, 0, "}");
        }
        out.push(candidate);
        if end >= 0 {
            let mut doubled = Candidate::of(LITERAL_BRACES, start);
            let mut at_pos = start;
            while at_pos <= end as usize && at_pos < self.n() {
                let c = self.ch(at_pos);
                if c == '\\' && at_pos + 1 < self.n() && !"{}".contains(self.ch(at_pos + 1)) {
                    at_pos += 2;
                    continue;
                }
                if c == '{' || c == '}' {
                    doubled = doubled.edit(at_pos, 0, c.to_string());
                }
                at_pos += 1;
            }
            if doubled.edits.len() > 2 {
                out.push(doubled);
            }
        }
    }
}

impl Work {
    fn current(&self) -> String {
        self.sc.text().iter().collect()
    }

    fn move_close(&mut self, line: isize, opened: &[usize], out: &mut Vec<Candidate>) {
        if line < 0 || opened.is_empty() {
            return;
        }
        let insertion = self.insertion_before(line as usize);
        if insertion < 0 || insertion as usize <= *opened.last().unwrap_or(&0) {
            return;
        }
        let insertion = insertion as usize;
        let mut candidate = Candidate::of(CLOSE_BRACKETS, nth(opened, 0)).edit(
            insertion,
            0,
            self.closers(opened, 0),
        );
        let start = insertion + opened.len();
        for _ in opened {
            if self.budget <= 0 {
                break;
            }
            let following = rescan_into(&mut self.budget, &candidate, &self.sc);
            let Some(problem) = following
                .problems()
                .iter()
                .filter(|p| p.pos >= start)
                .min_by_key(|p| p.pos)
            else {
                break;
            };
            if problem.kind != Kind::Unmatched {
                break;
            }
            let original = candidate.back(problem.pos);
            candidate = candidate.edit(original, 1, "");
        }
        out.push(candidate);
    }

    fn unclosed(&mut self, out: &mut Vec<Candidate>) {
        let opened: Vec<usize> = self
            .sc
            .problems()
            .iter()
            .filter(|p| p.kind == Kind::Unclosed)
            .map(|p| p.pos)
            .collect();
        if opened.is_empty() {
            return;
        }
        let mut made = 0;
        for (line, brackets) in self.sc.suspects().to_vec() {
            if made >= 3 {
                break;
            }
            if brackets.contains(&self.problem.pos) {
                let before = out.len();
                self.move_close(line as isize, &brackets, out);
                if out.len() > before {
                    made += 1;
                }
            }
        }
        let last = *opened.last().unwrap_or(&0);
        let n = self.n();
        self.sibling(last, n, out);
        let line = self.sc.line_of(last);
        let insertion = self.insertion_before(self.sc.lines());
        if insertion >= 0 && insertion as usize > last {
            out.push(Candidate::of(CLOSE_BRACKETS, nth(&opened, 0)).edit(
                insertion as usize,
                0,
                self.closers(&opened, 0),
            ));
        }
        let mut start = opened.len() - 1;
        while start > 0 && self.sc.line_of(nth(&opened, start - 1)) == line {
            start -= 1;
        }
        let earlier = self.insertion_before(line + 1);
        if earlier >= 0 && earlier as usize > last && earlier != insertion {
            out.push(Candidate::of(CLOSE_BRACKETS, nth(&opened, start)).edit(
                earlier as usize,
                0,
                self.closers(&opened, start),
            ));
        }
    }

    fn semicolon(&mut self, out: &mut Vec<Candidate>) {
        let opened = self.problem.opened.clone();
        if opened.is_empty() {
            return;
        }
        let pos = self.problem.pos;
        let mut made = 0;
        for (line, brackets) in self.sc.suspects().to_vec() {
            if made >= 2 {
                break;
            }
            if self.sc.line_start(line) < pos && brackets.contains(opened.last().unwrap_or(&0)) {
                let before = out.len();
                self.move_close(line as isize, &brackets, out);
                if out.len() > before {
                    made += 1;
                }
            }
        }
        let last = *opened.last().unwrap_or(&0);
        self.sibling(last, pos, out);
        let insertion = self.trim_end(last + 1, pos);
        out.push(Candidate::of(CLOSE_BRACKETS, nth(&opened, 0)).edit(
            insertion,
            0,
            self.closers(&opened, 0),
        ));
    }
}

impl Work {
    fn string_closer(&mut self, closer: char, out: &mut Vec<Candidate>) {
        let opener = closer_of(closer);
        let at = self.at();
        let limit = self.problem.pos;
        let n = self.n();
        let mut pos = at + 1;
        let mut depth = 0i64;
        while pos < limit && pos < n {
            let c = self.ch(pos);
            if matches!(c, '\'' | '"') {
                let end = self.skip_string(pos);
                let mut after = end;
                while after < n && matches!(self.ch(after), ' ' | '\t') {
                    after += 1;
                }
                if depth == 1
                    && after < limit
                    && self.ch(after) == closer
                    && end > pos + 1
                    && self.ch(end - 1) == c
                {
                    let content = self.slice(pos + 1, end - 1);
                    if content.matches(opener).count() > content.matches(closer).count() {
                        out.push(Candidate::of(REMOVE_CLOSER, after).edit(after, 1, ""));
                        return;
                    }
                }
                pos = end.saturating_sub(1);
            } else if c == '#' {
                while pos < n && self.ch(pos) != '\n' {
                    pos += 1;
                }
            } else if matches!(c, '(' | '[' | '{') {
                depth += 1;
            } else if matches!(c, ')' | ']' | '}') {
                depth -= 1;
                if depth < 0 {
                    return;
                }
            }
            pos += 1;
        }
    }

    fn mismatched(&mut self, out: &mut Vec<Candidate>) {
        let pos = self.problem.pos;
        let at = self.at();
        let opened = self.problem.opened.clone();
        let ch = self.ch(pos);
        let mut j: isize = opened.len() as isize - 2;
        while j >= 0 && closer_of(self.ch(nth(&opened, j as usize))) != ch {
            j -= 1;
        }
        self.string_closer(ch, out);
        if j >= 0 && ch == '}' {
            self.key_after_comma(&opened, j as usize + 1, out);
        }
        self.sibling(at, pos, out);
        if j >= 0 {
            let start = j as usize + 1;
            out.push(Candidate::of(CLOSE_BRACKETS, nth(&opened, start)).edit(
                pos,
                0,
                self.closers(&opened, start),
            ));
        }
        let mut replaced =
            Candidate::of(REPLACE_CLOSER, pos).edit(pos, 1, closer_of(self.ch(at)).to_string());
        replaced.ref2 = at as i64;
        out.push(replaced);
        out.push(Candidate::of(REMOVE_CLOSER, pos).edit(pos, 1, ""));
        let first_line = self.sc.line_of(at);
        let last_line = self.sc.line_of(pos);
        let mut made = 0;
        for (line, brackets) in self.sc.suspects().to_vec() {
            if made >= 2 {
                break;
            }
            if first_line < line && line <= last_line && brackets.contains(&at) {
                let before = out.len();
                self.move_close(line as isize, &brackets, out);
                if out.len() > before {
                    made += 1;
                }
            }
        }
    }
}

impl Work {
    fn key_after_comma(&mut self, opened: &[usize], start: usize, out: &mut Vec<Candidate>) {
        let mut level = 0usize;
        let mut nest = 0i64;
        let mut comma: isize = -1;
        let limit = self.problem.pos;
        let n = self.n();
        let mut pos = opened.get(start).copied().unwrap_or(0) + 1;
        while pos < limit && pos < n {
            let c = self.ch(pos);
            if c == '#' {
                while pos < n && self.ch(pos) != '\n' {
                    pos += 1;
                }
                continue;
            }
            if let Some(end) = self.quote_end(pos) {
                if comma >= 0 {
                    let mut after = end;
                    while after < n && matches!(self.ch(after), ' ' | '\t') {
                        after += 1;
                    }
                    let brace = opened
                        .get(start + level)
                        .is_some_and(|at| self.ch(*at) == '{');
                    if after + 1 < limit
                        && self.ch(after) == ':'
                        && self.ch(after + 1) != '='
                        && !brace
                    {
                        let anchor = opened.get(start).copied().unwrap_or(0);
                        let end =
                            self.closers(opened.get(..start + level + 1).unwrap_or(opened), start);
                        out.push(Candidate::of(CLOSE_BRACKETS, anchor).edit(
                            self.trim_end(anchor + 1, comma as usize),
                            0,
                            end,
                        ));
                        return;
                    }
                    comma = -1;
                }
                pos = end;
                continue;
            }
            if ")]}".contains(c) {
                comma = -1;
                nest -= 1;
                if nest < 0 {
                    return;
                }
            } else if matches!(c, '(' | '[' | '{') {
                comma = -1;
                if opened.get(start + level + 1).copied() == Some(pos) {
                    level += 1;
                } else {
                    nest += 1;
                }
            } else if c == ',' {
                comma = if nest == 0 { pos as isize } else { -1 };
            } else if !matches!(c, ' ' | '\t' | '\n' | '\r') {
                comma = -1;
            }
            pos += 1;
        }
    }

    fn sibling(&mut self, opener: usize, limit: usize, out: &mut Vec<Candidate>) {
        if self.ch(opener) != '(' {
            return;
        }
        let mut start = opener;
        while start > 0 && (ident_part(self.ch(start - 1)) || self.ch(start - 1) == '.') {
            start -= 1;
        }
        if start >= opener || !ident_start(self.ch(start)) {
            return;
        }
        let n = self.n();
        let mut depth = 0i64;
        let mut pos = opener + 1;
        while pos < n {
            let c = self.ch(pos);
            if let Some(end) = self.quote_end(pos) {
                pos = end;
                continue;
            }
            if c == '#' {
                while pos < n && self.ch(pos) != '\n' {
                    pos += 1;
                }
                continue;
            }
            if matches!(c, '(' | '[' | '{') {
                depth += 1;
            } else if ")]}".contains(c) {
                depth -= 1;
                if depth < 0 {
                    return;
                }
            } else if c == ',' && depth == 0 {
                let mut after = pos + 1;
                while after < n && matches!(self.ch(after), ' ' | '\t' | '\n' | '\r') {
                    after += 1;
                }
                let mut k = 0;
                while start + k < opener
                    && after + k < limit
                    && self.ch(after + k) == self.ch(start + k)
                {
                    k += 1;
                }
                if start + k == opener && after + k < limit && self.ch(after + k) == '(' {
                    out.push(Candidate::of(CLOSE_BRACKETS, opener).edit(pos, 0, ")"));
                    return;
                }
            }
            pos += 1;
        }
    }
}

impl Work {
    /// The end of the string that starts at `pos`, when `pos` holds a quote.
    fn quote_end(&self, pos: usize) -> Option<usize> {
        let ch = self.ch(pos);
        if ch == '\'' || ch == '"' {
            Some(self.skip_string(pos))
        } else {
            None
        }
    }

    fn backslash(&mut self, out: &mut Vec<Candidate>) {
        let pos = self.problem.pos;
        let line = self.sc.line_of(pos);
        let line_end = self.sc.line_end(line);
        let mut next = self.ch(pos + 1);
        if next == '\0' {
            next = '\n';
        }
        if next == '\'' || next == '"' {
            let mut candidate = Candidate::of(UNESCAPE_QUOTES, pos);
            let mut k = pos;
            while k + 1 < line_end {
                let quote = self.ch(k + 1);
                if self.ch(k) == '\\' {
                    if matches!(quote, '\'' | '"') {
                        candidate = candidate.edit(k, 1, "");
                    }
                    k += 1;
                }
                k += 1;
            }
            if !candidate.edits.is_empty() {
                out.push(candidate);
            }
        } else if next == 'n' {
            let mut candidate = Candidate::of(NEWLINE_ESCAPES, pos);
            for problem in self.sc.problems() {
                if problem.kind == Kind::StrayBackslash
                    && self.sc.line_of(problem.pos) == line
                    && self.ch(problem.pos + 1) == 'n'
                {
                    candidate = candidate.edit(problem.pos, 2, "\n");
                }
            }
            if !candidate.edits.is_empty() {
                out.push(candidate);
            }
        }
        let mut k = pos + 1;
        while self.ch(k) == ' ' || self.ch(k) == '\t' {
            k += 1;
        }
        if k > pos + 1 && (k >= self.n() || self.ch(k) == '\n' || self.ch(k) == '\r') {
            out.push(Candidate::of(TRIM_CONTINUATION, pos).edit(pos + 1, k - pos - 1, ""));
        }
        out.push(Candidate::of(REMOVE_BACKSLASH, pos).edit(pos, 1, ""));
    }

    fn typographic(&mut self, out: &mut Vec<Candidate>) {
        let pos = self.problem.pos;
        let quote = self.ch(pos);
        let straight = if quote == '\u{2018}' || quote == '\u{2019}' {
            '\''
        } else {
            '"'
        };
        let end = self.sc.line_end(self.sc.line_of(pos));
        let mut k = pos + 1;
        while k < end {
            if self.ch(k) == quote {
                out.push(
                    Candidate::of(STRAIGHT_QUOTES, pos)
                        .edit(pos, 1, straight.to_string())
                        .edit(k, 1, straight.to_string()),
                );
                break;
            }
            k += 1;
        }
        out.push(Candidate::of(STRAIGHT_QUOTES, pos).edit(pos, 1, straight.to_string()));
    }

    fn short_triple(&mut self, out: &mut Vec<Candidate>) {
        self.budget -= self.problem.pos as i64;
        let limit = self.problem.pos;
        let mut pos = 0usize;
        let mut made = 0usize;
        while pos < limit && made < 8 {
            let ch = self.ch(pos);
            if ch == '\\' {
                pos += 2;
                continue;
            }
            if ch == '#' {
                while pos < self.n() && self.ch(pos) != '\n' {
                    pos += 1;
                }
                continue;
            }
            if ch == '\'' || ch == '"' {
                let end = self.skip_string(pos);
                if end >= pos + 6
                    && end <= limit
                    && triple_at(self.s(), pos, ch)
                    && self.ch(end - 3) == ch
                    && self.ch(end - 2) == ch
                    && self.ch(end - 1) == ch
                    && self.opens_value(pos + 3, end - 3)
                {
                    let mut k = pos + 3;
                    while k < end - 3 && made < 8 {
                        if self.ch(k) == '\\' {
                            k += 2;
                            continue;
                        }
                        if self.ch(k) == ch {
                            let run = self.quote_run(k, ch);
                            if run < 3 && ")]}".contains(self.ch(k + run)) {
                                out.push(
                                    Candidate {
                                        ref2: k as i64,
                                        ..Candidate::of(EXTEND_TRIPLE, pos)
                                    }
                                    .edit(
                                        k + run,
                                        0,
                                        ch.to_string().repeat(3 - run),
                                    ),
                                );
                                made += 1;
                            }
                            k += run;
                            continue;
                        }
                        k += 1;
                    }
                }
                pos = end;
                continue;
            }
            pos += 1;
        }
    }

    fn ends_in_code(&mut self, out: &mut Vec<Candidate>, start: usize, end: usize) {
        let quote = self.ch(start);
        if triple_at(self.s(), start, quote) || end == 0 {
            return;
        }
        let mut pos = end - 1;
        let mut code = false;
        while pos > start + 1 {
            let before = self.ch(pos - 1);
            if !",([{)]}: \t".contains(before) {
                break;
            }
            if ",([{".contains(before) {
                code = true;
            }
            pos -= 1;
        }
        if code && pos > start + 1 && self.ch(pos - 1) != '\\' {
            out.push(Candidate::of(CLOSE_QUOTE, start).edit(pos, 0, quote.to_string()));
        }
    }

    fn swallowed(&mut self, out: &mut Vec<Candidate>, start: isize, end: usize, made: &mut usize) {
        if start < 0 {
            return;
        }
        let start = start as usize;
        let quote = self.ch(start);
        if triple_at(self.s(), start, quote) {
            return;
        }
        let mut pos = start + 2;
        while pos + 1 < end && *made < 4 {
            let before = self.ch(pos - 1);
            if ")]}".contains(self.ch(pos)) && before != ' ' && before != '\t' {
                out.push(Candidate::of(CLOSE_QUOTE, start).edit(pos, 0, quote.to_string()));
                *made += 1;
            }
            pos += 1;
        }
    }

    fn earlier_quote(&mut self, out: &mut Vec<Candidate>, qp: usize) {
        let line = self.sc.line_of(qp);
        if self.sc.line_depth(line) < 0 {
            return;
        }
        let mut ends = Vec::new();
        let mut recent = [None, None];
        let mut pos = self.sc.line_start(line);
        while pos < qp {
            let ch = self.ch(pos);
            if ch == '#' {
                return;
            }
            if matches!(ch, '\'' | '"') {
                let end = self.skip_string(pos);
                if end > qp || end < pos + 2 || self.ch(end - 1) != ch {
                    return;
                }
                if ends.len() < 2 {
                    self.ends_in_code(&mut ends, pos, end);
                }
                recent = [Some((pos, end)), recent[0]];
                pos = end;
            } else {
                pos += 1;
            }
        }
        let mut made = 0;
        for (start, end) in recent.into_iter().flatten() {
            self.swallowed(out, start as isize, end, &mut made);
        }
        out.extend(ends);
    }
}

/// The diagnostic of one problem, with the tool's own words.
#[must_use]
pub fn describe_problem(scanner: &Scanner, problem: &Problem) -> Diagnostic {
    let line = scanner.line_of(problem.pos);
    let column = scanner.column(problem.pos);
    let s = scanner.text();
    let at = problem.at.unwrap_or(problem.pos);
    let char_at = |pos: usize| s.get(pos).copied().unwrap_or(' ');
    let kind = match problem.kind {
        Kind::UnterminatedString => {
            let mut end = problem.pos;
            while end < s.len() && !matches!(char_at(end), '\'' | '"') {
                end += 1;
            }
            let what = if s
                .get(problem.pos..end)
                .unwrap_or_default()
                .iter()
                .any(|ch| matches!(ch, 'f' | 't' | 'F' | 'T'))
            {
                "f-string"
            } else {
                "string"
            };
            format!("the {what} is not closed on its line")
        }
        Kind::UnterminatedTriple => "the triple-quoted string is never closed".to_owned(),
        Kind::Unclosed => format!("'{}' is never closed", char_at(problem.pos)),
        Kind::Unmatched => format!("'{}' has no opening bracket", char_at(problem.pos)),
        Kind::Mismatched => format!(
            "'{}' does not match '{}' from line {}, column {}",
            char_at(problem.pos),
            char_at(at),
            scanner.line_of(at) + 1,
            scanner.column(at)
        ),
        Kind::StrayBackslash => "backslash outside a string; there it may only end a line".to_owned(),
        Kind::TypographicQuote => format!(
            "typographic quote {}; Python needs straight quotes (' or \")",
            char_at(problem.pos)
        ),
        Kind::Semicolon => format!(
            "';' ends the statement while '{}' from line {}, column {} is still open",
            char_at(at),
            scanner.line_of(at) + 1,
            scanner.column(at)
        ),
        Kind::FStringBrace => "single '}' in an f-string; write '}}' for a literal brace".to_owned(),
        Kind::FStringField => {
            "'{' opens an f-string field that holds no Python expression; write '{{' and '}}' for literal braces".to_owned()
        }
        Kind::InvalidEscape => {
            let escaped = s.get(problem.pos + 1).copied().unwrap_or(' ');
            format!(
                "'\\{escaped}' is not a valid escape; write '\\\\{escaped}' to keep the backslash, or use a raw string"
            )
        }
        Kind::TextAfterString => {
            let opener = scanner.line_of(at);
            let extra = if opener == line {
                String::new()
            } else {
                format!("line {}, ", opener + 1)
            };
            format!(
                "the string from {extra}column {} ends right before this text",
                scanner.column(at)
            )
        }
        Kind::Marker => format!("'{}' is a quote marker, not Python; remove it", char_at(problem.pos)),
        Kind::CompoundAfterSemicolon => {
            "a compound statement cannot follow ';'; start it on its own line".to_owned()
        }
        Kind::LostNewline => {
            let before = problem.pos.checked_sub(1).map_or(' ', char_at);
            format!("'n' right after '{before}' looks like a \\n that lost its backslash")
        }
    };
    Diagnostic {
        kind: PROBLEM_KINDS
            .get(kind_index(problem.kind) as usize)
            .copied()
            .unwrap_or_default()
            .to_owned(),
        line: line + 1,
        column,
        message: format!("line {}, column {column}: {kind}", line + 1),
    }
}

/// The problems of a scan, or the open brackets a statement left behind.
#[must_use]
pub fn diagnose(scanner: &Scanner, error_line: isize) -> Vec<Diagnostic> {
    let mut problems: Vec<&Problem> = scanner.problems().iter().collect();
    problems.sort_by_key(|problem| problem.pos);
    if !problems.is_empty() {
        return problems
            .into_iter()
            .take(MAX_PROBLEMS)
            .map(|problem| describe_problem(scanner, problem))
            .collect();
    }
    let s = scanner.text();
    let mut found = Vec::new();
    for (line, opened) in scanner.suspects() {
        if found.len() >= 3 {
            break;
        }
        if !near(
            scanner,
            *line,
            opened,
            usize::try_from(error_line).unwrap_or(0),
        ) {
            continue;
        }
        let pos = *opened.last().unwrap_or(&0);
        found.push(Diagnostic {
            kind: "open-bracket-at-statement".to_owned(),
            line: line + 1,
            column: 1,
            message: format!(
                "line {} starts a new statement while '{}' from line {}, column {} is still open",
                line + 1,
                s.get(pos).copied().unwrap_or(' '),
                scanner.line_of(pos) + 1,
                scanner.column(pos)
            ),
        });
    }
    found
}

/// The repaired source of `source`, and what the repair did.
#[must_use]
pub fn repair(source: &str) -> RepairResult {
    repair_with(source, 0)
}

/// `repair` for a caller that knows the line of the error.
#[must_use]
pub fn repair_with(source: &str, error_line: isize) -> RepairResult {
    let first = Scanner::new(source).scan();
    let problems = diagnose(&first, error_line);
    if problems.is_empty() {
        return RepairResult {
            source: source.to_owned(),
            changed: false,
            clean: true,
            fixes: Vec::new(),
            problems,
            spans: Vec::new(),
        };
    }
    let mut work = Work::new(first, usize::try_from(error_line).unwrap_or(0));
    work.run();
    let text = work.current();
    RepairResult {
        source: text.clone(),
        changed: text != source,
        clean: work.sc.problems().is_empty(),
        fixes: work.fixes.clone(),
        problems,
        spans: work.spans.clone(),
    }
}

/// A repair worth offering for edited text, or `None`.
///
/// `spans` are the edited lines, as 0-based `(first, last)` pairs. `parses_clean`
/// tells whether Python accepts a text; a proposal must parse and must stay
/// inside the edited lines, and a text that already parses is never repaired.
#[must_use]
pub fn repair_source(
    source: &str,
    spans: &[(usize, usize)],
    parses_clean: &dyn Fn(&str) -> bool,
) -> Option<RepairResult> {
    if parses_clean(source) {
        return None;
    }
    let result = repair(source);
    for (first, last) in &result.spans {
        let inside = spans
            .iter()
            .any(|(start, end)| first >= start && last <= end);
        if !inside {
            return None;
        }
    }
    (result.changed && !result.notes().is_empty() && result.clean && parses_clean(&result.source))
        .then_some(result)
}
