use regex_automata::meta::Regex as Automaton;
use std::{ops::Range, sync::OnceLock};

/// A compiled pattern. A pattern with a lookaround, which the linear engine cannot
/// run, uses a backtracking engine with a step limit, as the schema contract accepts it.
#[derive(Debug)]
pub(crate) enum Regex {
    Linear(Automaton),
    Backtracking(fancy_regex::Regex),
}

impl Regex {
    pub(crate) fn is_match(&self, text: &str) -> bool {
        match self {
            Self::Linear(regex) => regex.is_match(text),
            Self::Backtracking(regex) => regex.is_match(text).unwrap_or(false),
        }
    }
}

fn lookaround(pattern: &str) -> bool {
    ["(?=", "(?!", "(?<=", "(?<!"]
        .iter()
        .any(|open| pattern.contains(open))
}

const SPACE: &str =
    r"\t\n\x0B\f\r \x{a0}\x{1680}\x{2000}-\x{200a}\x{2028}\x{2029}\x{202f}\x{205f}\x{3000}\x{feff}";

/// `\1` or `\k<name>` outside a class: only the backtracking engine runs them.
fn backreference(pattern: &str) -> bool {
    let mut chars = pattern.chars();
    let mut class = false;
    while let Some(c) = chars.next() {
        match c {
            '\\' => match chars.next() {
                Some('1'..='9' | 'k') if !class => return true,
                _ => {}
            },
            '[' => class = true,
            ']' => class = false,
            _ => {}
        }
    }
    false
}

/// A find pattern read as VS Code reads it: a JavaScript regex with the `u` and `m` flags,
/// and `i` unless the find matches case.
pub struct FindRegex(Regex);

impl std::fmt::Debug for FindRegex {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("FindRegex")
    }
}

impl FindRegex {
    /// None when the pattern does not compile; a pattern still being typed finds nothing.
    pub fn new(pattern: &str, match_case: bool) -> Option<Self> {
        let flags = if match_case { "(?m)" } else { "(?mi)" };
        let translated = format!("{flags}{}", translate(pattern));
        let regex = if lookaround(pattern) || backreference(pattern) {
            Regex::Backtracking(
                fancy_regex::RegexBuilder::new(&translated)
                    .backtrack_limit(100_000)
                    .build()
                    .ok()?,
            )
        } else {
            Regex::Linear(
                Automaton::builder()
                    .configure(Automaton::config().nfa_size_limit(Some(512 * 1024)))
                    .build(&translated)
                    .ok()?,
            )
        };
        Some(Self(regex))
    }

    /// Byte ranges of the matches, left to right. An empty match marks no text and is left out.
    pub fn find_iter(&self, text: &str) -> Vec<Range<usize>> {
        match &self.0 {
            Regex::Linear(regex) => regex
                .find_iter(text)
                .map(|found| found.range())
                .filter(|range| !range.is_empty())
                .collect(),
            // A pattern past the step limit stops where it is, as a find with no more matches.
            Regex::Backtracking(regex) => regex
                .find_iter(text)
                .map_while(Result::ok)
                .map(|found| found.range())
                .filter(|range| !range.is_empty())
                .collect(),
        }
    }
}

/// A pattern of a contract, compiled at its first use.
#[derive(Debug)]
pub struct Pattern {
    text: Box<str>,
    compiled: OnceLock<Option<Regex>>,
}

impl Pattern {
    #[must_use]
    pub fn new(text: &str) -> Self {
        Self {
            text: text.into(),
            compiled: OnceLock::new(),
        }
    }

    /// Whether the pattern is in `text`. Nothing fits a pattern that does not compile.
    #[must_use]
    pub fn is_in(&self, text: &str) -> bool {
        let compiled = self.compiled.get_or_init(|| compile(&self.text).ok());
        compiled.as_ref().is_some_and(|regex| regex.is_match(text))
    }
}

pub(crate) fn compile(pattern: &str) -> Result<Regex, &'static str> {
    if lookaround(pattern) {
        let translated = translate(pattern);
        if let Ok(regex) = fancy_regex::RegexBuilder::new(&translated)
            .backtrack_limit(100_000)
            .build()
        {
            return Ok(Regex::Backtracking(regex));
        }
    }
    // These limits are on compiled data, not on how many bytes the caller's
    // input may have. Matching remains linear in the input length.
    Automaton::builder()
        .configure(
            Automaton::config()
                .nfa_size_limit(Some(512 * 1024))
                .hybrid_cache_capacity(64 * 1024),
        )
        .build(&translate(pattern))
        .map(Regex::Linear)
        .map_err(|err| {
            // Use the contract diagnostic for common grammar errors.
            let text = err.to_string();
            // `BuildError::Display` only says that syntax is invalid. The
            // source has the actual parse diagnostic.
            let syntax = std::error::Error::source(&err)
                .map(ToString::to_string)
                .unwrap_or(text);
            if syntax.contains("unclosed character class") {
                "Unclosed character class"
            } else if syntax.contains("unclosed group") {
                "Unclosed group"
            } else if syntax.contains("unopened group") {
                "Unmatched ')'"
            } else if syntax.contains("invalid escape sequence") {
                "Illegal/unsupported escape sequence"
            } else if syntax.contains("repetition operator missing expression") {
                "Dangling meta character"
            } else if syntax.contains("unrecognized escape sequence") {
                "Illegal/unsupported escape sequence"
            } else {
                "Invalid regular expression"
            }
        })
}

fn translate(s: &str) -> String {
    let mut out = String::new();
    let mut chars = s.chars().peekable();
    let mut class = false;
    while let Some(c) = chars.next() {
        match c {
            '[' => {
                let mut after = chars.clone();
                match (after.next(), after.next()) {
                    (Some(']'), _) => {
                        chars.next();
                        out.push_str("[a&&b]");
                    }
                    (Some('^'), Some(']')) => {
                        chars.next();
                        chars.next();
                        out.push_str("(?s:.)");
                    }
                    _ => {
                        class = true;
                        out.push(c);
                    }
                }
            }
            ']' => {
                class = false;
                out.push(c);
            }
            '.' if !class => out.push_str(r"[^\r\n\x{85}\x{2028}\x{2029}]"),
            '\\' => match chars.next() {
                Some(c @ ('s' | 'S' | 'd' | 'D' | 'w' | 'W')) => {
                    let negate = c.is_ascii_uppercase();
                    if !class || negate {
                        out.push('[');
                    }
                    if negate {
                        out.push('^');
                    }
                    out.push_str(match c.to_ascii_lowercase() {
                        's' => SPACE,
                        'd' => "0-9",
                        _ => "A-Za-z0-9_",
                    });
                    if !class || negate {
                        out.push(']');
                    }
                }
                Some('c') if chars.peek().is_some_and(char::is_ascii_alphabetic) => {
                    if let Some(letter) = chars.next() {
                        out.push_str(&format!("\\x{:02x}", letter as u8 & 31));
                    }
                }
                Some('v') => out.push_str(r"\x0b"),
                Some('b') if class => out.push_str(r"\x08"),
                Some('0') if !chars.peek().is_some_and(char::is_ascii_digit) => {
                    out.push_str(r"\x00")
                }
                Some('b') if !class => out.push_str(r"(?-u:\b)"),
                Some('B') if !class => out.push_str(r"(?-u:\B)"),
                escaped => {
                    out.push(c);
                    if let Some(escaped) = escaped {
                        out.push(escaped);
                    }
                }
            },
            _ => out.push(c),
        }
    }
    out
}

fn first(text: &str) -> Option<(char, &str)> {
    let mut chars = text.chars();
    Some((chars.next()?, chars.as_str()))
}

pub(crate) fn valid_format(text: &str) -> bool {
    let mut shape = String::new();
    let mut class = false;
    let mut names = Vec::new();
    let mut rest = text;
    while let Some((c, tail)) = first(rest) {
        rest = tail;
        match c {
            '\\' => {
                let Some((e, tail)) = first(rest) else {
                    return false;
                };
                rest = tail;
                if e.is_ascii_alphabetic() && !"dDwWsSbBfnrtvcxukpP".contains(e) {
                    return false;
                }
                if !class && e == 'k' {
                    let Some((name, tail)) = rest.strip_prefix('<').and_then(|r| r.split_once('>'))
                    else {
                        return false;
                    };
                    if !names.contains(&name) {
                        return false;
                    }
                    rest = tail;
                    shape.push('x');
                } else if !class && matches!(e, '1'..='9') {
                    rest = rest.trim_start_matches(|c: char| c.is_ascii_digit());
                    shape.push('x');
                } else {
                    shape.push(c);
                    shape.push(e);
                }
            }
            '[' => {
                class = true;
                shape.push(c);
            }
            ']' => {
                class = false;
                shape.push(c);
            }
            '(' if !class && rest.starts_with('?') => {
                if let Some(tail) = ["?:", "?=", "?!", "?<=", "?<!"]
                    .into_iter()
                    .find_map(|p| rest.strip_prefix(p))
                {
                    shape.push_str("(?:");
                    rest = tail;
                } else if let Some((name, _)) =
                    rest.strip_prefix("?<").and_then(|r| r.split_once('>'))
                {
                    if !name.starts_with(|c: char| c.is_ascii_alphabetic())
                        || !name.bytes().all(|c| c.is_ascii_alphanumeric())
                        || names.contains(&name)
                    {
                        return false;
                    }
                    names.push(name);
                    shape.push(c);
                } else {
                    return false;
                }
            }
            _ => shape.push(c),
        }
    }
    compile(&shape).is_ok()
}
