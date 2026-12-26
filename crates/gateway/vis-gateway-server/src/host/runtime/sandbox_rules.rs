//! The prompt texts of a runtime package are small templates, so each runtime keeps
//! its own text and the host only gives facts.
//!
//! The syntax is the Mustache subset of variables, sections and inverted sections. The
//! tests run the matching cases of the Mustache spec. `{{name}}` puts in a text fact.
//! `{{#name}}...{{/name}}` keeps its text when a flag fact is true, `{{^name}}...{{/name}}`
//! when it is false. A line that holds only a section tag and blanks is removed, as in
//! Mustache. Unlike Mustache, nothing is HTML-escaped, and an unknown name or a malformed
//! tag stays as written, so prompt inspection shows it. Facts: `shell` (the shell verb),
//! `shell_setting` (the label of its setting), `session_root` (the directory where
//! commands start, empty when unknown), `languages` (the project tools, such as `rs, js`,
//! empty when there are none), `shell_on` and `windows`.

use std::borrow::Cow;

/// The host facts that a template can use.
#[derive(Clone, Copy, Debug)]
pub(crate) struct Facts<'a> {
    /// Whether the session lets the model run shell commands.
    pub shell_on: bool,
    /// The session root as the prompt shows it, or empty when the session has none.
    pub session_root: &'a str,
    /// The names of the project tools, as in `rs, js`, or empty without one.
    pub languages: &'a str,
}

/// The value of one name in a template.
enum Fact<'a> {
    Text(Cow<'a, str>),
    Flag(bool),
    Unknown,
}

impl<'a> Facts<'a> {
    fn get(self, name: &str) -> Fact<'a> {
        match name {
            "shell" => Fact::Text(super::super::extensions::SHELL_VERB.into()),
            "shell_setting" => Fact::Text(
                if cfg!(windows) {
                    "PowerShell commands"
                } else {
                    "Bash commands"
                }
                .into(),
            ),
            "session_root" => Fact::Text(self.session_root.into()),
            "languages" => Fact::Text(self.languages.into()),
            "shell_on" => Fact::Flag(self.shell_on),
            "windows" => Fact::Flag(cfg!(windows)),
            _ => Fact::Unknown,
        }
    }
}

/// The rules text for these facts.
pub(crate) fn render(template: &str, facts: Facts<'_>) -> String {
    render_with(template, &|name| facts.get(name))
}

type Lookup<'f> = dyn Fn(&str) -> Fact<'f> + 'f;

fn render_with(template: &str, lookup: &Lookup<'_>) -> String {
    let tokens = tokens(template);
    let mut rest = tokens.as_slice();
    let mut out = String::with_capacity(template.len());
    fill(&mut rest, None, lookup, true, &mut out);
    out
}

#[derive(Clone, Copy, Debug)]
enum Token<'t> {
    Text(&'t str),
    /// A tag: the text between its braces, and its kind with the trimmed name.
    Tag(&'t str, Kind, &'t str),
}

#[derive(Clone, Copy, Debug, PartialEq)]
enum Kind {
    Var,
    Open(bool),
    Close,
}

/// Splits the template into text and tags, and drops the blanks of standalone section lines.
fn tokens(template: &str) -> Vec<Token<'_>> {
    let mut all = Vec::new();
    for line in template.split_inclusive('\n') {
        let mut found = scan(line);
        if standalone(&found) {
            found.retain(|token| matches!(token, Token::Tag(..)));
        }
        all.append(&mut found);
    }
    all
}

fn scan(line: &str) -> Vec<Token<'_>> {
    let mut found = Vec::new();
    let mut rest = line;
    while let Some((before, after)) = rest.split_once("{{")
        && let Some((inner, tail)) = after.split_once("}}")
    {
        if !before.is_empty() {
            found.push(Token::Text(before));
        }
        found.push(tag(inner));
        rest = tail;
    }
    if !rest.is_empty() {
        found.push(Token::Text(rest));
    }
    found
}

fn tag(inner: &str) -> Token<'_> {
    let trimmed = inner.trim();
    let marks = [
        ('#', Kind::Open(true)),
        ('^', Kind::Open(false)),
        ('/', Kind::Close),
    ];
    let (kind, name) = marks
        .into_iter()
        .find_map(|(mark, kind)| trimmed.strip_prefix(mark).map(|name| (kind, name)))
        .unwrap_or((Kind::Var, trimmed));
    Token::Tag(inner, kind, name.trim())
}

/// Whether a line holds one section tag and only blanks.
fn standalone(line: &[Token<'_>]) -> bool {
    let mut kinds = line.iter().filter_map(|token| match token {
        Token::Tag(_, kind, _) => Some(*kind),
        Token::Text(_) => None,
    });
    matches!(
        (kinds.next(), kinds.next()),
        (Some(Kind::Open(_) | Kind::Close), None)
    ) && line.iter().all(|token| match token {
        Token::Text(text) => text.trim().is_empty(),
        Token::Tag(..) => true,
    })
}

fn literal(out: &mut String, inner: &str) {
    out.push_str("{{");
    out.push_str(inner);
    out.push_str("}}");
}

/// Renders tokens until the close tag of `section`; `show` false renders nothing.
/// Returns the text of that close tag when it was found.
fn fill<'t>(
    rest: &mut &[Token<'t>],
    section: Option<&str>,
    lookup: &Lookup<'_>,
    show: bool,
    out: &mut String,
) -> Option<&'t str> {
    while let Some((token, tail)) = rest.split_first() {
        *rest = tail;
        match *token {
            Token::Tag(inner, Kind::Close, name) if section == Some(name) => return Some(inner),
            Token::Tag(inner, Kind::Open(wanted), name) => {
                open(rest, (inner, wanted, name), lookup, show, out);
            }
            _ if !show => {}
            Token::Text(text) => out.push_str(text),
            Token::Tag(inner, Kind::Close, _) => literal(out, inner),
            Token::Tag(inner, Kind::Var, name) => match lookup(name) {
                Fact::Text(text) => out.push_str(&text),
                Fact::Flag(flag) => out.push_str(if flag { "true" } else { "false" }),
                Fact::Unknown => literal(out, inner),
            },
        }
    }
    None
}

/// Renders one section whose open tag was just read.
fn open(
    rest: &mut &[Token<'_>],
    (inner, wanted, name): (&str, bool, &str),
    lookup: &Lookup<'_>,
    show: bool,
    out: &mut String,
) {
    let start = *rest;
    let truth = match lookup(name) {
        Fact::Flag(flag) => Some(flag),
        Fact::Text(text) => Some(!text.is_empty()),
        Fact::Unknown => None,
    };
    let mut body = String::new();
    let closed = fill(rest, Some(name), lookup, show, &mut body);
    if !show {
        if closed.is_none() {
            *rest = start;
        }
        return;
    }
    match (closed, truth) {
        (Some(_), Some(truth)) => {
            if truth == wanted {
                out.push_str(&body);
            }
        }
        (Some(close), None) => {
            literal(out, inner);
            out.push_str(&body);
            literal(out, close);
        }
        (None, _) => {
            // No close tag: the open tag is text, and the rest renders after it.
            *rest = start;
            literal(out, inner);
        }
    }
}

#[cfg(test)]
mod tests;
