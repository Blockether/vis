use super::{Arg, Kind, Spec, children, specs};
use std::io::IsTerminal;

/// The variable that turns colours off.
const NO_COLOR: &str = "NO_COLOR";
/// The variable that names the kind of terminal.
const TERMINAL: &str = "TERM";

struct Help {
    out: String,
    color: bool,
}

impl Help {
    fn new() -> Self {
        Self {
            out: String::new(),
            color: std::io::stdout().is_terminal()
                && std::env::var(NO_COLOR).map_or(true, |s| s.trim().is_empty())
                && std::env::var(TERMINAL).as_deref() != Ok("dumb"),
        }
    }

    fn paint(&self, code: &str, text: &str) -> String {
        if self.color {
            format!("\x1b[{code}m{text}\x1b[0m")
        } else {
            text.to_owned()
        }
    }

    fn section(&mut self, title: &str) {
        let title = self.paint("1", &self.paint("36", title));
        self.out.push_str(&title);
        self.out.push('\n');
    }

    fn row(&mut self, key: &str, doc: &str, width: usize, color: &str) {
        let pad = width.saturating_sub(key.encode_utf16().count());
        let key = self.paint(color, key);
        self.out.push_str(&format!("  {key}{:pad$}{doc}\n", ""));
    }

    fn children(&mut self, path: &[&str]) {
        let width = width(children(path).filter_map(|s| s.path.last().copied()), 16);
        for s in children(path) {
            if let Some(name) = s.path.last() {
                self.row(name, summary(s.doc), width, "35");
            }
        }
    }

    /// One titled table of command names and summaries.
    fn commands(&mut self, title: &str, rows: &[(&str, &str)], width: usize) {
        self.out.push('\n');
        self.section(title);
        for (name, doc) in rows {
            self.row(name, summary(doc), width, "35");
        }
    }

    /// Commands of the host, then the commands that extensions contribute, as in Vis.
    fn split_children(&mut self, path: &[&str]) {
        let width = width(children(path).filter_map(|s| s.path.last().copied()), 16);
        let contributed = |s: &Spec| specs::CONTRIBUTED.contains(&s.path);
        self.section("COMMANDS");
        for s in children(path).filter(|s| !contributed(s)) {
            self.row(
                s.path.last().copied().unwrap_or_default(),
                summary(s.doc),
                width,
                "35",
            );
        }
        self.out.push('\n');
        self.section("EXTENSION COMMANDS");
        for s in children(path).filter(|s| contributed(s)) {
            self.row(
                s.path.last().copied().unwrap_or_default(),
                summary(s.doc),
                width,
                "35",
            );
        }
    }

    /// A heading at column 0, or an indented or empty line as it is.
    fn extra_line(&mut self, line: &str) {
        if line.is_empty() || line.starts_with(' ') {
            self.out.push_str(line);
            self.out.push('\n');
        } else {
            self.section(line);
        }
    }

    /// Extra help sections: a heading line at column 0, then its indented lines.
    fn extra(&mut self, path: &[&str]) {
        for (_, text) in specs::EXTRA.iter().filter(|(p, _)| *p == path) {
            self.out.push('\n');
            for line in text.lines() {
                self.extra_line(line);
            }
        }
    }
}

/// The first sentence of a command doc, for one table row.
fn summary(doc: &str) -> &str {
    doc.split_inclusive(". ").next().unwrap_or(doc).trim_end()
}

fn width<'a>(tokens: impl Iterator<Item = &'a str>, min: usize) -> usize {
    min.max(tokens.map(|s| s.encode_utf16().count()).max().unwrap_or(0) + 2)
}

fn token(a: &Arg) -> String {
    if a.flag {
        match a.kind {
            Kind::Bool => format!("--{}", a.name),
            Kind::Int => format!("--{} N", a.name),
            Kind::Text => format!("--{} {}", a.name, a.name.text().to_uppercase()),
        }
    } else if a.required {
        format!("<{}>", a.name)
    } else {
        format!("[{}]", a.name)
    }
}

fn rows(h: &mut Help, args: &[&Arg], flags: bool) {
    if args.is_empty() {
        return;
    }
    h.out.push('\n');
    h.section(if flags { "FLAGS" } else { "ARGUMENTS" });
    let tokens: Vec<_> = args.iter().map(|a| token(a)).collect();
    let width = width(
        tokens.iter().map(String::as_str),
        if flags { 20 } else { 16 },
    );
    for (a, t) in args.iter().zip(tokens) {
        let mut doc = a.doc.to_owned();
        if flags && a.required {
            doc.push(' ');
            doc.push_str(&h.paint("90", "(required)"));
        }
        h.row(&t, &doc, width, "33");
    }
}

pub(super) fn root() -> String {
    let mut h = Help::new();
    let mut lines = specs::ROOT_DOC.iter();
    h.out.extend(lines.next().copied());
    h.out.push('\n');
    for line in lines {
        if line.is_empty() {
            h.out.push('\n');
        } else if line.bytes().next().is_some_and(|b| b.is_ascii_uppercase())
            && line
                .bytes()
                .all(|b| b.is_ascii_uppercase() || b.is_ascii_digit() || b"- ()/|,.:".contains(&b))
        {
            h.section(line);
        } else {
            h.out.push_str(&format!("  {line}\n"));
        }
    }
    let engine: Vec<_> = children(&[])
        .filter_map(|s| Some((*s.path.first()?, s.doc)))
        .collect();
    let (web, rest): (Vec<_>, Vec<_>) = engine.iter().partition(|(n, _)| *n == "web");
    let apps: Vec<_> = specs::APPS.iter().chain(web).copied().collect();
    let rest: Vec<_> = rest.into_iter().copied().collect();
    let width = width(
        engine
            .iter()
            .chain(specs::APPS)
            .chain(specs::INSTALLATION)
            .map(|(n, _)| *n),
        16,
    );
    h.commands("APPS", &apps, width);
    h.commands("COMMANDS", &rest, width);
    h.commands("INSTALLATION", specs::INSTALLATION, width);
    let hint = h.paint(
        "90",
        "Run \"vis-agent <command> --help\" for more information about a command.",
    );
    h.out.push_str(&format!("\n{hint}\n"));
    h.out
}

pub(super) fn command(s: &Spec) -> String {
    let mut h = Help::new();
    let pos: Vec<_> = s.args.iter().filter(|a| !a.flag).collect();
    let flags: Vec<_> = s.args.iter().filter(|a| a.flag).collect();
    let has_children = children(s.path).next().is_some();
    let path = format!("vis-agent {}", s.path.join(" "));
    let usage = s.usage.map(str::to_owned).unwrap_or_else(|| {
        let mut parts = vec![path.clone()];
        parts.extend(pos.iter().map(|p| token(p)));
        if !flags.is_empty() {
            parts.push("[FLAGS]".into());
        }
        if has_children {
            parts.push("<subcommand>".into());
        }
        parts.join(" ")
    });
    h.section("USAGE");
    let usage = h.paint("1", &usage);
    h.out.push_str(&format!("  {usage}\n"));
    if !s.doc.is_empty() {
        h.out.push('\n');
        h.section("DESCRIPTION");
        for line in s.doc.lines() {
            h.out.push_str(&format!("  {line}\n"));
        }
    }
    h.extra(s.path);
    if has_children {
        h.out.push('\n');
        if specs::CONTRIBUTED
            .iter()
            .any(|p| p.split_last().is_some_and(|(_, parent)| *parent == *s.path))
        {
            h.split_children(s.path);
        } else {
            h.section("SUBCOMMANDS");
            h.children(s.path);
        }
    }
    rows(&mut h, &pos, false);
    rows(&mut h, &flags, true);
    if !s.examples.is_empty() {
        h.out.push('\n');
        h.section("EXAMPLES");
        let dollar = h.paint("90", "$");
        for example in s.examples {
            h.out.push_str(&format!("  {dollar} {example}\n"));
        }
    }
    if has_children {
        let hint = h.paint(
            "90",
            &format!("Run \"{path} <subcommand> --help\" for more details."),
        );
        h.out.push_str(&format!("\n{hint}\n"));
    }
    h.out
}
