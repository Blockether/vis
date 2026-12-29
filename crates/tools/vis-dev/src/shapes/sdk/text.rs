//! The text of one type or class of the SDK, with the line breaks of `ruff format`.
use std::{collections::BTreeMap, fmt};

use serde_json::Value;

#[derive(Clone, PartialEq)]
pub(super) enum Type {
    /// A name, a scalar, or a value in a `Literal`.
    Word(String),
    /// `list[str]`, `dict[str, int]` or `Literal["a", "b"]`.
    Of(&'static str, Vec<Self>),
    Union(Vec<Self>),
}

/// Each page of a council list is this class with the type of its rows.
pub(super) const PAGE: &str = "_Row = TypeVar(\"_Row\")


class CursorPage(TypedDict, Generic[_Row]):
    entries: list[_Row]
    after: CouncilCursor
    has_more: bool
";

/// The keywords of the language. A field with such a name cannot stand in a class.
const KEYWORDS: &[&str] = &[
    "False", "None", "True", "and", "as", "assert", "async", "await", "break", "class", "continue",
    "def", "del", "elif", "else", "except", "finally", "for", "from", "global", "if", "import",
    "in", "is", "lambda", "nonlocal", "not", "or", "pass", "raise", "return", "try", "while",
    "with", "yield",
];

pub(super) fn word(text: &str) -> Type {
    Type::Word(text.to_owned())
}

/// A text in the quotes that need no escape, as Ruff writes it.
pub(super) fn quoted(text: &str) -> String {
    if text.contains('"') && !text.contains(['\'', '\\', '\n']) {
        return format!("'{text}'");
    }
    Value::from(text).to_string()
}

impl Type {
    /// The types inside this one.
    fn inner(self) -> Vec<Self> {
        match self {
            Self::Word(_) => Vec::new(),
            Self::Of(_, kinds) | Self::Union(kinds) => kinds,
        }
    }

    /// The names of the types in a union.
    pub(super) fn words(&self) -> Vec<&str> {
        match self {
            Self::Word(name) => vec![name],
            Self::Of(..) => Vec::new(),
            Self::Union(kinds) => kinds.iter().flat_map(Self::words).collect(),
        }
    }

    /// This type with the name of each copy instead of its source, and without `NotRequired`.
    pub(super) fn to_read(&self, copies: &BTreeMap<String, &str>) -> Self {
        let all = |kinds: &[Self]| kinds.iter().map(|kind| kind.to_read(copies)).collect();
        match self {
            Self::Word(name) => word(copies.get(name).unwrap_or(&name.as_str())),
            Self::Of("NotRequired", kinds) | Self::Union(kinds) => one_of(all(kinds)),
            Self::Of(head, kinds) => Self::Of(head, all(kinds)),
        }
    }
}

fn unique(kinds: impl IntoIterator<Item = Type>) -> Vec<Type> {
    let mut rows = Vec::new();
    for kind in kinds {
        if !rows.contains(&kind) {
            rows.push(kind);
        }
    }
    rows
}

/// One union without a second copy of a member. All its literals are one.
pub(super) fn one_of(kinds: Vec<Type>) -> Type {
    let parts = kinds.into_iter().flat_map(|kind| {
        if matches!(kind, Type::Union(_)) {
            kind.inner()
        } else {
            vec![kind]
        }
    });
    let mut rows = unique(parts);
    if rows.contains(&word("JSONValue")) {
        return word("JSONValue");
    }
    let is_literal = |kind: &Type| matches!(kind, Type::Of("Literal", _));
    if rows.iter().filter(|kind| is_literal(kind)).count() > 1 {
        let (literals, others): (Vec<Type>, _) = rows.into_iter().partition(is_literal);
        let words = unique(literals.into_iter().flat_map(Type::inner));
        rows = others;
        rows.insert(0, Type::Of("Literal", words));
    }
    if rows.len() == 1 {
        rows.remove(0)
    } else {
        Type::Union(rows)
    }
}

/// The type of one row, when `rows` are the fields of a page of a council list.
pub(super) fn page_row<'t>(rows: &'t [(&str, Type)]) -> Option<&'t Type> {
    let kind = |name: &str| {
        rows.iter()
            .find(|(key, _)| *key == name)
            .map(|(_, kind)| kind)
    };
    let is_page = rows.len() == 3
        && kind("after") == Some(&word("CouncilCursor"))
        && kind("has_more") == Some(&word("bool"));
    match kind("entries") {
        Some(Type::Of("list", row)) if is_page => row.first(),
        _ => None,
    }
}

fn is_identifier(name: &str) -> bool {
    !KEYWORDS.contains(&name)
        && !name.starts_with(|c: char| c.is_ascii_digit())
        && !name.is_empty()
        && name.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'_')
}

pub(super) fn class_text(name: &str, doc: Option<&str>, rows: &[(&str, Type)]) -> String {
    if !rows.iter().all(|(key, _)| is_identifier(key)) {
        let rows = rows.iter().map(|(key, kind)| {
            format!("        {}: {},\n", quoted(key), quoted(&kind.to_string()))
        });
        let rows: String = rows.collect();
        return format!(
            "{name} = TypedDict(\n    {},\n    {{\n{rows}    }},\n)\n",
            quoted(name)
        );
    }
    let lines = doc_lines(doc.unwrap_or_default());
    let mut text = format!("class {name}(TypedDict):\n");
    match lines.as_slice() {
        [] if rows.is_empty() => text.push_str("    pass\n"),
        [] => {}
        [line] => text.push_str(&format!("    \"\"\"{line}\"\"\"\n")),
        lines => text.push_str(&format!("    \"\"\"{}\n    \"\"\"\n", lines.join("\n    "))),
    }
    if !lines.is_empty() && !rows.is_empty() {
        text.push('\n');
    }
    for (key, kind) in rows {
        text.push_str(&broken(kind, "    ", &format!("{key}: "), "", false));
        text.push('\n');
    }
    text
}

/// The lines of a docstring. A line can end after the hyphen of a word.
fn doc_lines(text: &str) -> Vec<String> {
    const WIDTH: usize = 80;
    let mut lines: Vec<String> = Vec::new();
    for word in text.split_whitespace() {
        let mut gap = " ";
        for part in hyphenated(word) {
            match lines.last_mut() {
                Some(line) if fits(&[line, gap, &part], WIDTH) => {
                    line.push_str(gap);
                    line.push_str(&part);
                }
                _ => lines.push(part),
            }
            gap = "";
        }
    }
    lines
}

/// `well-known` as `well-` and `known`. A part starts and ends with two letters.
fn hyphenated(word: &str) -> Vec<String> {
    let mut parts: Vec<String> = Vec::new();
    for piece in word.split_inclusive('-') {
        let starts = piece.chars().take(2).filter(|c| c.is_alphabetic()).count() == 2;
        match parts.last_mut() {
            Some(last)
                if !starts
                    || last
                        .chars()
                        .rev()
                        .skip(1)
                        .take(2)
                        .filter(|c| c.is_alphabetic())
                        .count()
                        < 2 =>
            {
                last.push_str(piece);
            }
            _ => parts.push(piece.to_owned()),
        }
    }
    parts
}

fn fits(parts: &[&str], width: usize) -> bool {
    parts.iter().map(|part| part.chars().count()).sum::<usize>() <= width
}

impl fmt::Display for Type {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        let (kinds, gap) = match self {
            Self::Word(text) => return out.write_str(text),
            Self::Of(head, kinds) => {
                write!(out, "{head}[")?;
                (kinds, ", ")
            }
            Self::Union(kinds) => (kinds, " | "),
        };
        for (index, kind) in kinds.iter().enumerate() {
            out.write_str(if index == 0 { "" } else { gap })?;
            write!(out, "{kind}")?;
        }
        out.write_str(if matches!(self, Self::Of(..)) {
            "]"
        } else {
            ""
        })
    }
}

pub(super) fn alias_text(name: &str, kind: &Type) -> String {
    broken(kind, "", &format!("{name}: TypeAlias = "), "", false) + "\n"
}

/// `lead`, `kind` and `tail` with the line breaks of `ruff format`. Brackets are around an
/// enclosed type already.
fn broken(kind: &Type, indent: &str, lead: &str, tail: &str, is_enclosed: bool) -> String {
    const WIDTH: usize = 88;
    let flat = kind.to_string();
    let is_short = fits(&[indent, lead, &flat, tail], WIDTH);
    let inner = format!("{indent}    ");
    match kind {
        Type::Of(head, kinds) if !is_short => {
            let rows: Vec<String> = match kinds.as_slice() {
                [kind] => vec![broken(kind, &inner, "", "", true)],
                kinds => kinds
                    .iter()
                    .map(|kind| broken(kind, &inner, "", ",", false))
                    .collect(),
            };
            format!(
                "{indent}{lead}{head}[\n{}\n{indent}]{tail}",
                rows.join("\n")
            )
        }
        Type::Union(kinds) if !is_short => {
            let at = if is_enclosed { indent } else { &inner };
            let mut text = format!("{at}{flat}");
            if !fits(&[&text], WIDTH) {
                text = member_lines(kinds, at);
            }
            if is_enclosed {
                text
            } else {
                format!("{indent}{lead}(\n{text}\n{indent}){tail}")
            }
        }
        Type::Word(_) | Type::Of(..) | Type::Union(_) => format!("{indent}{lead}{flat}{tail}"),
    }
}

fn member_lines(kinds: &[Type], indent: &str) -> String {
    let leads = std::iter::once("").chain(std::iter::repeat("| "));
    let rows = leads.zip(kinds);
    let rows = rows.map(|(lead, kind)| broken(kind, indent, lead, "", false));
    rows.collect::<Vec<_>>().join("\n")
}
