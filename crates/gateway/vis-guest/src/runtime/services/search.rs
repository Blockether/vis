//! The text search of the session root.

use super::{
    Error, Refused, Service,
    arguments::{Extent, into_text, switch, whole},
};
use crate::runtime::Object;
use serde::Deserialize;
use serde_json::Value;
use vis_contract::foreign;

/// The page of `doc("grep")`. Each key that the search reads is listed.
pub const GREP_DOC: &str = "Search text in the session root.

query: regex or list; any match wins. Lowercase query ignores case.
is_literal: match plain text, not a regex.
paths: files or directories (default \".\").
include/exclude: globs on path or file name.
is_files_only: files with hit counts.
context: lines per side (default 0). Set before or after for one side.
limit: hits per page (50; 500 files with is_files_only). offset: first hit (0).
is_hidden/is_ignored: also search hidden or ignored files.
max_pages: join that many pages as one text.";

/// Search texts in files.
#[derive(Clone, Debug, Eq, PartialEq)]
#[expect(
    clippy::struct_excessive_bools,
    reason = "each flag is an option of the call"
)]
pub struct Grep {
    /// A line with any of them is a hit. Without one the search lists files.
    pub terms: Vec<String>,
    pub is_regex: bool,
    pub is_files_only: bool,
    pub is_hidden: bool,
    pub is_ignored: bool,
    pub paths: Vec<String>,
    /// Globs of paths or file names.
    pub include: Vec<String>,
    pub exclude: Vec<String>,
    /// Hits of one page, or files of a page that names only files.
    pub limit: usize,
    /// Hits to leave out at the start.
    pub offset: usize,
    /// Lines around a hit.
    pub before: usize,
    pub after: usize,
    pub extent: Extent,
}

/// Some keys have more than one spelling: the first one that is there counts, also with a null.
#[derive(Default, Deserialize)]
#[serde(default)]
#[expect(
    clippy::struct_excessive_bools,
    reason = "each flag is an option of the call"
)]
struct GrepArguments {
    #[serde(deserialize_with = "foreign::given")]
    query: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    any: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    all: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    pattern: Option<Value>,
    #[serde(deserialize_with = "switch")]
    is_literal: bool,
    /// Gone. A call that still has it is refused.
    #[serde(deserialize_with = "foreign::given")]
    is_regex: Option<Value>,
    #[serde(deserialize_with = "switch")]
    is_files_only: bool,
    #[serde(deserialize_with = "foreign::given")]
    paths: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    path: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    include: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    glob: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    globs: Option<Value>,
    exclude: Option<Value>,
    #[serde(deserialize_with = "switch")]
    is_hidden: bool,
    #[serde(deserialize_with = "switch")]
    is_ignored: bool,
    #[serde(deserialize_with = "foreign::given")]
    context: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    context_lines: Option<Value>,
    before: Option<Value>,
    after: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    limit: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    max_results: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    max_count: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    max_matches: Option<Value>,
    offset: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    max_pages: Option<Value>,
}

fn no_texts() -> Error {
    Error::tool("grep field must be a string or non-empty vector of strings.")
}

/// One text, a list of them, or the JSON text of such a list.
fn texts(value: Option<Value>, can_be_blank: bool) -> Result<Vec<String>, Error> {
    let values = match value {
        None | Some(Value::Null) => return Ok(Vec::new()),
        Some(Value::Array(values)) => values,
        Some(Value::String(text)) => Some(&text)
            .filter(|text| text.trim_start().starts_with('['))
            .and_then(|text| serde_json::from_str(text).ok())
            .unwrap_or_else(|| vec![Value::String(text)]),
        Some(Value::Bool(_) | Value::Number(_) | Value::Object(_)) => return Err(no_texts()),
    };
    let mut texts = values
        .into_iter()
        .map(into_text)
        .collect::<Option<Vec<_>>>()
        .ok_or_else(no_texts)?;
    let count = texts.len();
    texts.retain(|text| !text.trim().is_empty());
    if !can_be_blank && texts.len() < count {
        return Err(Error::tool("grep string values must be non-blank."));
    }
    Ok(texts)
}

fn count(label: &str, value: Option<&Value>, fallback: usize) -> Result<usize, Error> {
    value.map_or(Ok(fallback), |value| {
        whole(value)
            .ok_or_else(|| Error::tool(format!("grep :{label} must be a non-negative integer")))
    })
}

impl Grep {
    pub(super) fn read(arguments: Object) -> Result<Self, Refused> {
        let mut arguments: GrepArguments = foreign::view(arguments);
        let query = arguments.query.take().or(arguments.any.take());
        let query = query.or(arguments.all.take()).or(arguments.pattern.take());
        let is_blank = matches!(&query, Some(Value::String(text)) if text.trim().is_empty());
        let terms = texts(query.filter(|_| !is_blank), false)
            .map_err(|error| Refused::of(Service::Grep, error))?;
        match arguments.options() {
            Ok(options) => Ok(Self { terms, ..options }),
            Err(error) => Err(Refused::of(Service::Grep, error).about(Some(terms.join(" | ")))),
        }
    }

    /// The words that the call looks for, as one text.
    pub fn words(&self) -> String {
        self.terms.join(" | ")
    }
}

impl GrepArguments {
    /// The call without its terms.
    fn options(self) -> Result<Grep, Error> {
        if self.is_regex.is_some() {
            return Err(Error::tool(
                "grep: \"is_regex\" is gone. A query is a regex; add \"is_literal\": True to match the exact text.",
            ));
        }
        let mut paths = texts(self.paths.or(self.path), false)?;
        if paths.is_empty() {
            paths.push(".".into());
        }
        let context = self.context.or(self.context_lines);
        let context = count("context", context.as_ref().filter(|n| !n.is_null()), 0)?;
        let limit = self.limit.or(self.max_results);
        let limit = limit.or(self.max_count).or(self.max_matches);
        Ok(Grep {
            terms: Vec::new(),
            is_regex: !self.is_literal,
            is_files_only: self.is_files_only,
            is_hidden: self.is_hidden,
            is_ignored: self.is_ignored,
            paths,
            include: texts(self.include.or(self.glob).or(self.globs), true)?,
            exclude: texts(self.exclude, true)?,
            limit: limit
                .as_ref()
                .and_then(whole)
                .filter(|n| *n > 0)
                .unwrap_or(if self.is_files_only { 500 } else { 50 }),
            offset: count("offset", self.offset.as_ref(), 0)?,
            before: count("before", self.before.as_ref(), context)?,
            after: count("after", self.after.as_ref(), context)?,
            extent: Extent::read(self.max_pages.as_ref())?,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn grep(arguments: Value) -> Result<Grep, Refused> {
        let Value::Object(arguments) = arguments else {
            panic!("arguments have names");
        };
        Grep::read(arguments)
    }

    #[test]
    fn the_page_of_the_search_names_every_key_that_it_reads() {
        let source = include_str!("search.rs");
        let named = |key: &str| {
            GREP_DOC
                .split(|c: char| !c.is_alphanumeric() && c != '_')
                .any(|word| word == key)
        };
        for (keys, form) in [
            (
                &[
                    "query",
                    "paths",
                    "include",
                    "exclude",
                    "context",
                    "before",
                    "after",
                    "limit",
                    "offset",
                    "max_pages",
                ][..],
                "Option<Value>",
            ),
            (
                &["is_literal", "is_files_only", "is_hidden", "is_ignored"],
                "bool",
            ),
        ] {
            for key in keys {
                assert!(
                    source.contains(&format!("    {key}: {form},\n")),
                    "{key} is no longer read"
                );
                assert!(named(key), "doc(\"grep\") does not name {key}");
            }
        }
    }

    #[test]
    fn the_first_spelling_that_is_there_counts() {
        let terms = |arguments| grep(arguments).unwrap().terms;
        assert_eq!(terms(json!({"pattern":"needle"})), ["needle"]);
        assert_eq!(terms(json!({"pattern":"x","any":"needle"})), ["needle"]);
        // A null is there too, so the search has no query.
        assert!(terms(json!({"query":null,"any":"needle"})).is_empty());
        assert_eq!(terms(json!({"query":"[\"a\", \"b\"]"})), ["a", "b"]);
        assert_eq!(terms(json!({"query":"[a-z]+"})), ["[a-z]+"]);
        assert!(terms(json!({"query":"  "})).is_empty());
    }

    #[test]
    fn a_call_without_options_has_the_defaults_of_its_page() {
        let plain = grep(json!({"query":"x"})).unwrap();
        assert_eq!(plain.paths, ["."]);
        assert_eq!((plain.limit, plain.offset, plain.before), (50, 0, 0));
        assert_eq!((plain.is_regex, plain.extent), (true, Extent::Page));
        let files = grep(json!({"query":"x","is_files_only":1,"limit":"many"})).unwrap();
        assert_eq!((files.limit, files.is_files_only), (500, true));
        let around = grep(json!({"query":"x","context":2,"after":0,"max_pages":null})).unwrap();
        assert_eq!((around.before, around.after), (2, 0));
        assert_eq!(around.extent, Extent::Whole);
        let globs = grep(json!({"query":"x","glob":"*.rs","exclude":["", "*.md"]})).unwrap();
        assert_eq!(
            (globs.include, globs.exclude),
            (vec!["*.rs".into()], vec!["*.md".into()])
        );
    }

    #[test]
    fn a_refused_search_names_its_words_and_what_to_change() {
        for (arguments, message) in [
            (json!({"query":["a","b"],"is_regex":true}), "is_literal"),
            (json!({"query":["a","b"],"paths":5}), "grep field must be"),
            (json!({"query":["a","b"],"paths":[""]}), "must be non-blank"),
            (
                json!({"query":["a","b"],"offset":-1}),
                "grep :offset must be",
            ),
            (
                json!({"query":["a","b"],"max_pages":0}),
                "page count must be positive",
            ),
        ] {
            let refused = grep(arguments).unwrap_err();
            assert!(refused.error.message.contains(message), "{refused:?}");
            assert_eq!(refused.subject.as_deref(), Some("a | b"));
        }
        assert!(grep(json!({"query":["a", 1]})).is_err());
    }
}
