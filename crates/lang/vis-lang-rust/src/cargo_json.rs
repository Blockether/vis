//! What Cargo and rustc print as JSON. Only the keys that the tools read.
use serde::{
    Deserialize,
    de::{DeserializeOwned, IgnoredAny},
};
use serde_json::{Map, Value};
use std::{collections::BTreeMap, fmt};
use vis_lang::json::{or_default, rows};

/// The object of one line. JSON of another type is an error.
pub(crate) fn line<T: DeserializeOwned>(line: &str) -> serde_json::Result<T> {
    let fields: Map<String, Value> = serde_json::from_str(line)?;
    T::deserialize(Value::Object(fields))
}

/// One line of `cargo --message-format=json`.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(crate) struct Event {
    #[serde(deserialize_with = "or_default")]
    pub reason: Reason,
    #[serde(deserialize_with = "or_default")]
    pub package_id: Option<String>,
    #[serde(deserialize_with = "or_default")]
    pub message: Message,
    #[serde(deserialize_with = "or_default")]
    pub target: BuiltTarget,
    #[serde(deserialize_with = "or_default")]
    pub executable: Option<String>,
    #[serde(deserialize_with = "rows")]
    pub filenames: Vec<String>,
}

#[derive(Clone, Copy, Default, Deserialize, PartialEq)]
#[serde(rename_all = "kebab-case")]
pub(crate) enum Reason {
    CompilerMessage,
    CompilerArtifact,
    BuildScriptExecuted,
    BuildFinished,
    #[default]
    #[serde(other)]
    Other,
}

/// The target of an artifact.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(crate) struct BuiltTarget {
    #[serde(deserialize_with = "or_default")]
    pub name: String,
    #[serde(deserialize_with = "rows")]
    pub kind: Vec<TargetKind>,
}

/// A diagnostic of rustc, or a note below one.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(crate) struct Message {
    #[serde(deserialize_with = "or_default")]
    pub level: Option<Severity>,
    #[serde(deserialize_with = "or_default")]
    pub message: Option<String>,
    #[serde(deserialize_with = "or_default")]
    pub code: Code,
    #[serde(deserialize_with = "rows")]
    pub spans: Vec<Span>,
    #[serde(deserialize_with = "rows")]
    pub children: Vec<Self>,
    /// The text that Cargo prints for a person.
    #[serde(deserialize_with = "or_default")]
    pub rendered: Option<String>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
pub(crate) struct Code {
    #[serde(deserialize_with = "or_default")]
    pub code: Option<String>,
}

#[derive(Deserialize, PartialEq)]
#[serde(rename_all = "kebab-case")]
pub(crate) enum Severity {
    Error,
    Warning,
    Note,
    Help,
    #[serde(untagged)]
    Other(String),
}

impl fmt::Display for Severity {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.write_str(match self {
            Self::Error => "error",
            Self::Warning => "warning",
            Self::Note => "note",
            Self::Help => "help",
            Self::Other(word) => word,
        })
    }
}

/// A place in the source.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(crate) struct Span {
    #[serde(deserialize_with = "or_default")]
    pub file_name: Option<String>,
    #[serde(deserialize_with = "or_default")]
    pub byte_start: Option<usize>,
    #[serde(deserialize_with = "or_default")]
    pub line_start: Option<u32>,
    #[serde(deserialize_with = "or_default")]
    pub column_start: Option<u32>,
    #[serde(deserialize_with = "or_default")]
    pub is_primary: bool,
    #[serde(deserialize_with = "or_default")]
    pub label: Option<String>,
    #[serde(deserialize_with = "or_default")]
    pub suggested_replacement: Option<String>,
    /// The macro that made the code of this place.
    #[serde(deserialize_with = "or_default")]
    pub expansion: Option<Box<Expansion>>,
}

#[derive(Deserialize)]
pub(crate) struct Expansion {
    pub span: Span,
}

impl Span {
    /// This place, then the place that used its macro, and so on to the outermost one.
    pub(crate) fn sites(&self) -> impl Iterator<Item = &Self> {
        std::iter::successors(Some(self), |span| {
            span.expansion.as_ref().map(|expansion| &expansion.span)
        })
    }

    /// The first of these places in code of the project, such as the line of a `json!`.
    /// Without one it is the outermost place.
    pub(crate) fn own_site(&self) -> &Self {
        let mut sites = self.sites();
        let own = sites.find(|site| !site.is_foreign());
        own.or_else(|| self.sites().last()).unwrap_or(self)
    }

    /// Whether the file belongs to a downloaded crate or to the standard library.
    /// With `trim-paths = "all"` Cargo names these files `/cargo/registry/...` and `/cargo/git/...`.
    pub(crate) fn is_foreign(&self) -> bool {
        self.file_name.as_ref().is_none_or(|file| {
            let file = file.replace('\\', "/");
            ["/rustc/", "/cargo/registry/", "/cargo/git/", "<"]
                .iter()
                .any(|start| file.starts_with(start))
                || ["/registry/src/", "/git/checkouts/", "/lib/rustlib/src/"]
                    .iter()
                    .any(|part| file.contains(part))
        })
    }
}

/// The name in a package ID: `path+file:///w/crates/a#0.1.0` or `registry+https://x#a@1.0.0`.
pub(crate) fn package_name(id: &str) -> &str {
    let (path, fragment) = id.split_once('#').unwrap_or((id, ""));
    match fragment.split_once('@') {
        Some((name, _)) => name,
        None if fragment.is_empty() || fragment.starts_with(|c: char| c.is_ascii_digit()) => {
            let path = path.rsplit('/').next().unwrap_or(path);
            path.split(['@', ' ']).next().unwrap_or(path)
        }
        None => fragment,
    }
}

/// `cargo metadata --format-version=1`. A value of another type is not this format.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(crate) struct Metadata {
    pub workspace_root: String,
    pub target_directory: String,
    pub build_directory: Option<String>,
    pub workspace_members: Option<Vec<String>>,
    pub packages: Option<Vec<Package>>,
}

impl Metadata {
    pub(crate) fn packages(&self) -> &[Package] {
        self.packages.as_deref().unwrap_or_default()
    }
}

#[derive(Default, Deserialize)]
#[serde(default)]
pub(crate) struct Package {
    pub id: String,
    pub name: String,
    pub manifest_path: String,
    pub edition: String,
    /// The registry. A local package has none.
    pub source: Option<String>,
    pub targets: Vec<Target>,
    pub features: BTreeMap<String, IgnoredAny>,
    pub dependencies: Vec<Dependency>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
pub(crate) struct Target {
    pub name: String,
    pub kind: Vec<TargetKind>,
    pub src_path: String,
    /// `cargo test` runs it.
    pub test: bool,
}

#[derive(Clone, Copy, Deserialize, PartialEq)]
#[serde(rename_all = "kebab-case")]
pub(crate) enum TargetKind {
    Lib,
    Rlib,
    Dylib,
    Cdylib,
    Staticlib,
    ProcMacro,
    Bin,
    Test,
    CustomBuild,
    #[serde(other)]
    Other,
}

#[derive(Deserialize)]
#[serde(default)]
pub(crate) struct Dependency {
    pub name: String,
    pub rename: Option<String>,
    pub req: String,
    pub source: Option<String>,
    /// The directory of a local package.
    pub path: Option<String>,
    /// `dev` or `build`. A normal dependency has none.
    pub kind: Option<String>,
    /// The platform that needs it.
    pub target: Option<String>,
    pub uses_default_features: bool,
    pub features: Vec<String>,
}

impl Default for Dependency {
    fn default() -> Self {
        Self {
            name: String::new(),
            rename: None,
            req: String::new(),
            source: None,
            path: None,
            kind: None,
            target: None,
            uses_default_features: true,
            features: Vec::new(),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn one_odd_key_does_not_hide_a_finding() {
        let text = r#"{"reason":"compiler-message","package_id":7,"filenames":["a",1],"message":{
            "level":"failure-note","message":"m","code":null,"rendered":{},"children":[3,{"level":"help"}],
            "spans":[{"file_name":"a.rs","line_start":-1,"is_primary":"yes","expansion":{"span":{"file_name":"b.rs"}}}]}}"#;
        let event: Event = line(text).unwrap();
        assert!(event.reason == Reason::CompilerMessage && event.package_id.is_none());
        assert_eq!(event.filenames, ["a"]);
        let message = event.message;
        assert_eq!(message.level.unwrap().to_string(), "failure-note");
        assert_eq!(message.message.as_deref(), Some("m"));
        assert!(message.children.len() == 1 && message.children[0].level == Some(Severity::Help));
        let [span] = message.spans.as_slice() else {
            panic!("one span")
        };
        assert!(!span.is_primary && span.line_start.is_none());
        let expansion = span.expansion.as_ref().unwrap();
        assert_eq!(expansion.span.file_name.as_deref(), Some("b.rs"));
    }

    #[test]
    fn package_names_from_each_form_of_an_id() {
        for (id, name) in [
            ("path+file:///w/crates/a#0.1.0", "a"),
            ("path+file:///w/crates/dir#a@0.1.0", "a"),
            (
                "registry+https://github.com/rust-lang/crates.io-index#a@1.0.0",
                "a",
            ),
            ("a", "a"),
            ("a@1.0.0", "a"),
        ] {
            assert_eq!(package_name(id), name, "{id}");
        }
    }

    #[test]
    fn a_line_that_is_no_event_is_an_error() {
        for text in ["", "7", "[\"compiler-message\"]", "warning: x"] {
            assert!(line::<Event>(text).is_err(), "{text}");
        }
        let event: Event = line(r#"{"reason":"later"}"#).unwrap();
        assert!(event.reason == Reason::Other);
    }
}
