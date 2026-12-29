//! The files that the installer keeps beside a package.

use super::{gateway_call::given, version_ok};
use serde::{Deserialize, Deserializer, Serialize, de::Error as _};
use serde_json::Value;
use vis_config::document::{self, Key};

/// The packages that a configuration layer declares, by the name that the user gave.
pub(super) fn declared(layer: &Value) -> impl Iterator<Item = (&String, &Value)> {
    let rows = document::fields(layer, &[Key::Extensions.into()]);
    rows.into_iter().flatten()
}

/// One package that the configuration declares, or that the old sync recorded.
#[derive(Clone, Debug, Default, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub(super) struct Declared {
    pub source: String,
    #[serde(
        default,
        deserialize_with = "given",
        skip_serializing_if = "Option::is_none"
    )]
    pub subdirectory: Option<String>,
    #[serde(
        default,
        deserialize_with = "given",
        skip_serializing_if = "Option::is_none"
    )]
    pub revision: Option<String>,
    #[serde(
        default,
        deserialize_with = "given",
        skip_serializing_if = "Option::is_none"
    )]
    pub version: Option<String>,
}

impl Declared {
    /// Read a declaration that has only these keys, each with a text.
    pub(crate) fn read(raw: &Value) -> Option<Self> {
        // Serde also fills a struct from an array.
        raw.is_object().then(|| Self::deserialize(raw).ok())?
    }
}

/// `receipt.json`: where the files of a snapshot came from. The reviewed digest covers its bytes.
#[derive(Clone, Debug, Default, PartialEq, Deserialize, Serialize)]
pub(super) struct Receipt {
    pub name: String,
    pub version: String,
    pub source: Option<String>,
    pub repository_url: Option<String>,
    pub revision: Option<String>,
    pub subdirectory: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub archive_sha256: Option<String>,
}

/// Where the files of a package came from, as install and old sync records name it.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) enum SourceKind {
    Github,
    Archive,
    Source,
}

impl SourceKind {
    pub(crate) const fn name(self) -> &'static str {
        match self {
            Self::Github => "github",
            Self::Archive => "archive",
            Self::Source => "source",
        }
    }
}

impl Receipt {
    pub(crate) fn kind(&self) -> SourceKind {
        if self.repository_url.is_some() {
            SourceKind::Github
        } else if self.archive_sha256.is_some() {
            SourceKind::Archive
        } else {
            SourceKind::Source
        }
    }
}

/// `journal.json`: an open change of a package, so that a crash can be undone.
#[derive(Clone, Default, Deserialize, Serialize)]
pub(super) struct Journal {
    #[serde(deserialize_with = "version")]
    pub previous: Option<String>,
    #[serde(deserialize_with = "version")]
    pub next: Option<String>,
    /// The version that sync owns after the change.
    #[serde(deserialize_with = "version")]
    pub owner: Option<String>,
    /// The change made the snapshot of `next`.
    #[serde(default)]
    pub created: bool,
    #[serde(rename = "runtime-version")]
    pub runtime_version: String,
    #[serde(rename = "runtime-digest")]
    pub runtime_digest: String,
}

/// A version or null, and never absent.
fn version<'de, D: Deserializer<'de>>(source: D) -> Result<Option<String>, D::Error> {
    let version = Option::<String>::deserialize(source)?;
    if version.as_deref().is_some_and(|text| !version_ok(text)) {
        return Err(D::Error::custom("this is not a version"));
    }
    Ok(version)
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn a_declaration_has_only_text() {
        let raw = json!({"source":"owner/tool","version":"1.0.0"});
        assert_eq!(json!(Declared::read(&raw).unwrap()), raw);
        for raw in [
            json!({}),
            json!({"source":1}),
            json!({"source":"owner/tool","version":null}),
            json!({"source":"owner/tool","branch":"main"}),
        ] {
            assert_eq!(Declared::read(&raw), None, "{raw}");
        }
    }

    #[test]
    fn a_source_kind_keeps_its_text() {
        for (kind, text) in [
            (SourceKind::Github, "github"),
            (SourceKind::Archive, "archive"),
            (SourceKind::Source, "source"),
        ] {
            assert_eq!(kind.name(), text);
        }
    }

    #[test]
    fn a_receipt_keeps_its_bytes() {
        let git = r#"{"name":"tool","version":"1.0.0","source":null,"repository_url":"https://github.com/o/tool","revision":"ab","subdirectory":""}"#;
        let archive = r#"{"name":"tool","version":"1.0.0","source":"/a.zip","repository_url":null,"revision":null,"subdirectory":"x","archive_sha256":"cd"}"#;
        for (text, kind) in [(git, SourceKind::Github), (archive, SourceKind::Archive)] {
            let read: Receipt = serde_json::from_str(text).unwrap();
            assert_eq!(serde_json::to_string(&read).unwrap(), text);
            assert_eq!(read.kind(), kind);
        }
    }

    #[test]
    fn a_journal_needs_each_version_and_refuses_another_shape() {
        let row = json!({"previous":null,"next":"1.0.0","owner":null,"created":true,
            "runtime-version":"2.0.0","runtime-digest":"ab"});
        let read = |row: &Value| Journal::deserialize(row);
        let journal = read(&row).ok().unwrap();
        assert_eq!(serde_json::to_string(&journal).unwrap(), row.to_string());
        for (key, value) in [
            ("previous", json!("../x")),
            ("next", json!(1)),
            ("owner", json!("latest")),
            ("created", json!("true")),
            ("runtime-version", Value::Null),
        ] {
            let mut other = row.clone();
            other[key] = value;
            assert!(read(&other).is_err(), "{key}");
        }
        for key in ["previous", "next", "owner"] {
            let mut other = row.clone();
            other.as_object_mut().unwrap().shift_remove(key);
            assert!(read(&other).is_err(), "{key}");
        }
    }
}
