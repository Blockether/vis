//! Offline contract helpers for tests. Do not link this crate into a gateway.

pub mod counterexample;
pub mod link;
pub mod schedules;

use jsonschema::{Draft, Retrieve, Uri};
use serde_json::{Value, json};
use std::collections::HashMap;
use std::sync::{Arc, Mutex, OnceLock, PoisonError};
use std::{error::Error, fs, path::Path};

#[path = "../../../tools/testenv/workspace.rs"]
mod workspace;

const SCHEMA_BASE: &str = "https://vis.blockether.com/schema/";

/// Find the Cargo workspace above the current directory.
pub fn current_workspace() -> std::io::Result<std::path::PathBuf> {
    workspace::current_workspace()
}

fn file_name(name: &str) -> Option<String> {
    let name = name.strip_suffix(".json").unwrap_or(name);
    (!name.is_empty()
        && !name.starts_with('.')
        && name
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'_' | b'-' | b'.')))
    .then(|| format!("{name}.json"))
}

fn read(group: &str, name: &str) -> Result<Value, Box<dyn Error + Send + Sync>> {
    let name = file_name(name).ok_or_else(|| format!("Invalid contract file name {name:?}"))?;
    let path = current_workspace()?.join("contract").join(group).join(name);
    let bytes = fs::read(&path).map_err(|e| format!("{}: {e}", path.display()))?;
    Ok(serde_json::from_slice(&bytes).map_err(|e| format!("{}: {e}", path.display()))?)
}

struct LocalSchemas;

impl Retrieve for LocalSchemas {
    fn retrieve(&self, uri: &Uri<String>) -> Result<Value, Box<dyn Error + Send + Sync>> {
        let file = uri
            .as_str()
            .strip_prefix(SCHEMA_BASE)
            .ok_or_else(|| format!("A Vis schema cannot refer to {uri}"))?;
        let schema = read("schema", file)?;
        if schema["$id"].as_str() != Some(uri.as_str()) {
            return Err(format!("Schema $id does not match {uri}").into());
        }
        Ok(schema)
    }
}

/// Check a single `$defs` entry. Cross-file references resolve to the
/// checked-in schema directory, never the network.
pub fn validate_schema(file: &str, def_name: &str, value: &Value) -> Result<(), String> {
    let def = def_name.replace('~', "~0").replace('/', "~1");
    validate_reference(file, &format!("#/$defs/{def}"), value)
}

/// Check a schema root with the same offline reference rules as a `$defs` entry.
pub fn validate_root_schema(file: &str, value: &Value) -> Result<(), String> {
    validate_reference(file, "", value)
}

fn validate_reference(file: &str, fragment: &str, value: &Value) -> Result<(), String> {
    let file = file_name(file).ok_or_else(|| format!("Invalid schema file name {file:?}"))?;
    let reference = format!("{SCHEMA_BASE}{file}{fragment}");
    validator(&reference)?.validate(value).map_err(|e| {
        format!(
            "{reference} at {}: does not satisfy {}",
            e.instance_path(),
            e.schema_path()
        )
    })
}

/// Compiled validators by reference. A validator reads and compiles each schema
/// file that it refers to, so a test that checks many values builds each one once.
fn validator(reference: &str) -> Result<Arc<jsonschema::Validator>, String> {
    static BUILT: OnceLock<Mutex<HashMap<String, Arc<jsonschema::Validator>>>> = OnceLock::new();
    let built = BUILT.get_or_init(Mutex::default);
    if let Some(validator) = built
        .lock()
        .unwrap_or_else(PoisonError::into_inner)
        .get(reference)
    {
        return Ok(validator.clone());
    }
    let validator = Arc::new(
        jsonschema::options()
            .with_draft(Draft::Draft202012)
            .with_retriever(LocalSchemas)
            .build(&json!({"$ref": reference}))
            .map_err(|e| format!("Cannot load {reference}: {e}"))?,
    );
    built
        .lock()
        .unwrap_or_else(PoisonError::into_inner)
        .insert(reference.to_owned(), validator.clone());
    Ok(validator)
}

#[track_caller]
pub fn assert_schema(file: &str, def_name: &str, value: &Value) {
    if let Err(error) = validate_schema(file, def_name, value) {
        panic!("{error}");
    }
}

/// Read JSON from `contract/fixtures`. The `.json` suffix is optional.
#[track_caller]
pub fn load_fixture(name: &str) -> Value {
    read("fixtures", name).unwrap_or_else(|e| panic!("Cannot load fixture {name:?}: {e}"))
}

/// Normalize scalar values for comparisons: UUID-only strings, ISO 8601
/// timestamps, and numeric or string samples under known time fields. Values
/// under unrecognized field names are unchanged; object keys are never changed.
pub fn normalize(value: &Value) -> Value {
    normalize_value(value, "")
}

fn normalize_value(value: &Value, key: &str) -> Value {
    match value {
        Value::Object(map) => Value::Object(
            map.iter()
                .map(|(key, value)| (key.clone(), normalize_value(value, key)))
                .collect(),
        ),
        Value::Array(values) => Value::Array(
            values
                .iter()
                .map(|value| normalize_value(value, ""))
                .collect(),
        ),
        Value::String(s) if uuid(s) => json!("<uuid>"),
        Value::String(s) if timestamp(s) => json!("<timestamp>"),
        Value::String(s) if duration(s) => json!("<duration>"),
        Value::Number(_) | Value::String(_) if duration_field(key) => json!("<duration>"),
        Value::Number(_) | Value::String(_) if timestamp_field(key) => json!("<timestamp>"),
        _ => value.clone(),
    }
}

fn uuid(s: &str) -> bool {
    s.len() == 36
        && s.bytes().enumerate().all(|(i, b)| {
            if matches!(i, 8 | 13 | 18 | 23) {
                b == b'-'
            } else {
                b.is_ascii_hexdigit()
            }
        })
}

fn timestamp(s: &str) -> bool {
    let b = s.as_bytes();
    b.len() >= 20
        && b[..19].iter().enumerate().all(|(i, &b)| match i {
            4 | 7 => b == b'-',
            10 => b == b'T',
            13 | 16 => b == b':',
            _ => b.is_ascii_digit(),
        })
        && (s.ends_with('Z') || b[19..].iter().any(|b| matches!(b, b'+' | b'-')))
}

fn duration(s: &str) -> bool {
    let Some(s) = s.strip_prefix('-').unwrap_or(s).strip_prefix('P') else {
        return false;
    };
    s.as_bytes()
        .last()
        .is_some_and(|b| matches!(b, b'D' | b'H' | b'M' | b'S'))
        && s.bytes().any(|b| b.is_ascii_digit())
        && s.bytes().all(|b| {
            b.is_ascii_digit()
                || matches!(
                    b,
                    b'T' | b'D' | b'H' | b'M' | b'S' | b'.' | b',' | b'+' | b'-'
                )
        })
}

fn timestamp_field(key: &str) -> bool {
    matches!(
        key,
        "ts" | "server_time_ms"
            | "timestamp"
            | "timestamp_ms"
            | "owner_started_at"
            | "opened_at"
            | "since"
    ) || [
        "created", "updated", "started", "ended", "finished", "closed", "claimed", "seen",
        "expires", "archived",
    ]
    .iter()
    .any(|prefix| {
        key.strip_prefix(prefix)
            .is_some_and(|suffix| matches!(suffix, "_at" | "_at_ms" | "-at" | "-at-ms"))
    })
}

fn duration_field(key: &str) -> bool {
    matches!(
        key,
        "duration"
            | "duration_ms"
            | "duration-ms"
            | "elapsed_ms"
            | "elapsed-ms"
            | "worked_ms"
            | "latency_ms"
            | "time_to_first_token_ms"
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn gateway_defs_are_validated_offline() {
        for (schema, def, sample) in [
            (
                "gateway",
                "event_elided_payload",
                json!({"event_type":"block.output", "reason":"frame_size"}),
            ),
            (
                "gateway.json",
                "automations_list",
                json!({"automations":[]}),
            ),
            (
                "gateway",
                "mkdir_request",
                json!({"path":"tmp", "name":"vis"}),
            ),
        ] {
            assert_schema(schema, def, &sample);
        }
        let invalid = validate_schema("gateway", "automations_list", &json!({"automations":[{}]}))
            .unwrap_err();
        assert!(invalid.contains("/automations/0"), "{invalid}");
        assert!(validate_schema("gateway", "not_a_def", &Value::Null).is_err());
        assert!(
            LocalSchemas
                .retrieve(&Uri::parse(String::from("https://example.com/gateway.json")).unwrap())
                .is_err()
        );
    }

    #[test]
    fn load_fixture_and_normalize_only_samples() {
        assert!(load_fixture("sdk-legacy-v0.7.3.json").is_object());
        assert_eq!(
            normalize(&json!({
                "id":"11111111-2222-4333-8444-555555555555", "created_at":1700000000000i64,
                "duration_ms":812, "rows":["2026-02-20T13:14:15.123456789Z", "PT0.812S", "raw"], "seq":7
            })),
            json!({
                "id":"<uuid>", "created_at":"<timestamp>", "duration_ms":"<duration>",
                "rows":["<timestamp>", "<duration>", "raw"], "seq":7
            })
        );
    }
}

/// A Git repository with nested ignore files, `!` rules, folder rules, an
/// `info/exclude` file and a global excludes file.
#[derive(Debug)]
pub struct IgnoreFixture {
    /// The global excludes file, outside the repository.
    pub global: std::path::PathBuf,
}

impl IgnoreFixture {
    /// Files that a walk must show, relative to the repository root.
    pub const VISIBLE: &[&str] = &["keep.log", "src/debug.log", "src/main.rs", "src/wanted.tmp"];
    /// Files that a walk must skip, relative to the repository root.
    pub const IGNORED: &[&str] = &[
        "app.log",
        "build/out.rs",
        "notes.bak",
        "secret.txt",
        "src/a.tmp",
        "src/gen/made.rs",
        "vendor/lib.rs",
        "vendor/keep.log",
    ];

    /// Write the repository at `root/repo` and the global file at `root/global-ignore`.
    /// Each file holds the word `needle`.
    pub fn write(root: &Path) -> std::io::Result<Self> {
        let repo = root.join("repo");
        let files: &[(&str, &str)] = &[
            (".git/HEAD", "ref: refs/heads/main\n"),
            (".git/info/exclude", "secret.txt\n"),
            (".gitignore", "*.log\n!keep.log\n/build/\nvendor/\n"),
            ("src/.gitignore", "gen/\n*.tmp\n!wanted.tmp\n!debug.log\n"),
        ];
        for (name, text) in files {
            let path = repo.join(name);
            fs::create_dir_all(path.parent().unwrap_or(&repo))?;
            fs::write(path, text)?;
        }
        for name in Self::VISIBLE.iter().chain(Self::IGNORED) {
            let path = repo.join(name);
            fs::create_dir_all(path.parent().unwrap_or(&repo))?;
            fs::write(path, "needle\n")?;
        }
        let global = root.join("global-ignore");
        fs::write(&global, "*.bak\n")?;
        Ok(Self { global })
    }
}
