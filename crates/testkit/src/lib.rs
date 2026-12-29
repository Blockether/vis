//! Offline contract helpers for tests. Do not link this crate into a gateway.

#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]

pub mod counterexample;
pub mod heap;
pub mod link;
mod names;
pub mod schedules;
mod schemas;

use serde_json::Value;
use std::{error::Error, fs, path::Path};

#[path = "../../../tools/testenv/workspace.rs"]
mod workspace;

/// Find the Cargo workspace above the current directory.
pub fn current_workspace() -> std::io::Result<std::path::PathBuf> {
    workspace::current_workspace()
}

/// Write a program that the test then starts.
///
/// Another test can start a process at any time, and that process gets a copy of each open file.
/// Linux does not run a file that is open for writing ("text file busy"), and a shell then takes
/// the next program of that name on `PATH`. So a child process writes the file.
#[cfg(unix)]
pub fn write_program(path: &Path, text: impl AsRef<[u8]>) -> std::io::Result<()> {
    use std::io::{Error, Write};
    use std::process::{Command, Stdio};
    let mut writer = Command::new("/bin/sh")
        .args(["-c", r#"cat > "$1" && chmod 700 "$1""#, "sh"])
        .arg(path)
        .stdin(Stdio::piped())
        .spawn()?;
    if let Some(mut input) = writer.stdin.take() {
        input.write_all(text.as_ref())?;
    }
    if writer.wait()?.success() {
        return Ok(());
    }
    Err(Error::other(format!("cannot write {}", path.display())))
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

/// Check a single `$defs` entry. References resolve to the schema files of this build, never to
/// the network.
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
    let reference = format!("{}{file}{fragment}", schemas::BASE);
    schemas::validator(&reference)?
        .validate(value)
        .map_err(|e| {
            format!(
                "{reference} at {}: does not satisfy {}",
                e.instance_path(),
                e.schema_path()
            )
        })
}

/// Check a JSON answer of a route: it fits the schema of its status and has no name that the
/// contract lacks. A client cannot read such a name.
#[expect(clippy::panic, reason = "A test helper fails its test with a panic")]
#[track_caller]
pub fn assert_answer(method: &str, path: &str, status: u16, answer: &[u8]) {
    let route = format!("{method} {path} {status}");
    match heap::uncounted(|| names::check_answer(method, path, status, answer)) {
        Err(error) => panic!("{route}: {error}"),
        Ok(names) if !names.is_empty() => panic!("{route}: the contract lacks {names:?}"),
        Ok(_) => {}
    }
}

#[expect(clippy::panic, reason = "A test helper fails its test with a panic")]
#[track_caller]
pub fn assert_schema(file: &str, def_name: &str, value: &Value) {
    if let Err(error) = validate_schema(file, def_name, value) {
        panic!("{error}");
    }
}

/// Read JSON from `contract/fixtures`. The `.json` suffix is optional.
#[expect(clippy::panic, reason = "A test helper fails its test with a panic")]
#[track_caller]
pub fn load_fixture(name: &str) -> Value {
    read("fixtures", name).unwrap_or_else(|e| panic!("Cannot load fixture {name:?}: {e}"))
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

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn an_answer_has_no_name_that_the_contract_lacks() {
        let lacks = |path: &str, answer: Value| {
            names::check_answer("GET", path, 200, answer.to_string().as_bytes()).unwrap()
        };
        assert_eq!(
            lacks("/v1/mcp/servers", json!({"servers":[]})),
            Vec::<String>::new()
        );
        let more = json!({"servers":[], "more":1});
        assert_eq!(lacks("/v1/mcp/servers", more), ["/more"]);
        assert!(names::check_answer("GET", "/v1/mcp/servers", 200, b"{}").is_err());
        assert!(names::check_answer("GET", "/v1/no-route", 200, b"{}").is_err());
        let refused = |error: Value| {
            let answer = json!({"error":error}).to_string();
            names::check_answer("GET", "/v1/mcp/servers", 418, answer.as_bytes())
        };
        let known = json!({"type":"not-found", "message":"Gone.", "tool":"grep"});
        assert_eq!(refused(known), Ok(Vec::new()));
        let more = json!({"type":"not-found", "message":"Gone.", "why":1});
        assert_eq!(refused(more), Ok(vec!["/error/why".to_owned()]));
        assert!(refused(json!({"message":"Gone."})).is_err());
    }

    #[test]
    fn gateway_defs_are_validated_offline() {
        for (schema, def, sample) in [
            (
                "gateway",
                "event_elided_payload",
                json!({"event_type":"block.updated", "reason":"frame_size"}),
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
    }
}
