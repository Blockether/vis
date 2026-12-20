//! The edit hooks: keep the Clojure the person writes parseable.
//!
//! A Vis block can write Clojure files. `before_block` records the workspace,
//! `after_edit` asks the JVM reader which changed files no longer read, repairs
//! the ones whose indentation shows the missing closers, and keeps the rest in
//! the session state. The context callback beside them names what is still broken,
//! so the next request starts from it.

use std::{
    collections::BTreeMap,
    fs, io,
    path::{Path, PathBuf},
    time::UNIX_EPOCH,
};

use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use vis_extension::{CallContext, Error, Result};

use crate::{bridge, tools::MARKERS};

/// Key the workspace stamp is kept under between calls, per session.
pub const TREE: &str = "clojure_syntax_tree";
/// File the last report is kept in, beside the boot assets, per session.
pub const REPORT: &str = "syntax-report";

/// Endings the reader reads.
pub const SUFFIXES: [&str; 4] = [".clj", ".cljc", ".cljs", ".edn"];
/// Files one operation checks again.
const MOST_FILES: usize = 200;
/// Files one walk records.
const MOST_WALKED: usize = 20_000;
/// Directories a walk never enters.
const SKIPPED: [&str; 8] = [
    ".git",
    ".cpcache",
    "target",
    "node_modules",
    ".clj-kondo",
    ".lsp",
    ".venv",
    "dist",
];
/// Seconds a reader check may take.
const CHECK_TIMEOUT_S: u64 = 60;

/// One file as the walk found it: its size and the time it last changed.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub struct Stamp {
    pub len: u64,
    pub changed: i64,
}

/// The files of a workspace, by the path the result names them with.
pub type Tree = BTreeMap<String, Stamp>;

/// One file that does not read.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Broken {
    pub path: String,
    pub line: u64,
    pub column: u64,
    pub message: String,
}

/// What a check found: the files that still do not read, and what it repaired.
#[derive(Debug, Default)]
pub struct Report {
    pub broken: Vec<Broken>,
    pub repairs: Vec<String>,
    pub checked: bool,
}

/// Record the workspace before a block can write to it.
pub async fn before_block(cx: &CallContext) -> Result<Value> {
    let root = workspace(cx).await?;
    if recognized(&root)
        && let Err(error) = bridge::warm(cx, &root).await
    {
        eprintln!("vis-lang-clojure: the bridge did not warm up: {error}");
    }
    let key = state_key(cx).await;
    let tree = walk(&root);
    cx.state_set(&key, tree).await?;
    Ok(Value::Null)
}

/// A Git checkout alone is not a Clojure project.
fn recognized(root: &Path) -> bool {
    MARKERS
        .iter()
        .any(|&marker| marker != ".git" && root.join(marker).is_file())
}

/// Check and repair what a block wrote, and keep the report for the next request.
pub async fn after_edit(cx: &CallContext) -> Result<Value> {
    let root = workspace(cx).await?;
    let key = state_key(cx).await;
    let before: Tree = cx.state_get(&key).await?.unwrap_or_default();
    let now = walk(&root);
    let mut changed: Vec<String> = now
        .iter()
        .filter(|(path, stamp)| before.get(*path) != Some(*stamp))
        .map(|(path, _)| path.clone())
        .take(MOST_FILES)
        .collect();
    changed.sort();
    cx.state_set(&key, &now).await?;
    let report = check(cx, &root, &changed).await;
    keep(cx, &report).await?;
    Ok(Value::Null)
}

/// What is still broken or repaired, added after the fixed prompt; none when clean.
///
/// The report is a file beside the boot assets, so it survives the call that
/// wrote it and needs no host state.
pub async fn context(cx: &CallContext) -> Result<Option<String>> {
    Ok(read_report(cx)
        .await
        .map(|report| render("", &report).trim_start().to_owned())
        .filter(|text| !text.is_empty()))
}

/// The prompt, extended by what the last block left broken or repaired.
fn render(base: &str, report: &Stored) -> String {
    let mut text = base.to_owned();
    if !report.broken.is_empty() {
        text.push_str("\n\nClojure files that do not read:");
        for row in &report.broken {
            text.push_str(&format!(
                "\n- {}:{}:{}: {}",
                row.path, row.line, row.column, row.message
            ));
        }
        text.push_str("\nBalance the delimiters of these files before the next request.");
    }
    if !report.repairs.is_empty() {
        text.push_str("\n\nClojure syntax repairs from the last block:");
        for note in &report.repairs {
            text.push_str("\n- ");
            text.push_str(note);
        }
    }
    text
}

/// Check the changed files, repairing each one whose whole text reads after it.
pub async fn check(cx: &CallContext, root: &Path, changed: &[String]) -> Report {
    let mut report = Report::default();
    for relative in changed {
        let path = root.join(relative);
        let Ok(text) = fs::read_to_string(&path) else {
            continue;
        };
        let asked = json!({"code": text});
        let answer = match bridge::read_cached(
            cx,
            root,
            asked,
            std::time::Duration::from_secs(CHECK_TIMEOUT_S),
        )
        .await
        {
            Ok(Some(answer)) => answer,
            Ok(None) => break,
            Err(error) => {
                // Without a reader the guard allows the edit; it never guesses a repair.
                eprintln!("vis-lang-clojure: {relative} was not checked: {error}");
                continue;
            }
        };
        report.checked = true;
        if let Some(problem) = answer.get("problem").filter(|problem| !problem.is_null()) {
            report.broken.push(Broken {
                path: relative.clone(),
                line: number(problem, "line"),
                column: number(problem, "column"),
                message: text_of(problem, "message"),
            });
            continue;
        }
        let repaired = answer
            .get("code")
            .and_then(Value::as_str)
            .unwrap_or_default();
        if repaired.is_empty() || repaired == text {
            continue;
        }
        if let Err(error) = fs::write(&path, repaired) {
            eprintln!("vis-lang-clojure: {relative} was not repaired: {error}");
            continue;
        }
        for note in answer
            .get("repairs")
            .and_then(Value::as_array)
            .into_iter()
            .flatten()
            .filter_map(Value::as_str)
        {
            report.repairs.push(format!("{relative}: {note}"));
        }
    }
    report
}

/// Keep the report where the context callback reads it.
pub async fn keep(cx: &CallContext, report: &Report) -> Result<()> {
    write_report(cx, report).await
}

/// What the last block left: the files still broken, and the repairs written.
#[derive(Default, Serialize, Deserialize)]
struct Stored {
    #[serde(default)]
    broken: Vec<Broken>,
    #[serde(default)]
    repairs: Vec<String>,
}

/// Write the report beside the boot assets of this session.
async fn write_report(cx: &CallContext, report: &Report) -> Result<()> {
    let path = report_path(cx).await?;
    let stored = Stored {
        broken: report.broken.clone(),
        repairs: report.repairs.clone(),
    };
    let text = serde_json::to_vec(&stored).map_err(|_| Error::InvalidResult)?;
    fs::write(path, text).map_err(|error| Error::fault("clojure-hooks", error.to_string(), None))
}

/// The report of the last block in this session, when there is one.
async fn read_report(cx: &CallContext) -> Option<Stored> {
    let path = report_path(cx).await.ok()?;
    let text = fs::read(path).ok()?;
    serde_json::from_slice(&text).ok()
}

/// Where the report of this session lives.
///
/// The state directory is one per package, not one per session, so the session
/// names the file. Two sessions of the same project never read each other's report.
async fn report_path(cx: &CallContext) -> Result<PathBuf> {
    let boot = cx.state_dir().await.unwrap_or(cx.temp_dir().await?);
    Ok(boot.join(report_name(&state_key(cx).await)))
}

/// The state key of this session: what it wrote before, and what it left broken.
async fn state_key(cx: &CallContext) -> String {
    format!("{TREE}-{}", session(cx).await)
}

/// The session this call belongs to, spelled so it names a file.
async fn session(cx: &CallContext) -> String {
    let caller: Value = cx.host_call("caller", ()).await.unwrap_or(Value::Null);
    let id = caller
        .get("session_id")
        .and_then(Value::as_str)
        .unwrap_or_default();
    if id.is_empty() {
        return "shared".to_owned();
    }
    id.chars()
        .map(|ch| {
            if ch.is_ascii_alphanumeric() || matches!(ch, '-' | '_' | '.') {
                ch
            } else {
                '_'
            }
        })
        .collect()
}

/// The file name that holds one session's report.
fn report_name(key: &str) -> String {
    format!("{REPORT}-{key}.json")
}

/// The files of one workspace, without the directories no source lives in.
pub fn walk(root: &Path) -> Tree {
    let mut tree = Tree::new();
    let mut pending = vec![root.to_path_buf()];
    while let Some(dir) = pending.pop() {
        let Ok(entries) = fs::read_dir(&dir) else {
            continue;
        };
        for entry in entries.flatten() {
            if tree.len() >= MOST_WALKED {
                return tree;
            }
            match visit(&entry) {
                Visited::Directory(path) => pending.push(path),
                Visited::Source(stamp) => {
                    let named = entry
                        .path()
                        .strip_prefix(root)
                        .unwrap_or(&entry.path())
                        .to_string_lossy()
                        .replace('\\', "/");
                    tree.insert(named, stamp);
                }
                Visited::Other => (),
            }
        }
    }
    tree
}

/// What one directory entry is to the walk.
enum Visited {
    Directory(PathBuf),
    Source(Stamp),
    Other,
}

fn visit(entry: &fs::DirEntry) -> Visited {
    let name = entry.file_name().to_string_lossy().into_owned();
    let kind = match entry.file_type() {
        Ok(kind) => kind,
        Err(_) => return Visited::Other,
    };
    if kind.is_dir() {
        return if SKIPPED.contains(&name.as_str()) {
            Visited::Other
        } else {
            Visited::Directory(entry.path())
        };
    }
    if !covered(&name) {
        return Visited::Other;
    }
    stamp(entry).map_or(Visited::Other, Visited::Source)
}

/// Whether the reader reads a file with this name.
pub fn covered(name: &str) -> bool {
    let lower = name.to_lowercase();
    SUFFIXES.iter().any(|suffix| lower.ends_with(suffix))
}

fn stamp(entry: &fs::DirEntry) -> Option<Stamp> {
    let metadata = entry.metadata().ok()?;
    let changed = metadata
        .modified()
        .ok()
        .and_then(|time| time.duration_since(UNIX_EPOCH).ok())
        .map_or(0, |elapsed| {
            i64::try_from(elapsed.as_nanos()).unwrap_or(i64::MAX)
        });
    Some(Stamp {
        len: metadata.len(),
        changed,
    })
}

fn text_of(value: &Value, key: &str) -> String {
    value
        .get(key)
        .and_then(Value::as_str)
        .unwrap_or_default()
        .to_owned()
}

fn number(value: &Value, key: &str) -> u64 {
    value.get(key).and_then(Value::as_u64).unwrap_or(0)
}

/// The working copy of the session.
async fn workspace(cx: &CallContext) -> Result<PathBuf> {
    if let Some(root) = cx.project_root().await? {
        return Ok(root);
    }
    if let Some(root) = cx.session_root().await? {
        return Ok(root);
    }
    std::env::current_dir()
        .map_err(|error: io::Error| Error::fault("clojure-root", error.to_string(), None))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_walk_records_sources_and_skips_build_output() {
        let root = std::env::temp_dir().join(format!("vis-clj-hooks-{}", std::process::id()));
        let _ = fs::remove_dir_all(&root);
        fs::create_dir_all(root.join("src/app")).expect("src");
        fs::create_dir_all(root.join("target/classes")).expect("target");
        fs::write(root.join("src/app/core.clj"), "(ns app.core)\n").expect("a source");
        fs::write(root.join("src/app/notes.md"), "no Clojure\n").expect("a note");
        fs::write(root.join("target/classes/app.core.clj"), "()\n").expect("output");
        let tree = walk(&root);
        assert_eq!(tree.keys().collect::<Vec<_>>(), ["src/app/core.clj"]);
        assert_eq!(tree["src/app/core.clj"].len, 14);
        let _ = fs::remove_dir_all(&root);
    }

    #[test]
    fn a_git_repo_without_a_clojure_marker_is_not_a_warmup_target() {
        let root = std::env::temp_dir().join(format!("vis-clj-project-{}", std::process::id()));
        fs::create_dir_all(root.join(".git")).expect("git directory");
        assert!(!recognized(&root));
        fs::create_dir_all(root.join("deps.edn")).expect("not a file");
        assert!(!recognized(&root));
        fs::remove_dir(root.join("deps.edn")).expect("remove marker directory");
        fs::write(root.join("deps.edn"), "{}").expect("marker file");
        assert!(recognized(&root));
        fs::remove_dir_all(root).expect("clean up");
    }

    #[test]
    fn only_the_readers_endings_are_covered() {
        assert!(covered("core.clj"));
        assert!(covered("core.CLJC"));
        assert!(covered("deps.edn"));
        assert!(!covered("core.cljs.edn.bak"));
        assert!(!covered("README.md"));
    }

    #[test]
    fn the_prompt_names_what_does_not_read() {
        let report = Stored {
            broken: vec![Broken {
                path: "src/a.clj".into(),
                line: 2,
                column: 12,
                message: "Unmatched delimiter: )".into(),
            }],
            repairs: vec!["src/b.clj: line 3 added `)`".into()],
        };
        let text = render("clj prompt", &report);
        assert!(text.starts_with("clj prompt"));
        assert!(text.contains("Clojure files that do not read:"));
        assert!(text.contains("- src/a.clj:2:12: Unmatched delimiter: )"));
        assert!(text.contains("Clojure syntax repairs from the last block:"));
        assert!(text.contains("- src/b.clj: line 3 added `)`"));
    }

    #[test]
    fn a_block_that_left_nothing_broken_keeps_the_plain_prompt() {
        assert_eq!(render("clj prompt", &Stored::default()), "clj prompt");
    }

    #[test]
    fn a_report_is_named_after_its_session() {
        let one = report_name("clojure_syntax_tree-abc-1");
        let two = report_name("clojure_syntax_tree-abc-2");
        assert_ne!(one, two);
        assert!(one.starts_with("syntax-report-clojure_syntax_tree-abc-1"));
        assert!(one.ends_with(".json"));
    }

    #[test]
    fn the_stored_report_reads_back_what_was_written() {
        let stored = Stored {
            broken: vec![Broken {
                path: "src/a.clj".into(),
                line: 1,
                column: 1,
                message: "Unmatched delimiter: (".into(),
            }],
            repairs: vec!["src/a.clj: line 1 added `)`".into()],
        };
        let text = serde_json::to_vec(&stored).expect("stored");
        let back: Stored = serde_json::from_slice(&text).expect("readable");
        assert_eq!(back.broken.len(), 1);
        assert_eq!(back.broken[0].path, "src/a.clj");
        assert_eq!(back.repairs, ["src/a.clj: line 1 added `)`"]);
    }
}
