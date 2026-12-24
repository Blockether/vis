//! Keep formatting and linting off the REPL startup path.
use crate::{errors::failed, tools::row};
use serde::Deserialize;
use serde_json::{Value, json};
use std::{
    collections::BTreeSet,
    path::{Component, Path, PathBuf},
};
use vis_extension::{CallContext, Error, ExtensionArgs, HandlerFuture, Tool};
use vis_lang::{Diagnostic, FormatResult, Level, LintResult, OneOrMany, line_changes, run};

pub(crate) async fn directory(cx: &CallContext, cwd: &str) -> Result<PathBuf, Error> {
    Ok(cx
        .session_root()
        .await?
        .ok_or_else(|| failed("No working directory"))?
        .join(cwd))
}

#[derive(Debug, Deserialize, ExtensionArgs)]
#[serde(deny_unknown_fields)]
struct FormatArgs {
    /// A Rust source file as text. Never written to disk.
    #[serde(default)]
    source: Option<String>,
    /// One .rs file or a list of .rs files relative to cwd, instead of source.
    #[serde(default)]
    paths: Option<OneOrMany>,
    /// Base directory for paths and for formatting source text.
    #[serde(default)]
    cwd: String,
    /// Rust edition, defaults to 2024.
    #[serde(default)]
    edition: String,
    /// Preview changes without writing files.
    #[serde(default)]
    dry: bool,
}

#[derive(Debug, PartialEq)]
enum FormatTarget<'a> {
    Source(&'a str),
    Files(&'a [String]),
    /// Check all packages at cwd. A write names its files: other people edit there too.
    Project,
}

impl FormatArgs {
    fn target(&self) -> Result<FormatTarget<'_>, Error> {
        match (
            self.source.as_deref(),
            self.paths.as_ref().map(|paths| paths.0.as_slice()),
        ) {
            (Some(source), None) => Ok(FormatTarget::Source(source)),
            (None, Some(paths)) if !paths.is_empty() => Ok(FormatTarget::Files(paths)),
            (None, _) if self.dry => Ok(FormatTarget::Project),
            _ => Err(failed(
                "Give the .rs files to write in paths, or a text in source. dry=True alone checks the project",
            )),
        }
    }
}

fn file_target(cwd: &Path, name: &str) -> Result<PathBuf, Error> {
    let path = Path::new(name);
    if path.extension().is_none_or(|ext| ext != "rs")
        || path
            .components()
            .any(|part| !matches!(part, Component::Normal(_) | Component::CurDir))
    {
        return Err(failed(format!("Expected a relative .rs file: {name}")));
    }
    let path = cwd.join(path);
    let resolved = vis_lang::fs::canonicalize(&path)?;
    let meta = vis_lang::fs::symlink_metadata(&path)?;
    if !resolved.starts_with(cwd) || !meta.is_file() {
        return Err(failed(format!(
            "Expected a regular .rs file under cwd: {name}"
        )));
    }
    Ok(resolved)
}

struct FileEdit {
    path: PathBuf,
    before: String,
    after: String,
}

fn apply_edits(edits: Vec<FileEdit>, dry: bool) -> Result<bool, Error> {
    if dry || edits.is_empty() {
        return Ok(false);
    }
    for edit in &edits {
        let meta = vis_lang::fs::symlink_metadata(&edit.path)?;
        if !meta.is_file() || vis_lang::fs::read_to_string(&edit.path)? != edit.before {
            return Err(failed(format!(
                "File changed while rustfmt ran: {}",
                edit.path.display()
            )));
        }
    }
    for edit in edits {
        vis_lang::fs::write(edit.path, edit.after)?;
    }
    Ok(true)
}

/// Files that one call formats at the same time.
const FORMAT_JOBS: usize = 8;

struct Formatted {
    command: Vec<String>,
    text: String,
}

fn record(result: &mut FormatResult, before: &str, done: Formatted) -> String {
    let (added, removed) = line_changes(before, &done.text);
    result.command = done.command;
    result.lines_added += added as u64;
    result.lines_removed += removed as u64;
    done.text
}

async fn format_text(
    cx: &CallContext,
    cwd: &Path,
    edition: &str,
    text: &str,
) -> Result<Formatted, Error> {
    let done = run(cx, ["rustfmt", "--edition", edition, "--emit", "stdout"])
        .cwd(cwd)
        .stdin(text)
        .await?;
    if !done.is_ok() || (done.out.is_empty() && !text.trim().is_empty()) {
        return Err(failed(format!("rustfmt failed: {}", done.err.trim())));
    }
    Ok(Formatted {
        command: done.command,
        text: done.out,
    })
}

/// What `cargo fmt` would change: the files relative to `cwd`, the differences and the command.
async fn unformatted(
    cx: &CallContext,
    cwd: &Path,
) -> Result<(Vec<String>, String, Vec<String>), Error> {
    let check = ["cargo", "fmt", "--check", "--", "--color=never"];
    let (names, shown) = vis_lang::join(
        run(cx, check.into_iter().chain(["-l"]))
            .cwd(cwd)
            .into_future(),
        run(cx, check).cwd(cwd).into_future(),
    )
    .await;
    let (names, shown) = (names?, shown?);
    // Exit code 1 means both a difference and a file that does not parse.
    let is_broken = names.err.lines().any(|line| line.starts_with("error"));
    if !names.is_ok() && (is_broken || names.out.trim().is_empty()) {
        return Err(failed(format!("cargo fmt failed: {}", names.err.trim())));
    }
    let files: BTreeSet<_> = names
        .out
        .lines()
        .filter(|line| !line.trim().is_empty())
        .map(|line| {
            let path = Path::new(line);
            let path = path.strip_prefix(cwd).unwrap_or(path);
            path.to_string_lossy().into_owned()
        })
        .collect();
    let root = format!("Diff in {}/", cwd.display());
    let differences = shown.out.replace(&root, "Diff in ");
    Ok((files.into_iter().collect(), differences, shown.command))
}

/// The added and removed lines in the output of `cargo fmt --check`.
fn changed_lines(differences: &str) -> (u64, u64) {
    let count = |sign| differences.lines().filter(|l| l.starts_with(sign)).count() as u64;
    (count('+'), count('-'))
}

/// How much of the differences a preview shows.
const SHOWN_DIFFERENCES: usize = 4_000;

/// A preview shows the lines, like `cargo fmt --check`: whose lines they are decides what to do.
fn show_differences(mut value: Value, differences: &str) -> Value {
    let differences = differences.trim_end();
    if !differences.is_empty()
        && let Some(text) = value["text"].as_str()
    {
        let mut shown: String = differences.chars().take(SHOWN_DIFFERENCES).collect();
        if shown.len() < differences.len() {
            shown.push_str("\n… more differences. Give one file in paths to see its lines.");
        }
        value["text"] = json!(format!("{text}\n{shown}"));
    }
    value
}

/// The differences of one file, as `rustfmt --check` prints them.
async fn file_differences(
    cx: &CallContext,
    edition: &str,
    name: &str,
    edit: &FileEdit,
) -> Result<String, Error> {
    let done = run(
        cx,
        ["rustfmt", "--edition", edition, "--check", "--color=never"],
    )
    .cwd(edit.path.parent().unwrap_or(&edit.path))
    .stdin(&edit.before)
    .await?;
    Ok(done
        .out
        .replace("Diff in <stdin>", &format!("Diff in {name}")))
}

pub struct FormatTool;
impl Tool for FormatTool {
    fn id(&self) -> &'static str {
        "format"
    }
    fn namespace(&self) -> Option<&'static str> {
        Some("rs")
    }
    fn declaration(&self) -> vis_extension::Result<Value> {
        row::<FormatArgs, FormatResult>(
            self.id(),
            "Does cargo fmt on the .rs files in paths. dry=True alone is cargo fmt --check of the project.\n\nWith paths rustfmt uses edition, not the one of Cargo.toml. Files are written unless dry is true. Source text is always formatted in memory.",
            json!({"label":"Format Rust code","presenter":"format"}),
            "mutation",
        )
    }
    fn call<'a>(&'a self, cx: &'a CallContext, given: Value) -> HandlerFuture<'a> {
        Box::pin(async move {
            let args: FormatArgs = vis_extension::decode_args(given)?;
            let target = args.target()?;
            let cwd = directory(cx, &args.cwd).await?;
            let edition = if args.edition.is_empty() {
                "2024"
            } else {
                &args.edition
            };
            let mut result = FormatResult {
                language: "rust".into(),
                ..Default::default()
            };
            let mut differences = String::new();
            match target {
                FormatTarget::Source(text) => {
                    let done = format_text(cx, &cwd, edition, text).await?;
                    result.source = record(&mut result, text, done);
                }
                FormatTarget::Project => {
                    let cwd = vis_lang::fs::canonicalize(&cwd)?;
                    (result.changed, differences, result.command) = unformatted(cx, &cwd).await?;
                    (result.lines_added, result.lines_removed) = changed_lines(&differences);
                }
                FormatTarget::Files(names) => {
                    let cwd = vis_lang::fs::canonicalize(&cwd)?;
                    let mut seen = BTreeSet::new();
                    let mut files = Vec::new();
                    for name in names {
                        let path = file_target(&cwd, name)?;
                        if !seen.insert(path.clone()) {
                            continue;
                        }
                        let before = vis_lang::fs::read_to_string(&path)?;
                        files.push((name, path, before));
                    }
                    let mut done = Vec::new();
                    for batch in files.chunks(FORMAT_JOBS) {
                        done.extend(
                            vis_lang::join_all(batch.iter().map(|(_, path, before)| {
                                let parent = path.parent().unwrap_or(&cwd);
                                format_text(cx, parent, edition, before)
                            }))
                            .await,
                        );
                    }
                    let mut edits = Vec::new();
                    for ((name, path, before), done) in files.into_iter().zip(done) {
                        let after = record(&mut result, &before, done?);
                        if before == after {
                            result.unchanged.push(name.clone());
                        } else {
                            result.changed.push(name.clone());
                            edits.push(FileEdit {
                                path,
                                before,
                                after,
                            });
                        }
                    }
                    if args.dry {
                        let named = result.changed.iter().zip(&edits).take(FORMAT_JOBS);
                        let shown = vis_lang::join_all(
                            named.map(|(name, edit)| file_differences(cx, edition, name, edit)),
                        );
                        for one in shown.await {
                            differences.push_str(&one?);
                        }
                    }
                    result.is_written = apply_edits(edits, args.dry)?;
                }
            }
            crate::encoded(result).map(|value| show_differences(value, &differences))
        })
    }
}

/// The message with what the compiler prints around it: `mismatched types` alone does not
/// name the types.
fn explained(msg: &Value, primary: &Value) -> String {
    fn said(row: &Value, key: &str) -> Option<String> {
        let text = row[key].as_str()?.trim();
        (!text.is_empty()).then(|| text.to_owned())
    }
    fn rows(row: &Value, key: &str) -> Vec<Value> {
        row[key].as_array().cloned().unwrap_or_default()
    }
    let mut message = said(msg, "message").unwrap_or_default();
    if let Some(label) = said(primary, "label").filter(|label| !message.contains(label)) {
        message.push_str(&format!(": {label}"));
    }
    let labels = rows(msg, "spans").into_iter().filter_map(|span| {
        let label = said(&span, "label").filter(|_| span["is_primary"] != true)?;
        let line = span["line_start"].as_u64()?;
        let place = if span["file_name"] == primary["file_name"] {
            format!("line {line}")
        } else {
            format!("{}:{line}", said(&span, "file_name")?)
        };
        Some(format!("\n  {place}: {label}"))
    });
    let advice = rows(msg, "children").into_iter().filter_map(|child| {
        let level = said(&child, "level")?;
        // Where a lint is on, and a link to its page, do not help to fix it.
        let text = said(&child, "message").filter(|text| {
            !text.starts_with("`#[") && !text.starts_with("for further information visit")
        })?;
        let spans = rows(&child, "spans");
        let code = match spans.as_slice() {
            [span] => said(span, "suggested_replacement"),
            _ => None,
        };
        let code = code.map_or_else(String::new, |code| format!(": `{code}`"));
        Some(format!("\n  {level}: {text}{code}"))
    });
    message.extend(labels.take(3));
    message.extend(advice.take(3));
    message
}

/// Read each error, and the warnings of the packages `own` or of all packages. Cargo also
/// reports the warnings of the workspace crates that `own` depends on.
pub(crate) fn diagnostics(output: &str, own: Option<&[String]>) -> Result<LintResult, Error> {
    let mut findings = Vec::new();
    let mut files = BTreeSet::new();
    for line in output.lines() {
        let event: Value =
            serde_json::from_str(line).map_err(|_| failed("Invalid Cargo diagnostic"))?;
        if event["reason"] != "compiler-message" {
            continue;
        }
        let msg = &event["message"];
        let level = match msg["level"].as_str() {
            Some("warning") => Level::Warning,
            Some("error") => Level::Error,
            _ => continue,
        };
        if matches!(level, Level::Warning)
            && own.is_some_and(|own| !own.iter().any(|id| event["package_id"] == **id))
        {
            continue;
        }
        let span = msg["spans"]
            .as_array()
            .and_then(|spans| spans.iter().find(|s| s["is_primary"] == true))
            .unwrap_or(&Value::Null);
        let path = span["file_name"].as_str().unwrap_or_default().to_owned();
        if !path.is_empty() {
            files.insert(path.clone());
        }
        findings.push(Diagnostic {
            path,
            line: span["line_start"].as_u64().unwrap_or_default() as u32,
            column: span["column_start"].as_u64().unwrap_or_default() as u32,
            level,
            message: explained(msg, span),
            rule: msg["code"]["code"].as_str().unwrap_or_default().into(),
        });
    }
    findings.sort_by(|a, b| {
        let site = |row: &Diagnostic| (row.path.clone(), row.line, row.column);
        (site(a), &a.rule, &a.message).cmp(&(site(b), &b.rule, &b.message))
    });
    // Cargo reports a library once more for its unit tests.
    findings.dedup();
    Ok(LintResult::of("rust", files.len() as u32, findings))
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn format_has_one_contract() {
        assert_eq!(FormatTool.id(), "format");
        for name in ["is_written", "write", "path"] {
            let mut given = json!({"paths": ["src/lib.rs"]});
            given[name] = json!(true);
            assert!(vis_extension::decode_args::<FormatArgs>(given).is_err());
        }
        for dry in [json!("true"), json!("false"), json!(0), Value::Null] {
            let given = json!({"paths": "src/lib.rs", "dry": dry});
            assert!(vis_extension::decode_args::<FormatArgs>(given).is_err());
        }
        for given in [
            json!({}),
            json!({"paths": []}),
            json!({"source": "", "paths": []}),
            json!({"source": "", "paths": ["src/lib.rs"]}),
        ] {
            let args = vis_extension::decode_args::<FormatArgs>(given).unwrap();
            assert!(args.target().is_err());
        }
        for given in [json!({"source": ""}), json!({"source": "", "dry": true})] {
            let args = vis_extension::decode_args::<FormatArgs>(given).unwrap();
            assert!(matches!(args.target().unwrap(), FormatTarget::Source("")));
        }
        // `cargo fmt --check` names no file, so its tool needs none.
        let args = vis_extension::decode_args::<FormatArgs>(json!({"dry": true})).unwrap();
        assert_eq!(args.target().unwrap(), FormatTarget::Project);
    }

    #[test]
    fn a_preview_shows_the_lines_that_would_change() {
        let shown = |text: &str| {
            let value = show_differences(json!({"text": "1 file would change"}), text);
            value["text"].as_str().unwrap().to_owned()
        };
        assert_eq!(shown(""), "1 file would change");
        let lines = "Diff in src/lib.rs:4:\n-fn a(){}\n+fn a() {}\n";
        assert!(shown(lines).ends_with("+fn a() {}"));
        assert_eq!(changed_lines(lines), (1, 1));
        let long = shown(&"-line\n".repeat(2_000));
        assert!(long.len() < SHOWN_DIFFERENCES + 200 && long.contains("Give one file in paths"));
    }

    #[test]
    fn format_writes_only_explicit_files_unless_dry() {
        let cwd = std::env::temp_dir().join(format!("vis-rs-format-{}", std::process::id()));
        std::fs::create_dir(&cwd).unwrap();
        let cwd = cwd.canonicalize().unwrap();
        std::fs::create_dir(cwd.join("dir.rs")).unwrap();
        for name in ["", ".", "dir.rs", "missing.rs", "../escape.rs"] {
            assert!(file_target(&cwd, name).is_err(), "{name}");
        }
        let name = "lib.rs";
        let before = "fn main(){}";
        let after = "fn main() {}\n";
        let path = cwd.join(name);
        std::fs::write(&path, before).unwrap();
        for (given, expected) in [
            (json!({"paths": [name], "dry": true}), before),
            (json!({"paths": name}), after),
        ] {
            let args = vis_extension::decode_args::<FormatArgs>(given).unwrap();
            let FormatTarget::Files(names) = args.target().unwrap() else {
                panic!("expected files")
            };
            let edit = FileEdit {
                path: file_target(&cwd, &names[0]).unwrap(),
                before: before.into(),
                after: after.into(),
            };
            assert_eq!(apply_edits(vec![edit], args.dry).unwrap(), !args.dry);
            assert_eq!(std::fs::read_to_string(&path).unwrap(), expected);
        }
        std::fs::remove_file(path).unwrap();
        std::fs::remove_dir(cwd.join("dir.rs")).unwrap();
        std::fs::remove_dir(cwd).unwrap();
    }

    #[test]
    fn clippy_uses_the_primary_span() {
        let event = json!({"reason":"compiler-message","message":{"level":"warning","message":"unused","code":{"code":"unused_variables"},"spans":[{}, {"is_primary":true,"line_start":4,"column_start":7,"file_name":"src/lib.rs"}]}});
        let result = diagnostics(&event.to_string(), None).unwrap();
        assert_eq!(result.warnings, 1);
        assert_eq!(result.diagnostics[0].line, 4);
        assert_eq!(result.diagnostics[0].rule, "unused_variables");
        assert!(!result.is_clean);
    }

    #[test]
    fn a_finding_carries_what_the_compiler_prints_around_it() {
        let event = serde_json::json!({"reason":"compiler-message","message":{
            "level":"error","message":"mismatched types","code":{"code":"E0308"},
            "spans":[
                {"is_primary":true,"file_name":"src/lib.rs","line_start":22,"column_start":5,"label":"expected `String`, found `u64`"},
                {"is_primary":false,"file_name":"src/lib.rs","line_start":21,"label":"expected because of return type"}],
            "children":[
                {"level":"note","message":"`#[warn(x)]` on by default","spans":[]},
                {"level":"help","message":"for further information visit https://example.com","spans":[]},
                {"level":"help","message":"try a conversion","spans":[{"suggested_replacement":".to_string()"}]}]}});
        let result = diagnostics(&event.to_string(), None).unwrap();
        assert_eq!(
            result.diagnostics[0].message,
            "mismatched types: expected `String`, found `u64`\n  line 21: expected because of return type\n  help: try a conversion: `.to_string()`"
        );
    }
}
