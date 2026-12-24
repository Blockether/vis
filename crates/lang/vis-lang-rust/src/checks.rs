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

enum FormatTarget<'a> {
    Source(&'a str),
    Files(&'a [String]),
}

impl FormatArgs {
    fn target(&self) -> Result<FormatTarget<'_>, Error> {
        match (
            self.source.as_deref(),
            self.paths.as_ref().map(|paths| paths.0.as_slice()),
        ) {
            (Some(source), None) => Ok(FormatTarget::Source(source)),
            (None, Some(paths)) if !paths.is_empty() => Ok(FormatTarget::Files(paths)),
            _ => Err(failed(
                "Pass source or a nonempty list of .rs files in paths",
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
            "Format explicit .rs files with rustfmt. Files are written unless dry is true. Source text is always formatted in memory.",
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
            match target {
                FormatTarget::Source(text) => {
                    let done = format_text(cx, &cwd, edition, text).await?;
                    result.source = record(&mut result, text, done);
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
                    result.is_written = apply_edits(edits, args.dry)?;
                }
            }
            crate::encoded(result)
        })
    }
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
            message: msg["message"].as_str().unwrap_or_default().into(),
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
}
