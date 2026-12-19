//! Check Python source with the project interpreter.
//!
//! The parser is the project interpreter's own: the worker sends the text to
//! `compile` and reads back the error. No parser lives in this crate, so the
//! answer is exactly the answer the project's CI would give.
//!

use std::path::{Path, PathBuf};

use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use vis_extension::{CallContext, Error};
use vis_lang::{Diagnostic, SyntaxResult};

use crate::{errors, interpreter};

/// The program that compiles each source and prints one JSON row per failure.
const CHECK: &str = r"import json, sys
rows = json.load(sys.stdin)
out = []
for path, text in rows:
    try:
        compile(text, path, 'exec')
    except SyntaxError as error:
        out.append({'path': path, 'line': error.lineno or 0,
                    'column': error.offset or 0, 'message': error.msg or 'invalid syntax'})
    except ValueError as error:
        out.append({'path': path, 'line': 0, 'column': 0, 'message': str(error)})
print(json.dumps(out))
";

/// One parser answer.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct Finding {
    /// The path the source was checked under.
    pub path: String,
    /// 1-based line, or 0 when the parser located nothing.
    pub line: u32,
    /// 1-based column, or 0 when the parser located nothing.
    pub column: u32,
    /// What the parser said.
    pub message: String,
}

impl Finding {
    /// The finding as a contract diagnostic at error level.
    #[must_use]
    pub fn diagnostic(&self) -> Diagnostic {
        Diagnostic {
            path: self.path.clone(),
            line: self.line,
            column: self.column,
            level: vis_lang::Level::Error,
            message: self.message.clone(),
            rule: String::new(),
        }
    }

    /// `path:line:column: message`, leaving out what the parser did not locate.
    #[must_use]
    pub fn location(&self) -> String {
        let mut parts = vec![self.path.clone()];
        if self.line > 0 {
            parts.push(self.line.to_string());
            if self.column > 0 {
                parts.push(self.column.to_string());
            }
        }
        parts.join(":")
    }
}

/// The parser's findings for `sources`, in the order they were given.
///
/// # Errors
/// The interpreter is missing, or it answered with something else than JSON.
pub async fn check(
    cx: &CallContext,
    root: &Path,
    sources: &[(String, String)],
) -> Result<Vec<Finding>, Error> {
    if sources.is_empty() {
        return Ok(Vec::new());
    }
    let python = interpreter::command(cx, root).await?;
    let mut argv = python;
    argv.extend([
        "-I".to_owned(),
        "-S".to_owned(),
        "-c".to_owned(),
        CHECK.to_owned(),
    ]);
    let body = serde_json::to_string(sources).map_err(|error| errors::failed(error.to_string()))?;
    let done = vis_lang::run(cx, argv)
        .cwd(root)
        .stdin(body)
        .timeout(crate::interpreter::PROBE_TIMEOUT)
        .await?;
    if !done.is_ok() {
        return Err(errors::failed(format!(
            "the Python parser failed: {}",
            done.err.trim().lines().last().unwrap_or_default()
        )));
    }
    serde_json::from_str(&done.out).map_err(|_| {
        errors::failed(format!(
            "the Python parser answered with no JSON: {}",
            crate::errors::clip(done.out.trim(), 200)
        ))
    })
}

/// The findings as a contract syntax result.
#[must_use]
pub fn result_of(findings: &[Finding], files: u32) -> SyntaxResult {
    let diagnostics: Vec<Diagnostic> = findings.iter().map(Finding::diagnostic).collect();
    SyntaxResult::of("python", files, diagnostics)
}

/// Whether `source` parses in `root`.
///
/// # Errors
/// The interpreter is missing, or the host refused the run.
pub async fn parses(cx: &CallContext, root: &Path, source: &str) -> Result<bool, Error> {
    let found = check(cx, root, &[("<repl>".to_owned(), source.to_owned())]).await?;
    Ok(found.is_empty())
}

/// The files a hook reports, as the parser named them relative to `root`.
#[must_use]
pub fn shown(root: &Path, path: &Path) -> String {
    path.strip_prefix(root).map_or_else(
        |_| path.to_string_lossy().into_owned(),
        |rest| rest.to_string_lossy().into_owned(),
    )
}

/// The files of `root` that this extension reads, with their last change stamp.
///
/// # Errors
/// A directory cannot be read.
#[expect(
    clippy::filetype_is_file,
    reason = "stamp only regular files, not links or devices"
)]
pub fn stamps(root: &Path) -> std::io::Result<Vec<(PathBuf, u64)>> {
    let mut found = Vec::new();
    let mut pending = vec![root.to_path_buf()];
    while let Some(directory) = pending.pop() {
        for entry in vis_lang::fs::read_dir(&directory)?.flatten() {
            let path = entry.path();
            let name = entry.file_name().to_string_lossy().into_owned();
            let kind = entry.file_type()?;
            if kind.is_dir() {
                if !vis_lang::IGNORED_DIRECTORIES.contains(&name.as_str()) && !name.starts_with('.')
                {
                    pending.push(path);
                }
                continue;
            }
            let python = kind.is_file()
                && crate::project::PYTHON_SUFFIXES
                    .iter()
                    .any(|suffix| name.ends_with(suffix));
            if !python {
                continue;
            }
            let stamp = vis_lang::fs::metadata(&path)
                .ok()
                .and_then(|meta| meta.modified().ok())
                .and_then(|time| time.duration_since(std::time::UNIX_EPOCH).ok())
                .map_or(0, |elapsed| elapsed.as_nanos() as u64);
            found.push((path, stamp));
        }
    }
    found.sort();
    Ok(found)
}

/// The rows a state entry holds, as a list of `(path, stamp)`.
#[must_use]
pub fn stamps_of(value: &Value) -> Vec<(String, u64)> {
    value
        .as_array()
        .into_iter()
        .flatten()
        .filter_map(|row| {
            let path = row.get(0)?.as_str()?.to_owned();
            let stamp = row.get(1)?.as_u64()?;
            Some((path, stamp))
        })
        .collect()
}

/// The state value for `rows`.
#[must_use]
pub fn stamps_value(rows: &[(PathBuf, u64)]) -> Value {
    json!(
        rows.iter()
            .map(|(path, stamp)| json!([path.to_string_lossy(), stamp]))
            .collect::<Vec<_>>()
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn repairs_ignore_comments_and_string_literals() {
        for source in ["f(1)\n", "x = '('\n", "# ( [ {\n", "x = 1  # )\n"] {
            assert!(!crate::repair::repair(source).changed);
        }
    }

    #[test]
    fn a_finding_reads_as_path_line_column_and_message() {
        let finding = Finding {
            path: "src/a.py".into(),
            line: 3,
            column: 7,
            message: "invalid syntax".into(),
        };
        assert_eq!(finding.location(), "src/a.py:3:7");
        assert_eq!(finding.diagnostic().level, vis_lang::Level::Error);
        let unplaced = Finding {
            line: 0,
            column: 0,
            ..finding
        };
        assert_eq!(unplaced.location(), "src/a.py");
    }

    #[test]
    fn a_stamp_row_survives_the_round_trip_through_state() {
        let rows = vec![(PathBuf::from("/p/a.py"), 7_u64)];
        let value = stamps_value(&rows);
        assert_eq!(stamps_of(&value), [("/p/a.py".to_owned(), 7)]);
        assert!(stamps_of(&json!(null)).is_empty());
    }

    #[test]
    fn the_parser_answers_when_python_is_installed() {
        use std::{
            io::Write,
            process::{Command, Stdio},
        };
        let program = if cfg!(windows) { "python" } else { "python3" };
        let mut child = Command::new(program)
            .args(["-I", "-S", "-c", CHECK])
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .unwrap();
        child
            .stdin
            .take()
            .unwrap()
            .write_all(br#"[["ok.py","a = 1"],["broken.py","f(1"]]"#)
            .unwrap();
        let answer = child.wait_with_output().unwrap();
        assert!(answer.status.success());
        let findings: Vec<Finding> = serde_json::from_slice(&answer.stdout).unwrap();
        assert_eq!(findings.len(), 1);
        assert_eq!(findings[0].path, "broken.py");
        assert_eq!(findings[0].line, 1);
    }
}
