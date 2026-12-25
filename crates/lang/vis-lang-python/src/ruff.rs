//! Formatting and lint through ruff.
//!
//! The project's own ruff wins: a checkout that pins a ruff version formats the
//! same way here as in its CI. A bare directory uses Ruff from PATH.

use std::{
    collections::HashMap,
    iter::Peekable,
    path::{Path, PathBuf},
    time::Duration,
};
use vis_lang::fs::PathExt as _;

use serde::Deserialize;
use serde_json::Value;
use vis_extension::{CallContext, Error};
use vis_lang::{Diagnostic, FormatResult, Level, LintResult, line_changes, results::counts};

use crate::{
    errors::{self, clip},
    shell,
};
use vis_lang::json::or_default;

/// What to say when no ruff exists anywhere the worker can see.
pub const INSTALL_HINT: &str = "install it with `pip install ruff`, or add it to the project.";
/// Ruff names a syntax error this way instead of giving it a rule code.
const SYNTAX_ERROR: &str = "invalid-syntax";
/// Ruff calls text read on stdin `-`; findings for it are reported under this name.
const STDIN_NAME: &str = "<stdin>";
/// Ruff reports no severity. These families are defects rather than style:
/// E9 is a syntax error, F6/F7/F8 are broken or undefined code.
const ERROR_PREFIXES: [&str; 4] = ["E9", "F6", "F7", "F8"];
/// How long one ruff run may take.
pub const RUFF_TIMEOUT: Duration = Duration::from_secs(300);

/// The level of one ruff finding: a syntax error or a broken name is an error,
/// every other rule a warning.
#[must_use]
pub fn level_of(code: &str) -> Level {
    if code.is_empty()
        || code == SYNTAX_ERROR
        || ERROR_PREFIXES.iter().any(|prefix| code.starts_with(prefix))
    {
        Level::Error
    } else {
        Level::Warning
    }
}

/// One row of `ruff --output-format json`.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Finding {
    #[serde(deserialize_with = "or_default")]
    filename: String,
    #[serde(deserialize_with = "or_default")]
    location: Location,
    /// A syntax error has none in older releases.
    #[serde(deserialize_with = "or_default")]
    code: String,
    #[serde(deserialize_with = "or_default")]
    message: String,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Location {
    #[serde(deserialize_with = "or_default")]
    row: u32,
    #[serde(deserialize_with = "or_default")]
    column: u32,
}

/// Ruff's JSON report as contract diagnostics.
///
/// # Errors
/// The report is not the JSON ruff documents.
pub fn diagnostics_of(report: &str, root: &Path) -> Result<Vec<Diagnostic>, Error> {
    if report.trim().is_empty() {
        return Ok(Vec::new());
    }
    let rows: Vec<Value> = serde_json::from_str(report).map_err(|_| {
        errors::failed(format!(
            "ruff did not answer with JSON: {}",
            clip(report, 200)
        ))
    })?;
    Ok(rows
        .into_iter()
        .map(|row| {
            let row = Finding::deserialize(row).unwrap_or_default();
            Diagnostic {
                path: display_path(&row.filename, root),
                line: row.location.row,
                column: row.location.column,
                level: level_of(&row.code),
                message: row.message,
                rule: row.code,
            }
        })
        .collect())
}

/// The path a finding is reported against: `<stdin>` for text, relative inside
/// the project, and absolute outside it.
#[must_use]
pub fn display_path(name: &str, root: &Path) -> String {
    if name == "-" {
        return STDIN_NAME.to_owned();
    }
    if root.as_os_str().is_empty() {
        return name.to_owned();
    }
    Path::new(name).strip_prefix(root).map_or_else(
        |_| name.to_owned(),
        |rest| rest.to_string_lossy().into_owned(),
    )
}

/// The argv that checks formatting without writing.
#[must_use]
pub fn format_check_argv(ruff: &str, names: &[String]) -> Vec<String> {
    let mut argv = vec![
        ruff.to_owned(),
        "format".into(),
        "--check".into(),
        "--no-cache".into(),
        "--force-exclude".into(),
    ];
    argv.extend(names.iter().cloned());
    argv
}

/// The argv that shows what ruff would change in `names`, without writing.
#[must_use]
pub fn format_diff_argv(ruff: &str, names: &[String]) -> Vec<String> {
    let mut argv = vec![
        ruff.to_owned(),
        "format".into(),
        "--diff".into(),
        "--no-cache".into(),
        "--force-exclude".into(),
    ];
    argv.extend(names.iter().cloned());
    argv
}

/// The files that the output of a format check mentions. Ruff releases print them in
/// different forms, so without a match each file counts.
fn mentioned<'a>(output: &str, names: &'a [String], root: &Path) -> Vec<&'a String> {
    let found: Vec<_> = names
        .iter()
        .filter(|name| output.contains(&display_path(name, root)))
        .collect();
    if found.is_empty() {
        names.iter().collect()
    } else {
        found
    }
}

/// The argv that writes ruff's formatting over `names`.
#[must_use]
pub fn format_write_argv(ruff: &str, names: &[String]) -> Vec<String> {
    let mut argv = vec![
        ruff.to_owned(),
        "format".into(),
        "--force-exclude".into(),
        "--quiet".into(),
    ];
    argv.extend(names.iter().cloned());
    argv
}

/// The argv that formats `name`'s text, read on stdin.
#[must_use]
pub fn format_stdin_argv(ruff: &str, name: &str) -> Vec<String> {
    let mut argv = vec![
        ruff.to_owned(),
        "format".into(),
        "--no-cache".into(),
        "--force-exclude".into(),
        "--quiet".into(),
    ];
    if !name.is_empty() {
        argv.push("--stdin-filename".into());
        argv.push(name.to_owned());
    }
    argv.push("-".into());
    argv
}

/// The argv that reports every finding for `names` as JSON.
#[must_use]
pub fn check_argv(ruff: &str, names: &[String]) -> Vec<String> {
    let mut argv = vec![
        ruff.to_owned(),
        "check".into(),
        "--no-fix".into(),
        "--no-fix-only".into(),
        "--no-cache".into(),
        "--output-format".into(),
        "json".into(),
        "--quiet".into(),
    ];
    argv.extend(names.iter().cloned());
    argv
}

/// The argv that reports every finding for `name`'s text, read on stdin.
#[must_use]
pub fn check_stdin_argv(ruff: &str, name: &str) -> Vec<String> {
    let mut argv = check_argv(ruff, &[]);
    if !name.is_empty() {
        argv.push("--stdin-filename".into());
        argv.push(name.to_owned());
    }
    argv.push("-".into());
    argv
}

/// The ruff to run for `root`: the project's, then the one on `PATH`, else one
/// installed into the project's interpreter.
///
/// # Errors
/// ruff is missing and could not be installed, or the host refused a probe.
pub async fn path(cx: &CallContext, root: &Path) -> Result<String, Error> {
    let names = [
        ".venv/bin/ruff",
        "venv/bin/ruff",
        ".venv/Scripts/ruff.exe",
        "venv/Scripts/ruff.exe",
    ];
    for name in names {
        let candidate = root.join(name);
        if candidate.file_exists() {
            return Ok(candidate.to_string_lossy().into_owned());
        }
    }
    if let Some(found) = shell::which(cx, "ruff").await? {
        return Ok(found);
    }
    let python = crate::interpreter::command(cx, root).await?;
    // A pip --user install lands in a folder that PATH often lacks.
    if let Some(found) =
        crate::provision::script_in(&crate::provision::scripts(cx, root, &python).await?, "ruff")
    {
        return Ok(found);
    }
    crate::provision::ensure(cx, root, &python, "ruff", "ruff").await?;
    let argv = python.iter().cloned().chain([
        "-c".to_owned(),
        "from ruff.__main__ import find_ruff_bin; print(find_ruff_bin())".to_owned(),
    ]);
    let done = vis_lang::run(cx, argv)
        .cwd(root)
        .timeout(RUFF_TIMEOUT)
        .await?;
    shell::first_line(&done.out)
        .filter(|_| done.is_ok())
        .map(str::to_owned)
        .ok_or_else(|| errors::missing(format!("ruff is not installed. {INSTALL_HINT}")))
}

/// `source` as ruff would format it.
///
/// # Errors
/// ruff is missing, or refuses the text as unparsable.
pub async fn format_source(
    cx: &CallContext,
    source: &str,
    root: &Path,
    name: &str,
) -> Result<FormatResult, Error> {
    let ruff = path(cx, root).await?;
    let formatted = format_text(cx, &ruff, source, root, name).await?;
    let (lines_added, lines_removed) = changed_lines(source, &formatted);
    Ok(FormatResult {
        language: "python".into(),
        source: formatted,
        lines_added,
        lines_removed,
        ..FormatResult::default()
    })
}

fn changed_lines(before: &str, after: &str) -> (u64, u64) {
    let (added, removed) = line_changes(before, after);
    (added as u64, removed as u64)
}

/// `source` as ruff formats it on stdin.
async fn format_text(
    cx: &CallContext,
    ruff: &str,
    source: &str,
    root: &Path,
    name: &str,
) -> Result<String, Error> {
    let done = vis_lang::run(cx, format_stdin_argv(ruff, name))
        .env("RAYON_NUM_THREADS", "2")
        .cwd(root)
        .stdin(source)
        .timeout(RUFF_TIMEOUT)
        .await?;
    if !done.is_ok() {
        return Err(errors::failed(format!(
            "ruff could not format the source: {}",
            done.err.trim()
        )));
    }
    Ok(done.out)
}

/// The new text of each file in `diff`, which `ruff format --diff` printed, by the name there.
///
/// `None` if a part does not fit the text in `old` exactly: a notebook, a line that ends
/// with a lone carriage return, or a release with other output.
fn rebuilt<'a>(diff: &'a str, old: &HashMap<String, &str>) -> Option<HashMap<&'a str, String>> {
    let mut lines = diff.split_inclusive('\n').peekable();
    let mut texts = HashMap::new();
    // One empty line follows each file.
    while let Some(line) = lines.by_ref().find(|line| *line != "\n") {
        let name = line.strip_prefix("--- ")?.strip_suffix('\n')?;
        lines.next_if(|line| line.strip_prefix("+++ ") == Some(&format!("{name}\n")))?;
        texts.insert(name, patched(&mut lines, old.get(name)?)?);
    }
    Some(texts)
}

/// `before` with the hunks at the start of `lines`.
fn patched<'a>(
    lines: &mut Peekable<impl Iterator<Item = &'a str>>,
    before: &str,
) -> Option<String> {
    // Ruff ends a line at a lone carriage return too.
    if before.matches('\r').count() != before.matches("\r\n").count() {
        return None;
    }
    let mut old = before.split_inclusive('\n');
    let (mut after, mut taken) = (String::new(), 0);
    while let Some(head) = lines.next_if(|line| line.starts_with("@@ ")) {
        let (start, gone, come) = hunk(head)?;
        for _ in 0..usize::checked_sub(start, taken)? {
            after.push_str(old.next()?);
        }
        taken = start.checked_add(gone)?;
        apply(lines, &mut old, &mut after, (gone, come))?;
    }
    after.extend(old);
    Some(after)
}

/// Take the lines of one hunk: `gone` lines leave the old text and `come` lines join the new one.
fn apply<'a, 'b>(
    lines: &mut Peekable<impl Iterator<Item = &'a str>>,
    old: &mut impl Iterator<Item = &'b str>,
    after: &mut String,
    (mut gone, mut come): (usize, usize),
) -> Option<()> {
    while (gone, come) != (0, 0) {
        let (sign, mut text) = lines.next()?.split_at_checked(1)?;
        // `\ No newline at end of file`
        if lines.next_if(|line| line.starts_with('\\')).is_some() {
            text = text.strip_suffix('\n')?;
        }
        if !matches!(sign, " " | "+" | "-") {
            return None;
        }
        if sign != "+" {
            old.next().filter(|line| *line == text)?;
            gone = gone.checked_sub(1)?;
        }
        if sign != "-" {
            after.push_str(text);
            come = come.checked_sub(1)?;
        }
    }
    Some(())
}

/// The old lines before a hunk, and the old and new lines in it: `@@ -3,2 +3 @@` is (2, 2, 1).
fn hunk(head: &str) -> Option<(usize, usize, usize)> {
    let (old, new) = head.strip_prefix("@@ -")?.split_once(" +")?;
    let range = |text: &str| -> Option<(usize, usize)> {
        let (line, count) = text.split_once(',').unwrap_or((text, "1"));
        Some((line.parse().ok()?, count.parse().ok()?))
    };
    let (line, gone) = range(old)?;
    let (_, come) = range(new.split_once(" @@")?.0)?;
    // An empty range names the line before it.
    Some((line.checked_sub(usize::from(gone > 0))?, gone, come))
}

/// Files that a preview without a readable diff formats at the same time.
const FORMAT_JOBS: usize = 8;

/// The texts that ruff would give `files`, a name and its old text each. Writes nothing.
async fn preview(
    cx: &CallContext,
    ruff: &str,
    files: &[(String, String)],
    root: &Path,
) -> Result<Vec<String>, Error> {
    let names: Vec<String> = files.iter().map(|(name, _)| name.clone()).collect();
    let done = vis_lang::run(cx, format_diff_argv(ruff, &names))
        .env("RAYON_NUM_THREADS", "2")
        .cwd(root)
        .timeout(RUFF_TIMEOUT)
        .await?;
    let old = files
        .iter()
        .map(|(name, before)| (display_path(name, root), before.as_str()))
        .collect();
    if done.exit_code == 1
        && let Some(texts) = rebuilt(&done.out, &old).filter(|texts| !texts.is_empty())
    {
        let text = |(name, before): &(String, String)| {
            let after = texts.get(display_path(name, root).as_str());
            after.unwrap_or(before).clone()
        };
        return Ok(files.iter().map(text).collect());
    }
    let mut texts = Vec::with_capacity(files.len());
    for batch in files.chunks(FORMAT_JOBS) {
        let runs = batch
            .iter()
            .map(|(name, before)| format_text(cx, ruff, before, root, name));
        for text in vis_lang::join_all(runs).await {
            texts.push(text?);
        }
    }
    Ok(texts)
}

/// Report, and optionally apply, ruff's formatting to `files`.
///
/// The old text of each file is compared with the new one, so the answer does
/// not depend on how ruff words its own report.
///
/// # Errors
/// ruff is missing, or failed for a reason other than unformatted files.
pub async fn format_files(
    cx: &CallContext,
    files: &[PathBuf],
    root: &Path,
    dry: bool,
) -> Result<FormatResult, Error> {
    if files.is_empty() {
        return Err(errors::arguments("no Python files to format"));
    }
    let names: Vec<String> = files
        .iter()
        .map(|file| file.to_string_lossy().into_owned())
        .collect();
    let ruff = path(cx, root).await?;
    let done = vis_lang::run(cx, format_check_argv(&ruff, &names))
        .env("RAYON_NUM_THREADS", "2")
        .cwd(root)
        .timeout(RUFF_TIMEOUT)
        .await?;
    if !matches!(done.exit_code, 0 | 1) {
        return Err(errors::failed(format!(
            "ruff format failed: {}",
            done.err.trim()
        )));
    }
    if done.exit_code == 0 {
        return Ok(FormatResult {
            language: "python".into(),
            unchanged: names,
            ..FormatResult::default()
        });
    }
    let files = mentioned(&format!("{}{}", done.out, done.err), &names, root)
        .into_iter()
        .map(|name| Ok((name.clone(), shell::read_text(Path::new(name))?)))
        .collect::<Result<Vec<_>, Error>>()?;
    let texts = if dry {
        preview(cx, &ruff, &files, root).await?
    } else {
        let found: Vec<String> = files.iter().map(|(name, _)| name.clone()).collect();
        let done = vis_lang::run(cx, format_write_argv(&ruff, &found))
            .env("RAYON_NUM_THREADS", "2")
            .cwd(root)
            .timeout(RUFF_TIMEOUT)
            .await?;
        if !done.is_ok() {
            return Err(errors::failed(format!(
                "ruff format failed: {}",
                done.err.trim()
            )));
        }
        let read = |name: &String| shell::read_text(Path::new(name));
        found.iter().map(read).collect::<Result<_, _>>()?
    };
    let mut changed = Vec::new();
    let (mut added, mut removed) = (0_u64, 0_u64);
    for ((name, before), after) in files.into_iter().zip(texts) {
        if before != after {
            let lines = changed_lines(&before, &after);
            added += lines.0;
            removed += lines.1;
            changed.push(name);
        }
    }
    let unchanged = names
        .iter()
        .filter(|name| !changed.contains(name))
        .cloned()
        .collect();
    let wrote = !dry && !changed.is_empty();
    Ok(FormatResult {
        language: "python".into(),
        changed,
        unchanged,
        is_written: wrote,
        lines_added: added,
        lines_removed: removed,
        ..FormatResult::default()
    })
}

/// Every ruff finding for `files`.
///
/// # Errors
/// ruff is missing, or could not run.
pub async fn check_files(
    cx: &CallContext,
    files: &[PathBuf],
    root: &Path,
) -> Result<LintResult, Error> {
    let names: Vec<String> = files
        .iter()
        .map(|file| file.to_string_lossy().into_owned())
        .collect();
    let ruff = path(cx, root).await?;
    let done = vis_lang::run(cx, check_argv(&ruff, &names))
        .env("RAYON_NUM_THREADS", "2")
        .cwd(root)
        .timeout(RUFF_TIMEOUT)
        .await?;
    lint_of(&done, root, names.len())
}

/// Every ruff finding for `source`, which is read on stdin and never written.
///
/// # Errors
/// ruff is missing, or could not run.
pub async fn check_source(
    cx: &CallContext,
    source: &str,
    root: &Path,
    name: &str,
) -> Result<LintResult, Error> {
    let ruff = path(cx, root).await?;
    let done = vis_lang::run(cx, check_stdin_argv(&ruff, name))
        .env("RAYON_NUM_THREADS", "2")
        .cwd(root)
        .stdin(source)
        .timeout(RUFF_TIMEOUT)
        .await?;
    lint_of(&done, root, 1)
}

fn lint_of(done: &vis_lang::ToolRun, root: &Path, files: usize) -> Result<LintResult, Error> {
    let fail = || {
        errors::failed(format!(
            "ruff check produced no usable report.\n{}",
            done.failure_details(root)
        ))
    };
    if !matches!(done.exit_code, 0 | 1) {
        return Err(fail());
    }
    let diagnostics = diagnostics_of(&done.out, root).map_err(|_| fail())?;
    if done.exit_code != 0 && diagnostics.is_empty() {
        return Err(fail());
    }
    Ok(LintResult::of("python", count_files(files), diagnostics))
}

fn count_files(files: usize) -> u32 {
    u32::try_from(files).unwrap_or(u32::MAX)
}

/// The counts of a lint result, for callers that only need the verdict.
#[must_use]
pub fn totals(diagnostics: &[Diagnostic]) -> (u32, u32) {
    counts(diagnostics)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_format_check_leads_to_the_files_it_mentions() {
        let names = ["/app/a.py", "/app/b.py", "/app/c.py"].map(str::to_owned);
        let found = |output: &str| mentioned(output, &names, Path::new("/app"));
        assert_eq!(
            found("Would reformat: b.py\n1 file would be reformatted"),
            ["/app/b.py"]
        );
        assert_eq!(
            found("unformatted: File would be reformatted\n    --> a.py:2:1\n"),
            ["/app/a.py"]
        );
        assert_eq!(found("").len(), 3);
    }

    /// What `ruff format --diff` prints for the files that it changes, cut from a real run.
    const DIFF: &str = "\
--- a.py\n+++ a.py\n@@ -1,2 +1,2 @@\n x = 1\n-y=2\n\\ No newline at end of file\n+y = 2\n\n\
--- pkg/crlf.py\n+++ pkg/crlf.py\n@@ -1,2 +1,2 @@\n-x=1\r\n+x = 1\r\n y = 2\r\n\n\
--- text.py\n+++ text.py\n@@ -1,5 +1,5 @@\n-s=\"\"\"\n+s = \"\"\"\n --- a.py\n--- b\n +++ a.py\n \"\"\"\n+\n\
@@ -7 +7,0 @@\n-\n\n";

    #[test]
    fn a_diff_gives_the_new_text_of_each_file() {
        let old = HashMap::from([
            ("a.py".to_owned(), "x = 1\ny=2"),
            ("pkg/crlf.py".to_owned(), "x=1\r\ny = 2\r\n"),
            (
                "text.py".to_owned(),
                "s=\"\"\"\n--- a.py\n-- b\n+++ a.py\n\"\"\"\nkept\n\nkept = 2\n",
            ),
            ("clean.py".to_owned(), "z = 1\n"),
        ]);
        let new = rebuilt(DIFF, &old).unwrap();
        assert_eq!(new.len(), 3);
        assert_eq!(new["a.py"], "x = 1\ny = 2\n");
        assert_eq!(new["pkg/crlf.py"], "x = 1\r\ny = 2\r\n");
        assert_eq!(
            new["text.py"],
            "s = \"\"\"\n--- a.py\n+++ a.py\n\"\"\"\n\nkept\nkept = 2\n"
        );
    }

    #[test]
    fn a_diff_that_does_not_fit_gives_no_text() {
        fn given<'a>(diff: &'a str, text: &str) -> Option<HashMap<&'a str, String>> {
            rebuilt(diff, &HashMap::from([("a.py".to_owned(), text)]))
        }
        let diff = "--- a.py\n+++ a.py\n@@ -2 +2 @@\n-y=2\n+y = 2\n";
        assert_eq!(given(diff, "x\ny=2\n").unwrap()["a.py"], "x\ny = 2\n");
        assert!(given("", "x\n").unwrap().is_empty());
        for text in ["x\ny=3\n", "y=2\n", "x\n", "x\ny=2", "# \r\nx\ry\ny=2\n"] {
            assert!(given(diff, text).is_none(), "{text:?}");
        }
        for diff in [
            "--- a.ipynb:cell 1\n+++ a.ipynb:cell 1\n",
            "\u{1b}[31m--- a.py\n",
            "error: unexpected argument\n",
            "--- a.py\n+++ b.py\n",
            "--- a.py\n+++ a.py\n@@ -2,2 +2 @@\n-y=2\n+y = 2\n",
            "--- a.py\n+++ a.py\n@@ -2 +2 @@\n-y=2\n",
            "--- a.py\n+++ a.py\n@@ -2 +2 @@\n*y=2\n",
            "--- a.py\n+++ a.py\n@@ -5,0 +6 @@\n+y = 2\n",
        ] {
            assert!(given(diff, "x\ny=2\n").is_none(), "{diff:?}");
        }
    }

    #[test]
    fn a_syntax_error_and_a_broken_name_are_errors_and_style_is_a_warning() {
        assert_eq!(level_of(""), Level::Error);
        assert_eq!(level_of(SYNTAX_ERROR), Level::Error);
        assert_eq!(level_of("E999"), Level::Error);
        assert_eq!(level_of("F821"), Level::Error);
        assert_eq!(level_of("F401"), Level::Warning);
        assert_eq!(level_of("E501"), Level::Warning);
        assert_eq!(level_of("I001"), Level::Warning);
    }

    #[test]
    fn findings_keep_ruff_codes_and_become_relative_paths() {
        let report = r#"[
          {"code":"F401","filename":"/p/src/a.py","location":{"row":1,"column":8},
           "message":"`os` imported but unused"},
          {"code":null,"filename":"/p/b.py","location":{"row":3,"column":1},
           "message":"Expected an expression"},
          {"code":"E501","filename":"/elsewhere/c.py","location":{"row":2,"column":81},
           "message":"Line too long"}
        ]"#;
        let found = diagnostics_of(report, Path::new("/p")).unwrap();
        assert_eq!(found.len(), 3);
        assert_eq!(found[0].path, "src/a.py");
        assert_eq!(found[0].rule, "F401");
        assert_eq!(found[0].level, Level::Warning);
        assert_eq!((found[0].line, found[0].column), (1, 8));
        assert_eq!(found[1].level, Level::Error);
        assert_eq!(found[1].rule, "");
        assert_eq!(found[2].path, "/elsewhere/c.py");
        assert_eq!(
            found[1].to_string(),
            "b.py:3:1 error Expected an expression"
        );
    }

    #[test]
    fn stdin_findings_are_named_and_an_empty_report_is_clean() {
        let found = diagnostics_of(r#"[{"code":"F821","filename":"-","location":{"row":2,"column":4},"message":"Undefined name"}]"#, Path::new("/p")).unwrap();
        assert_eq!(found[0].path, "<stdin>");
        assert!(diagnostics_of("", Path::new("/p")).unwrap().is_empty());
        assert!(diagnostics_of("not json", Path::new("/p")).is_err());
    }

    #[test]
    fn a_ruff_check_never_writes() {
        let names = vec!["/p/a.py".to_owned()];
        assert!(format_check_argv("ruff", &names).contains(&"--check".to_owned()));
        assert!(format_diff_argv("ruff", &names).contains(&"--diff".to_owned()));
        for argv in [check_argv("ruff", &names), check_stdin_argv("ruff", "")] {
            for flag in ["--no-fix", "--no-fix-only"] {
                assert!(argv.contains(&flag.to_owned()), "{argv:?}");
            }
        }
    }
}
