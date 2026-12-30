//! Keep formatting and linting off the REPL startup path.
use crate::{
    cargo_json::{self, Event, Message, Reason, Severity, Span},
    errors::failed,
    toolchain,
};
use serde::Deserialize;
use serde_json::Value;
use std::{
    collections::{BTreeMap, BTreeSet},
    path::{Component, Path, PathBuf},
    time::SystemTime,
};
use tokio::sync::Semaphore;
use vis_extension::{CallContext, Error, ExtensionArgs, HandlerFuture, Tool};
use vis_lang::{
    Declaration, Diagnostic, FileEdit, FormatResult, Level, LintResult, OneOrMany, Presenter,
    Signal, ToolRun, apply_edits, count_lines, join_all, run, tool_row,
};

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

/// A file to format and its text, read after the time it was last written.
struct Target<'a> {
    name: &'a String,
    path: PathBuf,
    written: Option<SystemTime>,
    before: String,
}

/// Formatters that one call runs at the same time.
const FORMAT_JOBS: usize = 8;
/// Files that one formatter takes at most. The list stays far below the length limit of a command.
const FORMAT_TOGETHER: usize = 64;
/// Changed files whose lines a preview reads.
const PREVIEW_FILES: usize = 8;

struct Formatted {
    command: Vec<String>,
    text: String,
}

fn rustfmt(edition: &str) -> [&str; 5] {
    ["rustfmt", "--edition", edition, "--emit", "stdout"]
}

async fn format_text(
    cx: &CallContext,
    cwd: &Path,
    edition: &str,
    text: &str,
) -> Result<Formatted, Error> {
    let done = toolchain::checked(run(cx, rustfmt(edition)).cwd(cwd).stdin(text).await?)?;
    if !done.is_ok() || (done.out.is_empty() && !text.trim().is_empty()) {
        return Err(failed(format!("rustfmt failed: {}", done.err.trim())));
    }
    Ok(Formatted {
        command: done.command,
        text: done.out,
    })
}

/// Whether the text can name a module in another file, as `mod name;`. rustfmt on a named file
/// follows these. A `mod` in a comment counts too.
fn has_module_files(text: &str) -> bool {
    let in_word = |c: char| c.is_alphanumeric() || c == '_';
    text.match_indices("mod").any(|(at, word)| {
        let rest = at.checked_add(word.len()).and_then(|end| text.get(end..));
        let (Some(before), Some(rest)) = (text.get(..at), rest) else {
            return true;
        };
        let name = rest.trim_start();
        let after = name.trim_start_matches(|c| in_word(c) || c == '#');
        !before.ends_with(in_word)
            && !rest.starts_with(in_word)
            && !after.trim_start().starts_with('{')
    })
}

/// The text of each file in the output of `rustfmt --emit stdout`: for each file its path with a
/// colon, an empty line and the text. `None` unless each path is there once, in this order.
fn split_texts(output: &str, paths: &[String]) -> Option<Vec<String>> {
    let mut texts = Vec::with_capacity(paths.len());
    let mut rest = output;
    for path in paths {
        let head = format!("{path}:\n\n");
        if output.matches(&head).count() != 1 {
            return None;
        }
        let (text, next) = rest.split_once(&head)?;
        texts.push(text.to_owned());
        rest = next;
    }
    texts.push(rest.to_owned());
    texts.remove(0).is_empty().then_some(texts)
}

/// Format the files of one directory in one rustfmt. It prints the texts and writes no file.
///
/// `None` if the answer could differ from one run for each file on stdin: a file that does not
/// parse or that rustfmt skips, or a file that someone wrote meanwhile.
async fn format_together(
    cx: &CallContext,
    cwd: &Path,
    edition: &str,
    files: &[(usize, &Target<'_>)],
) -> Option<Vec<Formatted>> {
    let paths = files
        .iter()
        .map(|(_, file)| file.path.to_str().map(str::to_owned))
        .collect::<Option<Vec<_>>>()?;
    let argv = rustfmt(edition).map(str::to_owned).into_iter();
    let done = run(cx, argv.chain(paths.iter().cloned())).cwd(cwd).await;
    let texts = split_texts(&done.ok().filter(ToolRun::is_ok)?.out, &paths)?;
    let is_usable = |((_, file), text): (&(usize, &Target<'_>), &String)| {
        (!text.is_empty() || file.before.trim().is_empty())
            && file.written.is_some()
            && file.written == last_write(&file.path)
    };
    if !files.iter().zip(&texts).all(is_usable) {
        return None;
    }
    let formatted = |text| Formatted {
        command: rustfmt(edition).map(str::to_owned).to_vec(),
        text,
    };
    Some(texts.into_iter().map(formatted).collect())
}

fn last_write(path: &Path) -> Option<SystemTime> {
    vis_lang::fs::metadata(path).ok()?.modified().ok()
}

/// Format each file. Files of one directory share a run where possible: to start a run in the
/// jail takes longer than to format a file.
async fn format_targets(
    cx: &CallContext,
    edition: &str,
    files: &[Target<'_>],
) -> Vec<Result<Formatted, Error>> {
    let mut groups: BTreeMap<_, Vec<_>> = BTreeMap::new();
    for (at, file) in files.iter().enumerate() {
        let parent = file.path.parent().unwrap_or(&file.path);
        let alone = has_module_files(&file.before).then_some(at);
        groups.entry((parent, alone)).or_default().push((at, file));
    }
    let slots = &Semaphore::new(FORMAT_JOBS);
    let groups = groups.iter().flat_map(|((parent, _), group)| {
        let groups = group.chunks(FORMAT_TOGETHER);
        groups.map(move |group| (*parent, group))
    });
    let runs = groups.map(async |(parent, group)| {
        if group.len() > 1 {
            let _slot = slots.acquire().await;
            if let Some(done) = format_together(cx, parent, edition, group).await {
                let places = group.iter().map(|(at, _)| *at);
                return places.zip(done.into_iter().map(Ok)).collect();
            }
        }
        let each = group.iter().map(async |(at, file)| {
            let _slot = slots.acquire().await;
            (*at, format_text(cx, parent, edition, &file.before).await)
        });
        join_all(each).await
    });
    let mut done: Vec<_> = join_all(runs).await.into_iter().flatten().collect();
    done.sort_by_key(|(at, _)| *at);
    done.into_iter().map(|(_, one)| one).collect()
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
    let (names, shown) = (toolchain::checked(names?)?, shown?);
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
fn show_differences(text: &mut String, differences: &str) {
    let differences = differences.trim_end();
    if differences.is_empty() {
        return;
    }
    text.push('\n');
    let end = differences.char_indices().nth(SHOWN_DIFFERENCES);
    text.push_str(end.map_or(differences, |(at, _)| {
        differences.get(..at).unwrap_or_default()
    }));
    if end.is_some() {
        text.push_str("\n… more differences. Give one file in paths to see its lines.");
    }
}

/// The differences of one file, as `rustfmt --check` prints them.
async fn file_differences(
    cx: &CallContext,
    edition: &str,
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
        .replace("Diff in <stdin>", &format!("Diff in {}", edit.name)))
}

/// Do the work of the tool. Also returns the differences that a preview shows.
async fn format(cx: &CallContext, args: &FormatArgs) -> Result<(FormatResult, String), Error> {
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
            count_lines(&mut result, text, &done.text);
            (result.source, result.command) = (done.text, done.command);
        }
        FormatTarget::Project => {
            let cwd = vis_lang::fs::canonicalize(&cwd)?;
            (result.changed, differences, result.command) = unformatted(cx, &cwd).await?;
            (result.lines_added, result.lines_removed) = changed_lines(&differences);
        }
        FormatTarget::Files(names) => {
            differences = format_files(cx, &cwd, edition, names, args.dry, &mut result).await?;
        }
    }
    Ok((result, differences))
}

/// Format the named files. Nothing is written before all of them have their new text.
async fn format_files(
    cx: &CallContext,
    cwd: &Path,
    edition: &str,
    names: &[String],
    dry: bool,
    result: &mut FormatResult,
) -> Result<String, Error> {
    let mut differences = String::new();
    let cwd = vis_lang::fs::canonicalize(cwd)?;
    let mut seen = BTreeSet::new();
    let mut files = Vec::new();
    for name in names {
        let path = file_target(&cwd, name)?;
        if !seen.insert(path.clone()) {
            continue;
        }
        let written = last_write(&path);
        let before = vis_lang::fs::read_to_string(&path)?;
        files.push(Target {
            name,
            path,
            written,
            before,
        });
    }
    let done = format_targets(cx, edition, &files).await;
    let mut edits = Vec::new();
    for (file, done) in files.into_iter().zip(done) {
        let Target {
            name, path, before, ..
        } = file;
        let Formatted { command, text } = done?;
        result.command = command;
        edits.push(FileEdit {
            name: name.clone(),
            path,
            before,
            after: text,
        });
    }
    if dry {
        let changes = edits.iter().filter(|edit| edit.is_change());
        let shown = changes.take(PREVIEW_FILES);
        let shown = shown.map(|edit| file_differences(cx, edition, edit));
        for one in join_all(shown).await {
            differences.push_str(&one?);
        }
    }
    apply_edits(&edits, dry, result)?;
    Ok(differences)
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
        tool_row::<FormatArgs, FormatResult>(
            self.id(),
            "Does cargo fmt on the .rs files in paths. dry=True alone is cargo fmt --check of the project.\n\nWith paths rustfmt uses edition, not the one of Cargo.toml. Files are written unless dry is true. Source text is always formatted in memory.",
            Declaration::named("Format Rust code", Presenter::Format),
            Signal::Mutation,
        )
    }
    fn call<'a>(&'a self, cx: &'a CallContext, given: Value) -> HandlerFuture<'a> {
        Box::pin(async move {
            let args: FormatArgs = vis_extension::decode_args(given)?;
            let attempt = async || format(cx, &args).await;
            let ((result, differences), prepared) =
                toolchain::ready(cx, &args.cwd, attempt).await?;
            let mut shown = vis_lang::present(result);
            show_differences(&mut shown.text, &differences);
            vis_extension::encode_result(shown.noted(&prepared))
        })
    }
}

/// The message with what the compiler prints around it: `mismatched types` alone does not
/// name the types.
fn explained(msg: &Message, primary: &Span) -> String {
    fn said(text: Option<&String>) -> Option<&str> {
        let text = text?.trim();
        (!text.is_empty()).then_some(text)
    }
    let site = primary.own_site();
    let mut message = said(msg.message.as_ref()).unwrap_or_default().to_owned();
    if let Some(label) = said(primary.label.as_ref()).filter(|label| !message.contains(label)) {
        message.push_str(&format!(": {label}"));
    }
    let labels = msg.spans.iter().filter_map(|span| {
        let label = said(span.label.as_ref()).filter(|_| !span.is_primary)?;
        let span = span.own_site();
        let line = span.line_start?;
        let place = if span.file_name == site.file_name {
            format!("line {line}")
        } else {
            format!("{}:{line}", said(span.file_name.as_ref())?)
        };
        Some(format!("\n  {place}: {label}"))
    });
    let advice = msg.children.iter().filter_map(|child| {
        let level = child.level.as_ref()?;
        // Where a lint is on, and a link to its page, do not help to fix it.
        let text = said(child.message.as_ref()).filter(|text| {
            !text.starts_with("`#[") && !text.starts_with("for further information visit")
        })?;
        let code = match child.spans.as_slice() {
            [span] => said(span.suggested_replacement.as_ref()),
            _ => None,
        };
        let code = code.map_or_else(String::new, |code| format!(": `{code}`"));
        Some(format!("\n  {level}: {text}{code}"))
    });
    message.extend(labels.take(3));
    // The place is in a macro of the project. The code that uses it can be the cause.
    if let Some(used) = site.sites().filter(|used| !used.is_foreign()).last()
        && (&used.file_name, used.line_start) != (&site.file_name, site.line_start)
        && let (Some(file), Some(line)) = (&used.file_name, used.line_start)
    {
        message.push_str(&format!("\n  {file}:{line}: the macro is used here"));
    }
    message.extend(advice.take(3));
    message
}

/// A finding and the ID of its package.
pub(crate) struct Found {
    pub package: String,
    pub row: Diagnostic,
}

/// Read each error, and the warnings of the packages `own` or of all packages. Cargo also
/// reports the warnings of the workspace crates that `own` depends on.
pub(crate) fn findings(output: &str, own: Option<&[String]>) -> Result<Vec<Found>, Error> {
    let mut findings = Vec::new();
    for line in output.lines() {
        let event: Event =
            cargo_json::line(line).map_err(|_| failed("Invalid Cargo diagnostic"))?;
        if event.reason != Reason::CompilerMessage {
            continue;
        }
        let msg = &event.message;
        let level = match msg.level {
            Some(Severity::Warning) => Level::Warning,
            Some(Severity::Error) => Level::Error,
            Some(Severity::Note | Severity::Help | Severity::Other(_)) | None => continue,
        };
        let is_own = |own: &[String]| event.package_id.as_ref().is_some_and(|id| own.contains(id));
        if matches!(level, Level::Warning) && own.is_some_and(|own| !is_own(own)) {
            continue;
        }
        let nowhere = Span::default();
        let span = msg.spans.iter().find(|span| span.is_primary);
        let span = span.unwrap_or(&nowhere);
        let site = span.own_site();
        findings.push(Found {
            row: Diagnostic {
                path: site.file_name.clone().unwrap_or_default(),
                line: site.line_start.unwrap_or_default(),
                column: site.column_start.unwrap_or_default(),
                level,
                message: explained(msg, span),
                rule: msg.code.code.clone().unwrap_or_default(),
            },
            package: event.package_id.unwrap_or_default(),
        });
    }
    findings.sort_by(|a, b| {
        let site = |row: &Diagnostic| (row.path.clone(), row.line, row.column);
        let (a, b) = (&a.row, &b.row);
        (site(a), &a.rule, &a.message).cmp(&(site(b), &b.rule, &b.message))
    });
    // Cargo reports a library once more for its unit tests.
    findings.dedup_by(|a, b| a.row == b.row);
    Ok(findings)
}

/// The [`findings`] as the result of a check.
pub(crate) fn diagnostics(output: &str, own: Option<&[String]>) -> Result<LintResult, Error> {
    let findings = findings(output, own)?.into_iter().map(|found| found.row);
    let findings: Vec<_> = findings.collect();
    let paths = findings.iter().map(|row| row.path.as_str());
    let files: BTreeSet<_> = paths.filter(|path| !path.is_empty()).collect();
    let count = files.len() as u32;
    Ok(LintResult::of("rust", count, findings))
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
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
        let shown = |differences: &str| {
            let mut text = "1 file would change".to_owned();
            show_differences(&mut text, differences);
            text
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
                name: name.into(),
                path: file_target(&cwd, &names[0]).unwrap(),
                before: before.into(),
                after: after.into(),
            };
            let mut result = FormatResult::default();
            apply_edits(&[edit], args.dry, &mut result).unwrap();
            assert_eq!(result.is_written, !args.dry);
            assert_eq!(std::fs::read_to_string(&path).unwrap(), expected);
        }
        std::fs::remove_file(path).unwrap();
        std::fs::remove_dir(cwd.join("dir.rs")).unwrap();
        std::fs::remove_dir(cwd).unwrap();
    }

    #[test]
    fn a_text_that_can_name_a_module_file_is_formatted_alone() {
        for text in [
            "mod a;",
            "pub(crate) mod a ;",
            "mod r#async;",
            "mod /* note */ a;",
            "mod a // note\n;",
            "mod tests { mod inner; }",
            "cfg_if! { if #[cfg(unix)] { mod unix; } }",
            "// the mod operator",
        ] {
            assert!(has_module_files(text), "{text}");
        }
        for text in [
            "",
            "fn a() {}",
            "mod tests { fn a() {} }",
            "mod r#async\n{}",
            "let model = modulo(mod_a, a_mod);",
        ] {
            assert!(!has_module_files(text), "{text}");
        }
    }

    #[test]
    fn one_output_gives_the_text_of_each_file() {
        let paths = ["/p/a.rs", "/p/b.rs"].map(str::to_owned);
        let split = |output: &str| split_texts(output, &paths);
        assert_eq!(
            split("/p/a.rs:\n\nfn a() {}\n/p/b.rs:\n\n").unwrap(),
            ["fn a() {}\n", ""]
        );
        for output in [
            "",
            // rustfmt skipped a file.
            "/p/a.rs:\n\nfn a() {}\n",
            // Another order, another file or a line before the first path.
            "/p/b.rs:\n\n/p/a.rs:\n\n",
            "note\n/p/a.rs:\n\n/p/b.rs:\n\n",
            // A text has the line that starts a file.
            "/p/a.rs:\n\n// /p/b.rs:\n\n/p/b.rs:\n\n",
        ] {
            assert_eq!(split(output), None, "{output:?}");
        }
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

    /// A span as rustc prints it: each macro points at the place that used it.
    fn expanded(label: &str, places: &[(&str, u32, u32)]) -> Value {
        let mut outer = Value::Null;
        for (file, line, column) in places.iter().rev() {
            let expansion = if outer.is_null() {
                Value::Null
            } else {
                json!({"span": outer, "macro_decl_name": "json!"})
            };
            outer = json!({"file_name": file, "line_start": line, "column_start": column,
                "is_primary": true, "label": null, "expansion": expansion});
        }
        outer["label"] = json!(label);
        outer
    }

    fn compiler_error(message: &str, code: &str, span: &Value) -> String {
        json!({"reason":"compiler-message","package_id":"path+file:///w/crates/a#0.1.0","message":{
            "level":"error","message":message,"code":{"code":code},"spans":[span],"children":[]}})
        .to_string()
    }

    #[test]
    fn an_error_in_a_macro_of_another_crate_is_at_the_code_that_used_it() {
        const SERDE: &str = "/h/.cargo/registry/src/index.crates.io-1949cf8c6b5b557f/serde_json-1.0.157/src/macros.rs";
        for (inside, places) in [
            (
                SERDE,
                &[(SERDE, 279, 26), (SERDE, 57, 9), ("src/lib.rs", 5, 5)][..],
            ),
            (
                "core",
                &[
                    ("/rustc/4fe83d837/library/core/src/macros/mod.rs", 47, 22),
                    ("src/lib.rs", 5, 5),
                ],
            ),
            (
                "rust-src",
                &[
                    (
                        r"C:\r\toolchains\1.101.0\lib\rustlib\src\rust\library\core\src\macros\mod.rs",
                        47,
                        22,
                    ),
                    ("src/lib.rs", 5, 5),
                ],
            ),
            (
                "trim-paths, registry",
                &[
                    (
                        "/cargo/registry/25cdd57fae9f0462/serde_json-1.0.157/src/macros.rs",
                        279,
                        26,
                    ),
                    ("src/lib.rs", 5, 5),
                ],
            ),
            (
                "trim-paths, git",
                &[
                    ("/cargo/git/cc4f26b370bdb26c/f548aab/src/lib.rs", 9, 1),
                    ("src/lib.rs", 5, 5),
                ],
            ),
        ] {
            let span = expanded("unsatisfied trait bound", places);
            let line = compiler_error("`Plain: Serialize` is not satisfied", "E0277", &span);
            let found = &diagnostics(&line, None).unwrap().diagnostics[0];
            assert_eq!(
                (found.path.as_str(), found.line, found.column),
                ("src/lib.rs", 5, 5),
                "{inside}"
            );
        }
    }

    #[test]
    fn an_error_in_a_macro_of_the_workspace_names_the_macro_and_its_use() {
        let span = expanded(
            "expected `String`, found `u8`",
            &[("src/ours.rs", 2, 53), ("src/lib.rs", 3, 14)],
        );
        let line = compiler_error("mismatched types", "E0308", &span);
        let found = &diagnostics(&line, None).unwrap().diagnostics[0];
        assert_eq!((found.path.as_str(), found.line), ("src/ours.rs", 2));
        assert!(
            found
                .message
                .ends_with("\n  src/lib.rs:3: the macro is used here"),
            "{}",
            found.message
        );
    }
}
