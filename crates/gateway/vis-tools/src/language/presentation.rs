//! Language result presentations. The gateway stamps and publishes these shapes.

use std::collections::{BTreeMap, BTreeSet};

use serde_json::{Value, json};
use vis_contract::language::{
    BuildResult, Diagnostic, FormatResult, LintResult, ReplResult, ReplSession, Severity,
    SyntaxResult,
};

mod tests_run;
pub use tests_run::test_presentation;

const MAX_ROWS: usize = 20;
const MAX_SECTIONS: usize = 50;
const MAX_FINDINGS: usize = 100;

fn presentation(label: &str, summary: &str, content: Vec<Value>) -> Value {
    json!({"headline": title(label), "summary": line(summary, 200), "content": Value::Array(content)})
}

fn checks(
    label: &str,
    summary: &str,
    content: Vec<Value>,
    sections: Vec<Value>,
    passed: bool,
) -> Value {
    let mut result = presentation(label, summary, content);
    if !sections.is_empty() {
        put(&mut result, "sections", Value::Array(sections));
    }
    put(
        &mut result,
        "verdict",
        json!(if passed { "passed" } else { "failed" }),
    );
    result
}

fn put(value: &mut Value, key: &str, field: Value) {
    if let Some(object) = value.as_object_mut() {
        object.insert(key.into(), field);
    }
}

fn section(label: &str, summary: &str, content: Vec<Value>) -> Value {
    presentation(label, summary, content)
}

fn flat(text: &str) -> String {
    let plain = text.replace(char::is_control, " ");
    plain.split_whitespace().collect::<Vec<_>>().join(" ")
}

fn title(text: &str) -> String {
    let text = line(text, 200);
    if text.is_empty() {
        "Language tool".into()
    } else {
        text
    }
}

fn line(text: &str, chars: usize) -> String {
    let mut text = flat(text);
    let mut end = text.char_indices().skip(chars.saturating_sub(1));
    if let (Some((at, _)), Some(_)) = (end.next(), end.next()) {
        text.truncate(at);
        text = format!("{}…", text.trim_end());
    }
    if text.len() > 512 {
        text.truncate(text.floor_char_boundary(509));
        text.push('…');
    }
    text
}

fn tail(text: &str, chars: usize) -> String {
    let text = flat(text);
    let count = text.chars().count();
    let mut suffix = text.as_str();
    let shortened = count > chars;
    if shortened {
        let at = text
            .char_indices()
            .nth(count.saturating_sub(chars).saturating_add(1))
            .map_or(text.len(), |(at, _)| at);
        suffix = text.get(at..).unwrap_or_default();
    }
    if suffix.len() > 512 {
        let at = suffix.ceil_char_boundary(suffix.len().saturating_sub(509));
        format!("…{}", suffix.get(at..).unwrap_or_default())
    } else if shortened {
        format!("…{}", suffix.trim_start())
    } else {
        text
    }
}

fn clip(text: &str) -> String {
    let text = text
        .trim_end()
        .lines()
        .skip_while(|line| line.trim().is_empty())
        .collect::<Vec<_>>()
        .join("\n");
    text.char_indices().nth(4000).map_or_else(
        || text.clone(),
        |(end, _)| format!("{}\n… truncated", text.get(..end).unwrap_or_default()),
    )
}

fn text(value: impl AsRef<str>) -> Value {
    json!({"type": "text", "text": value.as_ref()})
}

fn code(value: &str, language: Option<&str>) -> Value {
    let mut block = json!({"type": "code", "text": clip(value)});
    if let Some(language) = language.filter(|lang| !lang.trim().is_empty()) {
        put(
            &mut block,
            "language",
            json!(language.chars().take(256).collect::<String>()),
        );
    }
    block
}

fn block(content: &mut Vec<Value>, heading: &str, value: &str, language: Option<&str>) {
    if !value.trim().is_empty() {
        content.push(json!({"type": "heading", "text": heading}));
        content.push(code(value, language));
    }
}

fn table(columns: &[&str], rows: impl IntoIterator<Item = Vec<String>>) -> Value {
    json!({"type": "table", "columns": columns, "rows": rows.into_iter().collect::<Vec<_>>()})
}

fn count(n: usize, noun: &str) -> String {
    let suffix = if n == 1 || noun == "info" { "" } else { "s" };
    format!("{n} {noun}{suffix}")
}

fn files(n: u64) -> String {
    let suffix = if n == 1 { "" } else { "s" };
    format!("{n} file{suffix}")
}

fn quote(arg: &str) -> String {
    if !arg.is_empty()
        && arg
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || b"_@%+=:,./-".contains(&b))
    {
        arg.into()
    } else {
        format!("'{}'", arg.replace('\'', "'\"'\"'"))
    }
}

fn command(argv: &[String]) -> Vec<Value> {
    let mut content = Vec::new();
    if !argv.is_empty() {
        let joined = argv
            .iter()
            .map(|arg| quote(arg))
            .collect::<Vec<_>>()
            .join(" ");
        block(&mut content, "Command", &joined, Some("shell"));
    }
    content
}

pub fn format_presentation(label: &str, result: &FormatResult) -> Value {
    let mut content = command(&result.command);
    if !content.is_empty() && !result.chosen_by.is_empty() {
        content.push(text(format!("Chosen by {}", result.chosen_by)));
    }
    presentation(label, &format_summary(result), content)
}

fn format_summary(result: &FormatResult) -> String {
    let changes = if result.lines_added == 0 && result.lines_removed == 0 {
        String::new()
    } else {
        format!(" (+{} −{} lines)", result.lines_added, result.lines_removed)
    };
    let changed = result.changed.len();
    let total = changed.saturating_add(result.unchanged.len());
    if total == 0 {
        return if !changes.is_empty() {
            format!("reformatted{changes}")
        } else if result.source.is_empty() {
            "nothing to format".into()
        } else {
            "already formatted".into()
        };
    }
    if changed == 0 {
        return format!("{} already formatted", count(total, "file"));
    }
    let where_ = if total > changed {
        format!("{changed} of {}", count(total, "file"))
    } else {
        count(changed, "file")
    };
    let verb = if result.is_written {
        "reformatted"
    } else if changed == 1 {
        "needs formatting"
    } else {
        "need formatting"
    };
    format!("{where_} {verb}{changes}")
}

fn location(path: &str, line: u64) -> String {
    match (path.is_empty(), line) {
        (_, 0) => path.into(),
        (true, _) => line.to_string(),
        (false, _) => format!("{path}:{line}"),
    }
}

fn basename(path: &str) -> &str {
    path.rsplit('/').next().unwrap_or_default()
}

fn dirname(path: &str) -> &str {
    let Some((head, _)) = path.rsplit_once('/') else {
        return ".";
    };
    let stem = head.trim_end_matches('/');
    if stem.is_empty() {
        if head.is_empty() { "/" } else { head }
    } else {
        stem
    }
}

fn level(severity: Severity) -> &'static str {
    match severity {
        Severity::Error => "error",
        Severity::Warning => "warning",
        Severity::Info => "info",
    }
}

fn rank(severity: Severity) -> u8 {
    match severity {
        Severity::Error => 0,
        Severity::Warning => 1,
        Severity::Info => 2,
    }
}

fn tally(rows: &[&Diagnostic]) -> String {
    [Severity::Error, Severity::Warning, Severity::Info]
        .into_iter()
        .filter_map(|severity| {
            let n = rows.iter().filter(|row| row.level == severity).count();
            (n > 0).then(|| count(n, level(severity)))
        })
        .collect::<Vec<_>>()
        .join(", ")
}

fn findings(rows: &[&Diagnostic], grouped: bool) -> Vec<Value> {
    let table = table(
        &["Location", "Level", "Rule", "Message"],
        rows.iter().take(MAX_FINDINGS).map(|row| {
            let path = if grouped {
                basename(&row.path)
            } else {
                &row.path
            };
            vec![
                location(path, row.line),
                level(row.level).into(),
                row.rule.clone(),
                row.message.clone(),
            ]
        }),
    );
    let mut content = vec![table];
    if rows.len() > MAX_FINDINGS {
        content.push(text(format!(
            "Showing the first {MAX_FINDINGS} of {} findings.",
            rows.len()
        )));
    }
    content
}

fn directory_section(directory: &str, rows: &[&Diagnostic]) -> Value {
    let paths: BTreeSet<_> = rows.iter().map(|row| row.path.as_str()).collect();
    let where_ = if paths.len() == 1 {
        basename(paths.first().copied().unwrap_or_default()).into()
    } else {
        count(paths.len(), "file")
    };
    section(
        directory,
        &format!("{} in {where_}", tally(rows)),
        findings(rows, true),
    )
}

fn found(label: &str, rows: &[Diagnostic], checked: u64, mut after: Vec<Value>) -> Value {
    let flagged = rows
        .iter()
        .map(|row| &row.path)
        .collect::<BTreeSet<_>>()
        .len();
    let flagged = u64::try_from(flagged).unwrap_or(u64::MAX);
    let where_ = if checked > flagged {
        format!("{flagged} of {}", files(checked))
    } else {
        files(flagged)
    };
    let mut rows: Vec<_> = rows.iter().collect();
    // A long list of warnings must not hide an error.
    rows.sort_by_key(|row| rank(row.level));
    let summary = format!("{} in {where_}", tally(&rows));
    let mut groups = BTreeMap::<_, Vec<_>>::new();
    for &row in &rows {
        groups.entry(dirname(&row.path)).or_default().push(row);
    }
    let mut groups: Vec<_> = groups.into_iter().collect();
    groups.sort_by_key(|(_, rows)| rows.first().map(|row| rank(row.level)));
    let mut content = Vec::new();
    if groups.len() == 1 {
        content = findings(&rows, false);
    } else if groups.len() > MAX_SECTIONS {
        content.push(text(format!(
            "Showing the first {MAX_SECTIONS} of {} directories.",
            groups.len()
        )));
    }
    content.append(&mut after);
    let sections = if groups.len() > 1 {
        groups
            .into_iter()
            .take(MAX_SECTIONS)
            .map(|(dir, rows)| directory_section(dir, &rows))
            .collect()
    } else {
        Vec::new()
    };
    checks(label, &summary, content, sections, false)
}

fn clean(label: &str, summary: &str, checked: u64, content: Vec<Value>) -> Value {
    let summary = if checked == 0 {
        summary.into()
    } else {
        format!("{summary} in {}", files(checked))
    };
    checks(label, &summary, content, Vec::new(), true)
}

pub fn lint_presentation(label: &str, result: &LintResult) -> Value {
    let mut content = command(&result.command);
    if !result.chosen_by.is_empty() {
        content.push(text(format!("Checked by {}", result.chosen_by)));
    }
    if result.is_clean {
        clean(label, "no findings", result.files, content)
    } else {
        found(label, &result.diagnostics, result.files, content)
    }
}

pub fn syntax_presentation(label: &str, result: &SyntaxResult) -> Value {
    if result.is_clean {
        clean(label, "no syntax errors", result.files, Vec::new())
    } else {
        found(label, &result.diagnostics, result.files, Vec::new())
    }
}

#[expect(
    clippy::cast_precision_loss,
    clippy::as_conversions,
    reason = "The size label deliberately shows one decimal place"
)]
pub(crate) fn size(bytes: u64) -> String {
    if bytes < 1000 {
        format!("{bytes} B")
    } else if bytes < 1_000_000 {
        format!("{:.1} kB", bytes as f64 / 1000.0)
    } else {
        format!("{:.1} MB", bytes as f64 / 1_000_000.0)
    }
}

pub fn build_presentation(label: &str, result: &BuildResult) -> Value {
    let seconds = seconds(result.duration_ms);
    let status = if !result.is_built {
        "build failed".into()
    } else if result.artifacts.is_empty() {
        "nothing to build".into()
    } else {
        count(result.artifacts.len(), "artifact")
    };
    let mut content = Vec::new();
    if !result.artifacts.is_empty() {
        content.push(table(
            &["Artifact", "Kind", "Size"],
            result
                .artifacts
                .iter()
                .take(MAX_ROWS)
                .map(|row| vec![row.path.clone(), row.kind.clone(), size(row.size_bytes)]),
        ));
    }
    if !result.diagnostics.is_empty() {
        content.push(table(
            &["Location", "Level", "Message"],
            result.diagnostics.iter().take(MAX_ROWS).map(|row| {
                vec![
                    if row.path.is_empty() {
                        row.line.to_string()
                    } else {
                        format!("{}:{}", row.path, row.line)
                    },
                    level(row.level).into(),
                    row.message.clone(),
                ]
            }),
        ));
    } else if result.artifacts.is_empty() && !result.output.is_empty() {
        content.push(text(clip(&result.output)));
    }
    presentation(label, &format!("{status} in {seconds:.1} s"), content)
}

#[expect(
    clippy::cast_precision_loss,
    clippy::as_conversions,
    reason = "The time label deliberately shows one decimal place"
)]
fn seconds(ms: u64) -> f64 {
    ms as f64 / 1000.0
}

fn repl_summary(result: &ReplResult) -> String {
    let ms = result.duration_ms;
    let mut took = if ms < 1000 {
        format!("{ms} ms")
    } else {
        format!("{:.1} s", seconds(ms))
    };
    if !result.repairs.is_empty() {
        took.push_str(&format!(" after {}", count(result.repairs.len(), "repair")));
    }
    if let Some(error) = result.error.trim().lines().next() {
        return format!("failed in {took} · {error}");
    }
    let value = result.value.trim();
    let lines = value.lines().count();
    let action = if lines > 1 {
        format!("returned a {lines}-line value")
    } else if value.is_empty() {
        "finished".into()
    } else if value.chars().count() > 80 {
        "returned a value".into()
    } else {
        format!("returned {value}")
    };
    format!("{action} in {took}")
}

pub fn repl_presentation(label: &str, result: &ReplResult) -> Value {
    let mut content = Vec::new();
    block(&mut content, "Code", &result.code, Some(&result.language));
    block(&mut content, "Repairs", &result.repairs.join("\n"), None);
    block(&mut content, "Output", &result.output, None);
    block(&mut content, "Error", &result.error, None);
    block(&mut content, "Value", &result.value, Some(&result.language));
    presentation(label, &repl_summary(result), content)
}

pub fn session_presentation(label: &str, session: &ReplSession) -> Value {
    let state = if session.is_running {
        "running"
    } else {
        "not running"
    };
    let happened = if session.detail.is_empty() {
        state
    } else {
        &session.detail
    };
    presentation(label, &format!("{} · {happened}", session.id), Vec::new())
}

#[cfg(test)]
mod tests;
