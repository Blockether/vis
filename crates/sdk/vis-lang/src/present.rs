//! Printable language records keep the structured fields for programmatic use.
use serde_json::Value;

fn text(value: &Value, key: &str) -> String {
    value
        .get(key)
        .unwrap_or(&Value::Null)
        .as_str()
        .unwrap_or_default()
        .to_owned()
}

fn count(value: &Value, key: &str) -> u64 {
    value
        .get(key)
        .unwrap_or(&Value::Null)
        .as_u64()
        .unwrap_or_default()
}

/// How many of `total` rows stay hidden after the first `shown`.
fn hidden(total: usize, shown: usize) -> Option<usize> {
    total.checked_sub(shown).filter(|left| *left > 0)
}

fn evaluation(value: &Value) -> String {
    let mut output = text(value, "output");
    for key in ["value", "error"] {
        let part = text(value, key);
        if !part.is_empty() {
            if !output.is_empty() && !output.ends_with('\n') {
                output.push('\n');
            }
            output.push_str(&part);
        }
    }
    if let Some(repairs) = value.get("repairs").and_then(Value::as_array) {
        for repair in repairs.iter().filter_map(Value::as_str) {
            output.push_str("\n↳ repaired: ");
            output.push_str(repair);
        }
    }
    if output.trim().is_empty() {
        return "finished".into();
    }
    crate::run::excerpt(output.trim_end()).into_owned()
}

fn formatted(value: &Value) -> String {
    let source = text(value, "source");
    let changed = value
        .get("changed")
        .unwrap_or(&Value::Null)
        .as_array()
        .map_or(0, Vec::len);
    let verb = if value.get("is_written").and_then(Value::as_bool) == Some(true) {
        "changed"
    } else {
        "would change"
    };
    if source.is_empty() {
        let noun = if changed == 1 { "file" } else { "files" };
        let mut line = format!("{changed} {noun} {verb}");
        let added = count(value, "lines_added");
        let removed = count(value, "lines_removed");
        if added != 0 || removed != 0 {
            line.push_str(&format!(" (+{added} -{removed})"));
        }
        if let Some(paths) = value.get("changed").and_then(Value::as_array) {
            for path in paths.iter().take(10).filter_map(Value::as_str) {
                line.push('\n');
                line.push_str(path);
            }
            if let Some(left) = hidden(changed, 10) {
                line.push_str(&format!("\n… {left} more in result[\"changed\"]"));
            }
        }
        line
    } else {
        source
    }
}

/// `path:line:column`, without the parts that the tool did not give.
fn location(row: &Value) -> String {
    let mut place = text(row, "path");
    for key in ["line", "column"] {
        match count(row, key) {
            0 => break,
            n => place.push_str(&format!(":{n}")),
        }
    }
    place
}

/// Where a repeated finding is too, the path only when it is another one.
fn other_places(row: &Value) -> Option<String> {
    const SHOWN: usize = 6;
    let also = row
        .get("also")?
        .as_array()
        .filter(|also| !also.is_empty())?;
    let path = text(row, "path");
    let places: Vec<_> = also
        .iter()
        .take(SHOWN)
        .map(|site| match (text(site, "path"), count(site, "line")) {
            (other, 0) => other,
            (other, line) if other == path => format!(":{line}"),
            (other, line) => format!("{other}:{line}"),
        })
        .collect();
    let left = hidden(also.len(), SHOWN).map_or_else(String::new, |n| format!(" and {n} more"));
    Some(format!("\n  also {}{left}", places.join(", ")))
}

/// Print a row. True when its message was cut.
fn append_row(line: &mut String, row: &Value) -> bool {
    // Output of a whole script has no path, and no other row explains it.
    let limit = if text(row, "path").is_empty() {
        4_000
    } else {
        1_200
    };
    let message = text(row, "message");
    let shown = crate::run::clip(message.trim(), limit);
    // A file that did not load has its own name as the test.
    let test = text(row, "test");
    let is_file = !test.is_empty() && text(row, "path").ends_with(test.as_str());
    let parts = [
        location(row),
        if is_file { String::new() } else { test },
        text(row, "rule"),
        shown.to_string(),
    ];
    let parts: Vec<_> = parts.into_iter().filter(|part| !part.is_empty()).collect();
    line.push('\n');
    line.push_str(&parts.join(" "));
    if let Some(places) = other_places(row) {
        line.push_str(&places);
    }
    shown.len() != message.trim().len()
}

/// Errors first: a list of warnings must not hide one.
fn rank(row: &Value) -> u8 {
    match row.get("level").and_then(Value::as_str) {
        Some("warning") => 1,
        Some("info") => 2,
        _ => 0,
    }
}

fn plural(n: u64, noun: &str) -> String {
    format!("{n} {noun}{}", if n == 1 { "" } else { "s" })
}

fn tests_line(value: &Value) -> String {
    let mut line = format!("{} passed", count(value, "passed"));
    for field in ["failed", "skipped"] {
        let n = count(value, field);
        if n > 0 {
            line.push_str(&format!(", {n} {field}"));
        }
    }
    line
}

/// Name what ran. A model that cannot see it runs the same checks again in the shell.
fn checked_by(value: &Value) -> String {
    match text(value, "chosen_by") {
        name if name.is_empty() => name,
        name => format!("Checked by {name}\n"),
    }
}

fn package_line(package: &Value) -> String {
    let mut line = text(package, "name");
    let Some(paths) = package.get("test_paths").and_then(Value::as_array) else {
        return line;
    };
    for (i, path) in paths.iter().take(6).filter_map(Value::as_str).enumerate() {
        line.push_str(if i == 0 { "  " } else { ", " });
        line.push_str(path);
    }
    if let Some(left) = hidden(paths.len(), 6) {
        line.push_str(&format!(", … {left} more test_paths"));
    }
    line
}

fn workspace(value: &Value) -> Option<String> {
    let packages = value.get("packages")?.as_array()?;
    if packages.is_empty() {
        return Some(format!("{}: no packages", text(value, "root")));
    }
    let mut lines: Vec<_> = packages.iter().take(12).map(package_line).collect();
    if let Some(left) = hidden(packages.len(), 12) {
        lines.push(format!("… {left} more in result[\"packages\"]"));
    }
    Some(lines.join("\n"))
}

fn heading(value: &Value) -> Option<(&'static str, String)> {
    let result = if value.get("state").is_some() {
        (
            "ReplSession",
            format!("{} · {}", text(value, "language"), text(value, "state")),
        )
    } else if value.get("is_running").is_some() {
        return Some(("ReplResult", evaluation(value)));
    } else if value.get("passed").is_some() {
        ("TestResult", tests_line(value))
    } else if value.get("is_built").is_some() {
        (
            "BuildResult",
            if value.get("is_built").and_then(Value::as_bool) == Some(true) {
                "Build succeeded"
            } else {
                "Build failed"
            }
            .to_owned(),
        )
    } else if value.get("diagnostics").is_some() {
        (
            "LintResult",
            format!(
                "{}{}, {}",
                checked_by(value),
                plural(count(value, "errors"), "error"),
                plural(count(value, "warnings"), "warning")
            ),
        )
    } else if value.get("changed").is_some() {
        ("FormatResult", formatted(value))
    } else {
        ("WorkspaceResult", workspace(value)?)
    };
    Some(result)
}

/// Print the runner log when no row explains the failure. Otherwise name its field.
fn append_log(line: &mut String, log: &str, is_only_evidence: bool) {
    if log.is_empty() || line.contains(log) {
        return;
    }
    if !is_only_evidence {
        line.push_str("\nRunner log in result[\"output\"]");
        return;
    }
    let excerpt = crate::run::excerpt(log);
    if excerpt.len() != log.len() {
        line.push_str("\nExcerpt from result[\"output\"]");
    }
    line.push('\n');
    line.push_str(&excerpt);
}

fn summary(value: &Value) -> Option<(&'static str, String)> {
    let (name, mut line) = heading(value)?;
    let field = if name == "TestResult" {
        "failures"
    } else {
        "diagnostics"
    };
    let rows = value
        .get(field)
        .and_then(Value::as_array)
        .map(Vec::as_slice)
        .unwrap_or_default();
    let failed = value.get("is_passed").and_then(Value::as_bool) == Some(false);
    if name == "TestResult" {
        if value.get("total").and_then(Value::as_u64) == Some(0) {
            line = if count(value, "failed") > 0 || !rows.is_empty() {
                "Runner failed before reporting any tests.".into()
            } else {
                "No tests ran.".into()
            };
        }
        if failed
            && count(value, "failed") == 0
            && value.get("total").and_then(Value::as_u64) != Some(0)
        {
            line.push_str("\nTest run did not pass.");
        }
    }
    let mut ordered: Vec<_> = rows.iter().collect();
    ordered.sort_by_key(|row| rank(row));
    let is_mixed = ordered.first().map(|row| rank(row)) != ordered.last().map(|row| rank(row));
    let mut last = 0;
    let mut is_cut = false;
    for row in ordered.into_iter().take(10) {
        if is_mixed && rank(row) != last {
            last = rank(row);
            line.push_str(if last == 1 { "\nWarnings:" } else { "\nInfo:" });
        }
        is_cut |= append_row(&mut line, row);
    }
    if is_cut {
        line.push_str(&format!("\nFull messages in result[\"{field}\"]"));
    }
    if rows.len() > 10 {
        line.push_str(&format!(
            "\n… {} more in result[\"{field}\"]",
            rows.len().saturating_sub(10)
        ));
    }
    if failed || value.get("is_built").and_then(Value::as_bool) == Some(false) {
        append_log(&mut line, text(value, "output").trim(), rows.is_empty());
    }
    Some((name, line.trim_end().to_owned()))
}

/// Show elapsed time without rounding a short call down to zero.
pub fn elapsed_label(ms: u64) -> String {
    match ms {
        0 => "<1ms".into(),
        1..1000 => format!("{ms}ms"),
        _ => format!("{}.{:02}s", ms / 1000, (ms % 1000) / 10),
    }
}

fn stamp(value: &Value, summary: &mut String, ms: u64) {
    let time = elapsed_label(ms);
    if value.get("is_running").is_some() && value.get("state").is_none()
        || value
            .get("source")
            .and_then(Value::as_str)
            .is_some_and(|s| !s.is_empty())
    {
        if !summary.ends_with('\n') {
            summary.push('\n');
        }
        summary.push_str(&format!("· {time}"));
    } else {
        let at = summary.find('\n').unwrap_or(summary.len());
        summary.insert_str(at, &format!(" · {time}"));
    }
}

/// Add the worker round trip only when the tool did not report its own time.
pub fn time_reply(value: &mut Value, ms: u64) {
    if value.get("duration_ms").and_then(Value::as_u64).is_some() {
        return;
    }
    if let Some(Value::String(summary)) = value.get_mut("text") {
        let mut line = std::mem::take(summary);
        stamp(value, &mut line, ms);
        if let Some(fields) = value.as_object_mut() {
            fields.insert("text".into(), Value::String(line));
        }
    } else if value.get("reloaded").is_some_and(Value::is_array)
        && value.get("not_loaded").is_some_and(Value::is_array)
        && let Some(fields) = value.as_object_mut()
    {
        // Clojure refresh returns a namespace map without a printable summary.
        fields.insert("duration_ms".into(), Value::from(ms));
    }
}

/// Add a printable summary without nesting the result fields.
#[must_use]
pub fn present(mut value: Value) -> Value {
    let Some((_, mut summary)) = summary(&value) else {
        return value;
    };
    if let Some(ms) = value.get("duration_ms").and_then(Value::as_u64) {
        stamp(&value, &mut summary, ms);
    }
    if let Some(fields) = value.as_object_mut() {
        fields.insert("text".into(), Value::String(summary));
    }
    value
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    #[test]
    fn output_preserves_the_runner_verdict() {
        for passed in [true, false] {
            let shown = present(json!({"total":1,"passed":1,"failed":0,"is_passed":passed}));
            assert_eq!(shown["is_passed"], passed);
            assert_eq!(text(&shown, "text").contains("did not pass"), !passed);
        }
    }

    #[test]
    fn failure_summary_names_the_hidden_field_and_the_failed_stage() {
        for field in ["diagnostics", "failures"] {
            let mut value = json!({"errors":12,"diagnostics":[]});
            if field == "failures" {
                value = json!({"total":12,"passed":0,"failed":12,"is_passed":false});
            }
            value[field] = json!(vec![json!({"message":"bad"}); 12]);
            let shown = present(value);
            assert!(
                shown["text"]
                    .as_str()
                    .unwrap()
                    .contains(&format!("2 more in result[\"{field}\"]"))
            );
            assert_eq!(shown[field].as_array().unwrap().len(), 12);
        }
        for (total, failed, why) in [
            (0, 0, "No tests ran"),
            (0, 1, "Runner failed"),
            (3, 0, "Test run did not pass"),
        ] {
            let shown = present(
                json!({"total":total,"passed":0,"failed":failed,"is_passed":false,"output":"boom"}),
            );
            let printed = shown["text"].as_str().unwrap();
            assert!(
                printed.contains(why) && printed.contains("boom"),
                "{printed}"
            );
        }
    }

    #[test]
    fn project_summaries_expose_selection_and_keep_raw_data() {
        let session = present(
            json!({"language":"python","state":"ready","detail":"running","directory":"/repo"}),
        );
        assert_eq!(session["text"], "python · ready");
        assert_eq!(session["directory"], "/repo");
        let workspace = present(
            json!({"root":"/repo","packages":[{"name":"finance","test_paths":["core/tests/ledger.rs"]}]}),
        );
        assert_eq!(workspace["text"], "finance  core/tests/ledger.rs");
        let formatted = present(
            json!({"changed":["sample.py"],"lines_added":2,"lines_removed":1,"is_written":false}),
        );
        assert_eq!(formatted["text"], "1 file would change (+2 -1)\nsample.py");
        let pass = present(json!({"passed":2,"total":2,"is_passed":true,"duration_ms":840}));
        assert_eq!(pass["text"], "2 passed · 840ms");
    }

    #[test]
    fn evaluation_summary_is_bounded_and_never_blank() {
        let empty = present(json!({"is_running":false,"output":"","value":""}));
        assert_eq!(empty["text"], "finished");
        let output = "x".repeat(4000);
        let long = present(json!({"is_running":false,"output":output,"error":"trace end"}));
        assert_eq!(long["output"], output);
        let printed = text(&long, "text");
        assert!(printed.len() < 1100 && printed.ends_with("trace end"));
    }

    #[test]
    fn project_time_keeps_output_intact() {
        let eval = present(json!({"is_running":true,"duration_ms":0,"value":"142"}));
        assert_eq!(eval["text"], "142\n· <1ms");
        assert_eq!(eval["value"], "142");
        let check = present(json!({"diagnostics":[],"duration_ms":1534}));
        assert_eq!(check["text"], "0 errors, 0 warnings · 1.53s");
        let named = present(json!({"diagnostics":[],"chosen_by":"tsc + npm run lint"}));
        assert_eq!(
            named["text"],
            "Checked by tsc + npm run lint\n0 errors, 0 warnings"
        );
        let code = present(json!({"changed":[],"source":"print(1)","duration_ms":47}));
        assert_eq!(code["text"], "print(1)\n· 47ms");
        assert_eq!(code["source"], "print(1)");
        let mut status = present(json!({"language":"rust","state":"ready","is_running":true}));
        time_reply(&mut status, 5);
        assert_eq!(status["text"], "rust · ready · 5ms");
        let mut run = present(json!({"passed":2,"duration_ms":800}));
        time_reply(&mut run, 950);
        assert_eq!(run["text"], "2 passed · 800ms");
        let mut refresh = json!({"reloaded":["app"],"not_loaded":[],"warning":"stale bindings"});
        time_reply(&mut refresh, 21);
        assert_eq!(refresh["duration_ms"], 21);
        assert_eq!(refresh["warning"], "stale bindings");
        let mut raw = json!({"value":1});
        time_reply(&mut raw, 10);
        assert_eq!(raw, json!({"value":1}));
    }

    #[test]
    fn a_row_gives_the_place_and_the_reason_without_noise() {
        let shown = present(json!({"errors":1,"warnings":3,"diagnostics":[
            {"level":"warning","path":"a.py","line":1,"column":8,"rule":"F401","message":"unused","count":3,
             "also":[{"position":1,"path":"a.py","line":4,"column":8},{"position":2,"path":"b.py","line":2,"column":8}]},
            {"level":"error","path":"z.ts","line":7,"column":0,"rule":"TS1","message":"wrong type \n"},
        ]}));
        assert_eq!(
            shown["text"],
            "1 error, 3 warnings\nz.ts:7 TS1 wrong type\nWarnings:\na.py:1:8 F401 unused\n  also :4, b.py:2"
        );
        let failure = present(json!({"passed":0,"failed":1,"total":1,"is_passed":false,
            "failures":[{"test":"adds","path":"a.test.ts","line":0,"message":"boom"}]}));
        assert_eq!(failure["text"], "0 passed, 1 failed\na.test.ts adds boom");
    }

    #[test]
    fn an_error_shows_before_a_long_list_of_warnings() {
        let mut rows = vec![json!({"level":"warning","path":"a","line":1,"message":"minor"}); 12];
        rows.push(json!({"level":"error","path":"z","line":1,"message":"broken"}));
        let shown = present(json!({"errors":1,"warnings":12,"diagnostics":rows}));
        assert!(text(&shown, "text").contains("\nz:1 broken\nWarnings:\n"));
    }

    #[test]
    fn a_long_message_is_cut_and_names_the_field() {
        let long = format!("start{}end", "x".repeat(5000));
        let shown = present(json!({"errors":1,"diagnostics":[
            {"level":"error","path":"a","line":1,"message":long}]}));
        let printed = text(&shown, "text");
        assert!(printed.len() < 1400 && printed.contains("start") && printed.contains("end\n"));
        assert!(printed.ends_with("Full messages in result[\"diagnostics\"]"));
        assert_eq!(shown["diagnostics"][0]["message"], long);
    }

    #[test]
    fn structured_fields_survive_printing() {
        let result = present(json!({"is_running":true,"output":"a\n","value":"42","error":""}));
        assert_eq!(result["value"], "42");
        assert!(result["text"].as_str().unwrap().contains("42"));
        let check = present(
            json!({"errors":1,"warnings":0,"diagnostics":[{"rule":"E0308","message":"wrong type"}]}),
        );
        assert!(check["text"].as_str().unwrap().contains("E0308"));
        assert_eq!(present(Value::Null), Value::Null);
    }
}
