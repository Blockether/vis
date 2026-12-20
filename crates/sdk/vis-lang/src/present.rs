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
    output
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
        format!("{changed} files {verb}")
    } else {
        source
    }
}

fn append_row(line: &mut String, row: &Value) {
    let path = text(row, "path");
    line.push('\n');
    if !path.is_empty() {
        line.push_str(&format!(
            "{path}:{}:{} ",
            count(row, "line"),
            count(row, "column")
        ));
    }
    for key in ["test", "rule", "message"] {
        let part = text(row, key);
        if !part.is_empty() {
            line.push_str(&part);
            line.push(' ');
        }
    }
    if count(row, "count") > 1 {
        line.push_str(&format!("(×{})", count(row, "count")));
    }
}

fn heading(value: &Value) -> Option<(&'static str, String)> {
    let result = if value.get("state").is_some() {
        (
            "ReplSession",
            format!(
                "{}: {} ({})",
                text(value, "language"),
                text(value, "state"),
                text(value, "directory")
            ),
        )
    } else if value.get("is_running").is_some() {
        return Some(("ReplResult", evaluation(value)));
    } else if value.get("passed").is_some() {
        (
            "TestResult",
            format!(
                "{} passed, {} failed, {} skipped",
                count(value, "passed"),
                count(value, "failed"),
                count(value, "skipped")
            ),
        )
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
                "{} errors, {} warnings",
                count(value, "errors"),
                count(value, "warnings")
            ),
        )
    } else if value.get("changed").is_some() {
        ("FormatResult", formatted(value))
    } else {
        let packages = value.get("packages").unwrap_or(&Value::Null).as_array()?;
        let names = packages
            .iter()
            .map(|p| text(p, "name"))
            .collect::<Vec<_>>()
            .join(", ");
        (
            "WorkspaceResult",
            format!("{}: {names}", text(value, "root")),
        )
    };
    Some(result)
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
        } else if failed && count(value, "failed") == 0 {
            line.push_str("\nTest run did not pass.");
        }
        match text(value, "freshness").as_str() {
            "changed" => line.push_str("\nCheckout changed during the test run."),
            "unknown" => line.push_str("\nCheckout freshness unknown."),
            _ => {}
        }
    }
    for row in rows.iter().take(10) {
        append_row(&mut line, row);
    }
    if rows.len() > 10 {
        line.push_str(&format!(
            "\n… {} more in result[\"{field}\"]",
            rows.len().saturating_sub(10)
        ));
    }
    if failed || value.get("is_built").and_then(Value::as_bool) == Some(false) {
        let output = text(value, "output");
        let log = output.trim();
        if !log.is_empty() && !line.contains(log) {
            if rows.is_empty() {
                let excerpt = crate::run::excerpt(log);
                if excerpt.len() != log.len() {
                    line.push_str("\nExcerpt from result[\"output\"]");
                }
                line.push('\n');
                line.push_str(&excerpt);
            } else {
                line.push_str("\nRunner log in result[\"output\"]");
            }
        }
    }
    Some((name, line.trim_end().to_owned()))
}

/// Add a printable summary without nesting the result fields.
#[must_use]
pub fn present(mut value: Value) -> Value {
    let Some((_, summary)) = summary(&value) else {
        return value;
    };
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
    fn checkout_warnings_leave_the_verdict_alone() {
        for state in ["stable", "changed", "unknown"] {
            for passed in [true, false] {
                let shown = present(
                    json!({"total":1,"passed":1,"failed":0,"is_passed":passed,"freshness":state}),
                );
                assert_eq!(shown["is_passed"], passed);
                assert_eq!(text(&shown, "text").contains("Checkout"), state != "stable");
                assert_eq!(text(&shown, "text").contains("did not pass"), !passed);
            }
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
