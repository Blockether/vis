//! Printable language records keep the structured fields for programmatic use.
use serde_json::{Value, json};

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
    if let Some(rows) = value
        .get("diagnostics")
        .unwrap_or(&Value::Null)
        .as_array()
        .or_else(|| value.get("failures").unwrap_or(&Value::Null).as_array())
    {
        for row in rows.iter().take(10) {
            append_row(&mut line, row);
        }
        if rows.len() > 10 {
            line.push_str(&format!("\n… {} more", rows.len().saturating_sub(10)));
        }
    }
    if (value.get("is_passed").and_then(Value::as_bool) == Some(false)
        || value.get("is_built").and_then(Value::as_bool) == Some(false))
        && !line.contains('\n')
    {
        line.push('\n');
        line.push_str(&text(value, "output"));
    }
    Some((name, line.trim_end().to_owned()))
}

/// Make a Vis record with the same text for printing and explicit field access.
#[must_use]
pub fn present(mut value: Value) -> Value {
    let Some((name, summary)) = summary(&value) else {
        return value;
    };
    if let Some(fields) = value.as_object_mut() {
        fields.insert("text".into(), Value::String(summary.clone()));
    }
    json!({"__vis_object__":name,"__vis_attrs__":value,"__vis_text__":summary})
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn structured_fields_survive_printing() {
        let result = present(json!({"is_running":true,"output":"a\n","value":"42","error":""}));
        assert_eq!(result["__vis_text__"], "a\n42");
        assert_eq!(result["__vis_attrs__"]["value"], "42");
        assert_eq!(result["__vis_attrs__"]["text"], result["__vis_text__"]);
        let check = present(
            json!({"errors":1,"warnings":0,"diagnostics":[{"rule":"E0308","message":"wrong type"}]}),
        );
        assert!(check["__vis_text__"].as_str().unwrap().contains("E0308"));
        assert_eq!(present(Value::Null), Value::Null);
    }
}
