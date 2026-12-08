//! Show the user home as `~` in text that the model or the user reads.

use serde_json::Value;
use std::{borrow::Cow, path::Path};

/// Shorten a path label, not an arbitrary string or a path used for I/O.
pub(crate) fn path_label<'a>(path: &'a str, home: Option<&Path>) -> Cow<'a, str> {
    let Some(home) = home.filter(|home| home.is_absolute() && home.parent().is_some()) else {
        return path.into();
    };
    match Path::new(path).strip_prefix(home) {
        Ok(tail) if tail.as_os_str().is_empty() => "~".into(),
        Ok(tail) => format!("~/{}", tail.display()).into(),
        Err(_) => path.into(),
    }
}

/// Replace each whole `home` path in `text` with `~`. A longer name such as
/// `/Users/ann2` for the home `/Users/ann` stays as it is.
pub fn tilde(text: &str, home: &Path) -> String {
    let Some(home) = home.to_str().map(|h| h.trim_end_matches('/')) else {
        return text.to_owned();
    };
    if home.is_empty() {
        return text.to_owned();
    }
    let mut out = String::with_capacity(text.len());
    let mut rest = text;
    while let Some(at) = rest.find(home) {
        let (before, after) = rest.split_at(at);
        let tail = after.get(home.len()..).unwrap_or_default();
        out.push_str(before);
        let whole = tail
            .chars()
            .next()
            .is_none_or(|c| !(c.is_alphanumeric() || matches!(c, '_' | '-' | '.')));
        out.push_str(if whole { "~" } else { home });
        rest = tail;
    }
    out.push_str(rest);
    out
}

/// Show the home as `~` in an error and in the output of a Bash result.
/// File text from other tools stays exact, so an edit can match it.
pub fn tilde_result(result: &mut crate::HostResult, home: &Path) {
    match result {
        crate::HostResult::Error { error, .. } => *error = tilde(error, home),
        crate::HostResult::Value { value } => {
            if let Some(Value::String(text)) = value.pointer_mut("/__vis_file_error__/message") {
                *text = tilde(text, home);
            }
            tilde_bash(value, home);
        }
    }
}

/// A Bash row has `command` and `out`. A task reply nests it.
fn tilde_bash(value: &mut Value, home: &Path) {
    match value {
        Value::Object(row) => {
            // The newer reply already has a separate display. Keep its snapshot exact.
            if row.contains_key("display") && row.contains_key("snapshot") {
                return;
            }
            let bash = row.contains_key("command") && row.get("out").is_some_and(Value::is_string);
            let preview = bash && row.get("stage").and_then(Value::as_str) != Some("logs");
            for (key, child) in row.iter_mut() {
                match (key.as_str(), child) {
                    ("out" | "note" | "error", Value::String(text)) if preview => {
                        *text = tilde(text, home);
                    }
                    (
                        "value" | "snapshot" | "result" | "results" | "finished"
                        | "__vis_shell_task__",
                        child,
                    ) => {
                        tilde_bash(child, home);
                    }
                    (
                        _,
                        Value::Null
                        | Value::Bool(_)
                        | Value::Number(_)
                        | Value::String(_)
                        | Value::Array(_)
                        | Value::Object(_),
                    ) => {}
                }
            }
        }
        Value::Array(rows) => rows.iter_mut().for_each(|row| tilde_bash(row, home)),
        Value::Null | Value::Bool(_) | Value::Number(_) | Value::String(_) => {}
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn the_home_reads_as_a_tilde_in_errors_and_bash_output() {
        let home = Path::new("/Users/ann");
        assert_eq!(
            tilde("ls: /Users/ann/.vis: Operation not permitted", home),
            "ls: ~/.vis: Operation not permitted"
        );
        assert_eq!(tilde("cd /Users/ann", home), "cd ~");
        assert_eq!(
            tilde("/Users/ann2/x, /Users/ann.bak, /Users/ann,", home),
            "/Users/ann2/x, /Users/ann.bak, ~,"
        );
        let mut error = crate::HostResult::Error {
            error: "/Users/ann/secret: denied".into(),
            error_data: None,
            cancelled: None,
        };
        tilde_result(&mut error, home);
        assert!(
            matches!(error, crate::HostResult::Error { ref error, .. } if error == "~/secret: denied")
        );
        let mut bash = crate::HostResult::Value {
            value: json!({"state":"done","value":{"command":"ls","out":"/Users/ann/a\n"}}),
        };
        tilde_result(&mut bash, home);
        let mut task = crate::HostResult::Value {
            value: json!({"value":{"__vis_shell_task__":{"snapshot":{
                "stage":"run", "command":"cd /Users/ann", "cwd":"/Users/ann", "out":"/Users/ann/a"
            }}}, "finished":[
                {"snapshot":{"stage":"logs", "command":"pwd", "out":"/Users/ann/a"}},
                {"display":"~", "snapshot":{"stage":"run", "command":"pwd", "out":"/Users/ann/a"}}
            ]}),
        };
        tilde_result(&mut task, home);
        let crate::HostResult::Value { value } = task else {
            unreachable!()
        };
        let preview = &value["value"]["__vis_shell_task__"]["snapshot"];
        assert_eq!(preview["out"], "~/a");
        assert_eq!(preview["cwd"], "/Users/ann");
        assert_eq!(preview["command"], "cd /Users/ann");
        assert_eq!(value["finished"][0]["snapshot"]["out"], "/Users/ann/a");
        assert_eq!(value["finished"][1]["snapshot"]["out"], "/Users/ann/a");
        let mut shown = crate::HostResult::Value {
            value: json!({"out":"/Users/ann/a"}),
        };
        tilde_result(&mut shown, home);
        assert_eq!(
            [bash, shown].map(|r| match r {
                crate::HostResult::Value { value } =>
                    value.pointer("/value/out").unwrap_or(&value["out"]).clone(),
                _ => Value::Null,
            }),
            [json!("~/a\n"), json!("/Users/ann/a")]
        );
    }
}
