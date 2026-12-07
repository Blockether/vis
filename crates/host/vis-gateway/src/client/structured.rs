//! `-p --json-schema`: ask for one JSON answer, check it, and ask again on a bad answer.

use serde_json::Value;
use std::path::PathBuf;

/// Turns of one run: the first answer, then one correction for each bad answer.
pub(super) const ATTEMPTS: u32 = 3;

/// A usable `--json-schema` value, or the error report of an unusable one.
#[derive(Debug)]
pub(super) struct SchemaArg {
    pub schema: Value,
}

#[derive(Debug, PartialEq)]
pub(super) struct SchemaArgError {
    pub error: String,
    pub schema_errors: Vec<String>,
}

impl SchemaArgError {
    fn new(error: String) -> Self {
        Self {
            error,
            schema_errors: Vec::new(),
        }
    }
}

fn problem_lines(problems: &[vis_schema::Problem]) -> Vec<String> {
    let mut lines: Vec<String> = Vec::new();
    for problem in problems {
        let at = if problem.instance_path.is_empty() {
            "/"
        } else {
            problem.instance_path.as_str()
        };
        let line = format!("{at}: {}", problem.message);
        if !lines.contains(&line) {
            lines.push(line);
        }
    }
    lines
}

/// Check a parsed schema. A Boolean `false` schema accepts no answer.
pub(super) fn check(schema: &Value) -> Result<(), Vec<String>> {
    vis_schema::check_schema(schema).map_err(|problems| problem_lines(&problems))?;
    if *schema == Value::Bool(false) {
        return Err(vec!["/: the schema false accepts no answer".into()]);
    }
    Ok(())
}

/// Read inline JSON, or `@PATH` for a JSON file.
pub(super) fn read_arg(value: &str, home: Option<PathBuf>) -> Result<SchemaArg, SchemaArgError> {
    let raw_path = value.strip_prefix('@').map(str::trim);
    let label = raw_path.map_or_else(
        || "--json-schema".to_owned(),
        |path| format!("--json-schema file {path}"),
    );
    let text = match raw_path {
        Some("") => {
            return Err(SchemaArgError::new(
                "--json-schema @ needs a file path, as in @schema.json".into(),
            ));
        }
        Some(path) => {
            let path = match (path.strip_prefix("~/"), home) {
                (Some(rest), Some(home)) => home.join(rest),
                _ => PathBuf::from(path),
            };
            if path.is_dir() {
                return Err(SchemaArgError::new(format!("{label} is a directory")));
            }
            if !path.is_file() {
                return Err(SchemaArgError::new(format!("{label} does not exist")));
            }
            std::fs::read_to_string(&path)
                .map_err(|_| SchemaArgError::new(format!("{label} is not readable")))?
        }
        None => value.to_owned(),
    };
    let schema: Value = serde_json::from_str(&text)
        .map_err(|error| SchemaArgError::new(format!("{label} is not valid JSON: {error}")))?;
    check(&schema).map_err(|schema_errors| SchemaArgError {
        error: format!("{label} is not a usable JSON Schema"),
        schema_errors,
    })?;
    Ok(SchemaArg { schema })
}

/// Texts that can hold the JSON answer, best first: the whole answer, each fenced
/// block, then the text from the first `{` or `[` to the last `}` or `]`.
pub(super) fn candidates(text: &str) -> Vec<String> {
    let text = text.trim();
    let mut out = vec![text.to_owned()];
    let mut rest = text;
    while let Some(open) = rest.find("```") {
        let after = rest.get(open.saturating_add(3)..).unwrap_or_default();
        let Some(newline) = after.find('\n') else {
            break;
        };
        let body = after.get(newline.saturating_add(1)..).unwrap_or_default();
        let Some(close) = body.find("```") else {
            break;
        };
        out.push(body.get(..close).unwrap_or_default().to_owned());
        rest = body.get(close.saturating_add(3)..).unwrap_or_default();
    }
    let start = [text.find('{'), text.find('[')].into_iter().flatten().min();
    let end = [text.rfind('}'), text.rfind(']')]
        .into_iter()
        .flatten()
        .max();
    if let (Some(start), Some(end)) = (start, end)
        && start < end
        && let Some(slice) = text.get(start..=end)
    {
        out.push(slice.to_owned());
    }
    let mut unique: Vec<String> = Vec::new();
    for candidate in out {
        let candidate = candidate.trim().to_owned();
        if !candidate.is_empty() && !unique.contains(&candidate) {
            unique.push(candidate);
        }
    }
    unique
}

/// The first candidate that validates, or the problems of the first that parses.
pub(super) fn answer(schema: &Value, text: &str) -> Result<Value, Vec<String>> {
    let parsed: Vec<Value> = candidates(text)
        .iter()
        .filter_map(|candidate| serde_json::from_str(candidate).ok())
        .collect();
    let Some(first) = parsed.first() else {
        return Err(vec!["the answer holds no JSON document".into()]);
    };
    if let Some(value) = parsed
        .iter()
        .find(|value| vis_schema::validate(schema, value).is_ok())
    {
        return Ok(value.clone());
    }
    Err(vis_schema::validate(schema, first)
        .err()
        .map(|problems| problem_lines(&problems))
        .unwrap_or_default())
}

/// The text that asks for a schema-shaped final answer.
pub(super) fn instruction(schema: &Value) -> String {
    format!(
        "Required final answer format: a program reads your final answer. When the task is done, give a final answer that is exactly one JSON document and nothing else: no prose and no Markdown fence. The document must validate against this JSON Schema (draft 2020-12):\n{schema}"
    )
}

/// The follow-up request after an answer that does not validate.
pub(super) fn correction(schema: &Value, errors: &[String]) -> String {
    format!(
        "Your final answer does not validate against the required JSON Schema:\n- {}\nDo not repeat the task work. Give the final answer again as exactly one JSON document and nothing else. It must validate against this JSON Schema (draft 2020-12):\n{schema}",
        errors.join("\n- ")
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn finds_the_answer_in_prose_and_fences() {
        let schema =
            json!({"type":"object","required":["n"],"properties":{"n":{"type":"integer"}}});
        assert_eq!(answer(&schema, r#"{"n":1}"#), Ok(json!({"n":1})));
        assert_eq!(
            answer(&schema, "Here:\n```json\n{\"n\":2}\n```\nDone."),
            Ok(json!({"n":2}))
        );
        assert_eq!(
            answer(&schema, "The value is {\"n\":3}."),
            Ok(json!({"n":3}))
        );
        assert_eq!(
            answer(&schema, "no json"),
            Err(vec!["the answer holds no JSON document".to_owned()])
        );
        let bad = answer(&schema, r#"{"n":"x"}"#).unwrap_err();
        assert_eq!(bad.len(), 1);
        assert!(bad[0].starts_with("/n: "), "{bad:?}");
    }

    #[test]
    fn reports_an_unusable_schema_before_any_turn() {
        assert_eq!(
            read_arg("@", None).unwrap_err().error,
            "--json-schema @ needs a file path, as in @schema.json"
        );
        assert_eq!(
            read_arg("@/no/such/schema.json", None).unwrap_err().error,
            "--json-schema file /no/such/schema.json does not exist"
        );
        assert!(
            read_arg("{", None)
                .unwrap_err()
                .error
                .starts_with("--json-schema is not valid JSON: ")
        );
        assert_eq!(
            read_arg("false", None).unwrap_err(),
            SchemaArgError {
                error: "--json-schema is not a usable JSON Schema".into(),
                schema_errors: vec!["/: the schema false accepts no answer".into()],
            }
        );
        let bad = read_arg(r#"{"type":7}"#, None).unwrap_err();
        assert_eq!(bad.error, "--json-schema is not a usable JSON Schema");
        assert!(!bad.schema_errors.is_empty());
        assert!(read_arg(r#"{"type":"object"}"#, None).is_ok());
    }

    #[test]
    fn correction_names_each_error() {
        let text = correction(&json!(true), &["/a: one".into(), "/b: two".into()]);
        assert!(text.starts_with(
            "Your final answer does not validate against the required JSON Schema:\n- /a: one\n- /b: two\n"
        ));
        assert!(text.ends_with("(draft 2020-12):\ntrue"));
    }
}
