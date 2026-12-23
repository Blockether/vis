//! The declared tools and the argument rules of their parameter rows.

use std::sync::LazyLock;

use serde_json::{Map, Value};
use vis_extension::{Error, Result};

/// The tools, as `vis-extension.json` declares them.
#[expect(
    clippy::expect_used,
    reason = "The text ships in the binary, and a test reads it."
)]
pub static ROWS: LazyLock<Vec<Value>> = LazyLock::new(|| {
    serde_json::from_str(vis_lang::language_text!("src/tools.json"))
        .expect("the tool rows are valid JSON")
});

/// The declaration row of one tool.
pub fn row(id: &str) -> Option<&'static Value> {
    ROWS.iter().find(|row| row["id"].as_str() == Some(id))
}

/// Give every argument its default, resolve aliases, and refuse the rest.
///
/// The parameters of a row are the contract: a model may pass an alias, and a
/// call without a default argument is refused before any JVM starts.
pub fn normalize(row: &Value, arguments: Value) -> Result<Value> {
    let mut given = arguments
        .as_object()
        .cloned()
        .ok_or_else(|| invalid("Give the arguments as one object."))?;
    let mut result = Map::new();
    for parameter in row["parameters"].as_array().into_iter().flatten() {
        let name = parameter["name"].as_str().unwrap_or_default();
        let mut value = given.remove(name);
        for alias in parameter["aliases"].as_array().into_iter().flatten() {
            let alias = alias.as_str().unwrap_or_default();
            if let Some(alternate) = given.remove(alias)
                && value.replace(alternate).is_some()
            {
                return Err(invalid(format!(
                    "Give {name} or its alias {alias}, not both."
                )));
            }
        }
        let value = match value {
            Some(value) => value,
            None if parameter["required"] == true => {
                return Err(invalid(format!("Argument {name} is required.")));
            }
            None => parameter["default"].clone(),
        };
        if !matches_type(&parameter["type"], &value) {
            return Err(invalid(format!(
                "Argument {name} must match {}.",
                parameter["type"]
            )));
        }
        result.insert(name.to_owned(), value);
    }
    if let Some(name) = given.keys().next() {
        return Err(invalid(format!("Unknown argument {name}.")));
    }
    Ok(Value::Object(result))
}

fn matches_type(declared: &Value, value: &Value) -> bool {
    let one = |kind: &str| match kind {
        "array" => value.is_array(),
        "boolean" => value.is_boolean(),
        "integer" => value.is_i64() || value.is_u64(),
        "number" => value.is_number(),
        "null" => value.is_null(),
        "object" => value.is_object(),
        "string" => value.is_string(),
        _ => false,
    };
    declared.as_str().is_some_and(one)
        || declared
            .as_array()
            .is_some_and(|kinds| kinds.iter().filter_map(Value::as_str).any(one))
}

fn invalid(message: impl Into<String>) -> Error {
    Error::fault("invalid-arguments", message.into(), None)
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn a_default_fills_an_argument_the_caller_left_out() {
        let row = row("repl_eval").unwrap();
        let args = normalize(row, json!({"code": "(+ 1 2)"})).unwrap();
        assert_eq!(args["timeout_ms"], json!(30000));
        assert_eq!(args["cwd"], json!(""));
    }

    #[test]
    fn an_alias_names_its_parameter() {
        let row = row("run_tests").unwrap();
        let args = normalize(row, json!({"ns": ["app.core-test"]})).unwrap();
        assert_eq!(args["namespaces"], json!(["app.core-test"]));
        assert_eq!(args["coverage"], json!(false));
    }

    /// The words a fault carries to the caller.
    fn said(error: Error) -> String {
        match error {
            Error::Handler(fault) | Error::Remote(fault) => fault.message,
            other => other.to_string(),
        }
    }

    #[test]
    fn giving_a_parameter_and_its_alias_is_refused() {
        let row = row("run_tests").unwrap();
        let both = normalize(row, json!({"ns": ["a"], "namespaces": ["b"]})).unwrap_err();
        assert!(said(both).contains("not both"));
    }

    #[test]
    fn a_missing_required_argument_names_itself() {
        let row = row("repl_eval").unwrap();
        let missing = normalize(row, json!({})).unwrap_err();
        assert_eq!(said(missing), "Argument code is required.");
    }

    #[test]
    fn refresh_requires_namespaces() {
        let refresh = row("repl_refresh").unwrap();
        assert!(normalize(refresh, json!({})).is_err());
        assert!(normalize(refresh, json!({"namespaces": null})).is_err());
        let reload = json!({"namespaces": ["app.core"]});
        assert!(normalize(refresh, reload).is_ok());
    }

    #[test]
    fn an_unknown_argument_is_refused() {
        let row = row("repl_status").unwrap();
        assert!(normalize(row, json!({"directory": "src"})).is_err());
    }

    #[test]
    fn every_declared_tool_has_rows_for_its_parameters() {
        let ids: Vec<&str> = ROWS.iter().filter_map(|row| row["id"].as_str()).collect();
        assert_eq!(
            ids,
            [
                "format",
                "check",
                "run_tests",
                "repl_start",
                "repl_status",
                "repl_stop",
                "repl_connect",
                "repl_eval",
                "repl_refresh"
            ]
        );
        assert!(ROWS.iter().all(|row| row["parameters"].is_array()));
        assert!(ROWS.iter().all(|row| {
            row.get("activity")
                .is_none_or(|activity| activity["presenter"].is_string())
        }));
    }
}
