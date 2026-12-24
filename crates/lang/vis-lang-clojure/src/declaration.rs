//! The declared tools and the argument rules of their parameter rows.

use std::sync::LazyLock;

use serde::{Deserialize, Serialize};
use serde_json::{Map, Value};
use vis_extension::{Error, Result};

/// One tool of `tools.json`.
#[derive(Debug, Deserialize)]
#[serde(try_from = "Value")]
pub struct Row {
    pub id: String,
    parameters: Vec<Parameter>,
    /// The whole row, as the extension declares it.
    pub declaration: Value,
}

impl TryFrom<Value> for Row {
    type Error = serde_json::Error;

    fn try_from(declaration: Value) -> serde_json::Result<Self> {
        #[derive(Deserialize)]
        struct Known {
            id: String,
            parameters: Vec<Parameter>,
        }
        let Known { id, parameters } = Known::deserialize(&declaration)?;
        Ok(Self {
            id,
            parameters,
            declaration,
        })
    }
}

#[derive(Debug, Deserialize)]
struct Parameter {
    name: String,
    #[serde(default)]
    aliases: Vec<String>,
    #[serde(default)]
    required: bool,
    #[serde(default)]
    default: Value,
    #[serde(rename = "type")]
    kinds: Kinds,
}

/// The JSON types that a parameter takes.
#[derive(Debug, Deserialize, Serialize)]
#[serde(untagged)]
enum Kinds {
    One(Kind),
    Some(Vec<Kind>),
}

#[derive(Clone, Copy, Debug, Deserialize, Serialize)]
#[serde(rename_all = "lowercase")]
enum Kind {
    Array,
    Boolean,
    Integer,
    Number,
    Null,
    Object,
    String,
}

impl Kinds {
    fn take(&self, value: &Value) -> bool {
        match self {
            Self::One(kind) => kind.takes(value),
            Self::Some(kinds) => kinds.iter().any(|kind| kind.takes(value)),
        }
    }
}

impl Kind {
    fn takes(self, value: &Value) -> bool {
        match self {
            Self::Array => value.is_array(),
            Self::Boolean => value.is_boolean(),
            Self::Integer => value.is_i64() || value.is_u64(),
            Self::Number => value.is_number(),
            Self::Null => value.is_null(),
            Self::Object => value.is_object(),
            Self::String => value.is_string(),
        }
    }
}

/// The tools, as `vis-extension.json` declares them.
#[expect(
    clippy::expect_used,
    reason = "The text ships in the binary, and a test reads it."
)]
pub static ROWS: LazyLock<Vec<Row>> = LazyLock::new(|| {
    serde_json::from_str(vis_lang::language_text!("src/tools.json"))
        .expect("the tool rows are valid JSON")
});

/// The declaration row of one tool.
pub fn row(id: &str) -> Option<&'static Row> {
    ROWS.iter().find(|row| row.id == id)
}

/// Give every argument its default, resolve aliases, and refuse the rest.
///
/// The parameters of a row are the contract: a model may pass an alias, and a
/// call without a default argument is refused before any JVM starts.
pub fn normalize(row: &Row, arguments: Value) -> Result<Value> {
    let mut given = arguments
        .as_object()
        .cloned()
        .ok_or_else(|| invalid("Give the arguments as one object."))?;
    let mut result = Map::new();
    for parameter in &row.parameters {
        let name = &parameter.name;
        let mut value = given.remove(name);
        for alias in &parameter.aliases {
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
            None if parameter.required => {
                return Err(invalid(format!("Argument {name} is required.")));
            }
            None => parameter.default.clone(),
        };
        if !parameter.kinds.take(&value) {
            let kinds = serde_json::to_string(&parameter.kinds).unwrap_or_default();
            return Err(invalid(format!("Argument {name} must match {kinds}.")));
        }
        result.insert(name.clone(), value);
    }
    if let Some(name) = given.keys().next() {
        return Err(invalid(format!("Unknown argument {name}.")));
    }
    Ok(Value::Object(result))
}

fn invalid(message: impl Into<String>) -> Error {
    Error::fault("invalid-arguments", message.into(), None)
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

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
    fn every_declared_tool_has_rows_for_its_parameters() {
        let ids: Vec<&str> = ROWS.iter().map(|row| row.id.as_str()).collect();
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
        assert!(ROWS.iter().all(|row| {
            row.declaration
                .get("activity")
                .is_none_or(|activity| activity["presenter"].is_string())
        }));
    }
}
