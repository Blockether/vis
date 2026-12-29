//! Mirror only valid tool arguments named by a stateless HTTP tool schema.

use serde::Deserialize;
use serde_json::Value;
use std::collections::BTreeMap;
use vis_contract::{
    base64::base64_encode,
    foreign::{self, filled, given},
};
use vis_llm_providers::ports::Headers;

#[derive(Default)]
pub(super) struct Parameters(BTreeMap<String, Annotations>);

type Annotations = BTreeMap<String, Vec<String>>;

#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Tool {
    #[serde(deserialize_with = "filled")]
    name: Option<String>,
    input_schema: Value,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Call {
    arguments: Value,
}

/// A schema of one parameter that goes to a header too.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Annotated {
    /// A header without a name is a fault of the server, so null counts too.
    #[serde(rename = "x-mcp-header", deserialize_with = "given")]
    header: Option<Value>,
    #[serde(rename = "type", deserialize_with = "filled")]
    kind: Option<String>,
}

impl Parameters {
    pub(super) fn admit(&mut self, tools: &mut Vec<Value>) {
        tools.retain(|tool| {
            let mut annotations = Annotations::new();
            let tool: Tool = foreign::view(tool);
            let scanned = scan(&tool.input_schema, &mut Vec::new(), true, &mut annotations);
            if let Some(name) = tool.name
                && scanned.is_ok()
                && !annotations.is_empty()
            {
                self.0.insert(name, annotations);
            }
            scanned.is_ok()
        });
    }

    /// The headers of a call to `tool` with the parameters `params`.
    pub(super) fn write(&self, tool: &str, params: &Value, headers: &mut Headers) {
        if let Some(fields) = self.0.get(tool) {
            let call: Call = foreign::view(params);
            for (name, path) in fields {
                let value = path
                    .iter()
                    .fold(&call.arguments, |parent, key| &parent[key]);
                let text = match value {
                    Value::String(text) => header_value(text),
                    Value::Bool(value) => value.to_string(),
                    Value::Number(number) if number.is_i64() || number.is_u64() => {
                        number.to_string()
                    }
                    _ => continue,
                };
                headers.insert_named(&format!("mcp-param-{name}"), text);
            }
        }
    }
}

fn scan(
    schema: &Value,
    path: &mut Vec<String>,
    property: bool,
    result: &mut Annotations,
) -> Result<(), ()> {
    let Some(fields) = schema.as_object() else {
        return Ok(());
    };
    let schema: Annotated = foreign::view(fields);
    if let Some(header) = schema.header {
        let name = header
            .as_str()
            .filter(|name| {
                !name.is_empty()
                    && name
                        .bytes()
                        .all(|b| b.is_ascii_alphanumeric() || b"!#$%&'*+-.^_`|~".contains(&b))
            })
            .ok_or(())?;
        if !property
            || path.is_empty()
            || !matches!(
                schema.kind.as_deref(),
                Some("string" | "integer" | "boolean")
            )
            || result
                .insert(name.to_ascii_lowercase(), path.clone())
                .is_some()
        {
            return Err(());
        }
    }
    for (key, value) in fields {
        match key.as_str() {
            "properties" => {
                if let Some(properties) = value.as_object() {
                    for (name, value) in properties {
                        path.push(name.clone());
                        scan(value, path, property, result)?;
                        path.pop();
                    }
                }
            }
            "default" | "examples" | "const" | "enum" => (),
            _ => match value {
                Value::Array(values) => {
                    for value in values {
                        scan(value, path, false, result)?;
                    }
                }
                _ => scan(value, path, false, result)?,
            },
        }
    }
    Ok(())
}

pub(super) fn header_value(text: &str) -> String {
    let escaped = text.starts_with(' ')
        || text.ends_with(' ')
        || text
            .get(..9)
            .is_some_and(|p| p.eq_ignore_ascii_case("=?base64?"))
            && text.ends_with("?=")
        || text.bytes().any(|b| !(0x20..=0x7e).contains(&b));
    if escaped {
        format!("=?base64?{}?=", base64_encode(text.as_bytes()))
    } else {
        text.into()
    }
}
