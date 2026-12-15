//! Mirror only valid tool arguments named by a stateless HTTP tool schema.

use serde_json::Value;
use std::collections::BTreeMap;
use vis_codec::base64::base64_encode;
use vis_llm_providers::ports::Headers;

#[derive(Default)]
pub(super) struct Parameters(BTreeMap<String, Annotations>);

type Annotations = BTreeMap<String, Vec<String>>;

impl Parameters {
    pub(super) fn admit(&mut self, tools: &mut Vec<Value>) {
        tools.retain(|tool| {
            let mut annotations = Annotations::new();
            if scan(
                &tool["inputSchema"],
                &mut Vec::new(),
                true,
                &mut annotations,
            )
            .is_err()
            {
                return false;
            }
            if let Some(name) = tool["name"].as_str()
                && !annotations.is_empty()
            {
                self.0.insert(name.into(), annotations);
            }
            true
        });
    }

    pub(super) fn write(&self, params: &Value, headers: &mut Headers) {
        if let Some(fields) = params["name"].as_str().and_then(|name| self.0.get(name)) {
            for (name, path) in fields {
                let value = path
                    .iter()
                    .fold(&params["arguments"], |parent, key| &parent[key]);
                let text = match value {
                    Value::String(text) => header_value(text),
                    Value::Bool(value) => value.to_string(),
                    Value::Number(number) if number.is_i64() || number.is_u64() => {
                        number.to_string()
                    }
                    _ => continue,
                };
                headers.insert(format!("mcp-param-{name}"), text);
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
    if let Some(name) = fields.get("x-mcp-header") {
        let name = name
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
                schema["type"].as_str(),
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
