use serde_json::{Value, json};
use std::{collections::BTreeMap, sync::LazyLock};

use crate::{NAMESPACE, declared_tools};

#[derive(Debug, PartialEq, Eq)]
pub enum CatalogError {
    Type(String),
    Value(String),
}

struct Tool {
    spec: Value,
    help: String,
}

static TOOLS: LazyLock<BTreeMap<String, Tool>> = LazyLock::new(|| {
    let data: Value =
        serde_json::from_str(include_str!("../data/catalog.json")).unwrap_or_default();
    declared_tools()
        .filter_map(|decl| read_tool(decl, &data))
        .collect()
});

fn read_tool(decl: &Value, data: &Value) -> Option<(String, Tool)> {
    let id = string(decl, "id")?;
    let name = format!("{NAMESPACE}.{id}");
    let doc = string(decl, "doc")?;
    let mut spec = data.get("tools")?.get(id)?.as_object()?.clone();
    let suffix = spec.remove("help_suffix")?;
    let help = format!(
        "{name}{}\n\n{doc}{}",
        spec.get("signature")?.as_str()?,
        suffix.as_str()?
    );
    spec.insert("name".into(), json!(name));
    spec.insert("description".into(), json!(doc));
    spec.insert("tag".into(), decl.get("tag")?.clone());
    let types = data.get("types")?;
    expand(spec.get_mut("returns")?, types)?;
    for field in spec.get_mut("parameters")?.as_array_mut()? {
        expand(field.get_mut("type")?, types)?;
    }
    Some((
        name,
        Tool {
            spec: Value::Object(spec),
            help,
        },
    ))
}

fn string<'a>(value: &'a Value, key: &str) -> Option<&'a str> {
    value.get(key)?.as_str()
}

fn expand(value: &mut Value, types: &Value) -> Option<()> {
    let id = usize::try_from(value.as_u64()?).ok()?;
    *value = types.get(id)?.clone();
    for arg in value.get_mut("arguments")?.as_array_mut()? {
        expand(arg, types)?;
    }
    for field in value.get_mut("fields")?.as_array_mut()? {
        expand(field.get_mut("type")?, types)?;
    }
    Some(())
}

pub fn spec(name: &Value) -> Result<Value, CatalogError> {
    let namespace = || json!({"name": NAMESPACE, "members": TOOLS.values().map(|t| &t.spec).collect::<Vec<_>>()});
    match name {
        Value::Null => Ok(json!([namespace()])),
        Value::String(name) if name == NAMESPACE => Ok(namespace()),
        Value::String(name) => TOOLS
            .get(name)
            .map(|tool| tool.spec.clone())
            .ok_or_else(|| unknown(name, "")),
        Value::Bool(_) | Value::Number(_) | Value::Array(_) | Value::Object(_) => Err(
            CatalogError::Type("Catalog name must be a string or None".into()),
        ),
    }
}

pub fn help(name: &Value) -> Result<String, CatalogError> {
    match name {
        Value::Null => Ok(listing()),
        Value::String(name) if name == "workflow" => Ok(include_str!("../data/workflow.md").into()),
        Value::String(name) if name == NAMESPACE => {
            let mut text = NAMESPACE.to_owned();
            for tool in TOOLS.values() {
                text.push_str("\n\n");
                text.push_str(&tool.help);
            }
            Ok(text)
        }
        Value::String(name) => TOOLS.get(name).map(|tool| tool.help.clone()).ok_or_else(|| unknown(name,
            ". Use spel.help() to list tools or spel.help('spel.command') for browser action syntax, including set viewport.")),
        Value::Bool(_) | Value::Number(_) | Value::Array(_) | Value::Object(_) => Err(CatalogError::Type("Catalog name must be a string".into())),
    }
}

fn listing() -> String {
    let mut listing = "Spel browser tools. Read one with spel.help('spel.<tool>');\n\
        spel.help('spel.command') gives action syntax, including set viewport.\n\
        spel.help('workflow') gives the browser guide.\n"
        .to_owned();
    for (name, tool) in &*TOOLS {
        let summary = string(&tool.spec, "description")
            .and_then(|doc| doc.lines().next())
            .unwrap_or_default();
        listing.push_str(&format!("\n{name} — {summary}"));
    }
    listing
}

fn unknown(name: &str, suffix: &str) -> CatalogError {
    let quote = if name.contains('\'') && !name.contains('"') {
        '"'
    } else {
        '\''
    };
    let mut text = format!("Unknown catalog name: {quote}");
    for ch in name.chars() {
        match ch {
            '\n' => text.push_str("\\n"),
            '\r' => text.push_str("\\r"),
            '\t' => text.push_str("\\t"),
            ch if ch == quote || ch == '\\' => {
                text.push('\\');
                text.push(ch);
            }
            ch if ch.is_control() || (ch.is_whitespace() && ch != ' ') => {
                let code = u32::from(ch);
                let escape = match code {
                    0..=0xff => format!("\\x{code:02x}"),
                    0x100..=0xffff => format!("\\u{code:04x}"),
                    _ => format!("\\U{code:08x}"),
                };
                text.push_str(&escape);
            }
            ch => text.push(ch),
        }
    }
    text.push(quote);
    text.push_str(suffix);
    CatalogError::Value(text)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn catalog_matches_python_offline_tools() {
        let fixture: Value =
            serde_json::from_str(include_str!("../data/python-parity.json")).unwrap();
        assert_eq!(help(&Value::Null).unwrap(), fixture["listing"]);
        assert_eq!(help(&json!("spel.snapshot")).unwrap(), fixture["help"]);
        assert_eq!(spec(&json!("spel.snapshot")).unwrap(), fixture["spec"]);
        let namespace = spec(&json!("spel")).unwrap();
        assert_eq!(spec(&Value::Null).unwrap(), json!([&namespace]));
        assert_eq!(namespace["members"].as_array().unwrap().len(), 23);
        for row in fixture["errors"].as_array().unwrap() {
            let error = if row[0] == "help" {
                help(&row[1]).unwrap_err()
            } else {
                spec(&row[1]).unwrap_err()
            };
            let want = row[3].as_str().unwrap().into();
            assert_eq!(
                error,
                if row[2] == "TypeError" {
                    CatalogError::Type(want)
                } else {
                    CatalogError::Value(want)
                }
            );
        }
    }
}
