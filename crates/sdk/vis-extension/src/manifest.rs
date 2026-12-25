//! Generate a declaration on the developer's machine, never at install time.

use schemars::{JsonSchema, generate::SchemaSettings};
use serde_json::{Value, json};
use std::{collections::BTreeMap, ffi::OsStr, fs, path::Path};

use crate::{Error, Extension, Result};

/// The argument schema used by manifest generation. Derive `ExtensionArgs` on a
/// named struct; nested field types implement `schemars::JsonSchema`.
pub trait ExtensionArgs {
    fn schema() -> Value;
}

#[doc(hidden)]
pub fn schema<T: JsonSchema>() -> Value {
    settings()
        .for_deserialize()
        .into_generator()
        .into_root_schema_for::<T>()
        .to_value()
}

fn settings() -> SchemaSettings {
    SchemaSettings::draft2020_12().with(|settings| {
        settings.inline_subschemas = true;
    })
}

#[doc(hidden)]
pub fn tool_declaration<A: ExtensionArgs, T: JsonSchema>(id: &str, doc: &str) -> Result<Value> {
    let mut arguments = A::schema();
    arguments.sort_all_objects();
    let mut result = SchemaSettings::draft2020_12()
        .for_serialize()
        .into_generator()
        .into_root_schema_for::<T>()
        .to_value();
    if let Some(fields) = result.as_object_mut() {
        fields.remove("$schema");
        fields.remove("title");
    }
    let fields = arguments.get("properties").and_then(Value::as_object);
    if fields.is_none() && arguments.get("type").and_then(Value::as_str) != Some("object") {
        return Err(Error::Declaration(format!(
            "Use object arguments for {id}."
        )));
    }
    let mut parameters = Vec::new();
    for (name, field) in fields.into_iter().flatten() {
        parameters.push(parameter(name, field, arguments.get("required"))?);
    }
    Ok(json!({"id": id, "doc": doc, "parameters": parameters, "result": result}))
}

fn parameter(name: &str, field: &Value, required: Option<&Value>) -> Result<Value> {
    if let Some(problem) = vis_contract::naming::duration_parameter(name) {
        return Err(Error::Declaration(problem));
    }
    let mut types = std::collections::BTreeSet::new();
    json_types(field, &mut types);
    if types.is_empty() {
        return Err(Error::Declaration(format!(
            "Cannot lower parameter {name} to JSON types."
        )));
    }
    let kind = if types.len() == 1 {
        json!(types.first())
    } else {
        json!(types)
    };
    let required = required
        .and_then(Value::as_array)
        .is_some_and(|rows| rows.iter().any(|row| row == name));
    let mut row = serde_json::Map::from_iter([
        ("name".into(), json!(name)),
        ("required".into(), json!(required)),
        ("type".into(), kind),
    ]);
    for (source, dest) in [
        ("description", "doc"),
        ("x-vis-aliases", "aliases"),
        ("default", "default"),
    ] {
        if let Some(value) = field
            .get(source)
            .filter(|_| source != "default" || !required)
        {
            row.insert(dest.into(), value.clone());
        }
    }
    Ok(Value::Object(row))
}

fn json_types<'a>(field: &'a Value, types: &mut std::collections::BTreeSet<&'a str>) {
    if let Some(kind) = field.get("type").and_then(Value::as_str) {
        types.insert(kind);
    } else if let Some(kinds) = field.get("type").and_then(Value::as_array) {
        types.extend(kinds.iter().filter_map(Value::as_str));
    } else if let Some(choices) = field
        .get("anyOf")
        .and_then(Value::as_array)
        .or_else(|| field.get("oneOf").and_then(Value::as_array))
    {
        for choice in choices {
            json_types(choice, types);
        }
    } else if field == true
        || field.as_object().is_some_and(|row| {
            row.keys()
                .all(|key| matches!(key.as_str(), "description" | "default" | "x-vis-aliases"))
        })
    {
        types.extend([
            "null", "boolean", "integer", "number", "string", "array", "object",
        ]);
    }
}

/// Merge tool rows, the prompt and the context callback into caller-supplied
/// package metadata. Implementation selection belongs to the package contract.
pub fn declaration(extension: &Extension, mut metadata: Value) -> Result<Value> {
    extension.validate()?;
    let Some(map) = metadata.as_object_mut() else {
        return Err(Error::Declaration(
            "Manifest metadata must be an object.".into(),
        ));
    };
    if map.contains_key("tools")
        || map.contains_key("groups")
        || (extension.prompt.is_some() && map.contains_key("prompt"))
        || (extension.context.is_some() && map.contains_key("context"))
    {
        return Err(Error::Declaration(
            "The SDK supplies tools, the prompt and the context callback.".into(),
        ));
    }
    let mut definitions = match map.remove("$defs") {
        Some(Value::Object(definitions)) => definitions,
        None => serde_json::Map::new(),
        _ => return Err(Error::Declaration("Use a $defs object.".into())),
    };
    let mut tools = Vec::new();
    let mut groups = BTreeMap::<_, Vec<_>>::new();
    for (index, tool) in extension.tools.values().enumerate() {
        let mut row = tool.declaration()?;
        if let Some(result) = row.get_mut("result") {
            collect_definitions(index, result, &mut definitions)?;
        }
        if let Some(namespace) = tool.namespace() {
            groups.entry(namespace).or_default().push(row);
        } else {
            tools.push(row);
        }
    }
    map.insert("tools".into(), json!(tools));
    if !groups.is_empty() {
        let groups: Vec<_> = groups
            .into_iter()
            .map(|(namespace, methods)| json!({"namespace": namespace, "methods": methods}))
            .collect();
        map.insert("groups".into(), json!(groups));
    }
    if !definitions.is_empty() {
        if definitions.len() > 128 {
            return Err(Error::Declaration(
                "Use no more than 128 result definitions.".into(),
            ));
        }
        map.insert("$defs".into(), Value::Object(definitions));
    }
    add_prompt_and_context(extension, map)?;
    metadata.sort_all_objects();
    Ok(metadata)
}

fn add_prompt_and_context(
    extension: &Extension,
    map: &mut serde_json::Map<String, Value>,
) -> Result<()> {
    if let Some(prompt) = &extension.prompt {
        map.insert("prompt".into(), json!(prompt));
    }
    if extension.context.is_some() {
        map.insert("context".into(), json!({"handler": "context"}));
    }
    if !map.contains_key("prompt") && !extension.tools.is_empty() {
        return Err(Error::Declaration(
            "An extension with tools needs a prompt.".into(),
        ));
    }
    Ok(())
}

// A result is embedded in an extension document, so its local definitions become
// package definitions. Use short per-tool keys to avoid name collisions.
fn collect_definitions(
    index: usize,
    result: &mut Value,
    definitions: &mut serde_json::Map<String, Value>,
) -> Result<()> {
    // Give each result type the same key with or without serde_json/preserve_order.
    result.sort_all_objects();
    let Some(Value::Object(local)) = result.as_object_mut().and_then(|row| row.remove("$defs"))
    else {
        return Ok(());
    };
    let names: BTreeMap<_, _> = local
        .keys()
        .enumerate()
        .map(|(item, key)| {
            let pointer = key.replace('~', "~0").replace('/', "~1");
            (pointer, format!("sdk_{index}_{item}"))
        })
        .collect();
    relocate_refs(result, &names);
    for (key, mut schema) in local {
        relocate_refs(&mut schema, &names);
        let pointer = key.replace('~', "~0").replace('/', "~1");
        let name = names
            .get(&pointer)
            .ok_or_else(|| Error::Declaration("Missing result definition name.".into()))?;
        if definitions.insert(name.clone(), schema).is_some() {
            return Err(Error::Declaration(
                "Result definition name collides with SDK output.".into(),
            ));
        }
    }
    Ok(())
}

fn relocate_refs(value: &mut Value, names: &BTreeMap<String, String>) {
    match value {
        Value::Object(row) => {
            if let Some(reference) = row.get_mut("$ref")
                && let Some(local) = reference
                    .as_str()
                    .and_then(|text| text.strip_prefix("#/$defs/"))
            {
                let (name, tail) = local.split_at(local.find('/').unwrap_or(local.len()));
                if let Some(key) = names.get(name) {
                    *reference = json!(format!("#/$defs/{key}{tail}"));
                }
            }
            for child in row.values_mut() {
                relocate_refs(child, names);
            }
        }
        Value::Array(rows) => rows
            .iter_mut()
            .for_each(|child| relocate_refs(child, names)),
        Value::Null | Value::Bool(_) | Value::Number(_) | Value::String(_) => (),
    }
}

/// Handle `manifest [--check]`. Return false if the first argument is not
/// `manifest`. Compare exact bytes in check mode; never rewrite them.
pub fn command(extension: &Extension, metadata: Value, path: impl AsRef<Path>) -> Result<bool> {
    let mut args = std::env::args_os().skip(1);
    if args.next().as_deref() != Some(OsStr::new("manifest")) {
        return Ok(false);
    }
    let check = match (args.next(), args.next()) {
        (None, None) => false,
        (Some(flag), None) if flag == "--check" => true,
        _ => return Err(Error::Declaration("Use manifest [--check].".into())),
    };
    emit(extension, metadata, path, check)?;
    Ok(true)
}

pub fn emit(
    extension: &Extension,
    metadata: Value,
    path: impl AsRef<Path>,
    check: bool,
) -> Result<()> {
    let mut content = serde_json::to_vec_pretty(&declaration(extension, metadata)?)
        .map_err(|_| Error::InvalidResult)?;
    content.push(b'\n');
    if !check {
        fs::write(path, content)?;
    } else if fs::read(path)? != content {
        return Err(Error::Declaration(
            "The manifest differs. Run the manifest command to update it.".into(),
        ));
    }
    Ok(())
}
