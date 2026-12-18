//! Closed schema subset for direct calls. Reject unknown constraints rather
//! than ignoring them. No free-form result strings, dynamic keys or file URLs.
use super::{
    Limits, Map, Value,
    arguments::{self, Fields},
};

type Object = Map<String, Value>;

/// Decode before a normal JSON map can discard duplicate worker fields.
pub fn frame(raw: &[u8]) -> Option<Value> {
    arguments::input::object(raw).map(Value::Object)
}

/// Validate both schemas before starting a process, including absent branches.
pub fn input(
    fields: &Fields,
    input: &Object,
    output: &Object,
    limits: Limits,
    raw: &[u8],
    handle: Option<&str>,
) -> Option<Object> {
    schema(input, 0)?;
    disclosure(output)?;
    let args = arguments::bind_raw(fields, input, limits.input_bytes.get(), raw)?;
    object(input, &args, handle)?;
    Some(args)
}

/// Review whole results, not just leaf types: even array lengths or omitted
/// keys could otherwise disclose worker state. Only a live handle is dynamic.
fn disclosure(s: &Object) -> Option<()> {
    if s.contains_key("format") {
        return schema(s, 0);
    }
    let choices = s.get("enum")?.as_array()?;
    if choices.is_empty() {
        return None;
    }
    if s.get("type")? == "string" {
        return schema(s, 0);
    }
    let mut shape = s.clone();
    shape.remove("enum");
    schema(&shape, 0)?;
    choices
        .iter()
        .try_for_each(|choice| check(&shape, choice, None))
}

/// Deliver the host's approved copy, never the worker's representation.
/// The byte budget covers the JSON value delivered, not protocol framing.
pub fn output(
    schema_map: &Object,
    limits: Limits,
    value: &Value,
    handle: Option<&str>,
) -> Option<Value> {
    disclosure(schema_map)?;
    let approved = if schema_map.contains_key("format") {
        check(schema_map, value, handle)?;
        Value::String(handle?.into())
    } else {
        schema_map
            .get("enum")?
            .as_array()?
            .iter()
            .find(|approved| *approved == value)?
            .clone()
    };
    (serde_json::to_vec(&approved).ok()?.len() as u64 <= limits.output_bytes.get())
        .then_some(approved)
}

fn token(name: &str) -> bool {
    (1..=128).contains(&name.len())
        && name
            .bytes()
            .all(|c| c.is_ascii_alphanumeric() || matches!(c, b'_' | b'-'))
}

fn schema(s: &Object, depth: usize) -> Option<()> {
    if depth > 16 {
        return None;
    }
    let allowed: &[&str] = match s.get("type")?.as_str()? {
        "object" => {
            if s.get("additionalProperties")? != false {
                return None;
            }
            let properties = s.get("properties")?.as_object()?;
            for (name, child) in properties {
                if !token(name) {
                    return None;
                }
                schema(child.as_object()?, depth + 1)?;
            }
            if let Some(required) = s.get("required") {
                let mut seen = std::collections::BTreeSet::new();
                for name in required.as_array()? {
                    let name = name.as_str()?;
                    if !properties.contains_key(name) || !seen.insert(name) {
                        return None;
                    }
                }
            }
            &["properties", "required", "additionalProperties"]
        }
        "array" => {
            s.get("maxItems")?.as_u64()?;
            schema(s.get("items")?.as_object()?, depth + 1)?;
            &["items", "maxItems"]
        }
        "string" if s.get("format").is_some_and(|v| v == "artifact") => &["format"],
        "string" => {
            let choices = s.get("enum")?.as_array()?;
            if choices.is_empty() || !choices.iter().all(|v| v.as_str().is_some_and(token)) {
                return None;
            }
            &["enum"]
        }
        "integer" | "boolean" | "null" => &[],
        _ => return None,
    };
    s.keys()
        .all(|key| key == "type" || allowed.contains(&key.as_str()))
        .then_some(())
}

fn object(s: &Object, fields: &Object, handle: Option<&str>) -> Option<()> {
    if let Some(required) = s.get("required") {
        for name in required.as_array()? {
            fields.get(name.as_str()?)?;
        }
    }
    let properties = s.get("properties")?.as_object()?;
    for (name, value) in fields {
        check(properties.get(name)?.as_object()?, value, handle)?;
    }
    Some(())
}

fn check(s: &Object, value: &Value, handle: Option<&str>) -> Option<()> {
    match s.get("type")?.as_str()? {
        "object" => object(s, value.as_object()?, handle),
        "array" => {
            let items = value.as_array()?;
            if items.len() as u64 > s.get("maxItems")?.as_u64()? {
                return None;
            }
            let item = s.get("items")?.as_object()?;
            items.iter().try_for_each(|v| check(item, v, handle))
        }
        "string" if s.contains_key("format") => {
            let id = handle?;
            (id.len() == 36
                && id.bytes().enumerate().all(|(i, c)| {
                    if matches!(i, 8 | 13 | 18 | 23) {
                        c == b'-'
                    } else {
                        c.is_ascii_hexdigit()
                    }
                })
                && value.as_str()? == id)
                .then_some(())
        }
        "string" => s.get("enum")?.as_array()?.contains(value).then_some(()),
        "integer" => value.as_i64().map(|_| ()),
        "boolean" => value.as_bool().map(|_| ()),
        "null" => value.as_null(),
        _ => None,
    }
}

#[cfg(test)]
mod tests;
