//! Check the extension declaration before it can claim a name or bind.

use serde::Deserialize;
use serde_json::{Map, Value};
use std::sync::LazyLock;

/// The rules of the declaration. Each rule is a JSON Schema, so its keywords stay JSON.
#[derive(Deserialize)]
struct Rules {
    body: Value,
    refs: Map<String, Value>,
}

#[expect(
    clippy::expect_used,
    reason = "the build embeds these rules and a test reads them"
)]
static RULES: LazyLock<Rules> = LazyLock::new(|| {
    let source =
        vis_codec::compression::decompress(include_bytes!("rules.gen.json.zst"), 128 << 10)
            .expect("compressed extension rules");
    serde_json::from_slice(&source).expect("generated extension rules")
});

pub(in crate::host::extensions::package) fn accepts(value: &Value) -> bool {
    check(&RULES.body, value)
}

/// Name the part of a refused declaration that breaks its rule, without its value.
pub(super) fn broken_part(value: &Value) -> String {
    let rules = RULES.body.get("properties");
    for (field, part) in value.as_object().into_iter().flatten() {
        let Some(rule) = rules.and_then(|rules| rules.get(field)) else {
            return format!("The field {field:?}");
        };
        if check(rule, part) {
            continue;
        }
        let rows = part.as_array().map_or(&[][..], Vec::as_slice);
        let row = rows
            .iter()
            .position(|row| rule.get("items").is_some_and(|rule| !check(rule, row)));
        return match row {
            Some(index) => format!("Entry {} of {field:?}", index.saturating_add(1)),
            None => format!("The field {field:?}"),
        };
    }
    "The declaration".into()
}

fn bounds(rule: &Value, size: usize, low: &str, high: &str) -> bool {
    let limit = |key: &str| rule.get(key).and_then(Value::as_u64);
    limit(low).is_none_or(|n| size as u64 >= n) && limit(high).is_none_or(|n| size as u64 <= n)
}

fn kind(tag: &str, value: &Value) -> bool {
    match tag {
        "null" => value.is_null(),
        "object" => value.is_object(),
        "array" => value.is_array(),
        "number" => value.is_number(),
        "string" => value.is_string(),
        "boolean" => value.is_boolean(),
        "integer" => value.as_f64().is_some_and(|n| n.fract() == 0.0),
        _ => false,
    }
}

fn distinct(values: &[Value]) -> bool {
    !values
        .iter()
        .enumerate()
        .any(|(i, v)| values.get(..i).is_some_and(|before| before.contains(v)))
}

fn check(rule: &Value, value: &Value) -> bool {
    if let Some(accept) = rule.as_bool() {
        return accept;
    }
    if rule
        .get("$ref")
        .and_then(Value::as_str)
        .is_some_and(|key| RULES.refs.get(key).is_none_or(|r| !check(r, value)))
        || rule.get("meta").and_then(Value::as_bool) == Some(true) && !result_schema(value)
        || rule.get("const").is_some_and(|c| c != value)
        || rule
            .get("enum")
            .and_then(Value::as_array)
            .is_some_and(|rows| !rows.contains(value))
        || rule.get("not").is_some_and(|r| check(r, value))
    {
        return false;
    }
    if let Some(types) = rule.get("type")
        && match types.as_array() {
            Some(tags) => !tags
                .iter()
                .any(|tag| kind(tag.as_str().unwrap_or(""), value)),
            None => !kind(types.as_str().unwrap_or(""), value),
        }
    {
        return false;
    }
    if rule
        .get("allOf")
        .and_then(Value::as_array)
        .is_some_and(|choices| choices.iter().any(|r| !check(r, value)))
        || rule
            .get("anyOf")
            .and_then(Value::as_array)
            .is_some_and(|choices| !choices.iter().any(|r| check(r, value)))
        || rule
            .get("oneOf")
            .and_then(Value::as_array)
            .is_some_and(|choices| choices.iter().filter(|r| check(r, value)).take(2).count() != 1)
    {
        return false;
    }
    if let Some(condition) = rule.get("if")
        && let Some(branch) = rule.get(if check(condition, value) {
            "then"
        } else {
            "else"
        })
        && !check(branch, value)
    {
        return false;
    }
    if let Some(fields) = value.as_object() {
        let has = |names: Option<&Value>| {
            names.and_then(Value::as_array).is_none_or(|list| {
                list.iter()
                    .all(|n| fields.contains_key(n.as_str().unwrap_or("")))
            })
        };
        return bounds(rule, fields.len(), "minProperties", "maxProperties")
            && has(rule.get("required"))
            && rule
                .get("dependentRequired")
                .and_then(Value::as_object)
                .is_none_or(|deps| {
                    deps.iter()
                        .all(|(name, list)| !fields.contains_key(name) || has(Some(list)))
                })
            && fields.iter().all(|(name, item)| {
                rule.get("propertyNames")
                    .is_none_or(|r| check(r, &Value::String(name.clone())))
                    && rule
                        .get("properties")
                        .and_then(|properties| properties.get(name))
                        .or_else(|| rule.get("additionalProperties"))
                        .is_none_or(|r| check(r, item))
            });
    }
    if let Some(items) = value.as_array() {
        return bounds(rule, items.len(), "minItems", "maxItems")
            && (rule.get("uniqueItems").and_then(Value::as_bool) != Some(true) || distinct(items))
            && rule
                .get("items")
                .is_none_or(|r| items.iter().all(|v| check(r, v)));
    }
    if let Some(s) = value.as_str() {
        return bounds(rule, s.chars().count(), "minLength", "maxLength")
            && rule
                .get("pattern")
                .and_then(Value::as_str)
                .is_none_or(|p| pattern(p, s));
    }
    value.as_f64().is_none_or(|n| {
        let limit = |key: &str| rule.get(key).and_then(Value::as_f64);
        limit("minimum").is_none_or(|min| n >= min) && limit("maximum").is_none_or(|max| n <= max)
    })
}

fn result_schema(value: &Value) -> bool {
    if value.is_boolean() {
        return true;
    }
    let Some(rows) = value.as_object() else {
        return false;
    };
    rows.iter().all(|(key, item)| {
        let list = |predicate: fn(&Value) -> bool| {
            item.as_array()
                .is_some_and(|rows| !rows.is_empty() && rows.iter().all(predicate))
        };
        let text = |v: &Value| v.is_string();
        let types = |v: &Value| {
            matches!(
                v.as_str(),
                Some("array" | "boolean" | "integer" | "null" | "number" | "object" | "string")
            )
        };
        match key.as_str() {
            "type" => types(item) || list(types) && item.as_array().is_some_and(|v| distinct(v)),
            "$schema" | "$id" | "$anchor" | "$dynamicAnchor" | "$ref" | "$dynamicRef"
            | "$comment" | "format" | "pattern" | "title" | "description" | "contentEncoding"
            | "contentMediaType" => text(item),
            "uniqueItems" | "readOnly" | "writeOnly" | "deprecated" => item.is_boolean(),
            "multipleOf" => item.as_f64().is_some_and(|n| n > 0.0),
            "minimum" | "maximum" | "exclusiveMinimum" | "exclusiveMaximum" => item.is_number(),
            "minItems" | "maxItems" | "minProperties" | "maxProperties" | "minLength"
            | "maxLength" | "minContains" | "maxContains" => {
                item.as_f64().is_some_and(|n| n >= 0.0 && n.fract() == 0.0)
            }
            "required" => item
                .as_array()
                .is_some_and(|v| distinct(v) && v.iter().all(text)),
            "examples" | "enum" => item.is_array(),
            "allOf" | "anyOf" | "oneOf" | "prefixItems" => list(result_schema),
            "$defs" | "definitions" | "properties" | "patternProperties" | "dependentSchemas" => {
                item.as_object()
                    .is_some_and(|m| m.values().all(result_schema))
            }
            "dependentRequired" => item.as_object().is_some_and(|m| {
                m.values().all(|v| {
                    v.as_array()
                        .is_some_and(|v| distinct(v) && v.iter().all(text))
                })
            }),
            "items"
            | "additionalProperties"
            | "propertyNames"
            | "contains"
            | "unevaluatedItems"
            | "unevaluatedProperties"
            | "not"
            | "if"
            | "then"
            | "else"
            | "contentSchema" => result_schema(item),
            _ => true,
        }
    })
}

fn pattern(rule: &str, s: &str) -> bool {
    let no_line = || !s.contains(['\r', '\n']);
    let visible = |c: char| c >= ' ' && c != '\u{7f}';
    let alpha = |b: u8| b.is_ascii_alphabetic() || b == b'_';
    let name = |b: u8| alpha(b) || b.is_ascii_digit();
    let slug = |b: u8| b.is_ascii_lowercase() || b.is_ascii_digit();
    let word = || !s.is_empty() && !s.chars().any(whitespace);
    let lower = || s.as_bytes().first().is_some_and(u8::is_ascii_lowercase);
    let plain = |b: u8| b.is_ascii_alphanumeric() || b == b'_';
    match rule {
        r"[\r\n\u2028\u2029]" => s.contains(['\r', '\n', '\u{2028}', '\u{2029}']),
        r"\S" => s.chars().any(|c| !whitespace(c)),
        r"^/" => s.starts_with('/'),
        r"^[!-~]$" => matches!(s.as_bytes(), [b] if b.is_ascii_graphic()),
        r"^[A-Za-z0-9_][A-Za-z0-9_.-]*(?![\s\S])" => {
            s.as_bytes().first().is_some_and(|b| plain(*b))
                && s.bytes().all(|b| plain(b) || b == b'.' || b == b'-')
        }
        r"^[A-Za-z_][A-Za-z0-9_-]*$" => {
            s.as_bytes().first().is_some_and(|&b| alpha(b))
                && s.bytes().all(|b| name(b) || b == b'-')
        }
        r"^[A-Za-z_][A-Za-z0-9_]*$" => {
            s.as_bytes().first().is_some_and(|&b| alpha(b)) && s.bytes().all(name)
        }
        r"^(?:\*|(?:\*\.)?[A-Za-z0-9](?:[A-Za-z0-9-]*[A-Za-z0-9])?(?:\.[A-Za-z0-9](?:[A-Za-z0-9-]*[A-Za-z0-9])?)*)$" => {
            s == "*"
                || s.strip_prefix("*.").unwrap_or(s).split('.').all(|label| {
                    let bytes = label.as_bytes();
                    bytes.first().is_some_and(u8::is_ascii_alphanumeric)
                        && bytes.last().is_some_and(u8::is_ascii_alphanumeric)
                        && bytes
                            .iter()
                            .all(|b| b.is_ascii_alphanumeric() || *b == b'-')
                })
        }
        r"^[^/\s]+$" => word() && !s.contains('/'),
        r"^[^\r\n]*\S[^\r\n]*$" => no_line() && s.chars().any(|c| !whitespace(c)),
        r"^[^\r\n]+$" => !s.is_empty() && no_line(),
        r"^\S+$" | r"^[^\s]+$" => word(),
        r"^[^\u0000-\u001f\u007f]*$" => s.chars().all(visible),
        r"^[^_]" => !s.is_empty() && !s.starts_with('_'),
        r"^[a-z0-9]+(-[a-z0-9]+)*$" | r"^[a-z0-9]+(?:-[a-z0-9]+)*$" => s
            .split('-')
            .all(|part| !part.is_empty() && part.bytes().all(slug)),
        r"^[a-z0-9][a-z0-9._-]{0,63}$" => {
            s.len() <= 64
                && s.as_bytes().first().is_some_and(|b| slug(*b))
                && s.bytes().all(|b| slug(b) || b"._-".contains(&b))
        }
        r"^[a-z][a-z0-9-]{0,39}$" => {
            lower() && s.len() <= 40 && s.bytes().all(|b| slug(b) || b == b'-')
        }
        r"^[a-z][a-z0-9]*(?:_[a-z0-9]+)*$" => {
            lower()
                && s.split('_')
                    .all(|part| !part.is_empty() && part.bytes().all(slug))
        }
        r"^[a-z][a-z0-9_]*$" => lower() && s.bytes().all(|b| slug(b) || b == b'_'),
        r"^(?!/|[A-Za-z]:|(?:[^/#]*/)*\.\.(?:/|#|$))[^#\\\x00-\x1f\x7f]{1,1024}(?:#[^\x00-\x1f\x7f-\x9f]{1,1024})?$(?![\s\S])" =>
        {
            let (path, suffix) = s.split_once('#').map_or((s, None), |(p, t)| (p, Some(t)));
            let drive = matches!(path.as_bytes(), [d, b':', ..] if d.is_ascii_alphabetic());
            !path.starts_with('/')
                && !drive
                && !path.contains('\\')
                && (1..=1024).contains(&path.chars().count())
                && path.chars().all(visible)
                && path.split('/').all(|part| part != "..")
                && suffix.is_none_or(|s| {
                    (1..=1024).contains(&s.chars().count()) && s.chars().all(|c| !c.is_control())
                })
        }
        r"^(?:(?!\.{1,2}(?:/|$)|(?:\.git|\.venv(?:-[^/]*)?|venv|__pycache__|node_modules|\.DS_Store)(?:/|$)|\.env)[^\\/:\u0000-\u001f\u007f]+/)*(?!\.{1,2}$|(?:\.git|\.venv(?:-[^/]*)?|venv|__pycache__|node_modules|\.DS_Store)$|\.env)[^\\/:\u0000-\u001f\u007f]+$" => {
            !s.contains(['\\', ':'])
                && s.chars().all(visible)
                && s.split('/').all(|p| {
                    !matches!(
                        p,
                        "" | "."
                            | ".."
                            | ".git"
                            | ".venv"
                            | "venv"
                            | "__pycache__"
                            | "node_modules"
                            | ".DS_Store"
                    ) && !p.starts_with(".venv-")
                        && !p.starts_with(".env")
                })
        }
        _ => false,
    }
}

fn whitespace(value: char) -> bool {
    matches!(value, '\t'..='\r' | ' ' | '\u{a0}' | '\u{1680}' | '\u{2000}'..='\u{200a}'
        | '\u{2028}' | '\u{2029}' | '\u{202f}' | '\u{205f}' | '\u{3000}' | '\u{feff}')
}
