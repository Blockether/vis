//! Reads the body of a request as its type of the contract.
use super::ApiError;
use crate::rules::{Fault, Shape};
use serde::de::DeserializeOwned;
use serde_json::{Value, error::Category};
use std::fmt::Write as _;
use vis_contract::open::Object;

/// The object in `body`. An empty body is an object without keys.
///
/// The refusal names the wrong field and what it takes. It never repeats what the client sent,
/// because that can be a secret.
pub(super) fn read<T: DeserializeOwned>(body: &[u8]) -> Result<T, ApiError> {
    let body = trimmed(body);
    // A struct also reads a list of its fields.
    if body.first() != Some(&b'{') {
        return Err(refused("The body must be a JSON object."));
    }
    serde_json::from_slice(body).map_err(|error| refused(&reason(body, &error)))
}

/// The object in `body`, when it also keeps the bounds of `shape`.
pub(super) fn checked<T: DeserializeOwned>(body: &[u8], shape: Shape) -> Result<T, ApiError> {
    let read = read(body);
    let value: Value = serde_json::from_slice(trimmed(body)).unwrap_or_default();
    let broken = match &read {
        Ok(_) => shape.bound(&value),
        // A type knows no exact place of a field that misses in one of its variants.
        Err(_) => shape.fault(&value).filter(is_about_name),
    };
    broken.map_or(read, |fault| Err(refused(&bound(&fault))))
}

fn is_about_name(fault: &Fault) -> bool {
    matches!(fault.keyword, "additionalProperties" | "required")
}

/// The arguments `args` of a call as their type, when they keep the bounds of `shape`.
pub(crate) fn arguments<T: DeserializeOwned>(args: &Object, shape: Shape) -> Result<T, ApiError> {
    checked(&vis_codec::json::to_vec(args).unwrap_or_default(), shape)
}

/// The body without the space before it. An empty one is an object without keys.
fn trimmed(body: &[u8]) -> &[u8] {
    let start = body.iter().position(|byte| !byte.is_ascii_whitespace());
    start.and_then(|start| body.get(start..)).unwrap_or(b"{}")
}

/// `triggers[0].seconds: the number is less than the minimum 60.`
fn bound(fault: &Fault) -> String {
    let mut place = String::new();
    for part in fault.path.split('/').skip(1) {
        let part = part.replace("~1", "/").replace("~0", "~");
        // Text takes each write.
        let _ = match part.parse::<usize>() {
            Ok(index) => write!(place, "[{index}]"),
            Err(_) if place.is_empty() => write!(place, "{part}"),
            Err(_) => write!(place, ".{part}"),
        };
    }
    let known = match fault.keyword {
        "required" => Some("is missing"),
        "additionalProperties" => Some("is not a known field"),
        _ => None,
    };
    if let (Some(message), Some((_, name))) = (known, fault.values.first()) {
        let dot = if place.is_empty() { "" } else { "." };
        return format!("{place}{dot}{name} {message}.");
    }
    let place = if place.is_empty() { "The body" } else { &place };
    let (_, message) = fault.message();
    format!("{place}: {message}.")
}

fn refused(message: &str) -> ApiError {
    ApiError::new(400, "invalid-request", message).public(message)
}

fn reason(body: &[u8], error: &serde_json::Error) -> String {
    if error.classify() != Category::Data {
        return "The body is not valid JSON.".into();
    }
    let place = path(body.get(..offset(body, error)).unwrap_or(body));
    let text = error.to_string();
    for (start, fault) in [
        ("missing field `", "is missing"),
        ("unknown field `", "is not a known field"),
    ] {
        if let Some(rest) = text.strip_prefix(start) {
            let name = rest.split('`').next().unwrap_or_default();
            // The place of an unknown field has its name already.
            let outer = place.strip_suffix(name).unwrap_or(&place);
            let outer = outer.strip_suffix('.').unwrap_or(outer);
            let dot = if outer.is_empty() { "" } else { "." };
            return format!("{outer}{dot}{name} {fault}.");
        }
    }
    let place = if place.is_empty() { "The body" } else { &place };
    let wanted = text
        .rsplit_once("expected ")
        .map(|(_, rest)| rest.split(" at line ").next().unwrap_or(rest));
    match wanted {
        Some(wanted) => format!("{place} must be {}.", words(wanted)),
        None => format!("{place} is not valid."),
    }
}

/// What a Rust type is to the reader of a refusal.
fn words(wanted: &str) -> &str {
    match wanted {
        "i64" | "i32" | "isize" => "a whole number",
        "u64" | "u32" | "u16" | "u8" | "usize" => "a whole number of at least 0",
        "f64" | "f32" => "a number",
        "a sequence" => "a list",
        "a map" => "an object",
        wanted if wanted.starts_with("struct ") => "an object",
        wanted => wanted,
    }
}

/// The bytes before the place of `error`.
fn offset(body: &[u8], error: &serde_json::Error) -> usize {
    let lines = body.split_inclusive(|byte| *byte == b'\n');
    let before = lines.take(error.line().saturating_sub(1));
    before.map(<[u8]>::len).sum::<usize>() + error.column()
}

enum Level<'a> {
    Object { key: &'a [u8], is_key_next: bool },
    List { index: usize },
}

/// The path to the end of `text`, which is the start of a JSON text: `attachments[2].size`.
fn path(text: &[u8]) -> String {
    let mut levels: Vec<Level<'_>> = Vec::new();
    let mut rest = text;
    while let Some((&byte, after)) = rest.split_first() {
        rest = after;
        match (byte, levels.last_mut()) {
            (b'{', _) => levels.push(Level::Object {
                key: b"",
                is_key_next: true,
            }),
            (b'[', _) => levels.push(Level::List { index: 0 }),
            (b'}' | b']', _) => {
                levels.pop();
            }
            (b',', Some(Level::Object { is_key_next, .. })) => *is_key_next = true,
            (b',', Some(Level::List { index })) => *index += 1,
            (b'"', level) => {
                let end = quoted(after);
                if let Some(Level::Object { key, is_key_next }) = level
                    && std::mem::take(is_key_next)
                {
                    *key = after.get(..end).unwrap_or(after);
                }
                rest = after.get(end + 1..).unwrap_or_default();
            }
            _ => {}
        }
    }
    let mut out = String::new();
    for level in &levels {
        // Text takes each write.
        let _ = match level {
            Level::Object { key: b"", .. } => Ok(()),
            Level::Object { key, .. } => {
                let dot = if out.is_empty() { "" } else { "." };
                write!(out, "{dot}{}", String::from_utf8_lossy(key))
            }
            Level::List { index } => write!(out, "[{index}]"),
        };
    }
    out
}

/// The length of the text up to its closing quote.
fn quoted(text: &[u8]) -> usize {
    let mut is_escaped = false;
    let end = text.iter().position(|byte| {
        let is_end = *byte == b'"' && !is_escaped;
        is_escaped = *byte == b'\\' && !is_escaped;
        is_end
    });
    end.unwrap_or(text.len())
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde::Deserialize;

    #[derive(Debug, Default, Deserialize, PartialEq)]
    #[serde(deny_unknown_fields)]
    struct File {
        name: String,
        size: Option<u64>,
    }

    #[derive(Debug, Default, Deserialize, PartialEq)]
    #[serde(default)]
    struct Form {
        title: Option<String>,
        is_new: bool,
        files: Vec<File>,
    }

    fn refusal(body: &str) -> String {
        read::<Form>(body.as_bytes()).unwrap_err().message().into()
    }

    #[test]
    fn a_body_is_an_object_with_typed_fields() {
        for empty in ["", " \n", "{}", " {\"other\": 1}", "{\"title\": null}"] {
            assert_eq!(read::<Form>(empty.as_bytes()).unwrap(), Form::default());
        }
        let form = read::<Form>(br#"{"title": "a", "files": [{"name": "b"}]}"#).unwrap();
        assert_eq!(form.title.as_deref(), Some("a"));
        assert_eq!(form.files[0].name, "b");
    }

    #[test]
    fn a_refusal_names_the_field_and_not_its_value() {
        for (body, message) in [
            ("[]", "The body must be a JSON object."),
            ("null", "The body must be a JSON object."),
            ("{\"title\"", "The body is not valid JSON."),
            ("{\"title\": 7}", "title must be a string."),
            (
                "{\"title\": \"k\", \"is_new\": \"s3cret\"}",
                "is_new must be a boolean.",
            ),
            ("{\"files\": \"s3cret\"}", "files must be a list."),
            ("{\"files\": [{}]}", "files[0].name is missing."),
            (
                "{\"files\": [{\"nam\": 1}]}",
                "files[0].nam is not a known field.",
            ),
            (
                "{\"files\": [\n{\"name\": \"\\\"}\"},\n{\"name\": \"b\", \"size\": -1}]}",
                "files[1].size must be a whole number of at least 0.",
            ),
        ] {
            assert_eq!(refusal(body), message, "{body}");
        }
    }
}
