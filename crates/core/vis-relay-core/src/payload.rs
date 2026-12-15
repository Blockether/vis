use super::{Value, json, text};

pub(super) const MAX_BYTES: usize = 4096;
fn bounded(s: &str) -> String {
    s.chars().take(4096).collect()
}

fn data_string(v: &Value) -> String {
    match v {
        Value::String(s) => s.clone(),
        Value::Object(_) => "[object Object]".into(),
        Value::Array(a) => a.iter().map(data_string).collect::<Vec<_>>().join(","),
        Value::Null | Value::Bool(_) | Value::Number(_) => v.to_string(),
    }
}

/// Build the final provider document before measuring it, including escapes.
pub(super) fn notification(body: &Value, android_token: Option<&str>) -> Option<Value> {
    let mut title = bounded(text(&body["title"]));
    let message = bounded(text(&body["body"]));
    if title.is_empty() && message.is_empty() {
        return None;
    }
    if title.is_empty() {
        title = "Vis".into();
    }
    let alert = json!({"title":title,"body":message});
    let mut data = serde_json::Map::new();
    if let Some(fields) = body["data"].as_object() {
        for (k, v) in fields.iter().take(32) {
            data.insert(k.clone(), Value::String(bounded(&data_string(v))));
        }
    }
    let thread = text(&body["thread_id"]);
    let collapse = text(&body["collapse_id"]);
    if let Some(token) = android_token {
        let mut notification = serde_json::Map::new();
        notification.insert("sound".into(), json!("default"));
        if !thread.is_empty() {
            notification.insert("tag".into(), json!(thread));
        }
        let mut android = serde_json::Map::new();
        android.insert("priority".into(), json!("HIGH"));
        android.insert("notification".into(), Value::Object(notification));
        if !collapse.is_empty() {
            android.insert("collapse_key".into(), json!(collapse));
        }
        return Some(json!({"message": {
            "token":token,"notification":alert,"data":data,"android":android
        }}));
    }
    let mut aps = serde_json::Map::new();
    aps.insert("alert".into(), alert);
    aps.insert("sound".into(), json!("default"));
    aps.insert("interruption-level".into(), json!("active"));
    if !thread.is_empty() {
        aps.insert("thread-id".into(), json!(thread));
    }
    if body["badge"].is_number() {
        aps.insert("badge".into(), body["badge"].clone());
    }
    if body["is_mutable"] == true {
        aps.insert("mutable-content".into(), json!(1));
    }
    data.insert("aps".into(), Value::Object(aps));
    Some(Value::Object(data))
}

/// Keep data intact. Shorten body first, then title, only at Unicode boundaries.
pub(super) fn fit(mut payload: Value, apple: bool) -> Option<(String, bool)> {
    let full = payload.to_string();
    if full.len() <= MAX_BYTES {
        return Some((full, false));
    }
    let path = if apple {
        "/aps/alert"
    } else {
        "/message/notification"
    };
    for field in ["body", "title"] {
        let slot = payload.pointer_mut(path)?.get_mut(field)?;
        let Value::String(original) = std::mem::replace(slot, Value::String(String::new())) else {
            return None;
        };
        let empty = payload.to_string();
        let Some(budget) = MAX_BYTES.checked_sub(empty.len()) else {
            continue;
        };
        let preview = preview(&original, budget);
        if preview.is_empty() {
            return Some((empty, true));
        }
        *payload.pointer_mut(path)?.get_mut(field)? = Value::String(preview);
        let fitted = payload.to_string();
        return (fitted.len() <= MAX_BYTES).then_some((fitted, true));
    }
    None
}

/// Count JSON string bytes once instead of serializing the entire document at each cut.
fn preview(text: &str, budget: usize) -> String {
    let mut left = budget.saturating_sub('…'.len_utf8());
    let mut out = String::new();
    for c in text.chars() {
        let cost = match c {
            '"' | '\\' | '\n' | '\r' | '\t' | '\u{8}' | '\u{c}' => 2,
            '\0'..='\u{1f}' => 6,
            _ => c.len_utf8(),
        };
        let Some(rest) = left.checked_sub(cost) else {
            break;
        };
        left = rest;
        out.push(c);
    }
    if !out.is_empty() {
        out.truncate(out.trim_end().len());
        out.push('…');
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn fits_both_providers_without_cutting_utf8_or_data() {
        for token in [None, Some("token")] {
            let body = json!({"body":"🙂\"".repeat(2000),"data":{"id":"42"}});
            let payload = notification(&body, token).unwrap();
            let (bytes, truncated) = fit(payload, token.is_none()).unwrap();
            assert!(
                truncated
                    && bytes.len() <= MAX_BYTES
                    && bytes.contains('…')
                    && bytes.contains("42")
            );
            let huge = json!({"title":"test","data":{"id":"b".repeat(MAX_BYTES)}});
            assert!(fit(notification(&huge, token).unwrap(), token.is_none()).is_none());
        }
    }

    #[test]
    fn matching_json_escapes_at_the_byte_limit() {
        for c in (0u8..=127).map(char::from).chain(['ą', '🙂']) {
            let width = json!(c).to_string().len() - 2;
            let text = format!("a{c}z");
            assert_eq!(preview(&text, 3 + width), "a…");
            assert_eq!(
                preview(&text, 4 + width),
                format!("{}…", format!("a{c}").trim_end())
            );
        }
        assert_eq!(preview("abcdef", 3), "");
    }
}
