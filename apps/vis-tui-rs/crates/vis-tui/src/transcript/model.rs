use serde_json::Value;

pub(super) fn text<'a>(value: &'a Value, field: &str) -> &'a str {
    value[field].as_str().unwrap_or_default()
}

pub(super) fn list<'a>(value: &'a Value, field: &str) -> &'a [Value] {
    value[field].as_array().map_or(&[], Vec::as_slice)
}

pub(super) fn nonblank(text: &str) -> Option<&str> {
    (!text.trim().is_empty()).then_some(text)
}

pub(super) fn source(form: &Value) -> &str {
    nonblank(text(form, "display_code"))
        .unwrap_or_else(|| text(form, "code"))
        .trim()
}

pub(super) fn language(form: &Value) -> &str {
    nonblank(text(form, "display_language"))
        .map(str::trim)
        .unwrap_or_else(|| {
            if form["block_kind"].is_null() {
                "python"
            } else {
                ""
            }
        })
}

pub(super) fn duration(ms: u64) -> String {
    if ms < 1000 {
        format!("{ms}ms")
    } else if ms < 60_000 {
        let tenths = (ms + 50) / 100;
        format!("{}.{}s", tenths / 10, tenths % 10)
    } else if ms < 3_600_000 {
        format!("{}m {}s", ms / 60_000, ms / 1000 % 60)
    } else {
        format!("{}h {}m", ms / 3_600_000, ms / 60_000 % 60)
    }
}

pub(super) fn error_message(error: &Value) -> String {
    error
        .as_str()
        .or_else(|| error["message"].as_str())
        .or_else(|| error["msg"].as_str())
        .map_or_else(|| error.to_string(), str::to_owned)
}

pub(super) fn error_text(error: &Value) -> String {
    let body = error_message(error);
    if body.starts_with("ERROR:") {
        body
    } else {
        format!("ERROR: {body}")
    }
}
