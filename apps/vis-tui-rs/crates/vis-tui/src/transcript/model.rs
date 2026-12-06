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

pub(super) fn turn_error(content: &[Value], fallback: Option<&Value>) -> Value {
    if content.is_empty() {
        return fallback.cloned().unwrap_or_default();
    }
    if content.iter().all(|block| block["type"] == "error") {
        content[0].clone()
    } else {
        Value::Null
    }
}

pub(super) fn display_value(value: &Value) -> String {
    value
        .as_str()
        .map_or_else(|| value.to_string(), str::to_owned)
}

fn field(block: &Value, key: &str) -> Option<String> {
    block.get(key).filter(|v| !v.is_null()).and_then(|v| {
        let printed = display_value(v);
        nonblank(&printed).map(str::to_owned)
    })
}

fn provider_attempt(attempt: &Value) -> Option<String> {
    let fields = |keys: [&str; 2], sep| {
        keys.into_iter()
            .filter_map(|k| field(attempt, k))
            .collect::<Vec<_>>()
            .join(sep)
    };
    let route = fields(["provider", "model"], "/");
    let verdict = fields(["status", "reason"], " ");
    match (route.is_empty(), verdict.is_empty()) {
        (true, true) => None,
        (true, false) => Some(verdict),
        (false, true) => Some(route),
        (false, false) => Some(format!("{route}: {verdict}")),
    }
}

pub(super) fn error_markdown(block: &Value) -> String {
    let Some(title) = field(block, "title") else {
        let message = text(block, "message");
        return match field(block, "code") {
            Some(code) if !message.is_empty() => format!("**{code}**\n\n{message}"),
            _ => message.to_owned(),
        };
    };
    let mut paragraphs = vec![title];
    paragraphs.extend(
        ["explanation", "next_step"]
            .into_iter()
            .filter_map(|k| field(block, k)),
    );
    if block["kind"] == "auth" {
        paragraphs.push("[Sign in](vis:providers)".into());
    }
    let provider = if block["kind"] == "unroutable" {
        "Route"
    } else {
        "Provider"
    };
    let facts = [
        ("status", "HTTP"),
        ("provider", provider),
        ("request_id", "Request"),
        ("log_id", "Log"),
    ]
    .into_iter()
    .filter_map(|(key, label)| field(block, key).map(|s| format!("`{label} {s}`")))
    .collect::<Vec<_>>();
    if !facts.is_empty() {
        paragraphs.push(facts.join(" · "));
    }
    let mut diagnostics = Vec::new();
    if let Some(code) = field(block, "code") {
        diagnostics.push(format!("Error code: `{code}`"));
    }
    let attempts = list(block, "attempts")
        .iter()
        .filter_map(provider_attempt)
        .collect::<Vec<_>>();
    if !attempts.is_empty() {
        diagnostics.push(format!("**Providers tried:** {}", attempts.join(" · ")));
    }
    if let Some(body) = field(block, "body") {
        diagnostics.push(format!(
            "**Provider response:**\n\n    {}",
            body.replace('\n', "\n    ")
        ));
    }
    if !diagnostics.is_empty() {
        paragraphs.push("**Diagnostics**".into());
        paragraphs.extend(diagnostics);
    }
    paragraphs.join("\n\n")
}
