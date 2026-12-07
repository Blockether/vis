use serde_json::Value;

fn string(value: &Value) -> &str {
    value.as_str().unwrap_or_default()
}
fn items(value: &Value) -> impl Iterator<Item = &Value> {
    value.as_array().into_iter().flatten()
}
fn number(value: &Value) -> String {
    value
        .as_number()
        .map_or_else(String::new, ToString::to_string)
}
fn one(value: &Value, key: &str) -> String {
    string(&value[key]).to_owned()
}

fn cells(values: &Value, join: &str) -> String {
    items(values).map(string).collect::<Vec<_>>().join(join)
}

fn content(block: &Value) -> String {
    match string(&block["type"]) {
        "tally" => {
            let mut labels = Vec::new();
            let mut sum = 0_i64;
            for seg in items(&block["segments"]) {
                sum = sum.saturating_add(seg["count"].as_i64().unwrap_or_default());
                labels.push(format!(
                    "{} {}",
                    number(&seg["count"]),
                    string(&seg["label"])
                ));
            }
            let mut text = labels.join(" · ");
            if let Some(total) = block["total"].as_i64() {
                text.push_str(&format!(" ({sum} of {total})"));
            }
            text
        }
        "compare" => items(&block["rows"])
            .map(|r| format!("{}: {}", string(&r["label"]), string(&r["text"])))
            .collect::<Vec<_>>()
            .join("\n"),
        "steps" => items(&block["steps"])
            .map(|r| {
                let mut s = format!(
                    "{}: {}",
                    string(&r["label"]),
                    r["tone"].as_str().unwrap_or("idle")
                );
                add(&mut s, " · ", &r["detail"]);
                s
            })
            .collect::<Vec<_>>()
            .join("\n"),
        "badge" => items(&block["badges"])
            .map(|r| string(&r["label"]))
            .collect::<Vec<_>>()
            .join(" · "),
        "table" => std::iter::once(&block["columns"])
            .chain(items(&block["rows"]))
            .map(|r| cells(r, "\t"))
            .collect::<Vec<_>>()
            .join("\n"),
        "progress" => {
            let mut text = one(block, "label");
            if !block["value"].is_null() {
                text.push_str(&format!(
                    ": {}/{}",
                    number(&block["value"]),
                    number(&block["total"])
                ));
            }
            text
        }
        "terminal" => {
            let mut lines = vec![format!("$ {}", cells(&block["command"], " "))];
            if let Some(missed) = block["omitted_lines"].as_i64().filter(|n| *n > 0) {
                lines.push(format!("… {missed} earlier lines"));
            }
            lines.extend(items(&block["lines"]).map(|r| one(r, "text")));
            lines.join("\n")
        }
        kind => block["text"].as_str().map_or_else(
            || {
                format!(
                    "{kind}: {} ({})",
                    string(&block["label"]),
                    string(&block["attachment_id"])
                )
            },
            str::to_owned,
        ),
    }
}

fn add(out: &mut String, prefix: &str, value: &Value) {
    if let Some(text) = value.as_str() {
        out.push_str(prefix);
        out.push_str(text);
    }
}

fn evidence(value: &Value) -> String {
    let kind = string(&value["kind"]);
    let mut out = format!("{kind}:\n{}", string(&value["text"]));
    if kind == "diff" {
        for line in items(&value["lines"]) {
            out.push('\n');
            out.push_str(match string(&line["kind"]) {
                "addition" => "+",
                "deletion" => "-",
                "context" => " ",
                _ => "",
            });
            out.push_str(string(&line["text"]));
        }
        for (key, note) in [
            ("is_truncated", "\nDiff truncated"),
            ("is_redacted", "\nDiff redacted"),
        ] {
            if value[key] == true {
                out.push_str(note);
            }
        }
    }
    out
}

fn details(row: &Value) -> Vec<String> {
    let mut out = vec![one(row, "summary")];
    for (key, prefix) in [("result_summary", "Result: "), ("error_summary", "Error: ")] {
        if let Some(text) = row[key].as_str() {
            out.push(format!("{prefix}{text}"));
        }
    }
    out.extend(
        items(&row["resources"]).map(|r| format!("{}: {}", string(&r["type"]), string(&r["id"]))),
    );
    out.extend(items(&row["evidence"]).map(evidence));
    let view = &row["presentation"];
    if view.is_object() {
        for section in std::iter::once(view).chain(items(&view["sections"])) {
            let trail = items(&section["trail"]).map(string);
            out.push(
                trail
                    .chain(std::iter::once(string(&section["headline"])))
                    .collect::<Vec<_>>()
                    .join(" › "),
            );
            out.extend([one(section, "summary"), one(section, "aside")]);
            if let Some(outcome) = section["outcome"].as_str() {
                out.push(format!("→ {outcome}"));
            }
            out.extend(items(&section["content"]).map(content));
        }
    }
    if row["is_truncated"] == true {
        out.push("Details truncated".into());
    }
    out
}

fn ordered(value: &Value) -> Vec<&Value> {
    let mut rows = items(value).collect::<Vec<_>>();
    rows.sort_by_key(|row| row["sequence"].as_i64().unwrap_or_default());
    rows
}

fn row_text(out: &mut String, row: &Value, depth: usize) {
    let indent = "  ".repeat(depth);
    out.push_str(&format!(
        "{indent}{} [{}]",
        string(&row["operation"]),
        string(&row["state"])
    ));
    if let Some(ms) = row["duration_ms"].as_i64() {
        out.push_str(&format!(" ({ms}ms)"));
    }
    for text in details(row).into_iter().filter(|s| !s.trim().is_empty()) {
        for line in text.split('\n') {
            out.push_str(&format!("\n{indent}  {line}"));
        }
    }
    for child in ordered(&row["children"]) {
        out.push_str("\n\n");
        row_text(out, child, depth + 1);
    }
}

pub(super) fn chunk(value: &Value, header: bool) -> Vec<u8> {
    let mut out = if header {
        "ACTIVITY".to_owned()
    } else {
        String::new()
    };
    for row in ordered(&value["rows"]) {
        out.push_str("\n\n");
        row_text(&mut out, row, 0);
    }
    out.into_bytes()
}
