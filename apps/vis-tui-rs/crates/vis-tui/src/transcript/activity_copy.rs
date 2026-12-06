//! Plain text for Activity copy, independent of wrapping, grouping and disclosure.

use serde_json::Value;

use super::model::{display_value, list, text};

fn sequential(rows: &[Value]) -> Vec<&Value> {
    let mut ordered: Vec<_> = rows.iter().collect();
    ordered.sort_by_key(|row| row["sequence"].as_u64());
    ordered
}

pub(super) fn copy_text(rows: &[Value]) -> String {
    let mut out = "ACTIVITY".to_owned();
    for row in sequential(rows) {
        out.push_str("\n\n");
        append_row(row, 0, &mut out);
    }
    out
}

fn append_detail(out: &mut String, indentation: &str, detail: &str) {
    if !detail.trim().is_empty() {
        for line in detail.split('\n') {
            out.push('\n');
            out.push_str(indentation);
            out.push_str(line);
        }
    }
}

fn append_row(row: &Value, depth: usize, out: &mut String) {
    let indent = "  ".repeat(depth + 1);
    out.push_str(&indent[2..]);
    out.push_str(text(row, "operation"));
    out.push_str(" [");
    out.push_str(text(row, "state"));
    out.push(']');
    if let Some(ms) = row["duration_ms"].as_u64() {
        out.push_str(&format!(" ({ms}ms)"));
    }
    append_detail(out, &indent, text(row, "summary"));
    for (key, label) in [("result_summary", "Result"), ("error_summary", "Error")] {
        if let Some(value) = row[key].as_str() {
            append_detail(out, &indent, &format!("{label}: {value}"));
        }
    }
    for resource in list(row, "resources") {
        append_detail(
            out,
            &indent,
            &format!("{}: {}", text(resource, "type"), text(resource, "id")),
        );
    }
    for evidence in list(row, "evidence") {
        append_detail(out, &indent, &evidence_text(evidence));
    }
    let presentation = &row["presentation"];
    if !presentation.is_null() {
        for section in std::iter::once(presentation).chain(list(presentation, "sections")) {
            let headline = list(section, "trail")
                .iter()
                .filter_map(Value::as_str)
                .chain(std::iter::once(text(section, "headline")))
                .collect::<Vec<_>>()
                .join(" › ");
            append_detail(out, &indent, &headline);
            for field in ["summary", "aside"] {
                append_detail(out, &indent, text(section, field));
            }
            if let Some(outcome) = section["outcome"].as_str() {
                append_detail(out, &indent, &format!("→ {outcome}"));
            }
            for block in list(section, "content") {
                append_detail(out, &indent, &content_text(block));
            }
        }
    }
    if row["is_truncated"] == true {
        append_detail(out, &indent, "Details truncated");
    }
    for child in sequential(list(row, "children")) {
        out.push_str("\n\n");
        append_row(child, depth + 1, out);
    }
}

fn evidence_text(evidence: &Value) -> String {
    let kind = text(evidence, "kind");
    let mut out = format!("{kind}:\n{}", text(evidence, "text"));
    if kind == "diff" {
        for line in list(evidence, "lines") {
            out.push('\n');
            out.push_str(match text(line, "kind") {
                "addition" => "+",
                "deletion" => "-",
                "context" => " ",
                _ => "",
            });
            out.push_str(text(line, "text"));
        }
        for (field, label) in [
            ("is_truncated", "Diff truncated"),
            ("is_redacted", "Diff redacted"),
        ] {
            if evidence[field] == true {
                out.push('\n');
                out.push_str(label);
            }
        }
    }
    out
}

fn joined_strings(values: &[Value], separator: &str) -> String {
    values
        .iter()
        .map(display_value)
        .collect::<Vec<_>>()
        .join(separator)
}

fn content_text(block: &Value) -> String {
    match text(block, "type") {
        "tally" => {
            let segments = list(block, "segments");
            let mut out = segments
                .iter()
                .map(|s| format!("{} {}", s["count"], text(s, "label")))
                .collect::<Vec<_>>()
                .join(" · ");
            if let Some(total) = block["total"].as_u64() {
                let settled = segments
                    .iter()
                    .filter_map(|s| s["count"].as_u64())
                    .fold(0, u64::saturating_add);
                out.push_str(&format!(" ({settled} of {total})"));
            }
            out
        }
        "compare" => list(block, "rows")
            .iter()
            .map(|row| format!("{}: {}", text(row, "label"), text(row, "text")))
            .collect::<Vec<_>>()
            .join("\n"),
        "steps" => list(block, "steps")
            .iter()
            .map(|step| {
                let mut line = format!(
                    "{}: {}",
                    text(step, "label"),
                    step["tone"].as_str().unwrap_or("idle")
                );
                if let Some(detail) = step["detail"].as_str() {
                    line.push_str(" · ");
                    line.push_str(detail);
                }
                line
            })
            .collect::<Vec<_>>()
            .join("\n"),
        "badge" => list(block, "badges")
            .iter()
            .map(|b| text(b, "label"))
            .collect::<Vec<_>>()
            .join(" · "),
        "table" => std::iter::once(list(block, "columns"))
            .chain(
                list(block, "rows")
                    .iter()
                    .filter_map(|row| row.as_array().map(Vec::as_slice)),
            )
            .map(|r| joined_strings(r, "\t"))
            .collect::<Vec<_>>()
            .join("\n"),
        "progress" => {
            if block["value"].is_null() {
                text(block, "label").to_owned()
            } else {
                format!(
                    "{}: {}/{}",
                    text(block, "label"),
                    block["value"],
                    block["total"]
                )
            }
        }
        "terminal" => {
            let mut out = format!("$ {}", joined_strings(list(block, "command"), " "));
            if let Some(n) = block["omitted_lines"].as_u64().filter(|n| *n > 0) {
                out.push_str(&format!("\n… {n} earlier lines"));
            }
            for line in list(block, "lines") {
                out.push('\n');
                out.push_str(text(line, "text"));
            }
            out
        }
        kind => block["text"].as_str().map_or_else(
            || {
                format!(
                    "{kind}: {} ({})",
                    text(block, "label"),
                    text(block, "attachment_id")
                )
            },
            str::to_owned,
        ),
    }
}
