//! Project stored Activity rows without exposing private fields.
use crate::store::{ActivityPage, StoreError, StoreResult};
use serde_json::{Value, json};
use vis_codec::{storage::StoredValue as S, wire::wire_key};

mod groups;

const BYTE_TARGET: usize = 1024 * 1024;

/// Metadata from the stored Activity history, separate from a filtered page.
#[derive(Debug)]
pub struct History {
    pub state: String,
    pub counts: [i64; 4],
    pub revision: i64,
}

/// One row with the identity and state from its database columns.
#[derive(Debug)]
pub struct Record {
    pub id: String,
    pub sequence: i64,
    pub state: String,
    pub value: S,
}

/// Get the history id if a form refers to an out-of-line Activity page.
pub fn history_id(form: &Value) -> Option<&str> {
    let activity = &form["activity"];
    if activity.get("rows").is_some() {
        return None;
    }
    activity["history"]["id"].as_str()
}

/// Match visible text in an Activity record. The search term is lowercase.
pub fn contains(value: &S, needle: &str) -> bool {
    project(&wire(value)).is_ok_and(|row| matches_text(&row, needle))
}

/// Project one page with the same shape and size limit on each host.
pub fn page(
    aid: &str,
    history: History,
    after: i64,
    next: Option<i64>,
    records: Vec<Record>,
) -> StoreResult<ActivityPage> {
    let total = records.len();
    let mut rows = Vec::with_capacity(total);
    for record in records {
        let mut row = wire(&record.value);
        if let Some(fields) = row.as_object_mut() {
            fields.insert("id".into(), json!(record.id));
            fields.insert("sequence".into(), json!(record.sequence));
            fields.insert("state".into(), json!(record.state));
        }
        rows.push((record.sequence, groups::Record::new(&row, project(&row)?)));
    }
    let revision = history.revision;
    let [running, succeeded, failed, cancelled] = history.counts;
    let create = |n: usize| {
        let next_after = if n < total {
            n.checked_sub(1).and_then(|i| rows.get(i)).map(|r| r.0)
        } else {
            next
        };
        let projection = json!({
            "state":history.state,"counts":{"running":running,"succeeded":succeeded,"failed":failed,"cancelled":cancelled},
            "rows":groups::rows(rows.iter().take(n).map(|(_, record)| record)),
            "history":{"id":aid,"revision":revision,"total":running+succeeded+failed+cancelled,"after":after,"next_after":next_after}
        });
        ActivityPage {
            after,
            next_after,
            revision,
            projection,
        }
    };
    let fits =
        |p: &ActivityPage| vis_codec::wire::canonical_json_str(&p.projection).len() <= BYTE_TARGET;
    let full = create(total);
    if total <= 1 || fits(&full) {
        return Ok(full);
    }
    let (mut lo, mut hi) = (1, total);
    while hi - lo > 1 {
        let mid = lo + (hi - lo) / 2;
        if fits(&create(mid)) {
            lo = mid;
        } else {
            hi = mid;
        }
    }
    Ok(create(lo))
}

fn wire(s: &S) -> Value {
    match s {
        S::Null => Value::Null,
        S::Bool(b) => json!(b),
        S::Integer(n) | S::DateMillis(n) => json!(n),
        S::I8(n) => json!(n),
        S::I16(n) => json!(n),
        S::I32(n) => json!(n),
        S::F32(n) => json!(f32::from_bits(*n)),
        S::F64(n) => json!(f64::from_bits(*n)),
        S::String(s) | S::Tagged(_, s) | S::Keyword(_, s) | S::Symbol(_, s) => json!(s),
        S::Map(pairs) | S::SortedMap(pairs) => Value::Object(
            pairs
                .iter()
                .filter_map(|(k, v)| match k {
                    S::Keyword(_, k) | S::Symbol(_, k) => Some((wire_key(k), wire(v))),
                    S::String(k) => Some((k.clone(), wire(v))),
                    _ => None,
                })
                .collect(),
        ),
        S::Vector(v) | S::List(v) | S::Queue(v) | S::SortedSet(v) | S::Set(v) => {
            Value::Array(v.iter().map(wire).collect())
        }
        S::Metadata(pair) => wire(&pair.0),
        _ => Value::Null,
    }
}

fn take(row: &Value, keys: &[&str]) -> serde_json::Map<String, Value> {
    keys.iter()
        .filter_map(|key| {
            row.get(key)
                .filter(|v| !v.is_null())
                .map(|v| ((*key).into(), v.clone()))
        })
        .collect()
}

fn array(value: &Value) -> impl Iterator<Item = &Value> {
    value.as_array().into_iter().flatten()
}

fn evidence(value: &Value) -> Value {
    let mut fields = take(value, &["kind", "text"]);
    if value["kind"] == "diff" {
        fields.insert(
            "lines".into(),
            Value::Array(
                array(&value["lines"])
                    .map(|line| Value::Object(take(line, &["kind", "text", "is_redacted"])))
                    .collect(),
            ),
        );
        for key in ["additions", "deletions", "modifications"] {
            fields.insert(key.into(), json!(value[key].as_i64().unwrap_or_default()));
        }
        for key in ["is_truncated", "is_redacted"] {
            fields.insert(key.into(), json!(value[key].as_bool().unwrap_or_default()));
        }
    }
    Value::Object(fields)
}

fn project(row: &Value) -> StoreResult<Value> {
    let mut fields = take(
        row,
        &[
            "id",
            "sequence",
            "operation",
            "presenter",
            "state",
            "group_token",
            "summary_format",
            "duration_ms",
            "result_summary",
            "result_format",
            "error_summary",
            "read_key",
            "argument_key",
            "handle_id",
        ],
    );
    for key in ["id", "sequence", "operation", "presenter", "state"] {
        if !fields.contains_key(key) {
            return Err(StoreError::Failed);
        }
    }
    let signal = row
        .get("classification")
        .or_else(|| row.get("signal"))
        .cloned()
        .unwrap_or_else(|| json!("generic"));
    fields.insert("signal".into(), signal);
    fields.insert(
        "summary".into(),
        json!(row["summary"].as_str().unwrap_or_default()),
    );
    fields.insert(
        "resources".into(),
        Value::Array(
            array(&row["resources"])
                .take(8)
                .map(|r| Value::Object(take(r, &["type", "id"])))
                .collect(),
        ),
    );
    fields.insert(
        "evidence".into(),
        Value::Array(array(&row["evidence"]).map(evidence).collect()),
    );
    if row["is_truncated"] == true {
        fields.insert("is_truncated".into(), json!(true));
    }
    if let Some(view) = presentation(&row["presentation"], true) {
        fields.insert("presentation".into(), view);
    } else {
        fields.insert("fallback".into(), fallback(row));
    }
    if let Some(children) = row["children"].as_array().filter(|v| !v.is_empty()) {
        fields.insert(
            "children".into(),
            Value::Array(
                children
                    .iter()
                    .map(project)
                    .collect::<StoreResult<Vec<_>>>()?,
            ),
        );
    }
    Ok(Value::Object(fields))
}

fn presentation(row: &Value, outer: bool) -> Option<Value> {
    if !row.is_object() {
        return None;
    }
    let mut fields = take(row, &["headline", "summary", "summary_format", "trail"]);
    if let Some(content) = row["content"].as_array() {
        fields.insert(
            "content".into(),
            Value::Array(content.iter().filter_map(presentation_content).collect()),
        );
    }
    if outer {
        fields.extend(take(row, &["aside", "outcome", "handle_id", "verdict"]));
        if let Some(sections) = row["sections"].as_array() {
            fields.insert(
                "sections".into(),
                Value::Array(
                    sections
                        .iter()
                        .filter_map(|v| presentation(v, false))
                        .collect(),
                ),
            );
        }
    }
    Some(Value::Object(fields))
}

fn presentation_content(block: &Value) -> Option<Value> {
    // These are already redacted by the producer. Do not copy unknown payload fields.
    let keys: &[&str] = match block["type"].as_str()? {
        "tally" => &["segments", "total"],
        "compare" => &["rows"],
        "steps" => &["steps"],
        "badge" => &["badges"],
        "table" => &["columns", "rows", "paths"],
        "progress" => &["label", "value", "total"],
        "terminal" => &["command", "lines", "omitted_lines", "exit"],
        "code" => &["text", "language", "start_line", "marks"],
        "diff" => &["text", "language"],
        "heading" | "text" | "markdown" => &["text"],
        "image" | "video" | "audio" | "file" => &["label", "attachment_id"],
        _ => return None,
    };
    let mut fields = take(block, keys);
    fields.insert("type".into(), block["type"].clone());
    let nested: Option<(&str, &[&str])> = match block["type"].as_str()? {
        "tally" => Some(("segments", &["label", "count", "tone"])),
        "compare" => Some(("rows", &["label", "text", "tone", "language"])),
        "steps" => Some(("steps", &["id", "label", "tone", "detail", "value"])),
        "badge" => Some(("badges", &["id", "label", "tone"])),
        "terminal" => Some(("lines", &["text", "stream"])),
        _ => None,
    };
    if let Some((key, known)) = nested
        && let Some(items) = block[key].as_array()
    {
        fields.insert(
            key.into(),
            Value::Array(
                items
                    .iter()
                    .map(|r| Value::Object(take(r, known)))
                    .collect(),
            ),
        );
    }
    Some(Value::Object(fields))
}

fn fallback(row: &Value) -> Value {
    let operation = row["operation"].as_str().unwrap_or_default();
    let lower = operation.to_lowercase();
    let verbs = match lower.as_str() {
        "grep" => ["Searching", "Searched", "Search failed"],
        "ls" => ["Listing", "Listed", "List failed"],
        "cat" => ["Reading", "Read", "Read failed"],
        "patch" => ["Patching", "Patched", "Patch refused"],
        "bash" | "powershell" => ["Running", "Ran", "Command failed"],
        "change" => ["Changing", "Changed", "Change failed"],
        "mkdir" => ["Creating", "Created", "Create failed"],
        "write" => ["Writing", "Wrote", "Write failed"],
        "copy" => ["Copying", "Copied", "Copy failed"],
        "move" => ["Moving", "Moved", "Move failed"],
        "link" => ["Linking", "Linked", "Link failed"],
        "delete" => ["Deleting", "Deleted", "Delete failed"],
        _ => [operation; 3],
    };
    let headline = match row["state"].as_str() {
        Some("cancelled") => "Cancelled",
        Some("failed") => verbs[2],
        Some("succeeded") => verbs[1],
        _ => verbs[0],
    };
    let summary = row["summary"].as_str().unwrap_or_default().trim();
    let object = if matches!(lower.as_str(), "bash" | "powershell") || row["presenter"] == "bash" {
        summary.strip_prefix("running: ").unwrap_or(summary)
    } else {
        summary
    };
    if object.trim().is_empty() || object.to_lowercase() == lower {
        json!({"headline":headline})
    } else {
        json!({"headline":headline,"object":object})
    }
}

fn matches_text(value: &Value, needle: &str) -> bool {
    match value {
        Value::String(s) => s.to_lowercase().contains(needle),
        Value::Array(v) => v.iter().any(|v| matches_text(v, needle)),
        Value::Object(fields) => fields.iter().any(|(k, v)| {
            !matches!(
                k.as_str(),
                "id" | "argument_key" | "read_key" | "handle_id" | "group_token"
            ) && matches_text(v, needle)
        }),
        _ => false,
    }
}
