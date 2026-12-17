//! The prompt audit: the system prompt of each variant, part by part, its audited
//! baseline and the decisions about each part.
//!
//! The ledger lives in the project, next to the code, so it travels with it:
//!
//! ```text
//! .vis/prompt-audit/baseline.json    the audited parts of each variant
//! .vis/prompt-audit/decisions.jsonl  one decision per line, append-only
//! ```
//!
//! A part key is `owner | label`, so a part keeps its key when another part moves.
//! A variant is `runtime/leader|subagent/interactive|cli`.

use serde_json::{Map, Value, json};
use std::collections::BTreeMap;

/// The verdicts of a decision.
pub const VERDICTS: [&str; 4] = ["keep", "rewrite", "move", "question"];
/// The roles of a variant.
pub const AUDIENCES: [&str; 2] = ["leader", "subagent"];
/// The longest part text that a change request quotes.
const QUOTE_CHARS: usize = 4000;
/// Times above this are milliseconds, not Unix seconds: 10^11 seconds is the year 5138.
const MILLISECONDS: i64 = 100_000_000_000;

/// A time as Unix seconds. The ledger holds seconds; a row of the days when the
/// gateway wrote milliseconds reads back in seconds.
pub fn seconds(value: i64) -> i64 {
    if value > MILLISECONDS {
        value.saturating_div(1000)
    } else {
        value
    }
}

/// A ledger time as the wire gives it: Unix milliseconds.
pub fn wire_ms(value: i64) -> i64 {
    seconds(value).saturating_mul(1000)
}

/// The text of a field, empty when the row has none.
pub fn text<'a>(row: &'a Value, key: &str) -> &'a str {
    row.get(key).and_then(Value::as_str).unwrap_or_default()
}

/// The number of a field, zero when the row has none.
pub fn int(row: &Value, key: &str) -> i64 {
    row.get(key).and_then(Value::as_i64).unwrap_or(0)
}

/// The rows of an array field, empty when the row has none.
fn array<'a>(row: &'a Value, key: &str) -> &'a [Value] {
    row.get(key)
        .and_then(Value::as_array)
        .map_or(&[], Vec::as_slice)
}

/// Put a field into a JSON object.
pub fn set(row: &mut Value, key: &str, value: Value) {
    if let Some(fields) = row.as_object_mut() {
        fields.insert(key.to_owned(), value);
    }
}

/// The name of a variant: a runtime, a role and the interactive flag.
pub fn variant(runtime: &str, audience: &str, interactive: bool) -> String {
    let mode = if interactive { "interactive" } else { "cli" };
    format!("{runtime}/{audience}/{mode}")
}

/// The key of a part: its owner and its label.
pub fn key(owner: &str, label: &str) -> String {
    format!("{owner} | {label}")
}

/// `new` when the baseline has no such key, `changed` when its digest differs.
pub fn status(audited: &Value, key: &str, digest: &str) -> &'static str {
    match audited
        .get(key)
        .and_then(|row| row.get("digest"))
        .and_then(Value::as_str)
    {
        None => "new",
        Some(before) if before == digest => "same",
        Some(_) => "changed",
    }
}

/// One variant of the audit: the parts of a rendered prompt against the baseline
/// entry of the same variant.
pub fn snapshot(prompt: &Value, audited: &Value) -> Value {
    let audited_parts = audited.get("parts");
    let runtime = prompt
        .get("runtime")
        .and_then(|row| row.get("id"))
        .and_then(Value::as_str)
        .unwrap_or_default();
    let audience = match text(prompt, "audience") {
        "" => "leader",
        audience => audience,
    };
    let interactive = prompt
        .get("interactive")
        .and_then(Value::as_bool)
        .unwrap_or(false);
    let mut parts = Vec::new();
    let mut owners: BTreeMap<String, i64> = BTreeMap::new();
    for message in array(prompt, "messages") {
        let tag = text(message, "tag");
        for part in array(message, "parts") {
            let owner = text(part, "owner");
            let tokens = int(part, "tokens");
            owners
                .entry(owner.to_owned())
                .and_modify(|sum| *sum = sum.saturating_add(tokens))
                .or_insert(tokens);
            parts.push(part_row(part, tag, audited_parts));
        }
    }
    let mut removed: Vec<String> = audited_parts
        .and_then(Value::as_object)
        .into_iter()
        .flatten()
        .map(|(key, _)| key.clone())
        .filter(|key| !parts.iter().any(|row| text(row, "key") == key.as_str()))
        .collect();
    removed.sort();
    let mut owners: Vec<(String, i64)> = owners.into_iter().collect();
    owners.sort_by(|a, b| b.1.cmp(&a.1).then_with(|| a.0.cmp(&b.0)));
    json!({
        "variant": variant(runtime, audience, interactive),
        "runtime": runtime,
        "audience": audience,
        "interactive": interactive,
        "tokens": int(prompt, "tokens"),
        "chars": int(prompt, "chars"),
        "digest": text(prompt, "digest"),
        "token_source": match text(prompt, "token_source") {
            "" => "estimate",
            source => source,
        },
        "baseline_at": audited.get("at").and_then(Value::as_i64).map(wire_ms),
        "by_owner": owners
            .into_iter()
            .map(|(owner, tokens)| json!({"owner":owner,"tokens":tokens}))
            .collect::<Vec<_>>(),
        "parts": parts,
        "removed": removed,
    })
}

/// One part of a variant, with its status against the baseline.
fn part_row(part: &Value, message: &str, audited: Option<&Value>) -> Value {
    let owner = match text(part, "owner") {
        "" => "unknown",
        owner => owner,
    };
    let label = text(part, "label");
    let key = key(owner, label);
    let digest = text(part, "digest");
    let mut row = json!({
        "key": key,
        "message": message,
        "owner": owner,
        "label": label,
        "tokens": int(part, "tokens"),
        "chars": int(part, "chars"),
        "digest": digest,
        "content": text(part, "content"),
        "status": audited.map_or("new", |audited| status(audited, &key, digest)),
    });
    if let Some(path) = part.get("path").and_then(Value::as_str) {
        set(&mut row, "path", json!(path));
    }
    if let Some(scope) = part.get("audience").and_then(Value::as_str) {
        set(&mut row, "audience", json!(scope));
    }
    row
}

/// Read the rows of `decisions.jsonl`. A `resolve` row closes the decision that it
/// names, so the earlier decision carries `resolved`.
pub fn folded(log: &str) -> Vec<Value> {
    let mut rows: Vec<Value> = Vec::new();
    for line in log.lines().filter(|line| !line.trim().is_empty()) {
        let Ok(row) = serde_json::from_str::<Value>(line) else {
            continue;
        };
        if text(&row, "type") != "resolve" {
            rows.push(row);
            continue;
        }
        let id = text(&row, "id").to_owned();
        if id.is_empty() {
            continue;
        }
        let note = text(&row, "note");
        if let Some(prior) = rows.iter_mut().find(|prior| text(prior, "id") == id) {
            set(prior, "resolved", json!(note));
        }
    }
    rows
}

/// One decision on the wire. `stale` tells that the text of its part changed since.
pub fn decision(row: &Value, stale: bool) -> Value {
    json!({
        "id": text(row, "id"),
        "at": wire_ms(int(row, "at")),
        "by": match text(row, "by") {
            "" => "human",
            by => by,
        },
        "key": text(row, "key"),
        "variant": text(row, "variant"),
        "digest": text(row, "digest"),
        "verdict": match text(row, "verdict") {
            "" => "keep",
            verdict => verdict,
        },
        "note": text(row, "note"),
        "resolved": row.get("resolved").cloned().unwrap_or(Value::Null),
        "stale": stale,
    })
}

/// The digest of a part now, when the audit holds it.
pub fn digest_of<'a>(variants: &'a [Value], variant: &str, key: &str) -> Option<&'a str> {
    variants
        .iter()
        .find(|row| row["variant"] == variant)?
        .get("parts")?
        .as_array()?
        .iter()
        .find(|part| part["key"] == key)?
        .get("digest")?
        .as_str()
}

/// The part of a variant, when the audit holds it.
pub fn part<'a>(variants: &'a [Value], variant: &str, key: &str) -> Option<&'a Value> {
    variants
        .iter()
        .find(|row| row["variant"] == variant)?
        .get("parts")?
        .as_array()?
        .iter()
        .find(|part| part["key"] == key)
}

/// The new `baseline.json` document: the current parts of each variant.
pub fn baseline(variants: &[Value], at: u64, note: &str) -> Value {
    let mut doc = Map::new();
    for row in variants {
        let parts: Map<String, Value> = row["parts"]
            .as_array()
            .into_iter()
            .flatten()
            .map(|part| {
                (
                    part["key"].as_str().unwrap_or_default().to_owned(),
                    json!({
                        "digest": part["digest"],
                        "tokens": part["tokens"],
                        "owner": part["owner"],
                    }),
                )
            })
            .collect();
        doc.insert(
            row["variant"].as_str().unwrap_or_default().to_owned(),
            json!({
                "at": at,
                "digest": row["digest"],
                "tokens": row["tokens"],
                "note": note,
                "parts": parts,
            }),
        );
    }
    Value::Object(doc)
}

/// The text of the turn that sends the change requests of a session, ready to queue.
pub fn change_request(sid: &str, rows: &[Value]) -> String {
    let mut text = String::from(
        "The prompt audit sent change requests for the system prompt of this project. \
         Apply each one in the source of its part, then close it.\n\n\
         Close a request with POST /v1/sessions/",
    );
    text.push_str(sid);
    text.push_str(
        "/prompt-audit/decisions/<id>/resolve and the body {\"note\": \"done in <sha>\"}, \
         or {\"note\": \"rejected: <why>\"} when you do not apply it.\n",
    );
    for (index, row) in rows.iter().enumerate() {
        let verdict = row["verdict"].as_str().unwrap_or("rewrite");
        let key = row["key"].as_str().unwrap_or_default();
        let position = index.saturating_add(1);
        text.push_str(&format!("\n### {position}. {verdict} — `{key}`\n"));
        text.push_str(&format!(
            "- id: {}\n- variant: {}\n",
            row["id"].as_str().unwrap_or_default(),
            row["variant"].as_str().unwrap_or_default()
        ));
        if let Some(path) = row["path"].as_str() {
            text.push_str(&format!("- source: {path}\n"));
        }
        if let Some(note) = row["note"].as_str().filter(|note| !note.is_empty()) {
            text.push_str(&format!("- note: {note}\n"));
        }
        if row["stale"].as_bool() == Some(true) {
            text.push_str("- the text changed after this request\n");
        }
        let content = row["content"].as_str().unwrap_or_default().trim();
        let quoted: String = content.chars().take(QUOTE_CHARS).collect();
        text.push_str("\n```text\n");
        text.push_str(&quoted);
        if quoted.len() < content.len() {
            text.push_str("\n…");
        }
        text.push_str("\n```\n");
    }
    text
}

#[cfg(test)]
mod tests {
    use super::*;

    fn prompt() -> Value {
        json!({
            "runtime": {"id": "alpha"},
            "runtimes": ["alpha"],
            "audience": "leader",
            "interactive": true,
            "tokens": 30,
            "chars": 100,
            "digest": "aaaaaaaaaaaaaaaa",
            "token_source": "estimate",
            "messages": [
                {"tag": "system-prompt", "parts": [
                    {"owner": "vis", "label": "Common rules", "tokens": 20, "chars": 80,
                     "digest": "bbbbbbbbbbbbbbbb", "content": "rules", "path": "rules.md"},
                    {"owner": "project", "label": "Main AGENTS.md", "tokens": 10, "chars": 20,
                     "digest": "cccccccccccccccc", "content": "project"},
                ]},
            ],
        })
    }

    #[test]
    fn a_part_is_new_then_same_then_changed() {
        let row = snapshot(&prompt(), &json!({}));
        assert_eq!(row["variant"], "alpha/leader/interactive");
        assert_eq!(row["parts"][0]["key"], "vis | Common rules");
        assert_eq!(row["parts"][0]["status"], "new");
        assert_eq!(row["parts"][0]["path"], "rules.md");
        assert_eq!(row["by_owner"][0], json!({"owner":"vis","tokens":20}));
        assert_eq!(row["parts"].as_array().unwrap().len(), 2);

        let audited = json!({
            "at": 5,
            "parts": {"vis | Common rules": {"digest": "bbbbbbbbbbbbbbbb"}},
        });
        let row = snapshot(&prompt(), &audited);
        assert_eq!(row["parts"][0]["status"], "same");
        assert_eq!(row["parts"][1]["status"], "new");
        assert_eq!(row["baseline_at"], 5000);

        let audited = json!({"parts": {
            "vis | Common rules": {"digest": "0000000000000000"},
            "old | Gone": {"digest": "1111111111111111"},
        }});
        let row = snapshot(&prompt(), &audited);
        assert_eq!(row["parts"][0]["status"], "changed");
        assert_eq!(row["removed"], json!(["old | Gone"]));
    }

    #[test]
    fn a_resolve_row_closes_its_decision_and_a_changed_digest_is_stale() {
        let text = concat!(
            "{\"id\":\"a\",\"at\":1,\"by\":\"human\",\"key\":\"vis | Rules\",\"variant\":\"v\",\
             \"digest\":\"bbbbbbbbbbbbbbbb\",\"verdict\":\"rewrite\",\"note\":\"short\"}\n",
            "{\"id\":\"b\",\"at\":2,\"by\":\"agent\",\"key\":\"vis | Rules\",\"variant\":\"v\",\
             \"digest\":\"cccccccccccccccc\",\"verdict\":\"question\"}\n",
            "{\"type\":\"resolve\",\"id\":\"a\",\"note\":\"done in abc123\",\"at\":3}\n",
            "not json\n",
        );
        let rows = folded(text);
        assert_eq!(rows.len(), 2);
        assert_eq!(decision(&rows[0], false)["resolved"], "done in abc123");
        assert_eq!(decision(&rows[1], true)["resolved"], Value::Null);
        assert_eq!(decision(&rows[1], true)["stale"], true);
        assert_eq!(decision(&rows[1], true)["by"], "agent");
    }

    #[test]
    fn a_ledger_time_is_unix_seconds_and_the_wire_gives_milliseconds() {
        // The ledger holds seconds. The gateway wrote milliseconds for a while, so
        // a ledger of those days reads back in seconds. The wire gives milliseconds.
        assert_eq!(seconds(1_797_101_858), 1_797_101_858);
        assert_eq!(seconds(1_797_101_858_695), 1_797_101_858);
        let row = json!({
            "id":"a","at":1_797_101_858_695i64,"key":"k","variant":"v","verdict":"keep",
        });
        assert_eq!(decision(&row, false)["at"], 1_797_101_858_000_i64);
        let audited = json!({"at": 1_797_101_858_695i64, "parts": {}});
        assert_eq!(
            snapshot(&prompt(), &audited)["baseline_at"],
            1_797_101_858_000_i64
        );
    }

    #[test]
    fn an_accepted_baseline_holds_the_parts_of_each_variant() {
        let rows = vec![snapshot(&prompt(), &json!({}))];
        assert_eq!(rows[0]["baseline_at"], Value::Null);
        let doc = baseline(&rows, 7, "start");
        let entry = &doc["alpha/leader/interactive"];
        assert_eq!(entry["at"], 7);
        assert_eq!(entry["note"], "start");
        assert_eq!(
            entry["parts"]["vis | Common rules"]["digest"],
            "bbbbbbbbbbbbbbbb"
        );
        assert_eq!(entry["parts"]["vis | Common rules"]["owner"], "vis");
    }

    #[test]
    fn a_change_request_names_the_part_its_source_and_how_to_close_it() {
        let rows = vec![json!({
            "id":"a","key":"vis | Common rules","variant":"alpha/leader/interactive",
            "verdict":"rewrite","note":"too long","path":"rules.md","stale":true,
            "content":"rules",
        })];
        let text = change_request("sid-1", &rows);
        assert!(text.starts_with("The prompt audit sent change requests"));
        assert!(text.contains("/v1/sessions/sid-1/prompt-audit/decisions/<id>/resolve"));
        assert!(text.contains("### 1. rewrite — `vis | Common rules`"));
        assert!(text.contains("- source: rules.md"));
        assert!(text.contains("- note: too long"));
        assert!(text.contains("the text changed after this request"));
        assert!(text.contains("```text\nrules\n```"));
    }

    #[test]
    fn a_long_part_is_quoted_up_to_the_limit() {
        let content = "x".repeat(QUOTE_CHARS + 10);
        let rows =
            vec![json!({"id":"a","key":"k","variant":"v","verdict":"keep","content":content})];
        let text = change_request("sid", &rows);
        assert!(text.contains(&format!("{}\n…", "x".repeat(QUOTE_CHARS))));
    }
}
