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

use serde::{Deserialize, Deserializer, Serialize};
use serde_json::{Map, Value, json};
use std::{borrow::Cow, collections::BTreeMap};
use vis_contract::{
    foreign,
    prompt::{
        PromptAuditAuthor, PromptAuditDecision, PromptAuditOwner, PromptAuditPart,
        PromptAuditStatus, PromptAuditVariant, PromptAuditVerdict, PromptPart, SessionPrompt,
    },
    sessions::SessionRole,
};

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
fn wire_ms(value: i64) -> u64 {
    u64::try_from(seconds(value).saturating_mul(1000)).unwrap_or_default()
}

/// The audited baseline of one variant in `baseline.json`.
#[derive(Debug, Default, Deserialize, Serialize)]
#[serde(default)]
pub struct Audited {
    #[serde(deserialize_with = "foreign::integer")]
    at: Option<i64>,
    #[serde(deserialize_with = "text")]
    digest: String,
    #[serde(deserialize_with = "foreign::count")]
    tokens: Option<u64>,
    #[serde(deserialize_with = "text")]
    note: String,
    /// The audited parts by their keys.
    #[serde(deserialize_with = "foreign::fields")]
    parts: Option<Map<String, Value>>,
}

/// One audited part in `baseline.json`.
#[derive(Default, Deserialize, Serialize)]
#[serde(default)]
struct AuditedPart<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    digest: Option<Cow<'a, str>>,
    #[serde(deserialize_with = "foreign::count")]
    tokens: Option<u64>,
    #[serde(borrow, deserialize_with = "foreign::text")]
    owner: Cow<'a, str>,
}

/// One row of `decisions.jsonl`. A person can edit the file, so a value of another type or an
/// unknown word counts as absent.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
#[serde(default)]
pub struct Decision {
    #[serde(deserialize_with = "text")]
    pub id: String,
    #[serde(deserialize_with = "time")]
    pub at: i64,
    #[serde(deserialize_with = "author")]
    pub by: Option<PromptAuditAuthor>,
    #[serde(deserialize_with = "text")]
    pub key: String,
    #[serde(deserialize_with = "text")]
    pub variant: String,
    #[serde(deserialize_with = "text")]
    pub digest: String,
    #[serde(deserialize_with = "verdict")]
    pub verdict: Option<PromptAuditVerdict>,
    #[serde(deserialize_with = "text")]
    pub note: String,
    /// The note that closed the decision. A later `resolve` row has it.
    #[serde(skip_serializing, deserialize_with = "word")]
    pub resolved: Option<String>,
    #[serde(rename = "type", skip_serializing, deserialize_with = "text")]
    pub(crate) kind: String,
}

/// The row of `decisions.jsonl` that closes a decision.
#[derive(Debug, Serialize)]
#[serde(tag = "type", rename = "resolve")]
pub struct Resolve<'a> {
    pub id: &'a str,
    pub note: &'a str,
    pub at: i64,
}

fn word<'de, D: Deserializer<'de>>(from: D) -> Result<Option<String>, D::Error> {
    Ok(foreign::word(from)?.map(Cow::into_owned))
}

/// A text, empty when it is absent.
pub fn text<'de, D: Deserializer<'de>>(from: D) -> Result<String, D::Error> {
    foreign::text(from).map(Cow::into_owned)
}

fn time<'de, D: Deserializer<'de>>(from: D) -> Result<i64, D::Error> {
    foreign::integer(from).map(Option::unwrap_or_default)
}

fn author<'de, D: Deserializer<'de>>(from: D) -> Result<Option<PromptAuditAuthor>, D::Error> {
    Ok(foreign::word(from)?.and_then(|word| PromptAuditAuthor::from_wire(&word)))
}

/// The word of a verdict, or nothing when it is not one.
pub fn verdict<'de, D>(from: D) -> Result<Option<PromptAuditVerdict>, D::Error>
where
    D: Deserializer<'de>,
{
    Ok(foreign::word(from)?.and_then(|word| PromptAuditVerdict::from_wire(&word)))
}

/// The name of a variant: a runtime, a role and the interactive flag.
pub fn variant(runtime: &str, audience: SessionRole, interactive: bool) -> String {
    let mode = if interactive { "interactive" } else { "cli" };
    format!("{runtime}/{}/{mode}", audience.wire())
}

/// The key of a part: its owner and its label.
pub fn key(owner: &str, label: &str) -> String {
    format!("{owner} | {label}")
}

impl Audited {
    /// `new` when the baseline has no such key, `changed` when its digest differs.
    fn status(&self, key: &str, digest: &str) -> PromptAuditStatus {
        let part = self.parts.as_ref().and_then(|parts| parts.get(key));
        let AuditedPart { digest: before, .. } = part.map(foreign::view).unwrap_or_default();
        match before {
            None => PromptAuditStatus::New,
            Some(before) if before == digest => PromptAuditStatus::Same,
            Some(_) => PromptAuditStatus::Changed,
        }
    }
}

/// One variant of the audit: the parts of a rendered prompt against the baseline
/// entry of the same variant.
pub fn snapshot(prompt: &SessionPrompt, audited: &Audited) -> PromptAuditVariant {
    let mut parts = Vec::new();
    let mut owners: BTreeMap<&str, u64> = BTreeMap::new();
    for message in &prompt.messages {
        for part in &message.parts {
            owners
                .entry(&part.owner)
                .and_modify(|sum| *sum = sum.saturating_add(part.tokens))
                .or_insert(part.tokens);
            parts.push(part_row(part, &message.tag, audited));
        }
    }
    let mut removed: Vec<String> = audited
        .parts
        .iter()
        .flat_map(Map::keys)
        .filter(|key| !parts.iter().any(|row| row.key == **key))
        .cloned()
        .collect();
    removed.sort();
    let mut by_owner: Vec<_> = owners
        .into_iter()
        .map(|(owner, tokens)| PromptAuditOwner {
            owner: owner.into(),
            tokens,
        })
        .collect();
    // The owners are in the order of their names, and the sort keeps it for equal counts.
    by_owner.sort_by_key(|row| std::cmp::Reverse(row.tokens));
    PromptAuditVariant {
        variant: variant(&prompt.runtime.id, prompt.audience, prompt.interactive),
        runtime: prompt.runtime.id.clone(),
        audience: prompt.audience,
        interactive: prompt.interactive,
        tokens: prompt.tokens,
        chars: prompt.chars,
        digest: prompt.digest.clone(),
        token_source: prompt.token_source,
        baseline_at: audited.at.map(wire_ms),
        by_owner,
        parts,
        removed,
    }
}

/// One part of a variant, with its status against the baseline.
fn part_row(part: &PromptPart, message: &str, audited: &Audited) -> PromptAuditPart {
    let owner = match part.owner.as_str() {
        "" => "unknown",
        owner => owner,
    };
    let key = key(owner, &part.label);
    PromptAuditPart {
        status: audited.status(&key, &part.digest),
        key,
        message: message.into(),
        owner: owner.into(),
        label: part.label.clone(),
        tokens: part.tokens,
        chars: part.chars,
        digest: part.digest.clone(),
        content: part.content.clone(),
        path: part.path.clone(),
        audience: part.audience,
    }
}

/// Read the rows of `decisions.jsonl`. A `resolve` row closes the decision that it
/// names, so the earlier decision carries `resolved`.
pub fn folded(log: &str) -> Vec<Decision> {
    let mut rows: Vec<Decision> = Vec::new();
    for line in log.lines().filter(|line| !line.trim().is_empty()) {
        let Ok(row) = foreign::read::<Decision>(line) else {
            continue;
        };
        if row.kind != "resolve" {
            rows.push(row);
            continue;
        }
        let mut priors = rows.iter_mut().filter(|_| !row.id.is_empty());
        if let Some(prior) = priors.find(|prior| prior.id == row.id) {
            prior.resolved = Some(row.note);
        }
    }
    rows
}

/// One decision on the wire. `stale` tells that the text of its part changed since.
pub fn decision(row: &Decision, stale: bool) -> PromptAuditDecision {
    PromptAuditDecision {
        id: row.id.clone(),
        at: wire_ms(row.at),
        by: row.by.unwrap_or(PromptAuditAuthor::Human),
        key: row.key.clone(),
        variant: row.variant.clone(),
        digest: row.digest.clone(),
        verdict: row.verdict.unwrap_or(PromptAuditVerdict::Keep),
        note: row.note.clone(),
        resolved: row.resolved.clone(),
        stale,
    }
}

/// The part of a variant, when the audit holds it.
pub fn part<'a>(
    variants: &'a [PromptAuditVariant],
    variant: &str,
    key: &str,
) -> Option<&'a PromptAuditPart> {
    let variant = variants.iter().find(|row| row.variant == variant)?;
    variant.parts.iter().find(|part| part.key == key)
}

/// The new `baseline.json` document: the current parts of each variant.
pub fn baseline(variants: &[PromptAuditVariant], at: i64, note: &str) -> Value {
    let audited = |row: &PromptAuditVariant| Audited {
        at: Some(at),
        digest: row.digest.clone(),
        tokens: Some(row.tokens),
        note: note.into(),
        parts: Some(row.parts.iter().map(audited_part).collect()),
    };
    let rows = variants.iter();
    Value::Object(
        rows.map(|row| (row.variant.clone(), json!(audited(row))))
            .collect(),
    )
}

fn audited_part(part: &PromptAuditPart) -> (String, Value) {
    let audited = AuditedPart {
        digest: Some(Cow::Borrowed(&part.digest)),
        tokens: Some(part.tokens),
        owner: Cow::Borrowed(&part.owner),
    };
    (part.key.clone(), json!(audited))
}

/// A decision to send to the agent, with the text of its part now.
#[derive(Debug)]
pub struct ChangeRequest {
    pub decision: PromptAuditDecision,
    pub path: Option<String>,
    pub content: String,
}

/// The text of the turn that sends the change requests of a session, ready to queue.
pub fn change_request(sid: &str, rows: &[ChangeRequest]) -> String {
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
    for (row, position) in rows.iter().zip(1..) {
        let decision = &row.decision;
        text.push_str(&format!(
            "\n### {position}. {} — `{}`\n- id: {}\n- variant: {}\n",
            decision.verdict.wire(),
            decision.key,
            decision.id,
            decision.variant
        ));
        if let Some(path) = &row.path {
            text.push_str(&format!("- source: {path}\n"));
        }
        if !decision.note.is_empty() {
            text.push_str(&format!("- note: {}\n", decision.note));
        }
        if decision.stale {
            text.push_str("- the text changed after this request\n");
        }
        let content = row.content.trim();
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

    fn request(note: &str, path: Option<&str>, content: &str) -> ChangeRequest {
        ChangeRequest {
            decision: PromptAuditDecision {
                id: "a".into(),
                at: 0,
                by: PromptAuditAuthor::Human,
                key: "vis | Common rules".into(),
                variant: "alpha/leader/interactive".into(),
                digest: String::new(),
                verdict: PromptAuditVerdict::Rewrite,
                note: note.into(),
                resolved: None,
                stale: true,
            },
            path: path.map(str::to_owned),
            content: content.into(),
        }
    }

    #[test]
    fn a_change_request_names_the_part_its_source_and_how_to_close_it() {
        let rows = [request("too long", Some("rules.md"), "rules")];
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
        let rows = [request("", None, &content)];
        let text = change_request("sid", &rows);
        assert!(text.contains(&format!("{}\n…", "x".repeat(QUOTE_CHARS))));
    }
}
