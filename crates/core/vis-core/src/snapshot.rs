//! Framing and credential removal for session snapshot trees.
use crate::ApiError;
use serde_json::{Value, json};
use vis_codec::{
    base64::{base64_decode, base64_encode},
    compression,
    etag::sha256_hex,
};

mod atif;
pub mod trajectory;
pub use atif::decode_atif;

const MAGIC: &[u8] = b"VISSNAP\0";
const VERSION: i32 = 4;
const HEADER: usize = 16;
const MAX_MANIFEST: usize = 16 * 1024 * 1024;

fn unreadable() -> ApiError {
    let text = "A saved record is not readable";
    ApiError::new(409, "session/snapshot-incomplete", text).public(text)
}

fn too_large(text: &'static str) -> ApiError {
    ApiError::new(413, "session/snapshot-too-large", text).public(text)
}

fn seq(v: &Value) -> &[Value] {
    v.as_array().map_or(&[], Vec::as_slice)
}

/// Encode the VISSNAP v4 manifest and its zstd JSON payload.
pub fn encode(tree: &Value, version: &str, now: u64, limit: usize) -> Result<Vec<u8>, ApiError> {
    let doc = serde_json::to_vec(tree).map_err(|_| unreadable())?;
    if doc.len() > limit {
        return Err(too_large("The expanded snapshot exceeds the size limit"));
    }
    let payload = compression::compress(&doc).map_err(|_| unreadable())?;
    let entries = seq(&tree["sessions"]);
    let sessions: Vec<_> = entries.iter().map(|row| json!({
        "id": row.pointer("/soul/id").and_then(Value::as_str), "parent_id": row["parent-id"].as_str(),
        "title": row.pointer("/state/title").and_then(Value::as_str),
            "runtime_id": row.pointer("/soul/runtime_id").and_then(Value::as_str),
    })).collect();
    let turns = || entries.iter().flat_map(|row| seq(&row["turns"]));
    let attachment_bytes: usize = tree["blobs"]
        .as_object()
        .into_iter()
        .flat_map(|blobs| blobs.values())
        .filter_map(Value::as_str)
        .map(|b| b.len() / 4 * 3 - b.bytes().rev().take_while(|c| *c == b'=').count())
        .sum();
    let head = serde_json::to_vec(&json!({
        "format_version": VERSION, "vis_version": version, "created_at": now,
        "root_session_id": tree["root-id"].as_str(), "sessions": sessions,
        "counts": { "sessions": sessions.len(), "turns": turns().count(),
            "iterations": turns().map(|row| seq(&row["iterations"]).len()).sum::<usize>(),
            "attachments": turns().map(|row| seq(&row["attachments"]).len()).sum::<usize>(),
            "council_entries": tree.pointer("/council/entries").map_or(0, |v| seq(v).len()) },
        "sizes": {"payload_bytes": payload.len(), "attachment_bytes": attachment_bytes},
        "payload_sha256": sha256_hex(&payload),
    }))
    .map_err(|_| unreadable())?;
    let size = HEADER + head.len() + payload.len();
    if size > limit || head.len() > MAX_MANIFEST {
        return Err(too_large("The session snapshot exceeds the size limit"));
    }
    let mut out = Vec::with_capacity(size);
    out.extend(MAGIC);
    out.extend(VERSION.to_be_bytes());
    out.extend((head.len() as u32).to_be_bytes());
    out.extend(head);
    out.extend(payload);
    Ok(out)
}

fn invalid(text: &'static str) -> ApiError {
    ApiError::new(400, "session/invalid-snapshot", text).public(text)
}

/// Verify the VISSNAP v4 frame, digest and expansion limit before restoring rows.
pub fn decode(data: &[u8], limit: usize) -> Result<Value, ApiError> {
    if data.len() > limit {
        return Err(too_large("The session snapshot exceeds the size limit"));
    }
    let Some((&[_, _, _, _, _, _, _, _, v0, v1, v2, v3, l0, l1, l2, l3], body)) = data
        .split_first_chunk::<HEADER>()
        .filter(|_| data.starts_with(MAGIC))
    else {
        return Err(invalid("This file is not a Vis session snapshot"));
    };
    let version = i32::from_be_bytes([v0, v1, v2, v3]);
    if version != VERSION {
        let msg = if version < VERSION {
            "This session snapshot is too old for this Vis.".into()
        } else {
            format!("This session snapshot needs a newer Vis: format version {version}")
        };
        return Err(ApiError::new(400, "session/unsupported-version", msg.clone()).public(msg));
    }
    let length = u32::from_be_bytes([l0, l1, l2, l3]) as usize;
    let bad_manifest = || invalid("The session snapshot manifest is damaged");
    if length > MAX_MANIFEST || HEADER + length > data.len() {
        return Err(bad_manifest());
    }
    let (head, payload) = body.split_at_checked(length).ok_or_else(bad_manifest)?;
    let head: Value = serde_json::from_slice(head).map_err(|_| bad_manifest())?;
    if head.get("payload_sha256").and_then(Value::as_str) != Some(sha256_hex(payload).as_str()) {
        return Err(invalid(
            "The session snapshot payload does not match its digest",
        ));
    }
    let damaged = || invalid("The session snapshot payload is damaged or has an unknown value");
    let doc = compression::decompress(payload, limit).map_err(|_| damaged())?;
    serde_json::from_slice(&doc).map_err(|_| damaged())
}

const REDACTED: &str = "[REDACTED]";

/// Text forms of credentials to remove from an exported snapshot.
#[derive(Default)]
pub struct Redact(Vec<String>);

impl std::fmt::Debug for Redact {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("Redact").finish_non_exhaustive()
    }
}

/// Test whether a configuration field name denotes a credential.
pub fn secret_name(key: &str) -> bool {
    let key = key.to_ascii_lowercase();
    ["token", "password", "passwd", "secret", "credential", "key"]
        .iter()
        .any(|name| key.contains(name))
}

/// Collect string values from credential fields of a parsed configuration.
pub fn gather_json(value: &Value, inside: bool, found: &mut Vec<String>) {
    match value {
        Value::Object(object) => {
            for (key, v) in object {
                gather_json(v, inside || secret_name(key), found);
            }
        }
        Value::Array(array) => {
            for v in array {
                gather_json(v, inside, found);
            }
        }
        Value::String(s) if inside => found.push(s.clone()),
        _ => (),
    }
}

fn percent(text: &str, spaces: &str, lower: bool) -> String {
    let mut encoded = String::new();
    for b in text.bytes() {
        if b.is_ascii_alphanumeric() || b"-._*".contains(&b) {
            encoded.push(b.into());
        } else if b == b' ' {
            encoded.push_str(spaces);
        } else {
            use std::fmt::Write as _;
            if lower {
                let _ = write!(encoded, "%{b:02x}");
            } else {
                let _ = write!(encoded, "%{b:02X}");
            }
        }
    }
    encoded
}

impl Redact {
    /// Include each literal and its common encoded forms.
    pub fn forms(found: Vec<String>) -> Self {
        let mut terms = Vec::new();
        for secret in found.into_iter().filter(|s| s.chars().count() >= 8) {
            if let Ok(escaped) = serde_json::to_string(&secret)
                && let Some(inner) = escaped.strip_prefix('"').and_then(|s| s.strip_suffix('"'))
            {
                terms.push(inner.into());
            }
            for spaces in ["+", "%20"] {
                for lower in [false, true] {
                    terms.push(percent(&secret, spaces, lower));
                }
            }
            terms.push(secret);
        }
        terms.sort_unstable_by(|a, b| b.len().cmp(&a.len()).then_with(|| a.cmp(b)));
        terms.dedup();
        Self(terms)
    }

    fn clean(&self, value: &mut String) -> bool {
        let mut changed = false;
        for term in &self.0 {
            if value.contains(term) {
                *value = value.replace(term, REDACTED);
                changed = true;
            }
        }
        changed
    }

    /// Combine the credential lists from two scopes.
    pub fn include(&mut self, other: Self) {
        self.0.extend(other.0);
        self.0
            .sort_unstable_by(|a, b| b.len().cmp(&a.len()).then_with(|| a.cmp(b)));
        self.0.dedup();
    }

    /// Remove known credential forms from a JSON document.
    pub fn json(&self, value: &mut Value) {
        match value {
            Value::String(s) => {
                self.clean(s);
            }
            Value::Array(values) => values.iter_mut().for_each(|v| self.json(v)),
            Value::Object(object) => {
                for (mut key, mut val) in std::mem::take(object) {
                    self.clean(&mut key);
                    self.json(&mut val);
                    object.insert(key, val);
                }
            }
            _ => {}
        }
    }

    /// Remove credentials from the snapshot tree, including text attachments.
    pub fn tree(self, tree: &mut Value, _limit: usize) -> Result<(), ApiError> {
        let settings = seq(&seq(&tree["sessions"]).first().ok_or_else(unreadable)?["settings"]);
        let mut values = Vec::new();
        for row in settings {
            if let Some(val) = row["value"].as_str() {
                let is_secret = row["setting_id"].as_str().is_some_and(secret_name);
                if let Ok(value) = serde_json::from_str::<Value>(val) {
                    gather_json(&value, is_secret, &mut values);
                } else if is_secret {
                    values.push(val.to_owned());
                }
            }
        }
        let mut redact = Self::forms(values);
        redact.0.extend(self.0);
        redact
            .0
            .sort_unstable_by_key(|s| std::cmp::Reverse(s.len()));
        let fields = tree.as_object_mut().ok_or_else(unreadable)?;
        // Rewrite text payloads and their lookup keys, never image, audio, video or font bytes.
        let Some(Value::Object(mut blobs)) = fields.remove("blobs") else {
            return Err(unreadable());
        };
        let mut rewritten = Vec::new();
        let mut used = std::collections::BTreeSet::new();
        let sessions = fields
            .get_mut("sessions")
            .and_then(Value::as_array_mut)
            .ok_or_else(unreadable)?;
        for session in sessions.iter_mut() {
            let turns = session["turns"].as_array_mut().ok_or_else(unreadable)?;
            for turn in turns {
                let att = turn["attachments"].as_array_mut().ok_or_else(unreadable)?;
                for row in att {
                    let sha = row["bytes_sha256"]
                        .as_str()
                        .ok_or_else(unreadable)?
                        .to_owned();
                    let mime = row["media_type"]
                        .as_str()
                        .unwrap_or_default()
                        .to_ascii_lowercase();
                    let binary = !mime.contains("svg")
                        && ["image/", "audio/", "video/", "font/"]
                            .iter()
                            .any(|p| mime.starts_with(p));
                    let mut new_sha = sha.clone();
                    if !binary
                        && let Some(bytes) = blobs
                            .get(&sha)
                            .and_then(Value::as_str)
                            .and_then(base64_decode)
                        && !bytes.contains(&0)
                        && let Ok(s) = String::from_utf8(bytes)
                    {
                        let mut s = s;
                        if redact.clean(&mut s) {
                            new_sha = sha256_hex(s.as_bytes());
                            row["bytes_sha256"] = json!(new_sha);
                            row["size_bytes"] = json!(s.len());
                            rewritten.push((new_sha.clone(), json!(base64_encode(s.as_bytes()))));
                        }
                    }
                    used.insert(new_sha);
                }
            }
        }
        for (key, part) in fields.iter_mut() {
            if key == "sessions" {
                redact.json(part);
            }
        }
        blobs.retain(|k, _| used.contains(k));
        blobs.extend(rewritten);
        fields.insert("blobs".into(), Value::Object(blobs));
        Ok(())
    }
}
