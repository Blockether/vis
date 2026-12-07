//! Framing and credential removal for typed session snapshot trees.
use crate::ApiError;
use serde_json::{Value, json};
use vis_codec::{
    etag::sha256_hex,
    storage::{self, StoredValue as S},
};

mod atif;
pub mod trajectory;
pub use atif::decode_atif;

const MAGIC: &[u8] = b"VISSNAP\0";
const VERSION: i32 = 3;
const HEADER: usize = 16;
const MAX_MANIFEST: usize = 16 * 1024 * 1024;

fn unreadable() -> ApiError {
    let text = "A saved record is not readable";
    ApiError::new(409, "session/snapshot-incomplete", text).public(text)
}

fn too_large(text: &'static str) -> ApiError {
    ApiError::new(413, "session/snapshot-too-large", text).public(text)
}

fn get<'a>(obj: &'a S, key: &str) -> &'a S {
    if let S::Map(rows) = obj {
        return rows
            .iter()
            .find_map(|(k, v)| match k {
                S::String(k) | S::Keyword(None, k) if k == key => Some(v),
                _ => None,
            })
            .unwrap_or(&S::Null);
    }
    &S::Null
}
fn seq(v: &S) -> &[S] {
    if let S::Vector(xs) = v { xs } else { &[] }
}
fn text(v: &S) -> Option<&str> {
    if let S::String(s) = v { Some(s) } else { None }
}
/// Encode the canonical VISSNAP v3 manifest and typed payload.
pub fn encode(tree: &S, version: &str, now: u64, limit: usize) -> Result<Vec<u8>, ApiError> {
    let doc = storage::json_document(tree).map_err(|_| unreadable())?;
    if doc.len() > limit {
        return Err(too_large("The expanded snapshot exceeds the size limit"));
    }
    let payload = storage::encode_document(doc.as_bytes()).map_err(|_| unreadable())?;
    let entries = seq(get(tree, "sessions"));
    let sessions: Vec<_> = entries.iter().map(|row| json!({
        "id": text(get(get(row, "soul"), "id")), "parent_id": text(get(row, "parent-id")),
        "title": text(get(get(row, "state"), "title")), "runtime_id": text(get(get(row, "soul"), "runtime_id")),
    })).collect();
    let turns = || entries.iter().flat_map(|row| seq(get(row, "turns")));
    let attachment_bytes: usize = match get(tree, "blobs") {
        S::Map(blobs) => blobs
            .iter()
            .map(|(_, v)| match v {
                S::Bytes(b) => b.len(),
                _ => 0,
            })
            .sum(),
        _ => 0,
    };
    let head = serde_json::to_vec(&json!({
        "format_version": VERSION, "vis_version": version, "created_at": now,
        "root_session_id": text(get(tree, "root-id")), "sessions": sessions,
        "counts": { "sessions": sessions.len(), "turns": turns().count(),
            "iterations": turns().map(|row| seq(get(row,"iterations")).len()).sum::<usize>(),
            "attachments": turns().map(|row| seq(get(row,"attachments")).len()).sum::<usize>(),
            "council_entries": seq(get(get(tree,"council"),"entries")).len() },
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

/// Verify the VISSNAP v3 frame, digest and expansion limit before restoring rows.
pub fn decode(data: &[u8], limit: usize) -> Result<S, ApiError> {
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
    storage::unpack(payload, limit)
        .map_err(|_| invalid("The session snapshot payload is damaged or has an unknown value"))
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

    fn row(&self, value: &mut S, depth: usize, limit: usize) -> Result<bool, ApiError> {
        if depth > 128 {
            return Err(unreadable());
        }
        let mut changed = false;
        match value {
            S::String(s) | S::Tagged(_, s) => changed |= self.clean(s),
            S::Bytes(bytes) if storage::framed(bytes) => {
                let mut value = storage::unpack(bytes, limit).map_err(|_| unreadable())?;
                if self.row(&mut value, depth + 1, limit)? {
                    *bytes = storage::pack(&value).map_err(|_| unreadable())?;
                    changed = true;
                }
            }
            S::Bytes(bytes) if !bytes.contains(&0) => {
                if let Ok(s) = std::str::from_utf8(bytes) {
                    let mut s = s.to_owned();
                    if self.clean(&mut s) {
                        *bytes = s.into_bytes();
                        changed = true;
                    }
                }
            }
            S::Vector(xs) | S::List(xs) | S::Queue(xs) | S::Set(xs) | S::SortedSet(xs) => {
                for x in xs {
                    changed |= self.row(x, depth + 1, limit)?;
                }
            }
            S::Map(xs) | S::SortedMap(xs) => {
                for (k, v) in xs {
                    changed |= self.row(k, depth + 1, limit)?;
                    changed |= self.row(v, depth + 1, limit)?;
                }
            }
            S::Metadata(pair) | S::Entry(pair) => {
                changed |= self.row(&mut pair.0, depth + 1, limit)?;
                changed |= self.row(&mut pair.1, depth + 1, limit)?;
            }
            _ => (),
        }
        Ok(changed)
    }

    /// Remove credentials from typed values, including text attachments.
    pub fn tree(self, tree: &mut S, limit: usize) -> Result<(), ApiError> {
        let settings = seq(get(
            seq(get(tree, "sessions")).first().ok_or_else(unreadable)?,
            "settings",
        ));
        let mut values = Vec::new();
        for row in settings {
            if let Some(val) = text(get(row, "value")) {
                let is_secret = text(get(row, "setting_id")).is_some_and(secret_name);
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
        let S::Map(fields) = tree else {
            return Err(unreadable());
        };
        // Rewrite text payloads and their lookup keys, never image, audio, video or font bytes.
        let blobs_at = fields
            .iter()
            .position(|(key, _)| matches!(key,S::Keyword(None,k) if k == "blobs"))
            .ok_or_else(unreadable)?;
        let S::Map(mut blobs) = std::mem::replace(
            &mut fields.get_mut(blobs_at).ok_or_else(unreadable)?.1,
            S::Null,
        ) else {
            return Err(unreadable());
        };
        let mut rewritten = Vec::new();
        let mut used = std::collections::BTreeSet::new();
        for (key, part) in fields.iter_mut() {
            if !matches!(key,S::Keyword(None,k) if k == "sessions") {
                continue;
            }
            let S::Vector(sessions) = part else {
                return Err(unreadable());
            };
            for session in sessions {
                let S::Vector(turns) = field_mut(session, "turns")? else {
                    return Err(unreadable());
                };
                for turn in turns {
                    let S::Vector(att) = field_mut(turn, "attachments")? else {
                        return Err(unreadable());
                    };
                    for row in att {
                        let sha = text(get(row, "bytes_sha256")).ok_or_else(unreadable)?;
                        let mime = text(get(row, "media_type"))
                            .unwrap_or_default()
                            .to_ascii_lowercase();
                        let binary = !mime.contains("svg")
                            && ["image/", "audio/", "video/", "font/"]
                                .iter()
                                .any(|p| mime.starts_with(p));
                        let mut new_sha = sha.to_owned();
                        if !binary
                            && let Some(S::Bytes(bytes)) = blobs
                                .iter()
                                .find_map(|(k, v)| (text(k) == Some(sha)).then_some(v))
                            && !bytes.contains(&0)
                            && let Ok(s) = std::str::from_utf8(bytes)
                        {
                            let mut s = s.to_owned();
                            if redact.clean(&mut s) {
                                new_sha = sha256_hex(s.as_bytes());
                                *field_mut(row, "bytes_sha256")? = S::String(new_sha.clone());
                                *field_mut(row, "size_bytes")? = S::Integer(s.len() as i64);
                                rewritten
                                    .push((S::String(new_sha.clone()), S::Bytes(s.into_bytes())));
                            }
                        }
                        used.insert(new_sha);
                    }
                }
            }
            redact.row(part, 0, limit)?;
        }
        blobs.retain(|(k, _)| text(k).is_some_and(|s| used.contains(s)));
        blobs.extend(rewritten);
        blobs.sort_unstable_by(|a, b| text(&a.0).cmp(&text(&b.0)));
        blobs.dedup_by(|a, b| a.0 == b.0);
        if let Some(slot) = fields.get_mut(blobs_at) {
            slot.1 = S::Map(blobs);
        }
        Ok(())
    }
}

fn field_mut<'a>(value: &'a mut S, name: &str) -> Result<&'a mut S, ApiError> {
    if let S::Map(fields) = value {
        for (key, val) in fields {
            if matches!(key, S::Keyword(None, key) if key == name) {
                return Ok(val);
            }
        }
    }
    Err(unreadable())
}
