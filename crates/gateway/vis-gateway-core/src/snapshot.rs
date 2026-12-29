//! Framing and credential removal for session snapshot trees.
use crate::ApiError;
use serde::{Deserialize, Serialize, de::IgnoredAny};
use serde_json::{Map, Value, json};
use std::borrow::Cow;
use vis_codec::{
    base64::{base64_decode, base64_encode},
    compression,
    etag::sha256_hex,
};
use vis_contract::foreign;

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

/// The parts of a snapshot tree that the manifest counts.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Tree<'a> {
    #[serde(borrow, rename = "root-id", deserialize_with = "foreign::word")]
    root_id: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "foreign::rows")]
    sessions: Vec<SessionTree<'a>>,
    #[serde(deserialize_with = "foreign::object")]
    council: CouncilTree,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct SessionTree<'a> {
    #[serde(borrow, rename = "parent-id", deserialize_with = "foreign::word")]
    parent_id: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "foreign::object")]
    soul: SoulRow<'a>,
    #[serde(borrow, deserialize_with = "foreign::object")]
    state: StateRow<'a>,
    #[serde(deserialize_with = "foreign::rows")]
    turns: Vec<TurnTree>,
    #[serde(borrow, deserialize_with = "foreign::rows")]
    settings: Vec<SettingRow<'a>>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct SoulRow<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    id: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "foreign::word")]
    runtime_id: Option<Cow<'a, str>>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct StateRow<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    title: Option<Cow<'a, str>>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct TurnTree {
    #[serde(deserialize_with = "foreign::rows")]
    iterations: Vec<IgnoredAny>,
    #[serde(deserialize_with = "foreign::rows")]
    attachments: Vec<IgnoredAny>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct CouncilTree {
    #[serde(deserialize_with = "foreign::rows")]
    entries: Vec<IgnoredAny>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct SettingRow<'a> {
    #[serde(borrow, deserialize_with = "foreign::text")]
    setting_id: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "foreign::word")]
    value: Option<Cow<'a, str>>,
}

/// The first JSON of a snapshot file. It tells what the payload holds.
#[derive(Serialize)]
struct Manifest<'a> {
    format_version: i32,
    vis_version: &'a str,
    created_at: u64,
    root_session_id: Option<&'a str>,
    sessions: Vec<ManifestSession<'a>>,
    counts: Counts,
    sizes: Sizes,
    payload_sha256: String,
}

#[derive(Serialize)]
struct ManifestSession<'a> {
    id: Option<&'a str>,
    parent_id: Option<&'a str>,
    title: Option<&'a str>,
    runtime_id: Option<&'a str>,
}

#[derive(Serialize)]
struct Counts {
    sessions: usize,
    turns: usize,
    iterations: usize,
    attachments: usize,
    council_entries: usize,
}

#[derive(Serialize)]
struct Sizes {
    payload_bytes: usize,
    attachment_bytes: usize,
}

/// The part of a manifest that a reader checks.
#[derive(Default, Deserialize)]
#[serde(default)]
struct ManifestDigest {
    #[serde(deserialize_with = "foreign::filled")]
    payload_sha256: Option<String>,
}

/// Encode the VISSNAP v4 manifest and its zstd JSON payload.
pub fn encode(tree: &Value, version: &str, now: u64, limit: usize) -> Result<Vec<u8>, ApiError> {
    let doc = vis_codec::json::to_vec(tree).map_err(|_| unreadable())?;
    if doc.len() > limit {
        return Err(too_large("The expanded snapshot exceeds the size limit"));
    }
    let payload = compression::compress(&doc).map_err(|_| unreadable())?;
    let blobs = tree.get("blobs").and_then(Value::as_object);
    let attachment_bytes = blobs
        .into_iter()
        .flat_map(|blobs| blobs.values())
        .filter_map(Value::as_str)
        .map(|b| b.len() / 4 * 3 - b.bytes().rev().take_while(|c| *c == b'=').count())
        .sum();
    let tree: Tree<'_> = foreign::view(tree);
    let turns = || tree.sessions.iter().flat_map(|session| &session.turns);
    let sessions = tree.sessions.iter().map(|session| ManifestSession {
        id: session.soul.id.as_deref(),
        parent_id: session.parent_id.as_deref(),
        title: session.state.title.as_deref(),
        runtime_id: session.soul.runtime_id.as_deref(),
    });
    let head = vis_codec::json::to_vec(&Manifest {
        format_version: VERSION,
        vis_version: version,
        created_at: now,
        root_session_id: tree.root_id.as_deref(),
        sessions: sessions.collect(),
        counts: Counts {
            sessions: tree.sessions.len(),
            turns: turns().count(),
            iterations: turns().map(|turn| turn.iterations.len()).sum(),
            attachments: turns().map(|turn| turn.attachments.len()).sum(),
            council_entries: tree.council.entries.len(),
        },
        sizes: Sizes {
            payload_bytes: payload.len(),
            attachment_bytes,
        },
        payload_sha256: sha256_hex(&payload),
    })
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
    let ManifestDigest { payload_sha256 } = foreign::view(&head);
    if payload_sha256 != Some(sha256_hex(payload)) {
        return Err(invalid(
            "The session snapshot payload does not match its digest",
        ));
    }
    let damaged = || invalid("The session snapshot payload is damaged or has an unknown value");
    let doc = compression::decompress(payload, limit).map_err(|_| damaged())?;
    serde_json::from_slice(&doc).map_err(|_| damaged())
}

const REDACTED: &str = "[REDACTED]";

#[derive(Default, Deserialize)]
#[serde(default)]
struct AttachmentRow<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    bytes_sha256: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "foreign::text")]
    media_type: Cow<'a, str>,
}

/// The rows of a table in a snapshot tree, to rewrite in place.
fn rows_mut<'a>(row: &'a mut Value, table: &str) -> Result<&'a mut Vec<Value>, ApiError> {
    let rows = row.get_mut(table).and_then(Value::as_array_mut);
    rows.ok_or_else(unreadable)
}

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
            if let Ok(escaped) = vis_codec::json::to_string(&secret)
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

    /// Remove credentials from one text attachment. The answer is the digest of its bytes.
    fn attachment(
        &self,
        row: &mut Value,
        blobs: &Map<String, Value>,
        rewritten: &mut Vec<(String, Value)>,
    ) -> Result<String, ApiError> {
        let info: AttachmentRow<'_> = foreign::view(&*row);
        let sha = info.bytes_sha256.ok_or_else(unreadable)?.into_owned();
        let mime = info.media_type.to_ascii_lowercase();
        let is_binary = !mime.contains("svg")
            && ["image/", "audio/", "video/", "font/"]
                .iter()
                .any(|p| mime.starts_with(p));
        let bytes = blobs.get(&sha).filter(|_| !is_binary);
        let bytes = bytes.and_then(Value::as_str).and_then(base64_decode);
        let text = bytes.filter(|bytes| !bytes.contains(&0));
        let Some(mut text) = text.and_then(|bytes| String::from_utf8(bytes).ok()) else {
            return Ok(sha);
        };
        if !self.clean(&mut text) {
            return Ok(sha);
        }
        let sha = sha256_hex(text.as_bytes());
        if let Some(row) = row.as_object_mut() {
            row.insert("bytes_sha256".into(), json!(sha));
            row.insert("size_bytes".into(), json!(text.len()));
        }
        rewritten.push((sha.clone(), json!(base64_encode(text.as_bytes()))));
        Ok(sha)
    }

    /// Remove credentials from the snapshot tree, including text attachments.
    pub fn tree(self, tree: &mut Value, _limit: usize) -> Result<(), ApiError> {
        let first = rows_mut(tree, "sessions")?.first().ok_or_else(unreadable)?;
        let SessionTree { settings, .. } = foreign::view(first);
        let mut values = Vec::new();
        for row in settings {
            let is_secret = secret_name(&row.setting_id);
            let Some(text) = row.value else {
                continue;
            };
            if let Ok(value) = serde_json::from_str::<Value>(&text) {
                gather_json(&value, is_secret, &mut values);
            } else if is_secret {
                values.push(text.into_owned());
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
        let sessions = fields.get_mut("sessions").ok_or_else(unreadable)?;
        for session in sessions.as_array_mut().ok_or_else(unreadable)? {
            for turn in rows_mut(session, "turns")? {
                for row in rows_mut(turn, "attachments")? {
                    let sha = redact.attachment(row, &blobs, &mut rewritten)?;
                    used.insert(sha);
                }
            }
        }
        redact.json(sessions);
        blobs.retain(|k, _| used.contains(k));
        blobs.extend(rewritten);
        fields.insert("blobs".into(), Value::Object(blobs));
        Ok(())
    }
}
