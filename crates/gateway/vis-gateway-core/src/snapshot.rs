//! Framing and credential removal for session snapshot trees.
use crate::ApiError;
use serde::{Deserialize, Serialize};
use serde_json::{Value, error::Category};
use std::collections::{BTreeMap, BTreeSet};
use vis_codec::{
    base64::{base64_decode, base64_encode},
    compression,
    etag::sha256_hex,
};
use vis_contract::{
    foreign,
    open::Object,
    snapshot::{Attachment, Row, Session, Tree, Turn},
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

/// The cells of a session row that the manifest names.
#[derive(Default, Deserialize)]
#[serde(default)]
struct SoulCells<'a> {
    id: Option<&'a str>,
    runtime_id: Option<&'a str>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct StateCells<'a> {
    title: Option<&'a str>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct AttachmentCells<'a> {
    bytes_sha256: Option<&'a str>,
    media_type: Option<&'a str>,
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

fn manifest_session(session: &Session) -> ManifestSession<'_> {
    let soul: SoulCells<'_> = foreign::view(&session.soul);
    let state: StateCells<'_> = foreign::view(&session.state);
    ManifestSession {
        id: soul.id,
        parent_id: session.parent_id.as_deref(),
        title: state.title,
        runtime_id: soul.runtime_id,
    }
}

/// The count of the bytes that `text` holds in base64.
fn decoded_len(text: &str) -> usize {
    text.len() / 4 * 3 - text.bytes().rev().take_while(|c| *c == b'=').count()
}

/// Encode the VISSNAP v4 manifest and its zstd JSON payload.
pub fn encode(tree: &Tree, version: &str, now: u64, limit: usize) -> Result<Vec<u8>, ApiError> {
    let doc = vis_codec::json::to_vec(tree).map_err(|_| unreadable())?;
    if doc.len() > limit {
        return Err(too_large("The expanded snapshot exceeds the size limit"));
    }
    let payload = compression::compress(&doc).map_err(|_| unreadable())?;
    let turns = || tree.sessions.iter().flat_map(|session| &session.turns);
    let head = vis_codec::json::to_vec(&Manifest {
        format_version: VERSION,
        vis_version: version,
        created_at: now,
        root_session_id: Some(&tree.root_id),
        sessions: tree.sessions.iter().map(manifest_session).collect(),
        counts: Counts {
            sessions: tree.sessions.len(),
            turns: turns().count(),
            iterations: turns().map(|turn| turn.iterations.len()).sum(),
            attachments: turns().map(|turn| turn.attachments.len()).sum(),
            council_entries: tree
                .council
                .as_ref()
                .map_or(0, |council| council.entries.len()),
        },
        sizes: Sizes {
            payload_bytes: payload.len(),
            attachment_bytes: tree.blobs.values().map(|data| decoded_len(data)).sum(),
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
pub fn decode(data: &[u8], limit: usize) -> Result<Tree, ApiError> {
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
    serde_json::from_slice(&doc).map_err(|error| match error.classify() {
        Category::Data => invalid("The session snapshot tree is damaged"),
        Category::Io | Category::Syntax | Category::Eof => damaged(),
    })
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
            Value::Object(object) => self.object(object),
            _ => {}
        }
    }

    fn object(&self, object: &mut Object) {
        for (mut key, mut val) in std::mem::take(object) {
            self.clean(&mut key);
            self.json(&mut val);
            object.insert(key, val);
        }
    }

    /// Remove credentials from one text attachment. The answer is the digest of its bytes.
    fn attachment(
        &self,
        file: &mut Attachment,
        blobs: &BTreeMap<String, String>,
        rewritten: &mut BTreeMap<String, String>,
    ) -> Result<String, ApiError> {
        let cells: AttachmentCells<'_> = foreign::view(&file.0);
        let sha = cells.bytes_sha256.ok_or_else(unreadable)?;
        let mime = cells.media_type.unwrap_or_default().to_ascii_lowercase();
        let is_binary = !mime.contains("svg")
            && ["image/", "audio/", "video/", "font/"]
                .iter()
                .any(|p| mime.starts_with(p));
        let bytes = blobs.get(sha).filter(|_| !is_binary);
        let bytes = bytes.and_then(|data| base64_decode(data));
        let text = bytes.filter(|bytes| !bytes.contains(&0));
        let Some(mut text) = text.and_then(|bytes| String::from_utf8(bytes).ok()) else {
            return Ok(sha.into());
        };
        if !self.clean(&mut text) {
            return Ok(sha.into());
        }
        let sha = sha256_hex(text.as_bytes());
        file.set_bytes(&sha, text.len());
        rewritten.insert(sha.clone(), base64_encode(text.as_bytes()));
        Ok(sha)
    }

    fn rows<'a>(&self, rows: impl IntoIterator<Item = &'a mut Row>) {
        rows.into_iter().for_each(|row| self.object(row));
    }

    fn turn(&self, turn: &mut Turn) {
        self.object(&mut turn.soul);
        self.rows(&mut turn.state);
        self.rows(&mut turn.iterations);
        for step in turn.steps.iter_mut().flatten() {
            if let Some(id) = &mut step.iteration_id {
                self.clean(id);
            }
            self.object(&mut step.step);
        }
        self.rows(turn.attachments.iter_mut().map(|file| &mut file.0));
    }

    fn session(&self, session: &mut Session) {
        self.object(&mut session.soul);
        self.object(&mut session.state);
        for setting in &mut session.settings {
            self.clean(&mut setting.setting_id);
            self.clean(&mut setting.value);
        }
        session.turns.iter_mut().for_each(|turn| self.turn(turn));
    }

    /// Remove credentials from the snapshot tree, including text attachments.
    pub fn tree(self, tree: &mut Tree) -> Result<(), ApiError> {
        let settings = &tree.sessions.first().ok_or_else(unreadable)?.settings;
        let mut values = Vec::new();
        for row in settings {
            let is_secret = secret_name(&row.setting_id);
            if let Ok(value) = serde_json::from_str::<Value>(&row.value) {
                gather_json(&value, is_secret, &mut values);
            } else if is_secret {
                values.push(row.value.clone());
            }
        }
        let mut redact = Self::forms(values);
        redact.0.extend(self.0);
        redact
            .0
            .sort_unstable_by_key(|s| std::cmp::Reverse(s.len()));
        // Rewrite text payloads and their lookup keys, never image, audio, video or font bytes.
        let mut rewritten = BTreeMap::new();
        let mut used = BTreeSet::new();
        for session in &mut tree.sessions {
            for file in session
                .turns
                .iter_mut()
                .flat_map(|turn| &mut turn.attachments)
            {
                used.insert(redact.attachment(file, &tree.blobs, &mut rewritten)?);
            }
            redact.session(session);
        }
        tree.blobs.retain(|sha, _| used.contains(sha));
        tree.blobs.append(&mut rewritten);
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    const LIMIT: usize = 1 << 20;

    fn file(media_type: &str, bytes: &[u8]) -> (Attachment, (String, String)) {
        let sha = sha256_hex(bytes);
        let row = json!({"media_type": media_type, "bytes_sha256": sha, "size_bytes": bytes.len()});
        let Value::Object(row) = row else { panic!() };
        (Attachment(row), (sha, base64_encode(bytes)))
    }

    #[test]
    fn a_text_file_loses_its_credentials_and_an_image_keeps_its_bytes() {
        let secret = b"the fixture-test-token";
        let (text, image) = (file("text/plain", secret), file("image/png", secret));
        let other = file("text/plain", b"no credential");
        let mut tree = Tree {
            sessions: vec![Session {
                turns: vec![Turn {
                    attachments: vec![text.0, other.0],
                    ..Turn::default()
                }],
                ..Session::default()
            }],
            blobs: BTreeMap::from([text.1, other.1.clone()]),
            ..Tree::default()
        };
        let redact = || Redact::forms(vec!["fixture-test-token".into()]);
        redact().tree(&mut tree).unwrap();
        let clean = file("text/plain", b"the [REDACTED]");
        let files = &tree.sessions[0].turns[0].attachments;
        assert_eq!(files[0].0, clean.0.0);
        assert_eq!(tree.blobs, BTreeMap::from([clean.1, other.1]));

        tree.sessions[0].turns[0].attachments = vec![image.0];
        tree.blobs = BTreeMap::from([image.1.clone()]);
        redact().tree(&mut tree).unwrap();
        assert_eq!(tree.blobs, BTreeMap::from([image.1]));
    }

    #[test]
    fn a_payload_of_another_shape_is_a_damaged_tree() {
        let file = encode(&Tree::default(), "dev", 0, LIMIT).unwrap();
        assert!(decode(&file, LIMIT).unwrap().sessions.is_empty());
        let payload = compression::compress(br#"{"root-id":7}"#).unwrap();
        let head = json!({"payload_sha256": sha256_hex(&payload)}).to_string();
        let mut file = file[..12].to_vec();
        file.extend(u32::try_from(head.len()).unwrap().to_be_bytes());
        file.extend(head.into_bytes());
        file.extend(payload);
        let error = decode(&file, LIMIT).unwrap_err();
        assert_eq!(error.status, 400);
        assert_eq!(
            error.envelope()["error"]["message"],
            "The session snapshot tree is damaged"
        );
    }
}
