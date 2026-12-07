//! Browser attachments use inline bytes in the OPFS SQLite store.
use crate::{ports::BrowserRandom, sqlite::statement};
use serde_json::{Map, Value, json};
use vis_codec::storage::base64_decode;
use vis_core::{
    ApiError,
    ports::Random,
    store::{StoreError::Failed, StoreResult},
};
use vis_engine::queue::{SessionQueue, Submission, Turn};
use vis_providers::canonical::{Content, GeneratedImage, Message};

// The queue store writes all pending rows in one call. Leave space for their JSON and other rows.
const ENCODED_LIMIT: usize = 2 * 1024 * 1024;

fn too_large() -> ApiError {
    ApiError::new(
        413,
        "attachment-too-large",
        "Browser pending attachments exceed their limit.",
    )
}

fn invalid() -> ApiError {
    ApiError::new(
        400,
        "invalid-request",
        "An attachment needs a media type and valid base64 bytes.",
    )
}

fn media(row: &Map<String, Value>) -> Option<&str> {
    let mime = row.get("media_type")?.as_str()?;
    let (a, b) = mime.split_once('/')?;
    let token = |s: &str| {
        !s.is_empty()
            && s.bytes()
                .all(|c| c.is_ascii_alphanumeric() || b"!#$&^_.+-".contains(&c))
    };
    (mime.len() <= 128 && token(a) && token(b)).then_some(mime)
}

fn audience(row: &Map<String, Value>) -> &str {
    match row.get("audience").and_then(Value::as_str) {
        Some("model") => "model",
        Some("user") => "user",
        _ => "both",
    }
}

fn kind(row: &Map<String, Value>, media: &str) -> String {
    row.get("kind").and_then(Value::as_str).map_or_else(
        || {
            if media.starts_with("image/") {
                "image".into()
            } else {
                "file".into()
            }
        },
        str::to_owned,
    )
}

fn descriptor(row: &Map<String, Value>, media: &str, size: usize) -> Value {
    let mut fields = json!({"media_type":media,"kind":kind(row, media),"size":size});
    for key in ["filename", "reference"] {
        if let Some(value) = row.get(key).and_then(Value::as_str) {
            fields[key] = json!(value);
        }
    }
    fields
}

fn encoded(input: &Submission) -> usize {
    input
        .attachments
        .iter()
        .filter_map(|row| row.get("base64").and_then(Value::as_str))
        .map(str::len)
        .sum()
}

pub(super) fn check_queue(queue: &SessionQueue) -> Result<(), ApiError> {
    if queue
        .queued()
        .map(|turn| encoded(&turn.input))
        .sum::<usize>()
        > ENCODED_LIMIT
    {
        return Err(too_large());
    }
    Ok(())
}

pub(super) fn previews(input: &Submission) -> Result<Vec<Value>, ApiError> {
    if encoded(input) > ENCODED_LIMIT {
        return Err(too_large());
    }
    let mut previews = vec![];
    for row in &input.attachments {
        if row.get("storage_uri").is_some_and(|v| !v.is_null()) {
            return Err(ApiError::new(
                503,
                "runtime-unavailable",
                "The browser does not open attachment file references.",
            ));
        }
        let mime = media(row).ok_or_else(invalid)?;
        let bytes = row
            .get("base64")
            .and_then(Value::as_str)
            .and_then(base64_decode)
            .ok_or_else(invalid)?;
        if audience(row) != "model" {
            previews.push(descriptor(row, mime, bytes.len()));
        }
    }
    Ok(previews)
}

pub(super) fn model_input(input: &Submission, request: &mut Message) -> Vec<Value> {
    for row in &input.attachments {
        if audience(row) == "user" {
            continue;
        }
        let Some(mime) = media(row) else { continue };
        let Some(data) = row.get("base64").and_then(Value::as_str) else {
            continue;
        };
        let Some(head) = data.get(..data.len().min(16)).and_then(base64_decode) else {
            continue;
        };
        let image = match mime {
            "image/png" => head.starts_with(b"\x89PNG\r\n\x1a\n"),
            "image/jpeg" => head.starts_with(b"\xff\xd8\xff"),
            "image/gif" => head.starts_with(b"GIF87a") || head.starts_with(b"GIF89a"),
            "image/webp" => head.starts_with(b"RIFF") && head.get(8..12) == Some(b"WEBP"),
            _ => false,
        };
        if image {
            request.parts.push(
                Content::Image {
                    url: format!("data:{mime};base64,{data}"),
                    detail: None,
                }
                .into(),
            );
        }
    }
    previews(input).unwrap_or_default()
}

fn hex(bytes: &[u8]) -> String {
    const HEX: &[u8] = b"0123456789abcdef";
    let mut out = String::with_capacity(bytes.len() * 2);
    for &byte in bytes {
        out.push(HEX[usize::from(byte >> 4)] as char);
        out.push(HEX[usize::from(byte & 15)] as char);
    }
    out
}

pub(super) fn inserts(sid: &str, turn: &Turn, now: u64) -> StoreResult<Vec<Value>> {
    turn.input.attachments.iter().enumerate().map(|(position, row)| {
        let mime = media(row).ok_or(Failed)?;
        let bytes = row.get("base64").and_then(Value::as_str).and_then(base64_decode).ok_or(Failed)?;
        let aid = BrowserRandom.uuid().ok_or(Failed)?;
        Ok(statement("INSERT INTO session_attachment(id,session_turn_soul_id,position,kind,media_type,filename,reference,version,size_bytes,audience,created_at,bytes)
            VALUES(?1,?2,?3,?4,?5,?6,?7,(SELECT coalesce(max(a.version)+1,1) FROM session_attachment a
            JOIN session_turn_soul q ON q.id=a.session_turn_soul_id JOIN session_state s ON s.id=q.session_state_id
            WHERE s.session_soul_id=?11 AND a.filename=?6 AND ?6<>''),?8,?9,?10,unhex(?12))",
            json!([aid,turn.turn_id,position,kind(row,mime),mime,row.get("filename").and_then(Value::as_str),
                row.get("reference").and_then(Value::as_str),bytes.len(),audience(row),now,sid,hex(&bytes)])))
    }).collect()
}

pub(super) fn image_inserts(
    tid: &str,
    iteration: &str,
    now: u64,
    images: Vec<GeneratedImage>,
) -> StoreResult<Vec<Value>> {
    images.into_iter().enumerate().map(|(position, image)| {
        let bytes = base64_decode(&image.data).ok_or(Failed)?;
        let aid = BrowserRandom.uuid().ok_or(Failed)?;
        // If the guarded step insert found no running turn, save no rows.
        Ok(statement("INSERT INTO session_attachment(id,session_turn_soul_id,session_turn_iteration_id,position,kind,media_type,size_bytes,audience,created_at,bytes)
            SELECT ?1,?2,id,?4,'image',?5,?6,'user',?7,unhex(?8) FROM session_turn_iteration WHERE id=?3",
            json!([aid,tid,iteration,position,image.media_type,bytes.len(),now,hex(&bytes)])))
    }).collect()
}

/// Bytes accepted from a scoped eval. They never enter tool replies or the event log.
pub(super) struct Published {
    id: String,
    call: String,
    file: vis_core::store::attachment::Inline,
}

const PUBLISHED_FILES: usize = 8;
const PUBLISHED_BYTES: usize = 512 * 1024;

#[derive(Default)]
pub(super) struct Pending {
    files: Vec<Published>,
    bytes: usize,
}

impl Pending {
    pub fn remaining(&self) -> (usize, usize) {
        (
            PUBLISHED_FILES - self.files.len(),
            PUBLISHED_BYTES - self.bytes,
        )
    }

    pub fn accept(&mut self, call: &str, payload: Value, limits: (usize, usize)) -> Option<Value> {
        if self.files.len() >= limits.0 {
            return None;
        }
        let file = vis_core::store::attachment::Inline::parse(payload)?;
        if file.bytes.len() > limits.1 - self.bytes {
            return None;
        }
        let id = BrowserRandom.uuid()?;
        let descriptor = file.descriptor(&id, call);
        self.bytes += file.bytes.len();
        self.files.push(Published {
            id,
            call: call.into(),
            file,
        });
        Some(descriptor)
    }

    pub(super) fn entries(&self) -> impl Iterator<Item = (Value, &[u8])> {
        self.files
            .iter()
            .rev()
            .map(|p| (p.file.descriptor(&p.id, &p.call), p.file.bytes.as_slice()))
    }

    pub fn append(&mut self, mut other: Self) -> Vec<Value> {
        let descriptors = other
            .files
            .iter()
            .map(|p| p.file.descriptor(&p.id, &p.call))
            .collect();
        self.bytes += other.bytes;
        self.files.append(&mut other.files);
        descriptors
    }

    pub fn take(&mut self) -> Vec<Published> {
        self.bytes = 0;
        std::mem::take(&mut self.files)
    }
}

pub(super) fn output_inserts(
    sid: &str,
    tid: &str,
    iteration: &str,
    now: u64,
    files: Vec<Published>,
) -> impl Iterator<Item = Value> {
    files.into_iter().enumerate().map(move |(position, p)| {
        statement("INSERT INTO session_attachment(id,session_turn_soul_id,session_turn_iteration_id,position,kind,media_type,filename,size_bytes,audience,created_at,bytes,tool_call_id,version)
            SELECT ?1,?2,id,?4,?5,?6,?7,?8,'user',?9,unhex(?10),?11,
                (SELECT coalesce(max(a.version)+1,1) FROM session_attachment a
                 JOIN session_turn_soul q ON q.id=a.session_turn_soul_id JOIN session_state s ON s.id=q.session_state_id
                 WHERE s.session_soul_id=?12 AND a.filename=?7 AND ?7<>'')
            FROM session_turn_iteration WHERE id=?3",
            json!([p.id,tid,iteration,position,p.file.kind(),p.file.media_type,p.file.filename,p.file.bytes.len(),now,hex(&p.file.bytes),p.call,sid]))
    })
}
