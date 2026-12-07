use crate::{
    Result, SqliteStore, blob_json, blob_text, column_error, json_col, new_id, one, payload, rows,
    turns::CHAIN,
};
use base64::{
    Engine as _, alphabet,
    engine::{DecodePaddingMode, GeneralPurpose, GeneralPurposeConfig, general_purpose::STANDARD},
};
use rusqlite::{Connection, Row, params};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::collections::BTreeMap;

const MAX_BYTES: usize = 64 * 1024 * 1024;
const DECODE: GeneralPurpose = GeneralPurpose::new(
    &alphabet::STANDARD,
    GeneralPurposeConfig::new()
        .with_decode_padding_mode(DecodePaddingMode::Indifferent)
        .with_decode_allow_trailing_bits(true),
);

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum AttachmentSource {
    User,
    Tool,
}

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct NewAttachment {
    pub id: Option<String>,
    pub version: Option<i64>,
    pub media_type: String,
    pub kind: Option<String>,
    pub filename: Option<String>,
    pub reference: Option<String>,
    pub audience: Option<String>,
    pub base64: Option<String>,
    pub storage_uri: Option<String>,
    pub size: Option<i64>,
    pub tool_call_id: Option<String>,
    pub transcription: Option<String>,
    pub transcription_segments: Option<Value>,
    pub transcription_status: Option<String>,
    pub view_id: Option<String>,
    pub owner: Option<AttachmentOwner>,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct AttachmentOwner {
    pub invocation_id: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub activity_id: Option<String>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct AttachmentInfo {
    pub id: String,
    pub source: AttachmentSource,
    pub tool_call_id: Option<String>,
    pub position: i64,
    pub kind: String,
    pub media_type: String,
    pub filename: Option<String>,
    pub reference: Option<String>,
    pub version: i64,
    pub audience: String,
    pub transcription: Option<String>,
    pub transcription_segments: Option<Value>,
    pub storage_uri: Option<String>,
    pub size: i64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub queued_turn_id: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub view_id: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub owner: Option<AttachmentOwner>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub duration: Option<f64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub peaks: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub transcription_status: Option<String>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct Attachment {
    #[serde(flatten)]
    pub info: AttachmentInfo,
    /// Absent when a byte-limited read omits the payload; null for an external payload.
    #[serde(
        default,
        deserialize_with = "inline_payload",
        skip_serializing_if = "Option::is_none"
    )]
    pub base64: Option<Option<String>>,
}

fn inline_payload<'de, D: serde::Deserializer<'de>>(
    d: D,
) -> std::result::Result<Option<Option<String>>, D::Error> {
    Option::<String>::deserialize(d).map(Some)
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct AttachmentMeta {
    #[serde(flatten)]
    pub info: AttachmentInfo,
    pub has_bytes: bool,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct SessionAttachment<T> {
    pub turn_soul_id: String,
    pub iteration_id: Option<String>,
    #[serde(flatten)]
    pub attachment: T,
}

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct AttachmentReadOptions {
    pub inline_limit: Option<i64>,
    pub attachment_id: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct StoredAttachment {
    pub id: String,
    pub turn_id: String,
    pub version: i64,
    pub position: i64,
}

const INFO:&str="a.id,a.session_turn_soul_id,a.session_turn_iteration_id,a.tool_call_id,a.position,a.kind,a.media_type,a.filename,a.reference,a.version,
 a.audience,a.transcription,a.transcription_segments,a.storage_uri,a.size_bytes,a.queued_turn_id,a.view_id,a.live_invocation_id,a.live_activity_id,
 audio.duration,audio.peaks,status.status transcription_status";
const AUDIO:&str="LEFT JOIN session_attachment_audio audio ON audio.attachment_id=a.id AND a.media_type GLOB 'audio/*'
 LEFT JOIN session_attachment_transcription_status status ON status.attachment_id=a.id AND a.media_type GLOB 'audio/*'";

fn info(row: &Row<'_>) -> rusqlite::Result<AttachmentInfo> {
    let iteration: Option<String> = row.get("session_turn_iteration_id")?;
    let owner: Option<String> = row.get("live_invocation_id")?;
    let activity_id = row.get("live_activity_id")?;
    let transcription = blob_text(row, "transcription")?.filter(|s| !s.is_empty());
    let transcription_status = if transcription.as_ref().is_none_or(|s| s.trim().is_empty()) {
        row.get("transcription_status")?
    } else {
        None
    };
    Ok(AttachmentInfo {
        id: row.get("id")?,
        source: if iteration.is_some() {
            AttachmentSource::Tool
        } else {
            AttachmentSource::User
        },
        tool_call_id: row.get("tool_call_id")?,
        position: row.get("position")?,
        kind: row.get("kind")?,
        media_type: row.get("media_type")?,
        filename: row.get("filename")?,
        reference: row.get("reference")?,
        version: row.get("version")?,
        audience: row.get("audience")?,
        transcription,
        transcription_segments: blob_json(row, "transcription_segments")?,
        storage_uri: row.get("storage_uri")?,
        size: row.get("size_bytes")?,
        queued_turn_id: row.get("queued_turn_id")?,
        view_id: row.get("view_id")?,
        owner: owner.map(|invocation_id| AttachmentOwner {
            invocation_id,
            activity_id,
        }),
        duration: row.get("duration")?,
        peaks: json_col(row, "peaks")?,
        transcription_status,
    })
}

fn bytes(row: &Row<'_>) -> rusqlite::Result<Option<Vec<u8>>> {
    let Some(bytes) = row.get::<_, Option<Vec<u8>>>("bytes")? else {
        return Ok(None);
    };
    let codec: Option<String> = row.get("storage_codec")?;
    if codec.as_deref().is_none_or(|c| c == "raw") {
        return Ok(Some(bytes));
    }
    vis_codec::attachment::unpack(Some(&bytes), codec.as_deref(), MAX_BYTES)
        .map(|v| v.map(std::borrow::Cow::into_owned))
        .map_err(|e| column_error(row, "bytes", e))
}

fn attachment(row: &Row<'_>) -> rusqlite::Result<Attachment> {
    Ok(Attachment {
        info: info(row)?,
        base64: Some(bytes(row)?.map(|b| STANDARD.encode(b))),
    })
}
fn meta(row: &Row<'_>) -> rusqlite::Result<AttachmentMeta> {
    Ok(AttachmentMeta {
        info: info(row)?,
        has_bytes: row.get("has_bytes")?,
    })
}
fn session_attachment<T>(
    row: &Row<'_>,
    map: impl FnOnce(&Row<'_>) -> rusqlite::Result<T>,
) -> rusqlite::Result<SessionAttachment<T>> {
    Ok(SessionAttachment {
        turn_soul_id: row.get("session_turn_soul_id")?,
        iteration_id: row.get("session_turn_iteration_id")?,
        attachment: map(row)?,
    })
}

struct AttachmentTarget<'a> {
    turn: &'a str,
    iteration: Option<&'a str>,
    queued: Option<&'a str>,
    position: i64,
    now: i64,
}

fn insert(
    db: &Connection,
    target: &AttachmentTarget<'_>,
    input: &NewAttachment,
    default_kind: &str,
    default_audience: &str,
) -> Result<Option<StoredAttachment>> {
    let bytes = if input.storage_uri.is_none() {
        let encoded = input.base64.as_deref().unwrap_or_default();
        if encoded.len() > MAX_BYTES.div_ceil(3) * 4 {
            return Ok(None);
        }
        match DECODE.decode(encoded) {
            Ok(bytes) if bytes.len() <= MAX_BYTES => Some(bytes),
            _ => return Ok(None),
        }
    } else {
        None
    };
    let size = bytes.as_ref().map_or_else(
        || input.size.unwrap_or_default(),
        |bytes| bytes.len() as i64,
    );
    let pending = bytes.as_ref().is_some_and(|v| v.len() >= 1024);
    let supplied_id = target
        .iteration
        .or(target.queued)
        .and(input.id.as_deref())
        .filter(|s| !s.is_empty());
    let version = if let Some(version) = target.iteration.and(input.version) {
        version
    } else if let Some(name) = input.filename.as_deref().filter(|s| !s.is_empty()) {
        db.query_row("SELECT coalesce(max(a.version)+1,1) FROM session_turn_soul q JOIN session_state s ON s.id=q.session_state_id
         JOIN session_state other ON other.session_soul_id=s.session_soul_id JOIN session_turn_soul ot ON ot.session_state_id=other.id
         JOIN session_attachment a ON a.session_turn_soul_id=ot.id AND a.filename=?2 WHERE q.id=?1",params![target.turn,name],|r|r.get(0))?
    } else {
        1
    };
    let id = supplied_id.map_or_else(|| new_id(db), |id| Ok(id.to_owned()))?;
    let audience = match input.audience.as_deref().unwrap_or(default_audience) {
        "user" => "user",
        "model" => "model",
        _ => "both",
    };
    let transcription = input
        .transcription
        .as_deref()
        .filter(|s| !s.is_empty())
        .map(|s| payload::pack(&s.into()))
        .transpose()?;
    let segments = input
        .transcription_segments
        .as_ref()
        .map(payload::pack)
        .transpose()?;
    db.execute("INSERT INTO session_attachment(id,session_turn_soul_id,session_turn_iteration_id,tool_call_id,position,kind,media_type,filename,reference,version,
        audience,transcription,transcription_segments,storage_uri,size_bytes,compaction_pending,created_at,bytes,view_id,live_invocation_id,live_activity_id,queued_turn_id)
        VALUES(?1,?2,?3,?4,?5,?6,?7,?8,?9,?10,?11,?12,?13,?14,?15,?16,?17,?18,?19,?20,?21,?22)",params![id,target.turn,target.iteration,input.tool_call_id,target.position,
            input.kind.as_deref().unwrap_or(default_kind),input.media_type,input.filename,input.reference,version,audience,transcription,segments,input.storage_uri,size,pending,target.now,bytes,
            input.view_id,input.owner.as_ref().map(|o|&o.invocation_id),input.owner.as_ref().and_then(|o|o.activity_id.as_ref()),target.queued])?;
    if input.media_type.starts_with("audio/")
        && input
            .transcription
            .as_ref()
            .is_none_or(|s| s.trim().is_empty())
        && let Some(status @ ("silent" | "unavailable")) = input.transcription_status.as_deref()
    {
        db.execute("INSERT INTO session_attachment_transcription_status(attachment_id,status) VALUES (?1,?2)",params![id,status])?;
    }
    Ok(Some(StoredAttachment {
        id,
        turn_id: target.turn.into(),
        version,
        position: target.position,
    }))
}

pub(crate) fn insert_batch(
    db: &Connection,
    turn: &str,
    iteration: Option<&str>,
    items: &[NewAttachment],
    now: i64,
) -> Result<()> {
    let mut counts = BTreeMap::new();
    for (position, item) in items.iter().enumerate() {
        let position = if iteration.is_some() {
            let next = counts.entry(item.tool_call_id.as_deref()).or_insert(0);
            let n = *next;
            *next += 1;
            n
        } else {
            position as i64
        };
        let mut inbound;
        let item = if iteration.is_none() {
            inbound = item.clone();
            inbound.tool_call_id = None;
            inbound.view_id = None;
            inbound.owner = None;
            &inbound
        } else {
            item
        };
        insert(
            db,
            &AttachmentTarget {
                turn,
                iteration,
                queued: None,
                position,
                now,
            },
            item,
            "image",
            "both",
        )?;
    }
    Ok(())
}

fn grouped_user_attachments(
    db: &Connection,
    ids: &[String],
    opt: &AttachmentReadOptions,
    queued: bool,
) -> Result<BTreeMap<String, Vec<Attachment>>> {
    let mut result = BTreeMap::<String, Vec<Attachment>>::new();
    if ids.is_empty() {
        return Ok(result);
    }
    let ids = serde_json::to_string(ids)?;
    let (source, join) = if queued {
        (
        "SELECT oldest.queued_turn_id sid,oldest.session_turn_soul_id turn FROM session_attachment oldest WHERE oldest.rowid IN (
          SELECT min(rowid) FROM session_attachment WHERE queued_turn_id IN (SELECT value FROM json_each(?1)) GROUP BY queued_turn_id)",
        "a.queued_turn_id=source.sid AND a.session_turn_soul_id=source.turn"
    )
    } else {
        (
        "SELECT DISTINCT session_turn_soul_id sid FROM session_attachment WHERE session_turn_iteration_id IS NULL AND queued_turn_id IS NULL
          AND session_turn_soul_id IN (SELECT value FROM json_each(?1))", "a.session_turn_soul_id=source.sid AND a.session_turn_iteration_id IS NULL AND a.queued_turn_id IS NULL"
    )
    };
    let sql=format!("WITH source AS ({source}) SELECT source.sid,{INFO},CASE WHEN ?2 IS NULL OR a.size_bytes<=?2 THEN a.bytes END bytes,a.storage_codec
       FROM source LEFT JOIN session_attachment a ON {join} AND (?3 IS NULL OR a.id=?3) {AUDIO} ORDER BY source.sid,a.position");
    for (id, value) in rows(
        db,
        &sql,
        params![ids, opt.inline_limit, opt.attachment_id],
        |r| {
            let a = r
                .get::<_, Option<String>>("id")?
                .map(|_| attachment(r))
                .transpose()?
                .map(|mut a| {
                    if opt.inline_limit.is_some() && a.base64.as_ref().is_some_and(Option::is_none)
                    {
                        a.base64 = None;
                    }
                    a
                });
            Ok((r.get::<_, String>("sid")?, a))
        },
    )? {
        let group = result.entry(id).or_default();
        if let Some(value) = value {
            group.push(value);
        }
    }
    Ok(result)
}

fn iteration_group<T>(
    db: &Connection,
    ids: &[String],
    projection: &str,
    map: impl Fn(&Row<'_>) -> rusqlite::Result<T>,
) -> Result<BTreeMap<String, Vec<T>>> {
    let ids = serde_json::to_string(ids)?;
    let mut result = BTreeMap::<String, Vec<T>>::new();
    let sql = format!(
        "SELECT {INFO},{projection} FROM session_attachment a {AUDIO} WHERE a.session_turn_iteration_id IN (SELECT value FROM json_each(?1)) ORDER BY a.session_turn_iteration_id,a.tool_call_id,a.position"
    );
    for (id, value) in rows(db, &sql, [ids], |r| {
        Ok((r.get::<_, String>("session_turn_iteration_id")?, map(r)?))
    })? {
        result.entry(id).or_default().push(value);
    }
    Ok(result)
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct AttachmentAddress {
    pub attachment_id: String,
    pub session_id: String,
    pub turn_id: String,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct TranscriptionUpdate {
    pub changed: Option<AttachmentAddress>,
}

impl SqliteStore {
    pub fn attachment_get(&self, id: &str) -> Result<Option<Attachment>> {
        self.read(|db|one(db,&format!("SELECT {INFO},a.bytes,a.storage_codec FROM session_attachment a {AUDIO} WHERE a.id=?1"),[id],attachment))
    }

    pub fn attachment_bytes(&self, id: &str) -> Result<Option<Vec<u8>>> {
        self.read(|db| {
            Ok(one(
                db,
                "SELECT bytes,storage_codec FROM session_attachment WHERE id=?1",
                [id],
                bytes,
            )?
            .flatten())
        })
    }

    pub fn turn_attachments(&self, turn: &str) -> Result<Vec<Attachment>> {
        self.read(|db|rows(db,&format!("SELECT {INFO},a.bytes,a.storage_codec FROM session_attachment a {AUDIO} WHERE a.session_turn_soul_id=?1 AND a.session_turn_iteration_id IS NULL AND a.queued_turn_id IS NULL ORDER BY a.position"),[turn],attachment))
    }

    pub fn turn_all_attachments(&self, turn: &str) -> Result<Vec<Attachment>> {
        self.read(|db|rows(db,&format!("SELECT {INFO},a.bytes,a.storage_codec FROM session_attachment a {AUDIO} WHERE a.session_turn_soul_id=?1 ORDER BY a.session_turn_iteration_id IS NOT NULL,a.position"),[turn],attachment))
    }

    pub fn turns_attachments(
        &self,
        ids: &[String],
        opt: &AttachmentReadOptions,
    ) -> Result<BTreeMap<String, Vec<Attachment>>> {
        self.read(|db| grouped_user_attachments(db, ids, opt, false))
    }

    pub fn queued_turn_attachments(
        &self,
        ids: &[String],
        opt: &AttachmentReadOptions,
    ) -> Result<BTreeMap<String, Vec<Attachment>>> {
        self.read(|db| grouped_user_attachments(db, ids, opt, true))
    }

    pub fn store_queued_turn_attachments(
        &self,
        turn: &str,
        queued: &str,
        items: &[NewAttachment],
    ) -> Result<Vec<String>> {
        if queued.trim().is_empty() {
            return Ok(Vec::new());
        }
        self.write(|db| {
            let mut ids = Vec::new();
            let now = crate::now_ms();
            for (position, item) in items.iter().enumerate() {
                let mut input = item.clone();
                input.tool_call_id = None;
                input.view_id = None;
                input.owner = None;
                input.transcription = None;
                input.transcription_segments = None;
                input.transcription_status = None;
                let target = AttachmentTarget {
                    turn,
                    iteration: None,
                    queued: Some(queued),
                    position: position as i64,
                    now,
                };
                if let Some(row) = insert(db, &target, &input, "image", "both")? {
                    ids.push(row.id);
                }
            }
            Ok(ids)
        })
    }

    pub fn iteration_attachments(&self, id: &str) -> Result<Vec<Attachment>> {
        self.read(|db| rows(db,&format!("SELECT {INFO},a.bytes,a.storage_codec FROM session_attachment a {AUDIO} WHERE a.session_turn_iteration_id=?1 ORDER BY a.tool_call_id,a.position"),[id],attachment))
    }

    pub fn iteration_attachments_meta(&self, id: &str) -> Result<Vec<AttachmentMeta>> {
        self.read(|db| rows(db,&format!("SELECT {INFO},a.bytes IS NOT NULL has_bytes FROM session_attachment a {AUDIO} WHERE a.session_turn_iteration_id=?1 ORDER BY a.tool_call_id,a.position"),[id],meta))
    }

    pub fn iterations_attachments(
        &self,
        ids: &[String],
    ) -> Result<BTreeMap<String, Vec<Attachment>>> {
        self.read(|db| iteration_group(db, ids, "a.bytes,a.storage_codec", attachment))
    }

    pub fn iterations_attachments_meta(
        &self,
        ids: &[String],
    ) -> Result<BTreeMap<String, Vec<AttachmentMeta>>> {
        self.read(|db| iteration_group(db, ids, "a.bytes IS NOT NULL has_bytes", meta))
    }

    pub fn session_attachments(&self, id: &str) -> Result<Vec<SessionAttachment<Attachment>>> {
        self.read(|db| rows(db,&format!("{CHAIN} SELECT {INFO},a.bytes,a.storage_codec FROM chain c JOIN session_turn_soul q ON q.session_state_id=c.id
            JOIN session_attachment a ON a.session_turn_soul_id=q.id {AUDIO} ORDER BY c.depth DESC,q.position,a.session_turn_iteration_id IS NOT NULL,a.position"),[id],|r|session_attachment(r,attachment)))
    }

    pub fn session_attachments_meta(
        &self,
        id: &str,
    ) -> Result<Vec<SessionAttachment<AttachmentMeta>>> {
        self.read(|db| rows(db,&format!("{CHAIN} SELECT {INFO},a.bytes IS NOT NULL has_bytes FROM chain c JOIN session_turn_soul q ON q.session_state_id=c.id
            JOIN session_attachment a ON a.session_turn_soul_id=q.id {AUDIO} ORDER BY c.depth DESC,q.position,a.session_turn_iteration_id IS NOT NULL,a.position"),[id],|r|session_attachment(r,meta)))
    }

    pub fn append_iteration_attachment(
        &self,
        id: &str,
        input: &NewAttachment,
    ) -> Result<Option<StoredAttachment>> {
        self.write(|db| {
            let Some(turn)=one(db,"SELECT s.session_turn_soul_id FROM session_turn_iteration i JOIN session_turn_state s ON s.id=i.session_turn_state_id WHERE i.id=?1",[id],|r|r.get::<_,String>(0))? else{return Ok(None)};
            let position=db.query_row("SELECT coalesce(max(position)+1,0) FROM session_attachment WHERE session_turn_iteration_id=?1 AND tool_call_id IS NULL",[id],|r|r.get(0))?;
            let mut input=input.clone();input.tool_call_id=None;input.id=None;input.version=None;input.reference=None;input.transcription=None;input.transcription_segments=None;input.transcription_status=None;
            insert(db,&AttachmentTarget{turn:&turn,iteration:Some(id),queued:None,position,now:crate::now_ms()},&input,"doc","user")
        })
    }

    pub fn turn_attachment_set_transcription(
        &self,
        turn: &str,
        position: i64,
        text: &str,
        segments: Option<&Value>,
    ) -> Result<Option<TranscriptionUpdate>> {
        if text.trim().is_empty() {
            return Ok(None);
        }
        let text_blob = payload::pack(&text.into())?;
        let segments = segments.map(payload::pack).transpose()?;
        self.write(|db| {
            let Some((address, prior, prior_segments))=one(db,&format!("SELECT a.id,s.session_soul_id,a.transcription,a.transcription_segments FROM session_attachment a JOIN session_turn_soul t ON t.id=a.session_turn_soul_id JOIN session_state s ON s.id=t.session_state_id WHERE {INBOUND}"),params![turn,position],|r|Ok((AttachmentAddress{attachment_id:r.get(0)?,session_id:r.get(1)?,turn_id:turn.into()},blob_text(r,"transcription")?,r.get::<_,Option<Vec<u8>>>(3)?)))? else { return Ok(None) };
            if prior.as_deref()==Some(text) && (segments.is_none() || prior_segments==segments) {
                return Ok(Some(TranscriptionUpdate{changed:None}));
            }
            db.execute("UPDATE session_attachment SET transcription=?2,transcription_segments=coalesce(?3,transcription_segments) WHERE id=?1",params![address.attachment_id,text_blob,segments])?;
            db.execute("UPDATE session_state SET prompt_cache_state=NULL,prompt_cache_expires_at=NULL WHERE session_soul_id=?1",[&address.session_id])?;
            Ok(Some(TranscriptionUpdate{changed:Some(address)}))
        })
    }

    pub fn turn_attachment_set_transcription_status(
        &self,
        turn: &str,
        position: i64,
        status: &str,
    ) -> Result<Option<AttachmentAddress>> {
        if !matches!(status, "silent" | "unavailable") {
            return Ok(None);
        }
        self.write(|db|{
            let Some((address, transcript))=one(db,&format!("SELECT a.id,s.session_soul_id,a.transcription FROM session_attachment a JOIN session_turn_soul t ON t.id=a.session_turn_soul_id JOIN session_state s ON s.id=t.session_state_id WHERE {INBOUND} AND a.media_type GLOB 'audio/*'"),params![turn,position],|r|Ok((AttachmentAddress{attachment_id:r.get(0)?,session_id:r.get(1)?,turn_id:turn.into()},blob_text(r,"transcription")?)))? else { return Ok(None) };
            if transcript.is_some_and(|s| !s.trim().is_empty()) {
                return Ok(None);
            }
            let n=db.execute("INSERT INTO session_attachment_transcription_status(attachment_id,status) VALUES (?1,?2) ON CONFLICT(attachment_id) DO UPDATE SET status=excluded.status WHERE status<>excluded.status",params![address.attachment_id,status])?;
            Ok((n>0).then_some(address))
        })
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AttachmentCompaction {
    pub id: String,
    pub media_type: String,
    pub bytes: Option<Vec<u8>>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CompactedAttachment {
    pub bytes: Vec<u8>,
    pub codec: String,
    pub size: i64,
    pub media_type: Option<String>,
}

impl SqliteStore {
    pub fn claim_attachment_compaction(&self) -> Result<Option<AttachmentCompaction>> {
        const NEXT: &str = "SELECT id FROM session_attachment WHERE compaction_pending=1 LIMIT 1";
        let first = |db: &Connection| one(db, NEXT, [], |r| r.get::<_, String>(0));
        if self.read(first)?.is_none() {
            return Ok(None);
        }
        self.write(|db| {
            let Some(id) = first(db)? else {return Ok(None)};
            db.execute("UPDATE session_attachment SET compaction_pending=0 WHERE id=?1",[&id])?;
            one(db,"SELECT id,media_type,CASE WHEN storage_codec='raw' THEN bytes END FROM session_attachment WHERE id=?1",[&id],|r|Ok(AttachmentCompaction{id:r.get(0)?,media_type:r.get(1)?,bytes:r.get(2)?}))
        })
    }

    pub fn finish_attachment_compaction(
        &self,
        id: &str,
        stored: &[u8],
        compacted: &CompactedAttachment,
    ) -> Result<()> {
        self.write(|db| {
            db.execute("UPDATE session_attachment SET bytes=?3,storage_codec=?4,size_bytes=?5,media_type=coalesce(?6,media_type) WHERE id=?1 AND storage_codec='raw' AND bytes=?2",params![id,stored,compacted.bytes,compacted.codec,compacted.size,compacted.media_type])?;
            Ok(())
        })
    }

    pub fn set_attachment_audio(
        &self,
        id: &str,
        duration: f64,
        peaks: &[f64],
    ) -> Result<Option<AttachmentAddress>> {
        let peaks = serde_json::to_string(peaks)?;
        self.write(|db| {
            db.execute("INSERT INTO session_attachment_audio(attachment_id,duration,peaks) SELECT id,?2,?3 FROM session_attachment WHERE id=?1 ON CONFLICT(attachment_id) DO UPDATE SET duration=excluded.duration,peaks=excluded.peaks",params![id,duration,peaks])?;
            one(db,"SELECT s.session_soul_id,t.id,a.id FROM session_attachment a JOIN session_turn_soul t ON t.id=a.session_turn_soul_id JOIN session_state s ON s.id=t.session_state_id WHERE a.id=?1 AND a.session_turn_iteration_id IS NULL AND a.queued_turn_id IS NULL",[id],|r|Ok(AttachmentAddress{session_id:r.get(0)?,turn_id:r.get(1)?,attachment_id:r.get(2)?}))
        })
    }
}

const INBOUND: &str = "a.session_turn_soul_id=?1 AND a.position=?2 AND a.session_turn_iteration_id IS NULL AND a.queued_turn_id IS NULL";

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{NewSession, NewTurn, NewWorkspace};
    use serde_json::json;

    #[test]
    fn reads_compacted_audio_and_invalidates_prefix_only_when_words_change() {
        let db = SqliteStore::memory().unwrap();
        let ws = db
            .workspace_insert(&NewWorkspace {
                repo_id: "repo".into(),
                root: "/work".into(),
                ..Default::default()
            })
            .unwrap();
        let sid = db
            .session_create(&NewSession {
                workspace_id: ws.id,
                ..Default::default()
            })
            .unwrap();
        let data = vec![42_u8; 2048];
        let tid = db
            .turn_create(&NewTurn {
                session_id: sid.clone(),
                attachments: vec![NewAttachment {
                    media_type: "audio/wav".into(),
                    filename: Some("audio.wav".into()),
                    base64: Some(STANDARD.encode(&data)),
                    ..Default::default()
                }],
                ..Default::default()
            })
            .unwrap();
        let id = db.turn_attachments(&tid).unwrap()[0].info.id.clone();
        let next = db.claim_attachment_compaction().unwrap().unwrap();
        assert_eq!(next.id, id);
        assert_eq!(next.bytes.as_deref(), Some(data.as_slice()));
        assert!(db.claim_attachment_compaction().unwrap().is_none());
        let compressed = vis_codec::attachment::pack(&data).bytes.into_owned();
        let replacement = CompactedAttachment {
            bytes: compressed,
            codec: "zstd".into(),
            size: data.len() as i64,
            media_type: None,
        };
        db.finish_attachment_compaction(&id, b"wrong bytes", &replacement)
            .unwrap();
        assert_eq!(db.attachment_bytes(&id).unwrap(), Some(data.clone()));
        db.finish_attachment_compaction(&id, &data, &replacement)
            .unwrap();
        let address = db
            .set_attachment_audio(&id, 2.0, &[0.01, 0.02])
            .unwrap()
            .unwrap();
        assert_eq!(address.session_id, sid);
        assert_eq!(
            db.attachment_get(&id).unwrap().unwrap().info.duration,
            Some(2.0)
        );
        assert_eq!(db.attachment_bytes(&id).unwrap(), Some(data));
        assert_eq!(
            db.turn_attachment_set_transcription_status(&tid, 0, "silent")
                .unwrap()
                .unwrap()
                .attachment_id,
            id
        );
        assert!(
            db.turn_attachment_set_transcription_status(&tid, 0, "silent")
                .unwrap()
                .is_none()
        );
        let state = db.session_latest_state_id(&sid).unwrap().unwrap();
        let cache = json!({"route":["openai"],"entry":{"at-ms":1}});
        db.session_set_prompt_cache(&state, Some(&cache), 1000)
            .unwrap();
        assert!(
            db.turn_attachment_set_transcription(&tid, 0, "  ", None)
                .unwrap()
                .is_none()
        );
        assert_eq!(
            db.session_prompt_cache(&state).unwrap(),
            Some(cache.clone())
        );
        let segments = json!([{"start":0.0,"end":1.0,"text":"words"}]);
        let changed = db
            .turn_attachment_set_transcription(&tid, 0, "words", Some(&segments))
            .unwrap()
            .unwrap()
            .changed
            .unwrap();
        assert_eq!(changed.session_id, sid);
        assert_eq!(changed.attachment_id, id);
        assert_eq!(db.session_prompt_cache(&state).unwrap(), None);
        let stored = db.attachment_get(&id).unwrap().unwrap();
        assert_eq!(stored.info.transcription.as_deref(), Some("words"));
        assert_eq!(stored.info.transcription_segments, Some(segments));
        assert_eq!(stored.info.transcription_status, None);
        db.session_set_prompt_cache(&state, Some(&cache), 1000)
            .unwrap();
        assert_eq!(
            db.turn_attachment_set_transcription(&tid, 0, "words", None)
                .unwrap(),
            Some(TranscriptionUpdate { changed: None })
        );
        assert_eq!(db.session_prompt_cache(&state).unwrap(), Some(cache));
    }
}
