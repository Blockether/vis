use crate::types::*;
use crate::{
    Result, SqliteStore, blob_text, column_error, json_col, new_id, one, payload, rows,
    turns::CHAIN,
};
use base64::{
    Engine as _, alphabet,
    engine::{DecodePaddingMode, GeneralPurpose, GeneralPurposeConfig, general_purpose::STANDARD},
};
use rusqlite::{Connection, Row, named_params, params};
use std::collections::BTreeMap;

const MAX_BYTES: usize = 64 * 1024 * 1024;
const DECODE: GeneralPurpose = GeneralPurpose::new(
    &alphabet::STANDARD,
    GeneralPurposeConfig::new()
        .with_decode_padding_mode(DecodePaddingMode::Indifferent)
        .with_decode_allow_trailing_bits(true),
);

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
        transcription_segments: json_col(row, "transcription_segments")?,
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
    let pending = bytes
        .as_ref()
        .is_some_and(|v| v.len() >= vis_codec::attachment::MIN_BYTES);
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
        .map(str::to_owned);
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

/// Keep one pack in flight per file pool. The worker does the SQLite calls, but
/// a large attachment must not keep it from accepting new store jobs.
#[derive(Default)]
pub(crate) struct Compaction {
    packing: Option<std::thread::JoinHandle<Compacted>>,
    ready: Option<Compacted>,
}

const PACKABLE_BYTES: &str =
    "CASE WHEN storage_codec='raw' AND length(bytes)<=:limit THEN bytes END";

struct Compacted {
    id: String,
    raw: Option<Vec<u8>>,
    packed: Option<Vec<u8>>,
}

impl std::fmt::Debug for Compaction {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("Compaction")
            .field("packing", &self.packing.is_some())
            .field("ready", &self.ready.is_some())
            .finish()
    }
}

impl Compaction {
    pub(crate) fn step(&mut self, db: &Connection) -> Result<bool> {
        if let Some(packing) = &self.packing {
            if !packing.is_finished() {
                return Ok(true);
            }
            self.ready = self.packing.take().and_then(|task| task.join().ok());
            if self.ready.is_none() {
                return Err(crate::Error::Invalid("Attachment compaction stopped."));
            }
        }
        if let Some(ready) = &self.ready {
            ready.write(db)?;
            self.ready = None;
            return Ok(true);
        }
        let pending = one(
            db,
            &format!(
                "SELECT id,{PACKABLE_BYTES} FROM session_attachment
                      WHERE compaction_pending=1 ORDER BY id LIMIT 1"
            ),
            named_params! {":limit": MAX_BYTES},
            |r| Ok((r.get::<_, String>(0)?, r.get::<_, Option<Vec<u8>>>(1)?)),
        )?;
        let Some((id, raw)) = pending else {
            return Ok(false);
        };
        self.packing = Some(
            std::thread::Builder::new()
                .name("vis-attachment-pack".into())
                .spawn(move || {
                    use vis_codec::attachment;
                    let packed = raw
                        .as_deref()
                        .map(attachment::pack)
                        .filter(|p| p.codec == attachment::ZSTD)
                        .map(|p| p.bytes.into_owned());
                    Compacted { id, raw, packed }
                })?,
        );
        Ok(true)
    }
}

impl Compacted {
    fn write(&self, db: &Connection) -> Result<()> {
        // The row may have been deleted or replaced while its bytes were packed.
        // Check the bytes we read, and commit the flag and codec in one statement.
        if let Some(packed) = &self.packed {
            db.execute("UPDATE session_attachment SET compaction_pending=0, storage_codec='zstd', bytes=?3
                        WHERE id=?1 AND compaction_pending=1 AND storage_codec='raw' AND bytes IS ?2",
                       params![self.id, self.raw, packed])?;
        } else {
            db.execute(
                &format!(
                    "UPDATE session_attachment SET compaction_pending=0
                WHERE id=:id AND compaction_pending=1 AND ({PACKABLE_BYTES}) IS :raw"
                ),
                named_params! {":id": self.id, ":raw": self.raw, ":limit": MAX_BYTES},
            )?;
        }
        Ok(())
    }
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

impl SqliteStore {
    pub fn turn_attachments(&self, turn: &str) -> vis_store::Result<Vec<Attachment>> {
        self.read(|db|rows(db,&format!("SELECT {INFO},a.bytes,a.storage_codec FROM session_attachment a {AUDIO} WHERE a.session_turn_soul_id=?1 AND a.session_turn_iteration_id IS NULL AND a.queued_turn_id IS NULL ORDER BY a.position"),[turn],attachment))
    }

    pub fn iterations_attachments(
        &self,
        ids: &[String],
    ) -> vis_store::Result<BTreeMap<String, Vec<Attachment>>> {
        self.read(|db| iteration_group(db, ids, "a.bytes,a.storage_codec", attachment))
    }

    pub fn append_iteration_attachment(
        &self,
        id: &str,
        input: &NewAttachment,
    ) -> vis_store::Result<Option<StoredAttachment>> {
        self.write(|db| {
            let Some(turn)=one(db,"SELECT s.session_turn_soul_id FROM session_turn_iteration i JOIN session_turn_state s ON s.id=i.session_turn_state_id WHERE i.id=?1",[id],|r|r.get::<_,String>(0))? else{return Ok(None)};
            let position=db.query_row("SELECT coalesce(max(position)+1,0) FROM session_attachment WHERE session_turn_iteration_id=?1 AND tool_call_id IS NULL",[id],|r|r.get(0))?;
            let mut input=input.clone();input.tool_call_id=None;input.id=None;input.version=None;input.reference=None;input.transcription=None;input.transcription_segments=None;input.transcription_status=None;
            insert(db,&AttachmentTarget{turn:&turn,iteration:Some(id),queued:None,position,now:crate::now_ms()},&input,"doc","user")
        })
    }
}

impl AttachmentStore for SqliteStore {
    fn attachment_bytes(&self, id: &str) -> vis_store::Result<Option<Vec<u8>>> {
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

    fn turns_attachments(
        &self,
        ids: &[String],
        opt: &AttachmentReadOptions,
    ) -> vis_store::Result<BTreeMap<String, Vec<Attachment>>> {
        self.read(|db| grouped_user_attachments(db, ids, opt, false))
    }

    fn iteration_attachments_meta(&self, id: &str) -> vis_store::Result<Vec<AttachmentMeta>> {
        self.read(|db| rows(db,&format!("SELECT {INFO},a.bytes IS NOT NULL has_bytes FROM session_attachment a {AUDIO} WHERE a.session_turn_iteration_id=?1 ORDER BY a.tool_call_id,a.position"),[id],meta))
    }

    fn iterations_attachments_meta(
        &self,
        ids: &[String],
    ) -> vis_store::Result<BTreeMap<String, Vec<AttachmentMeta>>> {
        self.read(|db| iteration_group(db, ids, "a.bytes IS NOT NULL has_bytes", meta))
    }

    fn session_attachments_meta(
        &self,
        id: &str,
    ) -> vis_store::Result<Vec<SessionAttachment<AttachmentMeta>>> {
        self.read(|db| rows(db,&format!("{CHAIN} SELECT {INFO},a.bytes IS NOT NULL has_bytes FROM chain c CROSS JOIN session_turn_soul q ON q.session_state_id=c.id
            JOIN session_attachment a ON a.session_turn_soul_id=q.id {AUDIO} ORDER BY c.depth DESC,q.position,a.session_turn_iteration_id IS NOT NULL,a.position"),[id],|r|session_attachment(r,meta)))
    }
}
