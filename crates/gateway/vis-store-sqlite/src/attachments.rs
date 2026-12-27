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
 a.audience,a.storage_uri,a.size_bytes,a.queued_turn_id,
 json_extract(live.value,'$.view_id') view_id,json_extract(live.value,'$.invocation_id') live_invocation_id,
 json_extract(live.value,'$.activity_id') live_activity_id,
 json_extract(transcript.value,'$.text') transcription,json_extract(transcript.value,'$.segments') transcription_segments,
 json_extract(audio.value,'$.duration_ms') duration_ms,json_extract(audio.value,'$.peaks') peaks,
 json_extract(transcript.value,'$.status') transcription_status,origin.value origin";
pub(crate) const METADATA:&str="LEFT JOIN session_attachment_meta audio ON audio.attachment_id=a.id AND audio.key='audio' AND a.media_type GLOB 'audio/*'
 LEFT JOIN session_attachment_meta transcript ON transcript.attachment_id=a.id AND transcript.key='transcription'
 LEFT JOIN session_attachment_meta live ON live.attachment_id=a.id AND live.key='live'
 LEFT JOIN session_attachment_meta origin ON origin.attachment_id=a.id AND origin.key='origin'";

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
        duration_ms: row.get("duration_ms")?,
        peaks: json_col(row, "peaks")?,
        transcription_status,
        origin: json_col(row, "origin")?
            .map(serde_json::from_value)
            .transpose()
            .map_err(|e| column_error(row, "origin", e))?,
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

fn transcription_value(
    text: Option<&str>,
    segments: Option<&serde_json::Value>,
    status: Option<&str>,
) -> Result<String> {
    #[derive(serde::Serialize)]
    struct Transcription<'a> {
        #[serde(skip_serializing_if = "Option::is_none")]
        text: Option<&'a str>,
        #[serde(skip_serializing_if = "Option::is_none")]
        segments: Option<&'a serde_json::Value>,
        #[serde(skip_serializing_if = "Option::is_none")]
        status: Option<&'a str>,
    }
    Ok(serde_json::to_string(&Transcription {
        text,
        segments,
        status,
    })?)
}

pub(crate) fn insert_metadata(db: &Connection, id: &str, input: &NewAttachment) -> Result<()> {
    if let Some(origin) = &input.origin {
        db.execute(
            "INSERT INTO session_attachment_meta(attachment_id,key,value) VALUES (?1,'origin',?2)",
            params![id, serde_json::to_string(origin)?],
        )?;
    }
    if input.view_id.is_some() || input.owner.is_some() {
        let mut live = match &input.owner {
            Some(owner) => serde_json::to_value(owner)?,
            None => serde_json::json!({}),
        };
        if let Some(view) = &input.view_id
            && let Some(live) = live.as_object_mut()
        {
            live.insert("view_id".into(), view.as_str().into());
        }
        db.execute(
            "INSERT INTO session_attachment_meta(attachment_id,key,value) VALUES (?1,'live',?2)",
            params![id, payload::pack(&live)?],
        )?;
    }
    let text = input.transcription.as_deref().filter(|s| !s.is_empty());
    let status = input.transcription_status.as_deref().filter(|s| {
        input.media_type.starts_with("audio/")
            && text.is_none_or(|t| t.trim().is_empty())
            && matches!(*s, "silent" | "unavailable")
    });
    if text.is_some() || input.transcription_segments.is_some() || status.is_some() {
        let value = transcription_value(text, input.transcription_segments.as_ref(), status)?;
        db.execute("INSERT INTO session_attachment_meta(attachment_id,key,value) VALUES (?1,'transcription',?2)",params![id,value])?;
    }
    Ok(())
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
    db.execute("INSERT INTO session_attachment(id,session_turn_soul_id,session_turn_iteration_id,tool_call_id,position,kind,media_type,filename,reference,version,
        audience,storage_uri,size_bytes,compaction_pending,created_at,queued_turn_id,bytes)
        VALUES(?1,?2,?3,?4,?5,?6,?7,?8,?9,?10,?11,?12,?13,?14,?15,?16,?17)",params![id,target.turn,target.iteration,input.tool_call_id,target.position,
            input.kind.as_deref().unwrap_or(default_kind),input.media_type,input.filename,input.reference,version,audience,input.storage_uri,size,pending,target.now,target.queued,bytes])?;
    insert_metadata(db, &id, input)?;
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

pub(crate) fn insert_sent(db: &Connection, sent: &SentAttachments, now: i64) -> Result<()> {
    for (position, item) in sent.attachments.iter().enumerate() {
        insert(
            db,
            &AttachmentTarget {
                turn: &sent.into_turn_id,
                iteration: None,
                queued: Some(&sent.queued_turn_id),
                position: position as i64,
                now,
            },
            item,
            "image",
            "both",
        )?
        .ok_or(crate::Error::Invalid("Invalid delivered attachment."))?;
    }
    Ok(())
}

/// The user attachments of the turns in a JSON array, or of messages sent into turns of a session.
/// The unary plus keeps the index of the iterations away: it holds the user attachments of all turns.
pub(crate) fn user_attachments_sql(is_sent: bool) -> String {
    let (prefix, source, join) = if is_sent {
        (
            format!("{CHAIN},"),
            "SELECT oldest.queued_turn_id sid,oldest.session_turn_soul_id turn FROM session_attachment oldest WHERE oldest.rowid IN (
          SELECT min(a.rowid) FROM session_attachment a JOIN session_turn_soul q ON q.id=a.session_turn_soul_id
          JOIN chain c ON c.id=q.session_state_id WHERE a.queued_turn_id IN (SELECT value FROM json_each(?2)) GROUP BY a.queued_turn_id)",
            "a.queued_turn_id=source.sid AND a.session_turn_soul_id=source.turn",
        )
    } else {
        (
            "WITH".to_owned(),
            "SELECT DISTINCT session_turn_soul_id sid FROM session_attachment WHERE +session_turn_iteration_id IS NULL AND queued_turn_id IS NULL
          AND session_turn_soul_id IN (SELECT value FROM json_each(?2))",
            "a.session_turn_soul_id=source.sid AND a.session_turn_iteration_id IS NULL AND a.queued_turn_id IS NULL",
        )
    };
    format!("{prefix} source AS ({source}) SELECT source.sid,{INFO},CASE WHEN ?3 IS NULL OR a.size_bytes<=?3 THEN a.bytes END bytes,a.storage_codec
       FROM source LEFT JOIN session_attachment a ON {join} AND (?4 IS NULL OR a.id=?4) {METADATA} ORDER BY source.sid,a.position")
}

fn grouped_user_attachments(
    db: &Connection,
    ids: &[String],
    opt: &AttachmentReadOptions,
    session: Option<&str>,
) -> Result<BTreeMap<String, Vec<Attachment>>> {
    let mut result = BTreeMap::<String, Vec<Attachment>>::new();
    if ids.is_empty() {
        return Ok(result);
    }
    let ids = serde_json::to_string(ids)?;
    let sql = user_attachments_sql(session.is_some());
    for (id, value) in rows(
        db,
        &sql,
        params![session, ids, opt.inline_limit, opt.attachment_id],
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
        "SELECT {INFO},{projection} FROM session_attachment a {METADATA} WHERE a.session_turn_iteration_id IN (SELECT value FROM json_each(?1)) ORDER BY a.session_turn_iteration_id,a.tool_call_id,a.position"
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
        self.read(|db|rows(db,&format!("SELECT {INFO},a.bytes,a.storage_codec FROM session_attachment a {METADATA} WHERE a.session_turn_soul_id=?1 AND a.session_turn_iteration_id IS NULL AND a.queued_turn_id IS NULL ORDER BY a.position"),[turn],attachment))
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

// Cache image IDs and turn ordinals. Always read live audiences, attempts and step status.
// The writer sees local changes through triggers and external commits via data_version.
fn image_ids(db: &Connection, sid: &str) -> Result<String> {
    let Some(branch) = crate::sessions::latest_state(db, sid)? else {
        return Ok("[]".into());
    };
    let version: i64 = db.pragma_query_value(None, "data_version", |r| r.get(0))?;
    if one(
        db,
        "SELECT 1 FROM temp.sqlite_schema WHERE name='vis_image_ids'",
        [],
        |_| Ok(()),
    )?
    .is_none()
    {
        db.execute_batch(
        "CREATE TEMP TABLE vis_image_ids(branch TEXT PRIMARY KEY, rev INTEGER, ids TEXT);
         CREATE TEMP TRIGGER vis_image_insert AFTER INSERT ON main.session_attachment
         WHEN NEW.media_type GLOB 'image/*' BEGIN DELETE FROM vis_image_ids; END;
         CREATE TEMP TRIGGER vis_image_delete AFTER DELETE ON main.session_attachment
         WHEN OLD.media_type GLOB 'image/*' BEGIN DELETE FROM vis_image_ids; END;
         CREATE TEMP TRIGGER vis_image_update
         AFTER UPDATE OF id,media_type,session_turn_soul_id ON main.session_attachment
         BEGIN DELETE FROM vis_image_ids; END;
         CREATE TEMP TRIGGER vis_image_move
         AFTER UPDATE OF id,session_state_id,position ON main.session_turn_soul BEGIN DELETE FROM vis_image_ids; END;
         CREATE TEMP TRIGGER vis_image_remove AFTER DELETE ON main.session_turn_soul
         BEGIN DELETE FROM vis_image_ids; END;
         CREATE TEMP TRIGGER vis_image_insert_turn AFTER INSERT ON main.session_turn_soul
         WHEN EXISTS (SELECT 1 FROM session_turn_soul WHERE session_state_id=NEW.session_state_id AND position>NEW.position)
           OR EXISTS (SELECT 1 FROM session_state WHERE parent_state_id=NEW.session_state_id)
         BEGIN DELETE FROM vis_image_ids; END;
         CREATE TEMP TRIGGER vis_image_parent
         AFTER UPDATE OF id,parent_state_id ON main.session_state BEGIN DELETE FROM vis_image_ids; END;"
        )?;
    }
    if let Some(ids) = one(
        db,
        "SELECT ids FROM vis_image_ids WHERE branch=?1 AND rev=?2",
        params![branch.as_str(), version],
        |r| r.get(0),
    )? {
        return Ok(ids);
    }
    let ids = db.query_row(
        &format!(
            "{CHAIN}, {NUMBERED}
        SELECT CASE WHEN EXISTS (
            SELECT 1 FROM chain c CROSS JOIN session_turn_soul q ON q.session_state_id=c.id
            CROSS JOIN session_attachment a ON a.session_turn_soul_id=q.id
            WHERE a.media_type GLOB 'image/*')
        THEN (SELECT json_group_array(json_array(a.id,q.ordinal))
            FROM numbered q CROSS JOIN session_attachment a ON a.session_turn_soul_id=q.id
            WHERE a.media_type GLOB 'image/*') ELSE '[]' END"
        ),
        [sid],
        |r| r.get::<_, String>(0),
    )?;
    db.execute(
        "INSERT OR REPLACE INTO vis_image_ids VALUES(?1,?2,?3)",
        params![branch.as_str(), version, ids],
    )?;
    db.execute(
        "DELETE FROM vis_image_ids WHERE rowid IN
        (SELECT rowid FROM vis_image_ids ORDER BY rowid DESC LIMIT -1 OFFSET 16)",
        [],
    )?;
    Ok(ids)
}

// Positions can have gaps and restart in a child branch.
const NUMBERED: &str = "numbered AS (
    SELECT q.id,row_number() OVER (ORDER BY c.depth DESC,q.position) AS ordinal
    FROM chain c CROSS JOIN session_turn_soul q ON q.session_state_id=c.id)";
const THROUGH_CURRENT: &str = "JOIN chain c ON c.id=q.session_state_id
    JOIN session_turn_soul cur ON cur.id=?2 JOIN chain head ON head.id=cur.session_state_id";
const ELIGIBLE: &str = concat!(
    "(c.depth>head.depth OR (c.depth=head.depth AND q.position<=cur.position))
    AND (q.id=?2 OR ts.status!='running') AND coalesce(substr(",
    crate::messages::request!(),
    ",1,1),'')!='/'"
);

const SESSION_ATTACHMENT: &str = "SELECT a.id FROM session_attachment a
    JOIN session_turn_soul q ON q.id=a.session_turn_soul_id
    WHERE a.id=?2 AND q.session_state_id IN (SELECT id FROM chain)";

impl AttachmentStore for SqliteStore {
    fn replay_image_meta(
        &self,
        session: &str,
        current: &str,
    ) -> vis_store::Result<Vec<ReplayImage>> {
        self.writer_snapshot(|db| {
            let ids = image_ids(db, session)?;
            if ids == "[]" {
                return Ok(Vec::new());
            }
            let join = crate::sql::TURN_JOIN;
            rows(db, &format!("{CHAIN} SELECT {INFO},a.bytes IS NOT NULL has_bytes,
                CASE WHEN {ELIGIBLE} AND ((a.session_turn_iteration_id IS NULL AND q.id!=?2)
                    OR i.status!='running') THEN json_extract(ids.value,'$[1]') END AS turn_number,
                coalesce(i.position,0) AS step_number
                FROM json_each(?3) ids CROSS JOIN session_attachment a ON a.id=json_extract(ids.value,'$[0]')
                CROSS JOIN session_turn_soul q ON q.id=a.session_turn_soul_id
                {THROUGH_CURRENT} {join}
                LEFT JOIN session_turn_iteration i ON i.id=a.session_turn_iteration_id AND i.session_turn_state_id=ts.id
                {METADATA} WHERE a.media_type GLOB 'image/*'
                ORDER BY c.depth DESC,q.position,a.session_turn_iteration_id IS NOT NULL,a.position,a.rowid"),
                params![session, current, ids], |r| {
                    let turn: Option<u64> = r.get("turn_number")?;
                    let step = r.get("step_number")?;
                    Ok(ReplayImage {
                        turn_id: r.get("session_turn_soul_id")?,
                        attachment: meta(r)?,
                        scope: turn.map(|t| (t, step)),
                    })
                })
        })
    }

    fn replay_reinspections(
        &self,
        session: &str,
        current: &str,
        requests: &[(&str, &str, u64)],
    ) -> vis_store::Result<Vec<ReplayImage>> {
        if requests.is_empty() {
            return Ok(Vec::new());
        }
        let join = crate::sql::TURN_JOIN;
        self.read(|db| {
            let requests = serde_json::to_string(requests)?;
            rows(db, &format!("{CHAIN}, {NUMBERED}
                SELECT {INFO},a.bytes IS NOT NULL has_bytes,q.id shown_turn,n.ordinal,i.position step
                FROM json_each(?3) request
                CROSS JOIN session_attachment a ON a.id=json_extract(request.value,'$[0]')
                CROSS JOIN session_turn_soul q ON q.id=json_extract(request.value,'$[1]')
                {THROUGH_CURRENT} {join}
                JOIN numbered n ON n.id=q.id
                JOIN session_turn_iteration i ON i.session_turn_state_id=ts.id
                    AND i.position=json_extract(request.value,'$[2]')
                {METADATA}
                WHERE {ELIGIBLE} AND i.status!='running'
                    AND a.session_turn_soul_id IN (SELECT id FROM numbered)"),
                params![session, current, requests], |r| Ok(ReplayImage {
                    turn_id: r.get("shown_turn")?,
                    attachment: meta(r)?,
                    scope: Some((r.get("ordinal")?, r.get("step")?)),
                }))
        })
    }

    fn save_transcription(
        &self,
        run: &TurnStateId,
        id: &str,
        text: Option<&str>,
        segments: Option<&serde_json::Value>,
    ) -> vis_store::Result<()> {
        let words = text.filter(|s| !s.trim().is_empty());
        let status = words.is_none().then_some(if text.is_some() {
            "silent"
        } else {
            "unavailable"
        });
        let value = transcription_value(words, words.and(segments), status)?;
        self.write(|db| {
            db.execute("INSERT INTO session_attachment_meta(attachment_id,key,value)
                SELECT id,'transcription',?3 FROM session_attachment
                WHERE id=?1 AND session_turn_iteration_id IS NULL AND media_type GLOB 'audio/*'
                AND session_turn_soul_id=(SELECT session_turn_soul_id FROM session_turn_state WHERE id=?2 AND status='running')
                ON CONFLICT(attachment_id,key) DO UPDATE SET value=excluded.value",
                params![id,run.as_str(),value])?;
            Ok(())
        })
    }

    fn attachment_meta(
        &self,
        sid: &str,
        id: &str,
        key: &str,
    ) -> vis_store::Result<Option<serde_json::Value>> {
        self.read(|db| {
            let sql = format!(
                "{CHAIN} SELECT value FROM session_attachment_meta
                WHERE attachment_id=({SESSION_ATTACHMENT}) AND key=?3"
            );
            one(db, &sql, params![sid, id, key], |r| r.get::<_, String>(0))?
                .as_deref()
                .map(payload::json)
                .transpose()
        })
    }

    fn save_attachment_meta(
        &self,
        sid: &str,
        id: &str,
        key: &str,
        value: &serde_json::Value,
    ) -> vis_store::Result<()> {
        if key == "origin" {
            return Err(vis_store::Error::Invalid(
                "Attachment origin is fixed on admission.",
            ));
        }
        let text = payload::pack(value)?;
        self.write_session_metadata(sid, |db| {
            let sql = format!(
                "{CHAIN} INSERT INTO session_attachment_meta(attachment_id,key,value)
                SELECT id,?3,?4 FROM ({SESSION_ATTACHMENT}) WHERE true
                ON CONFLICT(attachment_id,key) DO UPDATE SET value=excluded.value"
            );
            if db.execute(&sql, params![sid, id, key, text])? == 0 {
                return Err(crate::Error::Invalid("Unknown session attachment."));
            }
            Ok(())
        })
    }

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
        self.read(|db| grouped_user_attachments(db, ids, opt, None))
    }

    fn sent_attachments(
        &self,
        sid: &str,
        queued: &str,
        opt: &AttachmentReadOptions,
    ) -> vis_store::Result<Vec<Attachment>> {
        self.read(|db| {
            Ok(
                grouped_user_attachments(db, &[queued.to_owned()], opt, Some(sid))?
                    .remove(queued)
                    .unwrap_or_default(),
            )
        })
    }

    fn iteration_attachments_meta(&self, id: &str) -> vis_store::Result<Vec<AttachmentMeta>> {
        self.read(|db| rows(db,&format!("SELECT {INFO},a.bytes IS NOT NULL has_bytes FROM session_attachment a {METADATA} WHERE a.session_turn_iteration_id=?1 ORDER BY a.tool_call_id,a.position"),[id],meta))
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
            JOIN session_attachment a ON a.session_turn_soul_id=q.id {METADATA} ORDER BY c.depth DESC,q.position,a.session_turn_iteration_id IS NOT NULL,a.position"),[id],|r|session_attachment(r,meta)))
    }
}

#[cfg(test)]
mod replay_tests {
    use super::*;

    #[test]
    fn reinspections_resolve_non_image_ids_in_one_batch() {
        let store = SqliteStore::memory().unwrap();
        let sid = store
            .session_create(&NewSession {
                root: "/images".into(),
                ..Default::default()
            })
            .unwrap();
        let turn = store
            .turn_create(&NewTurn {
                session_id: sid.clone(),
                ..Default::default()
            })
            .unwrap();
        let ids: Vec<_> = (0..100).map(|n| format!("file-{n}")).collect();
        store
            .iteration_append(&NewIteration {
                turn_id: turn.clone(),
                attachments: ids
                    .iter()
                    .map(|id| NewAttachment {
                        id: Some(id.clone()),
                        media_type: "application/octet-stream".into(),
                        ..Default::default()
                    })
                    .collect(),
                ..Default::default()
            })
            .unwrap();
        let requests: Vec<_> = ids
            .iter()
            .map(|id| (id.as_str(), turn.as_str(), 2))
            .collect();
        let shown = || store.replay_reinspections(&sid, &turn, &requests).unwrap();
        assert!(store.replay_image_meta(&sid, &turn).unwrap().is_empty());
        assert!(shown().is_empty());
        store
            .iteration_append(&NewIteration {
                turn_id: turn.clone(),
                ..Default::default()
            })
            .unwrap();
        let rows = shown();
        assert_eq!(rows.len(), requests.len());
        assert!(rows.iter().all(|row| row.scope == Some((1, 2))));
    }

    #[test]
    fn empty_image_index_survives_text_growth_and_images_follow_latest_attempt() {
        let store = SqliteStore::memory().unwrap();
        let sid = store
            .session_create(&NewSession {
                root: "/images".into(),
                ..Default::default()
            })
            .unwrap();
        let turn = store
            .turn_create(&NewTurn {
                session_id: sid.clone(),
                ..Default::default()
            })
            .unwrap();
        let images = || store.replay_image_meta(&sid, &turn).unwrap();
        assert!(images().is_empty());
        let changes = || store.writer_snapshot(|db| Ok(db.total_changes())).unwrap();
        for _ in 0..32 {
            store
                .iteration_append(&NewIteration {
                    turn_id: turn.clone(),
                    ..Default::default()
                })
                .unwrap();
        }
        let before = changes();
        assert!(images().is_empty());
        assert_eq!(changes(), before, "text steps must reuse the empty index");
        store
            .iteration_append(&NewIteration {
                turn_id: turn.clone(),
                attachments: vec![NewAttachment {
                    media_type: "image/png".into(),
                    audience: Some("both".into()),
                    ..Default::default()
                }],
                ..Default::default()
            })
            .unwrap();
        assert_eq!(images()[0].scope, Some((1, 33)));
        let id = images()[0].attachment.info.id.clone();
        let shown = || {
            store
                .replay_reinspections(&sid, &turn, &[(&id, &turn, 33)])
                .unwrap()
        };
        assert_eq!(shown()[0].scope, Some((1, 33)));
        store.write(|db| {
            db.execute("INSERT INTO session_turn_state(id,session_turn_soul_id,version,status,created_at)
                VALUES('retry',?1,1,'running',0)", [&turn])?;
            Ok(())
        }).unwrap();
        assert_eq!(images()[0].scope, None);
        assert!(shown().is_empty());
    }
}
