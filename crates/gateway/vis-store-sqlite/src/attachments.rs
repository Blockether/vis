use crate::columns::{Cells, Columns, Select, columns, select, text};
use crate::types::*;
use crate::{
    Result, SqliteStore, messages::REQUEST, new_id, one, payload, sql::TURN_JOIN, turns::CHAIN,
};
use base64::{
    Engine as _, alphabet,
    engine::{DecodePaddingMode, GeneralPurpose, GeneralPurposeConfig, general_purpose::STANDARD},
};
use rusqlite::{Connection, named_params, params};
use serde::{Serialize, de::DeserializeOwned};
use std::{borrow::Cow, collections::BTreeMap};
use vis_contract::{nullable::Nullable, view::LiveOwner, voice::SpeechSegment};

const MAX_BYTES: usize = 64 * 1024 * 1024;
const DECODE: GeneralPurpose = GeneralPurpose::new(
    &alphabet::STANDARD,
    GeneralPurposeConfig::new()
        .with_decode_padding_mode(DecodePaddingMode::Indifferent)
        .with_decode_allow_trailing_bits(true),
);

pub(crate) const METADATA:&str="LEFT JOIN session_attachment_meta audio ON audio.attachment_id=a.id AND audio.key='audio' AND a.media_type GLOB 'audio/*'
 LEFT JOIN session_attachment_meta transcript ON transcript.attachment_id=a.id AND transcript.key='transcription'
 LEFT JOIN session_attachment_meta live ON live.attachment_id=a.id AND live.key='live'
 LEFT JOIN session_attachment_meta origin ON origin.attachment_id=a.id AND origin.key='origin'";

/// The rows of a stored list. None when one of them has another shape.
fn fitting<T: DeserializeOwned>(cells: &mut Cells<'_>) -> rusqlite::Result<Option<Vec<T>>> {
    cells.json_or(|rows| serde_json::from_value(rows).ok())
}

/// Who can see a file. All can see one whose word is not known.
fn audience(cells: &mut Cells<'_>) -> rusqlite::Result<AttachmentAudience> {
    let audience = cells.text()?.and_then(AttachmentAudience::from_wire);
    Ok(audience.unwrap_or(AttachmentAudience::Both))
}

/// A file with the metadata of `METADATA`.
const INFO: Columns<AttachmentInfo> = columns!(AttachmentInfo {
    id: "a.id",
    source: "a.session_turn_iteration_id IS NOT NULL" => source,
    tool_call_id: "a.tool_call_id",
    position: "a.position",
    kind: "a.kind",
    media_type: "a.media_type",
    filename: "a.filename",
    reference: "a.reference",
    version: "a.version",
    audience: "a.audience" => audience,
    transcription: "json_extract(transcript.value,'$.text')" => transcription,
    transcription_segments: "json_extract(transcript.value,'$.segments')" => fitting,
    storage_uri: "a.storage_uri",
    size: "a.size_bytes",
    queued_turn_id: "a.queued_turn_id",
    view_id: "json_extract(live.value,'$.view_id')",
    owner: "json_extract(live.value,'$.invocation_id'),json_extract(live.value,'$.activity_id')" => owner,
    duration_ms: "json_extract(audio.value,'$.duration_ms')",
    peaks: "json_extract(audio.value,'$.peaks')" => fitting,
    transcription_status: "json_extract(transcript.value,'$.text'),json_extract(transcript.value,'$.status')"
        => transcription_status,
    origin: "origin.value" => Cells::json,
});
const META: Columns<AttachmentMeta> = columns!(AttachmentMeta {
    info: INFO.list => INFO.read,
    has_bytes: "a.bytes IS NOT NULL",
});
const ATTACHMENT: Columns<Attachment> = columns!(Attachment {
    info: INFO.list => INFO.read,
    base64: "a.bytes,a.storage_codec" => base64,
});
/// The same without the bytes of a file over the limit `?3`.
const LIMITED: Columns<Attachment> = columns!(Attachment {
    info: INFO.list => INFO.read,
    base64: "CASE WHEN ?3 IS NULL OR a.size_bytes<=?3 THEN a.bytes END,a.storage_codec" => base64,
});

fn source(cells: &mut Cells<'_>) -> rusqlite::Result<TurnAttachmentSource> {
    let is_of_tool: bool = cells.get()?;
    Ok(if is_of_tool {
        TurnAttachmentSource::Tool
    } else {
        TurnAttachmentSource::User
    })
}

fn transcription(cells: &mut Cells<'_>) -> rusqlite::Result<Option<String>> {
    let text = cells.text()?.filter(|text| !text.is_empty());
    Ok(text.map(str::to_owned))
}

/// Why a recording has no words. Absent when it has some.
fn transcription_status(cells: &mut Cells<'_>) -> rusqlite::Result<Option<String>> {
    let has_words = cells.text()?.is_some_and(|text| !text.trim().is_empty());
    let status = cells.text()?.filter(|_| !has_words);
    Ok(status.map(str::to_owned))
}

fn owner(cells: &mut Cells<'_>) -> rusqlite::Result<Option<LiveOwner>> {
    let owner: Option<String> = cells.get()?;
    let activity_id = cells.get()?;
    Ok(owner.map(|invocation_id| LiveOwner {
        invocation_id,
        activity_id,
    }))
}

/// The stored bytes of a file and their codec.
fn bytes<'r>(cells: &mut Cells<'r>) -> rusqlite::Result<Option<Cow<'r, [u8]>>> {
    let stored = cells.raw()?.as_blob_or_null();
    let stored = stored.map_err(|error| cells.refuse(error))?;
    let codec = cells.text()?.filter(|codec| *codec != "raw");
    let (Some(stored), Some(codec)) = (stored, codec) else {
        return Ok(stored.map(Cow::Borrowed));
    };
    vis_codec::attachment::unpack(Some(stored), Some(codec), MAX_BYTES)
        .map_err(|error| cells.refuse(error))
}

fn base64(cells: &mut Cells<'_>) -> rusqlite::Result<Nullable<String>> {
    let bytes = bytes(cells)?;
    Ok(bytes.map(|bytes| STANDARD.encode(bytes)).into())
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
    segments: Option<&[SpeechSegment]>,
    status: Option<&str>,
) -> Result<String> {
    #[derive(serde::Serialize)]
    struct Transcription<'a> {
        #[serde(skip_serializing_if = "Option::is_none")]
        text: Option<&'a str>,
        #[serde(skip_serializing_if = "Option::is_none")]
        segments: Option<&'a [SpeechSegment]>,
        #[serde(skip_serializing_if = "Option::is_none")]
        status: Option<&'a str>,
    }
    Ok(vis_codec::json::to_string(&Transcription {
        text,
        segments,
        status,
    })?)
}

/// The view that a file belongs to and the call that owns the view.
#[derive(Serialize)]
struct Live<'a> {
    #[serde(flatten)]
    owner: Option<&'a LiveOwner>,
    #[serde(skip_serializing_if = "Option::is_none")]
    view_id: Option<&'a str>,
}

pub(crate) fn insert_metadata(db: &Connection, id: &str, input: &NewAttachment) -> Result<()> {
    if let Some(origin) = &input.origin {
        crate::execute_cached(
            db,
            "INSERT INTO session_attachment_meta(attachment_id,key,value) VALUES (?1,'origin',?2)",
            params![id, vis_codec::json::to_string(origin)?],
        )?;
    }
    if input.view_id.is_some() || input.owner.is_some() {
        let live = Live {
            owner: input.owner.as_ref(),
            view_id: input.view_id.as_deref(),
        };
        crate::execute_cached(
            db,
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
        let value = transcription_value(text, input.transcription_segments.as_deref(), status)?;
        crate::execute_cached(
            db,
            "INSERT INTO session_attachment_meta(attachment_id,key,value) VALUES (?1,'transcription',?2)",
            params![id, value],
        )?;
    }
    Ok(())
}

fn insert(
    db: &Connection,
    target: &AttachmentTarget<'_>,
    input: &NewAttachment,
    default_kind: &str,
    default_audience: AttachmentAudience,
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
        crate::value(db, "SELECT coalesce(max(a.version)+1,1) FROM session_turn_soul q JOIN session_state s ON s.id=q.session_state_id
         JOIN session_state other ON other.session_soul_id=s.session_soul_id JOIN session_turn_soul ot ON ot.session_state_id=other.id
         JOIN session_attachment a ON a.session_turn_soul_id=ot.id AND a.filename=?2 WHERE q.id=?1",params![target.turn,name],|r|r.get(0))?
    } else {
        1
    };
    let id = supplied_id.map_or_else(|| new_id(db), |id| Ok(id.to_owned()))?;
    let audience = input.audience.unwrap_or(default_audience).wire();
    crate::execute_cached(db, "INSERT INTO session_attachment(id,session_turn_soul_id,session_turn_iteration_id,tool_call_id,position,kind,media_type,filename,reference,version,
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
            text!(
                "SELECT id,",
                PACKABLE_BYTES,
                " FROM session_attachment WHERE compaction_pending=1 ORDER BY id LIMIT 1"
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
            crate::execute_cached(db, "UPDATE session_attachment SET compaction_pending=0, storage_codec='zstd', bytes=?3
                        WHERE id=?1 AND compaction_pending=1 AND storage_codec='raw' AND bytes IS ?2",
                       params![self.id, self.raw, packed])?;
        } else {
            crate::execute_cached(
                db,
                text!(
                    "UPDATE session_attachment SET compaction_pending=0
                WHERE id=:id AND compaction_pending=1 AND (",
                    PACKABLE_BYTES,
                    ") IS :raw"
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
            AttachmentAudience::Both,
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
            AttachmentAudience::Both,
        )?
        .ok_or(crate::Error::Invalid("Invalid delivered attachment."))?;
    }
    Ok(())
}

/// The key of a wanted list, and one of its files. A list without files has one empty row.
const WANTED: Columns<(String, Option<Attachment>)> = columns!((
    "source.sid",
    text!(between ",": "a.id IS NOT NULL", LIMITED.list) => wanted,
));

fn wanted(cells: &mut Cells<'_>) -> rusqlite::Result<Option<Attachment>> {
    let is_found = cells.get()?;
    cells.joined(is_found, &LIMITED)
}

/// Of the wanted files, the one with the ID `?4` when it is given.
const WANTED_FILES: &str = text!(
    " AND (?4 IS NULL OR a.id=?4) ",
    METADATA,
    " ORDER BY source.sid,a.position"
);
/// The user attachments of the turns in the JSON array `?2`. The unary plus keeps the index of the
/// iterations away: it holds the user attachments of all turns.
pub(crate) const FILES_OF_TURNS: Select<(String, Option<Attachment>)> = select!(
    "WITH source AS (SELECT DISTINCT session_turn_soul_id sid FROM session_attachment
        WHERE +session_turn_iteration_id IS NULL AND queued_turn_id IS NULL
        AND session_turn_soul_id IN (SELECT value FROM json_each(?2)))" => WANTED,
    "FROM source LEFT JOIN session_attachment a ON a.session_turn_soul_id=source.sid
        AND a.session_turn_iteration_id IS NULL AND a.queued_turn_id IS NULL",
    WANTED_FILES
);
/// The attachments of the messages in the JSON array `?2` that were sent into turns of session `?1`.
const FILES_OF_MESSAGES: Select<(String, Option<Attachment>)> = select!(
    CHAIN,
    ",source AS (SELECT oldest.queued_turn_id sid,oldest.session_turn_soul_id turn
        FROM session_attachment oldest WHERE oldest.rowid IN (
          SELECT min(a.rowid) FROM session_attachment a JOIN session_turn_soul q ON q.id=a.session_turn_soul_id
          JOIN chain c ON c.id=q.session_state_id WHERE a.queued_turn_id IN (SELECT value FROM json_each(?2))
          GROUP BY a.queued_turn_id))" => WANTED,
    "FROM source LEFT JOIN session_attachment a ON a.queued_turn_id=source.sid
        AND a.session_turn_soul_id=source.turn",
    WANTED_FILES
);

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
    let ids = vis_codec::json::to_string(ids)?;
    let files = if session.is_some() {
        &FILES_OF_MESSAGES
    } else {
        &FILES_OF_TURNS
    };
    let params = params![session, ids, opt.inline_limit, opt.attachment_id];
    files.each(db, params, |(id, file)| {
        let group = result.entry(id).or_default();
        if let Some(mut file) = file {
            // A file over the limit has no bytes here, but it is not empty.
            if opt.inline_limit.is_some() && file.base64 == Nullable::Null {
                file.base64 = Nullable::Absent;
            }
            group.push(file);
        }
        Ok(())
    })?;
    Ok(result)
}

const OF_ITERATIONS: &str = text!(
    "FROM session_attachment a ",
    METADATA,
    " WHERE a.session_turn_iteration_id IN (SELECT value FROM json_each(?1))
     ORDER BY a.session_turn_iteration_id,a.tool_call_id,a.position"
);
const FILE_OF_ITERATION: Columns<(String, Attachment)> =
    columns!(("a.session_turn_iteration_id", ATTACHMENT.list => ATTACHMENT.read));
const FILES_OF_ITERATIONS: Select<(String, Attachment)> = select!(FILE_OF_ITERATION, OF_ITERATIONS);
const META_OF_ITERATION: Columns<(String, AttachmentMeta)> =
    columns!(("a.session_turn_iteration_id", META.list => META.read));
const METAS_OF_ITERATIONS: Select<(String, AttachmentMeta)> =
    select!(META_OF_ITERATION, OF_ITERATIONS);

fn iteration_group<T>(
    db: &Connection,
    ids: &[String],
    files: &Select<(String, T)>,
) -> Result<BTreeMap<String, Vec<T>>> {
    let mut result = BTreeMap::<String, Vec<T>>::new();
    files.group(db, [vis_codec::json::to_string(ids)?], &mut result)?;
    Ok(result)
}

impl SqliteStore {
    pub fn turn_attachments(&self, turn: &str) -> vis_store::Result<Vec<Attachment>> {
        const FILES: Select<Attachment> = select!(
            ATTACHMENT,
            "FROM session_attachment a ",
            METADATA,
            " WHERE a.session_turn_soul_id=?1 AND a.session_turn_iteration_id IS NULL
              AND a.queued_turn_id IS NULL ORDER BY a.position"
        );
        self.read(|db| FILES.all(db, [turn]))
    }

    pub fn iterations_attachments(
        &self,
        ids: &[String],
    ) -> vis_store::Result<BTreeMap<String, Vec<Attachment>>> {
        self.read(|db| iteration_group(db, ids, &FILES_OF_ITERATIONS))
    }

    pub fn append_iteration_attachment(
        &self,
        id: &str,
        input: &NewAttachment,
    ) -> vis_store::Result<Option<StoredAttachment>> {
        self.write(|db| {
            let Some(turn)=one(db,"SELECT s.session_turn_soul_id FROM session_turn_iteration i JOIN session_turn_state s ON s.id=i.session_turn_state_id WHERE i.id=?1",[id],|r|r.get::<_,String>(0))? else{return Ok(None)};
            let position=crate::value(db, "SELECT coalesce(max(position)+1,0) FROM session_attachment WHERE session_turn_iteration_id=?1 AND tool_call_id IS NULL",[id],|r|r.get(0))?;
            let mut input=input.clone();input.tool_call_id=None;input.id=None;input.version=None;input.reference=None;input.transcription=None;input.transcription_segments=None;input.transcription_status=None;
            insert(db,&AttachmentTarget{turn:&turn,iteration:Some(id),queued:None,position,now:crate::now_ms()},&input,"doc",AttachmentAudience::User)
        })
    }
}

// Cache image IDs and turn ordinals. Always read live audiences, attempts and step status.
// The writer sees local changes through triggers and external commits via data_version.
fn image_ids(db: &Connection, sid: &str) -> Result<String> {
    let Some(branch) = crate::sessions::latest_state(db, sid)? else {
        return Ok("[]".into());
    };
    let version: i64 = crate::value(db, "PRAGMA data_version", [], |r| r.get(0))?;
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
    let ids = crate::value(
        db,
        text!(
            CHAIN,
            ", ",
            NUMBERED,
            " SELECT CASE WHEN EXISTS (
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
    crate::execute_cached(
        db,
        "INSERT OR REPLACE INTO vis_image_ids VALUES(?1,?2,?3)",
        params![branch.as_str(), version, ids],
    )?;
    crate::execute_cached(
        db,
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
const ELIGIBLE: &str = text!(
    "(c.depth>head.depth OR (c.depth=head.depth AND q.position<=cur.position))
    AND (q.id=?2 OR ts.status!='running') AND coalesce(substr(",
    REQUEST,
    ",1,1),'')!='/'"
);

const REPLAYED: Columns<ReplayImage> = columns!(ReplayImage {
    turn_id: "a.session_turn_soul_id",
    attachment: META.list => META.read,
    scope: text!(
        "CASE WHEN ",
        ELIGIBLE,
        " AND ((a.session_turn_iteration_id IS NULL AND q.id!=?2) OR i.status!='running')
            THEN json_extract(ids.value,'$[1]') END,coalesce(i.position,0)"
    ) => scope,
});
const REPLAYED_IMAGES: Select<ReplayImage> = select!(
    CHAIN => REPLAYED,
    "FROM json_each(?3) ids CROSS JOIN session_attachment a ON a.id=json_extract(ids.value,'$[0]')
     CROSS JOIN session_turn_soul q ON q.id=a.session_turn_soul_id ",
    THROUGH_CURRENT,
    " ",
    TURN_JOIN,
    " LEFT JOIN session_turn_iteration i ON i.id=a.session_turn_iteration_id AND i.session_turn_state_id=ts.id ",
    METADATA,
    " WHERE a.media_type GLOB 'image/*'
     ORDER BY c.depth DESC,q.position,a.session_turn_iteration_id IS NOT NULL,a.position,a.rowid"
);
const REINSPECTED: Columns<ReplayImage> = columns!(ReplayImage {
    turn_id: "q.id",
    attachment: META.list => META.read,
    scope: "n.ordinal,i.position" => scope,
});
const REINSPECTED_IMAGES: Select<ReplayImage> = select!(
    CHAIN,
    ", ",
    NUMBERED => REINSPECTED,
    "FROM json_each(?3) request
     CROSS JOIN session_attachment a ON a.id=json_extract(request.value,'$[0]')
     CROSS JOIN session_turn_soul q ON q.id=json_extract(request.value,'$[1]') ",
    THROUGH_CURRENT,
    " ",
    TURN_JOIN,
    " JOIN numbered n ON n.id=q.id
     JOIN session_turn_iteration i ON i.session_turn_state_id=ts.id
        AND i.position=json_extract(request.value,'$[2]') ",
    METADATA,
    " WHERE ",
    ELIGIBLE,
    " AND i.status!='running' AND a.session_turn_soul_id IN (SELECT id FROM numbered)"
);

/// The turn and the step that show an image. No turn when the model does not see it.
fn scope(cells: &mut Cells<'_>) -> rusqlite::Result<Option<(u64, u64)>> {
    let turn: Option<u64> = cells.get()?;
    let step = cells.get()?;
    Ok(turn.map(|turn| (turn, step)))
}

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
            REPLAYED_IMAGES.all(db, params![session, current, ids])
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
        self.read(|db| {
            let requests = vis_codec::json::to_string(requests)?;
            REINSPECTED_IMAGES.all(db, params![session, current, requests])
        })
    }

    fn save_transcription(
        &self,
        run: &TurnStateId,
        id: &str,
        text: Option<&str>,
        segments: Option<&[SpeechSegment]>,
    ) -> vis_store::Result<()> {
        let words = text.filter(|s| !s.trim().is_empty());
        let status = words.is_none().then_some(if text.is_some() {
            "silent"
        } else {
            "unavailable"
        });
        let value = transcription_value(words, words.and(segments), status)?;
        self.write(|db| {
            crate::execute_cached(db, "INSERT INTO session_attachment_meta(attachment_id,key,value)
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
            const VALUE: &str = text!(
                CHAIN,
                " SELECT value FROM session_attachment_meta WHERE attachment_id=(",
                SESSION_ATTACHMENT,
                ") AND key=?3"
            );
            Ok(one(db, VALUE, params![sid, id, key], |r| Cells::new(r).json())?.flatten())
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
            return Err(Error::Invalid("Attachment origin is fixed on admission."));
        }
        let text = payload::pack(value)?;
        self.write_session_metadata(sid, |db| {
            const PUT: &str = text!(
                CHAIN,
                " INSERT INTO session_attachment_meta(attachment_id,key,value) SELECT id,?3,?4 FROM (",
                SESSION_ATTACHMENT,
                ") WHERE true ON CONFLICT(attachment_id,key) DO UPDATE SET value=excluded.value"
            );
            if crate::execute_cached(db, PUT, params![sid, id, key, text])? == 0 {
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
                |r| Ok(bytes(&mut Cells::new(r))?.map(Cow::into_owned)),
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
        const METAS: Select<AttachmentMeta> = select!(
            META,
            "FROM session_attachment a ",
            METADATA,
            " WHERE a.session_turn_iteration_id=?1 ORDER BY a.tool_call_id,a.position"
        );
        self.read(|db| METAS.all(db, [id]))
    }

    fn iterations_attachments_meta(
        &self,
        ids: &[String],
    ) -> vis_store::Result<BTreeMap<String, Vec<AttachmentMeta>>> {
        self.read(|db| iteration_group(db, ids, &METAS_OF_ITERATIONS))
    }

    fn session_attachments_meta(
        &self,
        id: &str,
    ) -> vis_store::Result<Vec<SessionAttachment<AttachmentMeta>>> {
        const OF_SESSION: Columns<SessionAttachment<AttachmentMeta>> = columns!(SessionAttachment {
            turn_soul_id: "a.session_turn_soul_id",
            iteration_id: "a.session_turn_iteration_id",
            attachment: META.list => META.read,
        });
        const METAS: Select<SessionAttachment<AttachmentMeta>> = select!(
            CHAIN => OF_SESSION,
            "FROM chain c CROSS JOIN session_turn_soul q ON q.session_state_id=c.id
             JOIN session_attachment a ON a.session_turn_soul_id=q.id ",
            METADATA,
            " ORDER BY c.depth DESC,q.position,a.session_turn_iteration_id IS NOT NULL,a.position"
        );
        self.read(|db| METAS.all(db, [id]))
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

    /// Older rows have this text. A reader finds each key by its name.
    #[test]
    fn the_owner_of_a_view_has_one_stored_form() {
        let owner = |activity: Option<&str>| LiveOwner {
            invocation_id: "call".into(),
            activity_id: activity.map(Into::into),
        };
        let (named, bare) = (owner(Some("activity")), owner(None));
        let text = |owner, view_id| payload::pack(&Live { owner, view_id }).unwrap();
        assert_eq!(
            text(Some(&named), Some("view")),
            r#"{"invocation_id":"call","activity_id":"activity","view_id":"view"}"#
        );
        assert_eq!(text(Some(&bare), None), r#"{"invocation_id":"call"}"#);
        assert_eq!(text(None, Some("view")), r#"{"view_id":"view"}"#);
    }

    /// An older gateway or an import can have written them. The file still shows.
    #[test]
    fn a_list_of_another_shape_shows_as_none() {
        let store = SqliteStore::memory().unwrap();
        let sid = store
            .session_create(&NewSession {
                root: "/audio".into(),
                ..Default::default()
            })
            .unwrap();
        let turn = store
            .turn_create(&NewTurn {
                session_id: sid.clone(),
                attachments: vec![NewAttachment {
                    media_type: "audio/wav".into(),
                    base64: Some("YWJj".into()),
                    ..Default::default()
                }],
                ..Default::default()
            })
            .unwrap();
        let id = store.turn_attachments(&turn).unwrap()[0].info.id.clone();
        let read = |segments: &str, peaks: &str| {
            let words = format!(r#"{{"text":"hello","segments":{segments}}}"#);
            let audio = format!(r#"{{"duration_ms":5,"peaks":{peaks}}}"#);
            store
                .write(|db| {
                    db.execute(
                        "INSERT OR REPLACE INTO session_attachment_meta(attachment_id,key,value)
                         VALUES(?1,'transcription',?2),(?1,'audio',?3)",
                        [&id, &words, &audio],
                    )?;
                    Ok(())
                })
                .unwrap();
            let info = store.turn_attachments(&turn).unwrap().remove(0).info;
            assert_eq!(info.transcription.as_deref(), Some("hello"));
            assert_eq!(info.duration_ms, Some(5));
            (info.transcription_segments, info.peaks)
        };
        let line = SpeechSegment {
            start: 0.0,
            end: 1.5,
            text: "hello".into(),
        };
        let old = r#"[{"text":"hello","start":0,"end":1.5,"speaker":1}]"#;
        assert_eq!(
            read(old, "[0,100.5]"),
            (Some(vec![line]), Some(vec![0.0, 100.5]))
        );
        assert_eq!(read("[]", "[]"), (Some(vec![]), Some(vec![])));
        for (segments, peaks) in [
            ("null", "null"),
            (r#"[{"text":"hello"}]"#, r#"[0,"loud"]"#),
            (r#"{"text":"hello"}"#, r#"{"max":100}"#),
        ] {
            assert_eq!(read(segments, peaks), (None, None), "{segments} {peaks}");
        }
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
                    audience: Some(AttachmentAudience::Both),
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
