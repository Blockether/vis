//! Resolve inline bytes from a trusted host manifest captured at iteration save.
//! This is not an attachment picker or an authorization to publish.

use super::denied;
use crate::columns::{Columns, Select, columns, select};
use crate::spaces::chat::{File, agent::validate_files};
use crate::{Result, SqliteStore};
use rusqlite::{Connection, named_params};
use vis_codec::{attachment, etag::sha256};
use vis_store::TurnStateId;

/// One output recorded by the host at save. Never construct this from a
/// client, model selection, or a later listing of session attachments.
#[derive(Clone, Debug)]
pub struct Receipt {
    operation: [u8; 32],
    session: String,
    turn: String,
    state: TurnStateId,
    iteration: String,
    label: &'static str,
    attachment_id: String,
    /// SHA-256 of the original bytes, not of the stored compression frame.
    digest: [u8; 32],
    name: String,
    media_type: String,
}
impl Receipt {
    pub fn label(&self) -> &'static str {
        self.label
    }
}
/// Trusted host only. Mint receipts exclusively for new user-visible bytes
/// after the real iteration write confirms this exact attempt. Never adopt
/// existing attachment IDs. A stale write yields no usable receipts.
pub fn save(
    store: &SqliteStore,
    session: &str,
    operation: [u8; 32],
    input: &vis_store::NewIteration,
    state: &TurnStateId,
    labels: &[&'static str],
) -> Result<Vec<Receipt>> {
    use vis_store::{AttachmentAudience, PackedForms};
    let iteration = input.id.as_ref().ok_or_else(denied)?;
    if labels.is_empty()
        || labels.len() > MAX_FILES
        || labels.len() != input.attachments.len()
        || operation == [0; 32]
    {
        return Err(denied());
    }
    let mut remaining = MAX_BYTES;
    let mut rows = Vec::new();
    for (a, &label) in input.attachments.iter().zip(labels) {
        if !matches!(
            a.audience,
            Some(AttachmentAudience::User | AttachmentAudience::Both)
        ) {
            return Err(denied());
        }
        let encoded = a.base64.as_ref().ok_or_else(denied)?;
        if encoded.len() > remaining.div_ceil(3).saturating_mul(4) {
            return Err(denied());
        }
        let bytes = vis_contract::base64::base64_decode(encoded).ok_or_else(denied)?;
        remaining = remaining.checked_sub(bytes.len()).ok_or_else(denied)?;
        rows.push(Receipt {
            operation,
            session: session.into(),
            turn: input.turn_id.clone(),
            state: state.clone(),
            iteration: iteration.clone(),
            label,
            attachment_id: a.id.clone().ok_or_else(denied)?,
            digest: sha256(&bytes),
            name: a.filename.clone().ok_or_else(denied)?,
            media_type: a.media_type.clone(),
        });
    }
    let saved =
        store.append_iteration(input, &PackedForms::new(input)?, Some(state), None, |db| {
            load_on(db, session, operation, &rows).map(|_| ())
        })?;
    if saved.as_ref() != Some(iteration) {
        return Err(denied());
    }
    Ok(rows)
}

// Match the private chat limits. Apply them before pulling or decoding blobs.
const MAX_FILES: usize = 8;
const MAX_BYTES: usize = 1024 * 1024;

/// Freeze the complete manifest in its original order, or reject it as a unit.
/// The host still owns authorization and must keep the original operation bound
/// through handoff. This read only checks the manifest against one DB snapshot.
pub fn load(
    store: &SqliteStore,
    session: &str,
    operation: [u8; 32],
    receipts: &[Receipt],
) -> Result<Vec<File>> {
    Ok(store.read(|db| load_on(db, session, operation, receipts))?)
}
fn load_on(
    db: &Connection,
    session: &str,
    operation: [u8; 32],
    receipts: &[Receipt],
) -> Result<Vec<File>> {
    if receipts.len() > MAX_FILES {
        return Err(denied());
    }
    for (index, row) in receipts.iter().enumerate() {
        if row.session != session
            || row.operation != operation
            || row.label.trim().is_empty()
            || row.label.len() > 96
            || !row
                .label
                .bytes()
                .all(|b| b.is_ascii_alphanumeric() || b" -_".contains(&b))
            || receipts[..index]
                .iter()
                .any(|other| other.label == row.label || other.attachment_id == row.attachment_id)
        {
            return Err(denied());
        }
    }
    if receipts.is_empty() {
        return Ok(Vec::new());
    }
    let mut remaining = MAX_BYTES;
    let files = receipts
        .iter()
        .map(|row| read_file(db, row, &mut remaining))
        .collect::<Result<Vec<_>>>()?;
    validate_files(&files).map_err(|_| denied())?;
    Ok(files)
}

struct Stored {
    size: i64,
    codec: String,
    bytes: Vec<u8>,
}

const STORED: Columns<Stored> = columns!(Stored {
    size: "a.size_bytes",
    codec: "a.storage_codec",
    bytes: "a.bytes",
});
// Start from the exact attachment, not a session or iteration listing.
const EXACT: Select<Stored> = select!(
    STORED,
    "FROM session_attachment a
     JOIN session_turn_iteration i ON i.id=a.session_turn_iteration_id
     JOIN session_turn_soul q ON q.id=a.session_turn_soul_id
     JOIN session_state s ON s.id=q.session_state_id ",
    crate::sql::TURN_JOIN,
    " WHERE a.id=:attachment AND q.id=:turn AND s.session_soul_id=:session
       AND ts.id=:state AND i.id=:iteration AND i.session_turn_state_id=ts.id
       AND a.queued_turn_id IS NULL AND a.audience IN ('user','both')
       AND a.filename=:name AND a.media_type=:mime AND a.storage_uri IS NULL
       AND a.size_bytes BETWEEN 1 AND :remaining
       AND length(a.bytes) BETWEEN 1 AND a.size_bytes"
);

fn read_file(db: &Connection, receipt: &Receipt, remaining: &mut usize) -> Result<File> {
    let bound = i64::try_from(*remaining).map_err(|_| denied())?;
    let stored = EXACT
        .one(
            db,
            named_params! {
                ":attachment": receipt.attachment_id,
                ":turn": receipt.turn,
                ":session": receipt.session,
                ":state": receipt.state.as_str(),
                ":iteration": receipt.iteration,
                ":name": receipt.name,
                ":mime": receipt.media_type,
                ":remaining": bound,
            },
        )?
        .ok_or_else(denied)?;
    let size = usize::try_from(stored.size).map_err(|_| denied())?;
    let bytes = attachment::unpack(Some(&stored.bytes), Some(&stored.codec), size)
        .map_err(|_| denied())?
        .ok_or_else(denied)?;
    if bytes.len() != size || sha256(&bytes) != receipt.digest {
        return Err(denied());
    }
    *remaining -= bytes.len();
    Ok(File {
        name: receipt.name.clone(),
        media_type: receipt.media_type.clone(),
        bytes: bytes.into_owned(),
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_contract::base64::base64_encode;
    use vis_store::{
        AttachmentAudience, IterationStore, NewAttachment, NewIteration, NewSession, NewTurn,
        SessionStore, TurnStore,
    };

    const OPERATION: [u8; 32] = [1; 32];
    const FIRST: &[u8] = b"result one";
    const SECOND: &[u8] = b"result two";

    fn session(db: &SqliteStore) -> String {
        db.session_create(&NewSession {
            root: "/work".into(),
            ..Default::default()
        })
        .unwrap()
    }

    fn turn(db: &SqliteStore, session: &str) -> String {
        db.turn_create(&NewTurn {
            session_id: session.into(),
            user_request: Some("fixture".into()),
            ..Default::default()
        })
        .unwrap()
    }

    /// Write two named byte attachments on one iteration. Build receipts from
    /// the IDs and bytes supplied at save, not from an attachment listing.
    fn save_two(db: &SqliteStore, session: &str, turn: &str, tag: &str) -> [Receipt; 2] {
        let state = db.turn_states(turn).unwrap().pop().unwrap().state_id;
        let iteration = format!("{tag}-step");
        let receipts = [("first", FIRST), ("second", SECOND)].map(|(label, bytes)| Receipt {
            operation: OPERATION,
            session: session.into(),
            turn: turn.into(),
            state: state.clone(),
            iteration: iteration.clone(),
            label,
            attachment_id: format!("{tag}-{label}"),
            digest: sha256(bytes),
            name: format!("{label}.txt"),
            media_type: "text/plain".into(),
        });
        let attachments = receipts
            .iter()
            .zip([FIRST, SECOND])
            .zip([AttachmentAudience::User, AttachmentAudience::Both])
            .map(|((row, bytes), audience)| NewAttachment {
                id: Some(row.attachment_id.clone()),
                filename: Some(row.name.clone()),
                media_type: row.media_type.clone(),
                audience: Some(audience),
                base64: Some(base64_encode(bytes)),
                ..Default::default()
            })
            .collect();
        let id = db
            .iteration_append_run(
                &NewIteration {
                    id: Some(iteration.clone()),
                    turn_id: turn.into(),
                    attachments,
                    ..Default::default()
                },
                &state,
            )
            .unwrap();
        assert_eq!(id.as_deref(), Some(iteration.as_str()));
        receipts
    }

    #[test]
    fn invalid_manifest_rolls_back_iteration_and_attachments() {
        let db = SqliteStore::memory().unwrap();
        let sid = session(&db);
        let tid = turn(&db, &sid);
        let state = db.turn_states(&tid).unwrap().pop().unwrap().state_id;
        let step = NewIteration {
            id: Some("step".into()),
            turn_id: tid,
            attachments: vec![NewAttachment {
                id: Some("file".into()),
                filename: Some("report.txt".into()),
                media_type: "text/plain".into(),
                audience: Some(AttachmentAudience::User),
                base64: Some(base64_encode(FIRST)),
                ..Default::default()
            }],
            ..Default::default()
        };
        assert!(save(&db, &sid, OPERATION, &step, &state, &["bad/label"]).is_err());
        assert!(save(&db, "wrong", OPERATION, &step, &state, &["Report"]).is_err());
        let rows = save(&db, &sid, OPERATION, &step, &state, &["Report"]).unwrap();
        assert_eq!(load(&db, &sid, OPERATION, &rows).unwrap()[0].bytes, FIRST);
    }
    #[test]
    fn freezes_only_manifest_ids_in_manifest_order() {
        let db = SqliteStore::memory().unwrap();
        let sid = session(&db);
        let tid = turn(&db, &sid);
        let [first, second] = save_two(&db, &sid, &tid, "original");
        db.append_iteration_attachment(
            &first.iteration,
            &NewAttachment {
                filename: Some("late.txt".into()),
                media_type: "text/plain".into(),
                base64: Some(base64_encode(b"late")),
                ..Default::default()
            },
        )
        .unwrap()
        .unwrap();
        let files = load(&db, &sid, OPERATION, &[second, first]).unwrap();
        assert_eq!(files.len(), 2);
        assert_eq!(files[0].name, "second.txt");
        assert_eq!(files[0].media_type, "text/plain");
        assert_eq!(files[0].bytes, SECOND);
        assert_eq!(files[1].name, "first.txt");
        assert_eq!(files[1].bytes, FIRST);
    }

    #[test]
    fn rejects_wrong_operation_scope_or_receipt_fields() {
        let db = SqliteStore::memory().unwrap();
        let sid = session(&db);
        let tid = turn(&db, &sid);
        let [first, second] = save_two(&db, &sid, &tid, "original");
        assert!(load(&db, &sid, [2; 32], std::slice::from_ref(&first)).is_err());
        let other = session(&db);
        for wrong in [
            Receipt {
                session: other.clone(),
                ..first.clone()
            },
            Receipt {
                turn: "wrong".into(),
                ..first.clone()
            },
            Receipt {
                iteration: "wrong".into(),
                ..first.clone()
            },
            Receipt {
                attachment_id: "missing".into(),
                ..first.clone()
            },
            Receipt {
                digest: sha256(b"wrong"),
                ..first.clone()
            },
            Receipt {
                name: "wrong.txt".into(),
                ..first.clone()
            },
            Receipt {
                media_type: "application/pdf".into(),
                ..first.clone()
            },
            Receipt {
                label: second.label,
                ..first.clone()
            },
            Receipt {
                label: "../private",
                ..first.clone()
            },
            Receipt {
                attachment_id: second.attachment_id.clone(),
                ..first.clone()
            },
        ] {
            assert!(load(&db, &sid, OPERATION, &[second.clone(), wrong]).is_err());
        }
        let [later, _] = save_two(&db, &sid, &tid, "later");
        let wrong_iteration = Receipt {
            attachment_id: later.attachment_id,
            ..first.clone()
        };
        assert!(load(&db, &sid, OPERATION, &[wrong_iteration]).is_err());
        let moved = Receipt {
            session: other.clone(),
            ..first
        };
        assert!(load(&db, &other, OPERATION, &[moved]).is_err());
    }

    #[test]
    fn rejects_old_attempt_even_when_the_new_attempt_wrote_identical_bytes() {
        let db = SqliteStore::memory().unwrap();
        let sid = session(&db);
        let tid = turn(&db, &sid);
        let [old, _] = save_two(&db, &sid, &tid, "old");
        let state = db.turn_retry(&tid, None, None, None).unwrap().unwrap();
        let [fresh, _] = save_two(&db, &sid, &tid, "retry");
        assert_eq!(state, fresh.state);
        assert_eq!(old.digest, fresh.digest);
        assert!(load(&db, &sid, OPERATION, std::slice::from_ref(&fresh)).is_ok());
        assert!(load(&db, &sid, OPERATION, std::slice::from_ref(&old)).is_err());
        let relabeled = Receipt { state, ..old };
        assert!(load(&db, &sid, OPERATION, &[relabeled]).is_err());
    }

    #[test]
    fn rejects_hidden_and_external_payloads() {
        let db = SqliteStore::memory().unwrap();
        let sid = session(&db);
        let tid = turn(&db, &sid);
        let [first, second] = save_two(&db, &sid, &tid, "original");
        db.write(|conn| {
            conn.execute(
                "UPDATE session_attachment SET audience='model' WHERE id=?1",
                [&first.attachment_id],
            )?;
            conn.execute(
                "UPDATE session_attachment SET storage_uri='file:///not-read',bytes=NULL WHERE id=?1",
                [&second.attachment_id],
            )?;
            Ok(())
        })
        .unwrap();
        assert!(load(&db, &sid, OPERATION, &[first]).is_err());
        assert!(load(&db, &sid, OPERATION, &[second]).is_err());
    }
}
