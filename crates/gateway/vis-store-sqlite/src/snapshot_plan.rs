//! Validate snapshot rows and assign fresh local identifiers before restore.
use serde_json::{Value as S, json};
use std::collections::BTreeMap;
use vis_contract::gateway::{StepRecord, StepStatus};
use vis_store::TurnStatus;

pub(crate) struct Invalid(pub(crate) &'static str);
pub(crate) const INVALID: Invalid = Invalid("The session snapshot tree is damaged");
const INCOMPLETE: Invalid = Invalid("An attachment payload is not readable");
pub(crate) type Fields = BTreeMap<String, S>;
/// A row to insert, and the attachment bytes of a `session_attachment` row.
pub(crate) type Emit<'a, E> =
    dyn FnMut(&'static str, Fields, Option<Vec<u8>>) -> Result<(), E> + 'a;

pub(crate) fn fields(value: &S) -> Result<Fields, Invalid> {
    let S::Object(pairs) = value else {
        return Err(INVALID);
    };
    Ok(pairs.iter().map(|(k, v)| (k.clone(), v.clone())).collect())
}

pub(crate) fn value<'a>(row: &'a Fields, key: &str) -> &'a S {
    row.get(key).unwrap_or(&S::Null)
}

pub(crate) fn text<'a>(row: &'a Fields, key: &str) -> Option<&'a str> {
    match value(row, key) {
        S::String(s) => Some(s),
        _ => None,
    }
}

pub(crate) fn vector(value: &S) -> Result<&[S], Invalid> {
    match value {
        S::Array(rows) => Ok(rows),
        _ => Err(INVALID),
    }
}

pub(crate) fn set(row: &mut Fields, changes: &[(&str, S)]) {
    row.extend(changes.iter().map(|(k, v)| (k.to_string(), v.clone())));
}

pub(crate) fn s(text: &str) -> S {
    S::String(text.into())
}

fn settled(row: &mut Fields) {
    if text(row, "status") == Some(TurnStatus::Running.as_str()) {
        row.insert("status".into(), s(TurnStatus::Interrupted.as_str()));
    }
}

fn restore_turn<E: From<Invalid>>(
    id: &mut impl FnMut() -> Result<String, E>,
    emit: &mut Emit<'_, E>,
    session_state: &str,
    position: usize,
    turn: &S,
    blobs: &BTreeMap<String, Vec<u8>>,
) -> Result<(), E> {
    let turn = fields(turn)?;
    let mut soul = fields(value(&turn, "soul"))?;
    if text(&soul, "request_kind") == Some("council") {
        return Err(Invalid("Council history is not supported in snapshot import.").into());
    }
    let turn_id = id()?;
    let mut messages = 0;
    set(
        &mut soul,
        &[
            ("id", s(&turn_id)),
            ("session_state_id", s(session_state)),
            ("position", json!(position)),
        ],
    );
    let mut message = |emit: &mut Emit<'_, E>, id: String, iteration: S, fields: [S; 4], at: S| {
        messages += 1;
        let [content, display, attachments, queued] = fields;
        // The file names no author that this gateway can check.
        let row = Fields::from([
            ("id".to_owned(), s(&id)),
            ("turn_id".to_owned(), s(&turn_id)),
            ("position".to_owned(), json!(messages)),
            ("iteration_id".to_owned(), iteration),
            ("author_kind".to_owned(), s("unknown")),
            ("content".to_owned(), content),
            ("display_content".to_owned(), display),
            ("attachments".to_owned(), attachments),
            ("queued_turn_id".to_owned(), queued),
            ("created_at".to_owned(), at),
        ]);
        emit("session_message", row, None)
    };
    let [request, display] =
        ["user_request", "display_request"].map(|key| soul.remove(key).unwrap_or(S::Null));
    let created_at = value(&soul, "created_at").clone();
    emit("session_turn_soul", soul, None)?;
    message(
        emit,
        id()?,
        S::Null,
        [request, display, S::Null, S::Null],
        created_at,
    )?;
    let mut iteration_ids = BTreeMap::new();
    if !value(&turn, "state").is_null() {
        let mut state = fields(value(&turn, "state"))?;
        let state_id = id()?;
        settled(&mut state);
        set(
            &mut state,
            &[
                ("id", s(&state_id)),
                ("session_turn_soul_id", s(&turn_id)),
                ("version", json!(0)),
                ("forked_from_session_turn_state_id", S::Null),
            ],
        );
        emit("session_turn_state", state, None)?;
        for (index, row) in vector(value(&turn, "iterations"))?.iter().enumerate() {
            let mut row = fields(row)?;
            let original = text(&row, "id").ok_or(INVALID)?.to_string();
            let new = id()?;
            if iteration_ids.insert(original, new.clone()).is_some() {
                return Err(INVALID.into());
            }
            settled(&mut row);
            set(
                &mut row,
                &[
                    ("id", s(&new)),
                    ("session_turn_state_id", s(&state_id)),
                    ("position", json!(index + 1)),
                ],
            );
            let input = match row.remove("user_input") {
                Some(S::String(text)) => serde_json::from_str(&text).map_err(|_| INVALID)?,
                _ => S::Null,
            };
            emit("session_turn_iteration", row, None)?;
            for sent in input.as_array().into_iter().flatten() {
                let part = |key: &str| sent.get(key).cloned().unwrap_or(S::Null);
                let files = part("attachment_previews");
                let files = if files.is_null() {
                    files
                } else {
                    S::String(files.to_string())
                };
                let fields = [
                    part("request"),
                    part("display_request"),
                    files,
                    part("queued_turn_id"),
                ];
                message(emit, id()?, s(&new), fields, S::Null)?;
            }
        }
        let steps = value(&turn, "steps");
        for source in if steps.is_null() { &[] } else { vector(steps)? } {
            let source = fields(source)?;
            let mut record = StepRecord::read(value(&source, "step").clone()).ok_or(INVALID)?;
            crate::steps::closed(&mut record, StepStatus::Interrupted);
            record.step.move_to(&turn_id);
            let call = text(&source, "iteration_id")
                .map(|old| iteration_ids.get(old).map(|new| s(new)).ok_or(INVALID))
                .transpose()?
                .unwrap_or(S::Null);
            let row = Fields::from([
                ("session_turn_state_id".to_owned(), s(&state_id)),
                ("position".to_owned(), json!(record.step.position)),
                ("revision".to_owned(), json!(record.step.revision)),
                ("status".to_owned(), json!(record.step.status)),
                ("view".to_owned(), s(&json!(record).to_string())),
                ("iteration_id".to_owned(), call),
                ("updated_at".to_owned(), json!(0)),
            ]);
            emit("session_turn_step", row, None)?;
        }
    }
    for old in vector(value(&turn, "attachments"))? {
        let mut row = fields(old)?;
        let data = text(&row, "bytes_sha256")
            .and_then(|sha| blobs.get(sha))
            .ok_or(INCOMPLETE)?
            .clone();
        let iteration = text(&row, "session_turn_iteration_id")
            .map(|id| iteration_ids.get(id).map(|id| s(id)).ok_or(INVALID))
            .transpose()?
            .unwrap_or(S::Null);
        set(
            &mut row,
            &[
                ("id", s(&id()?)),
                ("session_turn_soul_id", s(&turn_id)),
                ("session_turn_iteration_id", iteration),
                ("storage_uri", S::Null),
                ("storage_codec", s("raw")),
                ("size_bytes", json!(data.len())),
                ("compaction_pending", json!(0)),
            ],
        );
        row.remove("bytes");
        emit("session_attachment", row, Some(data))?;
    }
    Ok(())
}

pub(crate) struct Plan {
    entry: Fields,
    soul: Fields,
    state: Fields,
    blobs: BTreeMap<String, Vec<u8>>,
    pub(crate) original: String,
}

impl Plan {
    pub(crate) fn read(tree: &S) -> Result<Self, Invalid> {
        let tree = fields(tree)?;
        let sessions = vector(value(&tree, "sessions"))?;
        if sessions.is_empty() {
            return Err(Invalid("The session snapshot has no sessions"));
        }
        let [session] = sessions else {
            return Err(Invalid(
                "Managed session trees are not supported in snapshot import.",
            ));
        };
        let entry = fields(session)?;
        if !value(&entry, "parent-id").is_null() {
            return Err(INVALID);
        }
        let soul = fields(value(&entry, "soul"))?;
        let state = fields(value(&entry, "state"))?;
        let original = text(&soul, "id")
            .filter(|id| text(&tree, "root-id") == Some(*id))
            .ok_or(INVALID)?;
        let mut blobs = BTreeMap::new();
        for (sha, data) in fields(value(&tree, "blobs"))? {
            let data = data
                .as_str()
                .and_then(vis_codec::base64::base64_decode)
                .filter(|data| vis_codec::etag::sha256_hex(data) == sha)
                .ok_or(INVALID)?;
            blobs.insert(sha, data);
        }
        if let Ok(histories) = fields(value(&entry, "histories"))
            && !histories.is_empty()
        {
            return Err(Invalid(
                "Activity history is not supported in snapshot import.",
            ));
        }
        if let Ok(council) = fields(value(&tree, "council"))
            && !vector(value(&council, "entries"))?.is_empty()
        {
            return Err(Invalid(
                "Council history is not supported in snapshot import.",
            ));
        }
        Ok(Self {
            original: original.into(),
            entry,
            soul,
            state,
            blobs,
        })
    }

    pub(crate) fn soul(&self) -> Fields {
        project(
            &self.soul,
            &[
                "channel",
                "runtime_id",
                "llm_pref_model",
                "llm_pref_provider",
                "goal",
                "created_at",
                "origin",
            ],
        )
    }

    pub(crate) fn atif_model_name(&self) -> Option<&str> {
        text(&self.entry, "atif-model-name")
    }

    pub(crate) fn state(&self) -> Fields {
        project(
            &self.state,
            &["title", "llm_root_model", "llm_root_provider", "created_at"],
        )
    }

    pub(crate) fn turns<E: From<Invalid>>(
        &self,
        state: &str,
        mut id: impl FnMut() -> Result<String, E>,
        emit: &mut Emit<'_, E>,
    ) -> Result<(), E> {
        for (index, turn) in vector(value(&self.entry, "turns"))?.iter().enumerate() {
            restore_turn(&mut id, emit, state, index + 1, turn, &self.blobs)?;
        }
        Ok(())
    }
}

fn project(fields: &Fields, keys: &[&str]) -> Fields {
    keys.iter()
        .filter_map(|&key| Some((key.into(), fields.get(key)?.clone())))
        .collect()
}
