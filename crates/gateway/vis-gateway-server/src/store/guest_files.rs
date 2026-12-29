//! The confined host stages tool artifacts until the corresponding iteration commits.
use super::{NativeStore, Worker, db, run_state};
use crate::server::NativeRandom;
use std::sync::{Arc, Mutex, PoisonError};
use vis_contract::turns::{AttachmentAudience, TurnAttachmentSource};
use vis_engine::driver::{Invocation, Run};
use vis_gateway_core::ports::Random;
use vis_guest::runtime::services::attachments::{
    FileRow, MadeBy, PendingFile, Reference, SessionFile, StoredFile,
};
use vis_tools::{AttachmentData, AttachmentDraft, Attachments, Caller, Error, MediaInfo};

#[derive(Clone)]
struct InvocationOwner {
    run: Arc<Run>,
    iteration: u64,
    index: u64,
    tool_call: String,
    provider: Option<String>,
}

#[derive(Clone, Default)]
pub(crate) struct Active(Arc<Mutex<Option<InvocationOwner>>>);

pub(crate) struct Activation<'a>(&'a Active);
impl Drop for Activation<'_> {
    fn drop(&mut self) {
        self.0
            .0
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .take();
    }
}

impl Active {
    pub(crate) fn begin(&self, call: &Invocation) -> Activation<'_> {
        let owner = InvocationOwner {
            run: call.run.clone(),
            iteration: call.iteration,
            index: call.index,
            tool_call: call.call.id.clone(),
            provider: call.provider.clone(),
        };
        self.0
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .replace(owner);
        Activation(self)
    }
    /// Whether both handles mark the same block.
    #[cfg(test)]
    pub(crate) fn same(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.0, &other.0)
    }

    pub(crate) fn invocation(&self, session: &str) -> Option<(Arc<Run>, u64)> {
        let owner = self.0.lock().unwrap_or_else(PoisonError::into_inner);
        let owner = owner
            .as_ref()
            .filter(|owner| owner.run.session_id == session)?;
        Some((owner.run.clone(), owner.iteration))
    }

    pub(crate) fn form(&self, session: &str) -> Option<(Arc<Run>, u64, u64)> {
        let owner = self.0.lock().ok()?;
        let owner = owner.as_ref().filter(|o| o.run.session_id == session)?;
        Some((owner.run.clone(), owner.iteration, owner.index))
    }

    pub(crate) fn council_coordinates(
        &self,
        session: &str,
        activation: &str,
    ) -> Option<(u64, String)> {
        let owner = self.0.lock().unwrap_or_else(PoisonError::into_inner);
        let owner = owner
            .as_ref()
            .filter(|o| o.run.session_id == session && o.run.turn_id == activation)?;
        Some((owner.index.saturating_add(1), owner.tool_call.clone()))
    }

    pub(crate) fn provider(&self, session: &str) -> Option<String> {
        self.0
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .as_ref()
            .filter(|o| o.run.session_id == session)?
            .provider
            .clone()
    }

    fn owner(&self, caller: &Caller) -> Result<InvocationOwner, Error> {
        self.0
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .as_ref()
            .filter(|o| o.run.session_id == caller.session && caller.call.is_some())
            .cloned()
            .ok_or_else(|| Error::tool("Attachments require an active session block."))
    }
}

pub(super) struct Pending {
    owner: InvocationOwner,
    row: PendingFile,
    input: db::NewAttachment,
}

impl Worker {
    pub(super) fn take_attachments(&mut self, run: &Run, iteration: u64) -> Vec<db::NewAttachment> {
        self.guest_attachments
            .extract_if(.., |p| {
                *p.owner.run == *run && p.owner.iteration == iteration
            })
            .map(|p| p.input)
            .collect()
    }
    pub(super) fn discard_attachments(&mut self, run: &Run) {
        self.guest_attachments.retain(|p| *p.owner.run != *run);
    }
}

pub(crate) struct GuestFiles {
    pub store: NativeStore,
    pub active: Active,
}

fn failed<T>(_: T) -> Error {
    Error::tool("Cannot access session attachments.")
}

/// The limit of all pending files, in base64.
const MAX_PENDING_BASE64: usize = 96 * 1024 * 1024;

/// Where the bytes of a new file are.
struct Bytes {
    base64: Option<String>,
    storage_uri: Option<String>,
    size: i64,
    /// The path of a file that stays on this machine.
    path: Option<String>,
}

impl Worker {
    /// Check the limits of the pending files and take the bytes of one more.
    fn hold(&self, data: AttachmentData) -> db::Result<Bytes> {
        let held = match data {
            AttachmentData::Bytes(bytes) => {
                let pending = self.guest_attachments.iter();
                let total = pending
                    .filter_map(|p| p.input.base64.as_ref())
                    .fold(0, |total: usize, base64| total.saturating_add(base64.len()));
                let encoded = bytes.len().div_ceil(3).saturating_mul(4);
                if total.saturating_add(encoded) > MAX_PENDING_BASE64 {
                    return Err(db::Error::Invalid("The pending attachments are too large."));
                }
                Bytes {
                    base64: Some(vis_codec::base64::base64_encode(&bytes)),
                    storage_uri: None,
                    size: i64::try_from(bytes.len()).unwrap_or(i64::MAX),
                    path: None,
                }
            }
            AttachmentData::Reference { path, size } => Bytes {
                base64: None,
                storage_uri: Some(format!("vis-ref://{path}")),
                size: i64::try_from(size).unwrap_or(i64::MAX),
                path: Some(path),
            },
        };
        if self.guest_attachments.len() >= 256 {
            return Err(db::Error::Invalid("Too many pending attachments."));
        }
        Ok(held)
    }

    /// The version after the last file with this name, stored or pending.
    fn next_version(&self, owner: &InvocationOwner, filename: &str) -> db::Result<i64> {
        let stored = self.db.session_attachments_meta(&owner.run.session_id)?;
        let stored = stored.iter().map(|row| &row.attachment.info);
        let stored = stored
            .filter(|info| info.filename.as_deref() == Some(filename))
            .map(|info| info.version);
        let pending = self.guest_attachments.iter();
        let pending = pending
            .filter(|p| p.owner.run == owner.run && p.input.filename.as_deref() == Some(filename))
            .filter_map(|p| p.input.version);
        let last = stored.chain(pending).max().unwrap_or_default();
        Ok(last.saturating_add(1))
    }

    /// The place of the next file of this tool call.
    fn position(&self, owner: &InvocationOwner) -> i64 {
        let same = self.guest_attachments.iter().filter(|p| {
            p.owner.run == owner.run
                && p.owner.iteration == owner.iteration
                && p.owner.tool_call == owner.tool_call
        });
        i64::try_from(same.count()).unwrap_or(i64::MAX)
    }
}

fn descriptor(row: db::SessionAttachment<db::AttachmentMeta>) -> SessionFile {
    let info = row.attachment.info;
    let path = info.storage_uri.as_deref();
    let path = path.and_then(|uri| uri.strip_prefix("vis-ref://"));
    SessionFile::Stored(StoredFile {
        reference: path.map(|path| Reference::to(path.to_owned())),
        file: FileRow {
            id: info.id,
            source: if row.iteration_id.is_some() {
                TurnAttachmentSource::Tool
            } else {
                TurnAttachmentSource::User
            },
            filename: info.filename,
            version: info.version,
            media_type: info.media_type,
            kind: info.kind,
            size: info.size,
            position: info.position,
            turn_id: row.turn_soul_id,
        },
        is_pending: false,
        audience: AttachmentAudience::from_wire(&info.audience).unwrap_or(AttachmentAudience::Both),
        call: row.iteration_id.map(|iteration_id| MadeBy {
            iteration_id,
            tool_call_id: info.tool_call_id,
        }),
        view_id: info.view_id,
    })
}

pub(crate) fn classify(filename: &str, data: &[u8], explicit: Option<&str>) -> MediaInfo {
    classify_with_hint(filename, data, explicit, None)
}

fn classify_with_hint(
    filename: &str,
    data: &[u8],
    explicit: Option<&str>,
    hint: Option<&str>,
) -> MediaInfo {
    let media = vis_tools::native::file_image(data).or_else(|| {
        if data.starts_with(b"%PDF-") {
            Some("application/pdf")
        } else if data.starts_with(b"RIFF") && data.get(8..12) == Some(b"WAVE") {
            Some("audio/wav")
        } else {
            None
        }
    });
    // The contract table comes before the runtime's hint: a jailed Python cannot read
    // the host MIME files, so its hint is missing exactly when a file needs one.
    let media_type = explicit
        .or(media)
        .or_else(|| vis_contract::media::by_filename(filename))
        .or(hint)
        .unwrap_or("application/octet-stream");
    let viewer_document = matches!(
        media_type,
        "application/pdf" | "text/html" | "image/svg+xml"
    );
    MediaInfo {
        media_type: media_type.into(),
        viewer_document,
        human_only: viewer_document,
    }
}

#[cfg(test)]
#[test]
fn attachment_media_uses_explicit_type_then_signature_then_name_then_hint() {
    let signature = b"%PDF-1.6";
    let hint = Some("text/markdown");
    let checks = [
        (
            "fixture.bin",
            &signature[..],
            Some("text/plain"),
            "text/plain",
        ),
        ("fixture.bin", &signature[..], None, "application/pdf"),
        ("voice.wav", &b"RIFF1234WAVEfmt "[..], None, "audio/wav"),
        ("other.wav", &b"RIFF1234AVI "[..], None, "audio/wav"),
        ("fixture.bin", &b"example"[..], None, "text/markdown"),
        (
            "council_api_przewodnik.py",
            &b"print()"[..],
            None,
            "text/x-python",
        ),
        (
            "fixture.NDJSON",
            &b"example"[..],
            None,
            "application/x-ndjson",
        ),
    ];
    for (name, data, explicit, expected) in checks {
        assert_eq!(
            classify_with_hint(name, data, explicit, hint).media_type,
            expected
        );
    }
}

impl Attachments for GuestFiles {
    fn classify(&self, filename: &str, data: &[u8], explicit: Option<&str>) -> MediaInfo {
        classify(filename, data, explicit)
    }

    fn classify_with_hint(
        &self,
        filename: &str,
        data: &[u8],
        explicit: Option<&str>,
        hint: Option<&str>,
    ) -> MediaInfo {
        classify_with_hint(filename, data, explicit, hint)
    }

    fn record(
        &self,
        caller: &Caller,
        draft: AttachmentDraft,
    ) -> Result<(SessionFile, Option<String>), Error> {
        let owner = self.active.owner(caller)?;
        self.store
            .call_blocking(move |w| {
                if !w
                    .db
                    .turn_run_is_active(&owner.run.turn_id, &run_state(&owner.run))?
                {
                    return Err(db::Error::Invalid("Attachment owner stopped."));
                }
                let Bytes {
                    base64,
                    storage_uri,
                    size,
                    path,
                } = w.hold(draft.data)?;
                let version = w.next_version(&owner, &draft.filename)?;
                let id = NativeRandom
                    .uuid()
                    .ok_or(db::Error::Invalid("Cannot allocate an attachment ID."))?;
                let row = PendingFile {
                    file: FileRow {
                        id: id.clone(),
                        source: TurnAttachmentSource::Tool,
                        filename: Some(draft.filename.clone()),
                        version,
                        media_type: draft.media_type.clone(),
                        kind: draft.kind.clone(),
                        size,
                        position: w.position(&owner),
                        turn_id: owner.run.turn_id.clone(),
                    },
                    tool_call_id: owner.tool_call.clone(),
                    is_pending: true,
                    audience: draft.audience,
                    reference: path.map(Reference::to),
                };
                let shown = SessionFile::Pending(row.clone());
                let print = Some(format!(
                    "Attached {}.",
                    draft.label.as_deref().unwrap_or(&draft.filename)
                ));
                let input = db::NewAttachment {
                    id: Some(id),
                    version: Some(version),
                    media_type: draft.media_type,
                    kind: Some(draft.kind),
                    filename: Some(draft.filename),
                    audience: Some(draft.audience.wire().into()),
                    base64,
                    storage_uri,
                    size: Some(size),
                    tool_call_id: Some(owner.tool_call.clone()),
                    ..Default::default()
                };
                w.guest_attachments.push(Pending { owner, row, input });
                Ok((shown, print))
            })
            .map_err(failed)
    }

    fn rows(&self, caller: &Caller, outside: bool) -> Result<Vec<SessionFile>, Error> {
        let owner = self.active.owner(caller)?;
        if outside {
            return Ok(vec![]);
        }
        self.store
            .call_blocking(move |w| {
                let mut rows: Vec<_> =
                    w.db.session_attachments_meta(&owner.run.session_id)?
                        .into_iter()
                        .map(descriptor)
                        .collect();
                rows.extend(
                    w.guest_attachments
                        .iter()
                        .filter(|p| p.owner.run == owner.run)
                        .map(|p| SessionFile::Pending(p.row.clone())),
                );
                Ok(rows)
            })
            .map_err(failed)
    }

    fn bytes(&self, caller: &Caller, id: &str) -> Result<Option<Vec<u8>>, Error> {
        let owner = self.active.owner(caller)?;
        let id = id.to_owned();
        self.store
            .call_blocking(move |w| {
                if let Some(p) = w
                    .guest_attachments
                    .iter()
                    .find(|p| p.owner.run == owner.run && p.input.id.as_deref() == Some(&id))
                {
                    return Ok(p
                        .input
                        .base64
                        .as_deref()
                        .and_then(vis_codec::base64::base64_decode));
                }
                if w.db
                    .session_attachments_meta(&owner.run.session_id)?
                    .iter()
                    .any(|a| a.attachment.info.id == id)
                {
                    return w.db.attachment_bytes(&id);
                }
                Ok(None)
            })
            .map_err(failed)
    }

    fn reinspect(&self, caller: &Caller, id: &str) -> Result<bool, Error> {
        if !self
            .bytes(caller, id)?
            .is_some_and(|bytes| vis_tools::native::file_image(&bytes).is_some())
        {
            return Ok(false);
        }
        let owner = self.active.owner(caller)?;
        let id = id.to_owned();
        self.store
            .call_blocking(move |w| {
                w.db.save_reinspection(
                    &owner.run.turn_id,
                    &run_state(&owner.run),
                    &id,
                    owner.iteration,
                )
            })
            .map_err(failed)
    }
}
