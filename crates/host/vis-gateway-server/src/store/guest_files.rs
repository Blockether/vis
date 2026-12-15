//! The confined host stages tool artifacts until the corresponding iteration commits.
use super::{NativeStore, Worker, db};
use crate::server::NativeRandom;
use serde_json::{Value, json};
use std::sync::{Arc, Mutex, PoisonError};
use vis_engine::driver::{Invocation, Run};
use vis_gateway_core::ports::Random;
use vis_tools::{AttachmentData, AttachmentDraft, Attachments, Caller, Error, MediaInfo};

#[derive(Clone)]
struct InvocationOwner {
    run: Run,
    iteration: u64,
    index: usize,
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
    pub(crate) fn same(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.0, &other.0)
    }

    pub(crate) fn invocation(&self, session: &str) -> Option<(Run, u64)> {
        let owner = self.0.lock().unwrap_or_else(PoisonError::into_inner);
        let owner = owner
            .as_ref()
            .filter(|owner| owner.run.session_id == session)?;
        Some((owner.run.clone(), owner.iteration))
    }

    pub(crate) fn form(&self, session: &str) -> Option<(Run, u64, usize)> {
        let owner = self.0.lock().ok()?;
        let owner = owner.as_ref().filter(|o| o.run.session_id == session)?;
        Some((owner.run.clone(), owner.iteration, owner.index))
    }

    pub(crate) fn council_coordinates(
        &self,
        session: &str,
        activation: &str,
    ) -> Option<(usize, String)> {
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
    row: Value,
    input: db::NewAttachment,
}

impl Worker {
    pub(super) fn take_attachments(&mut self, run: &Run, iteration: u64) -> Vec<db::NewAttachment> {
        self.guest_attachments
            .extract_if(.., |p| {
                p.owner.run == *run && p.owner.iteration == iteration
            })
            .map(|p| p.input)
            .collect()
    }
    pub(super) fn discard_attachments(&mut self, run: &Run) {
        self.guest_attachments.retain(|p| p.owner.run != *run);
    }
}

pub(crate) struct GuestFiles {
    pub store: NativeStore,
    pub active: Active,
}

fn failed<T>(_: T) -> Error {
    Error::tool("Cannot access session attachments.")
}

fn descriptor(row: db::SessionAttachment<db::AttachmentMeta>) -> Value {
    let info = row.attachment.info;
    let source = if row.iteration_id.is_some() {
        "tool"
    } else {
        "user"
    };
    let mut value = json!({"id":info.id,"source":source,"filename":info.filename,"version":info.version,"media_type":info.media_type,
        "kind":info.kind,"size":info.size,"position":info.position,"turn_id":row.turn_soul_id,"is_pending":false,"audience":info.audience});
    if let Some(iteration) = row.iteration_id {
        value["iteration_id"] = json!(iteration);
        value["tool_call_id"] = json!(info.tool_call_id);
    }
    if let Some(path) = info
        .storage_uri
        .as_deref()
        .and_then(|u| u.strip_prefix("vis-ref://"))
    {
        value["storage"] = "reference".into();
        value["path"] = path.into();
    }
    if let Some(view) = info.view_id {
        value["view_id"] = view.into();
    }
    value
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
    let extension = filename
        .rsplit('.')
        .next()
        .unwrap_or_default()
        .to_ascii_lowercase();
    let media = vis_tools::native::file_image(data).or_else(|| {
        if data.starts_with(b"%PDF-") {
            Some("application/pdf")
        } else if data.starts_with(b"RIFF") && data.get(8..12) == Some(b"WAVE") {
            Some("audio/wav")
        } else {
            None
        }
    });
    let named = if matches!(extension.as_str(), "jsonl" | "ndjson") {
        Some("application/x-ndjson")
    } else {
        hint
    };
    let media_type = explicit
        .or(media)
        .or(named)
        .unwrap_or(match extension.as_str() {
            "txt" | "log" => "text/plain",
            "md" => "text/markdown",
            "csv" => "text/csv",
            "json" => "application/json",
            "html" | "htm" => "text/html",
            "pdf" => "application/pdf",
            "svg" => "image/svg+xml",
            _ => "application/octet-stream",
        });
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
fn attachment_media_uses_explicit_type_then_signature_then_hint() {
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
        ("other.wav", &b"RIFF1234AVI "[..], None, "text/markdown"),
        ("fixture.bin", &b"example"[..], None, "text/markdown"),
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
    ) -> Result<(Value, Option<String>), Error> {
        let owner = self.active.owner(caller)?;
        self.store.call_blocking(move |w| {
            if !w.db.turn_run_is_active(&owner.run.turn_id, &owner.run.run_id)? {
                return Err(db::Error::Invalid("Attachment owner stopped."));
            }
            let (base64, storage_uri, size, path) = match draft.data {
                AttachmentData::Bytes(bytes) => {
                    let size = bytes.len() as i64;
                    let total = w.guest_attachments.iter().filter_map(|p| p.input.base64.as_ref()).map(String::len).sum::<usize>();
                    if total + bytes.len().div_ceil(3) * 4 > 96 * 1024 * 1024 {
                        return Err(db::Error::Invalid("The pending attachments are too large."));
                    }
                    (Some(vis_codec::base64::base64_encode(&bytes)), None, size, None)
                }
                AttachmentData::Reference { path, size } => (None, Some(format!("vis-ref://{path}")), size.min(i64::MAX as u64) as i64, Some(path)),
            };
            if w.guest_attachments.len() >= 256 {
                return Err(db::Error::Invalid("Too many pending attachments."));
            }
            let stored = w.db.session_attachments_meta(&owner.run.session_id)?;
            let version = stored.iter().filter(|a| a.attachment.info.filename.as_deref() == Some(&draft.filename))
                .map(|a| a.attachment.info.version)
                .chain(w.guest_attachments.iter().filter(|p| p.owner.run == owner.run && p.input.filename.as_deref() == Some(&draft.filename))
                    .filter_map(|p| p.input.version)).max().unwrap_or_default().saturating_add(1);
            let id = NativeRandom.uuid().ok_or(db::Error::Invalid("Cannot allocate an attachment ID."))?;
            let index = w.guest_attachments.iter().filter(|p| p.owner.run == owner.run && p.owner.iteration == owner.iteration && p.owner.tool_call == owner.tool_call).count();
            let mut row = json!({"id":id,"source":"tool","filename":draft.filename,"version":version,"media_type":draft.media_type,
                "kind":draft.kind,"size":size,"position":index,"turn_id":owner.run.turn_id,"tool_call_id":owner.tool_call,"is_pending":true,"audience":draft.audience});
            if let Some(path) = path {
                row["storage"] = "reference".into();
                row["path"] = path.into();
            }
            let print = Some(format!("Attached {}.", draft.label.as_deref().unwrap_or(&draft.filename)));
            let input = db::NewAttachment { id: Some(id), version: Some(version), media_type: draft.media_type, kind: Some(draft.kind), filename: Some(draft.filename), audience: Some(draft.audience), base64, storage_uri, size: Some(size), tool_call_id: Some(owner.tool_call.clone()), ..Default::default() };
            w.guest_attachments.push(Pending { owner, row: row.clone(), input });
            Ok((row, print))
        }).map_err(failed)
    }

    fn rows(&self, caller: &Caller, outside: bool) -> Result<Vec<Value>, Error> {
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
                        .map(|p| p.row.clone()),
                );
                Ok(rows)
            })
            .map_err(failed)
    }

    fn bytes(&self, caller: &Caller, row: &Value) -> Result<Option<Vec<u8>>, Error> {
        let owner = self.active.owner(caller)?;
        let Some(id) = row["id"].as_str().map(str::to_owned) else {
            return Ok(None);
        };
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

    fn reinspect(&self, caller: &Caller, row: &Value) -> Result<bool, Error> {
        if !self
            .bytes(caller, row)?
            .is_some_and(|bytes| vis_tools::native::file_image(&bytes).is_some())
        {
            return Ok(false);
        }
        let owner = self.active.owner(caller)?;
        let Some(id) = row["id"].as_str().map(str::to_owned) else {
            return Ok(false);
        };
        self.store
            .call_blocking(move |w| {
                let saved =
                    w.db.session_latest_ctx(&owner.run.session_id)?
                        .unwrap_or_default();
                let mut shown = saved
                    .get("image_reinspections")
                    .and_then(Value::as_object)
                    .cloned()
                    .unwrap_or_default();
                shown.insert(
                    id,
                    json!({"turn_id":owner.run.turn_id,"iteration":owner.iteration}),
                );
                w.db.turn_merge_ctx(
                    &owner.run.turn_id,
                    &owner.run.run_id,
                    serde_json::Map::from_iter([(
                        "image_reinspections".into(),
                        Value::Object(shown),
                    )]),
                )
            })
            .map_err(failed)
    }
}
