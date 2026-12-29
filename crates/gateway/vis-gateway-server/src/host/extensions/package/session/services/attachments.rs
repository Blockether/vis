//! Use the same checked file and attachment ports as the active session block.

use super::{super::HostContext, problem};
use crate::{
    host::runtime::{FileGate, WorkerAuthority},
    server::NativeRandom,
    store::guest_files::GuestFiles,
};
use serde::Deserialize;
use serde_json::Value;
use std::{
    path::{Path, PathBuf},
    sync::Arc,
};
use vis_codec::base64::base64_decode;
use vis_contract::{foreign, turns::AttachmentAudience};
use vis_guest::HostResult;
use vis_guest::native::{CallbackCancel, HostFailure, HostRequest};
use vis_guest::runtime::services::{
    Answer, Error, SessionCall,
    attachments::{Attach, Source, Target},
};
use vis_policy::{Access, Policy};
use vis_tools::native::{FileAuthority, Scope};
use vis_tools::{Caller, Tools, native::NativeFiles};

#[derive(Clone, Copy)]
pub(super) enum Door {
    Attach,
    List,
    Get,
    Read,
    Show,
}

impl Door {
    pub(super) fn named(name: &str) -> Option<Self> {
        Some(match name {
            "attach" => Self::Attach,
            "attachment-list" => Self::List,
            "attachment-get" => Self::Get,
            "attachment-read" => Self::Read,
            "attachment-show" => Self::Show,
            _ => return None,
        })
    }

    /// The call that the payload of this service means. `None` when it has another shape.
    fn call(self, payload: Value) -> Option<Result<SessionCall, Error>> {
        Some(Ok(match self {
            Self::Attach => {
                let file = File::deserialize(payload).ok()?;
                return Some(file.attach()?.map(SessionCall::Attach));
            }
            Self::List => SessionCall::ListAttachments(Option::deserialize(payload).ok()?),
            Self::Get => SessionCall::GetAttachment(target(payload)?),
            Self::Read => SessionCall::ReadAttachment(target(payload)?),
            Self::Show => SessionCall::ShowAttachment(target(payload)?),
        }))
    }
}

/// The payload of `attach`: a path, or the bytes as base64 text.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct File {
    path: Option<String>,
    base64: Option<String>,
    #[serde(default, deserialize_with = "foreign::filled")]
    filename: Option<String>,
    #[serde(default, deserialize_with = "foreign::filled")]
    media_type: Option<String>,
    #[serde(default, deserialize_with = "foreign::filled")]
    media_type_hint: Option<String>,
    #[serde(default, deserialize_with = "foreign::filled")]
    kind: Option<String>,
    #[serde(default, deserialize_with = "foreign::filled")]
    label: Option<String>,
    audience: Option<AttachmentAudience>,
}

impl File {
    fn attach(self) -> Option<Result<Attach, Error>> {
        let source = match (self.path, self.base64) {
            (Some(path), None) => Source::Path(path),
            (None, Some(data)) => match base64_decode(&data) {
                Some(bytes) => Source::Bytes(bytes),
                None => return Some(Err(Error::tool("attach: invalid base64."))),
            },
            (Some(_), Some(_)) | (None, None) => return None,
        };
        Some(Ok(Attach {
            source,
            filename: self.filename,
            kind: self.kind,
            media_type: self.media_type,
            media_type_hint: self.media_type_hint,
            label: self.label,
            audience: self.audience.unwrap_or(AttachmentAudience::Both),
        }))
    }
}

/// `[target, version]`. An id can also be a number.
fn target(payload: Value) -> Option<Target> {
    #[derive(Deserialize)]
    #[serde(untagged)]
    enum Name {
        Text(String),
        Number(i64),
    }
    let (name, version) = <(Name, Option<i64>)>::deserialize(payload).ok()?;
    let name = match name {
        Name::Text(name) => name,
        Name::Number(id) => id.to_string(),
    };
    Some(Target { name, version })
}

/// The answer without the words for a model.
fn reply(answer: &Answer) -> serde_json::Result<Value> {
    if let Answer::Attached(row) = answer {
        serde_json::to_value(&row.value)
    } else {
        serde_json::to_value(answer)
    }
}

struct GrantGate {
    read: Vec<PathBuf>,
    write: Vec<PathBuf>,
    scratch: Option<PathBuf>,
}

impl FileGate for GrantGate {
    fn check(&self, access: Access, path: &Path) -> Result<(), String> {
        let covered = |roots: &[PathBuf]| roots.iter().any(|root| path.starts_with(root));
        if self.scratch.as_ref().is_some_and(|p| path.starts_with(p))
            || covered(&self.write)
            || (access == Access::Read && covered(&self.read))
        {
            Ok(())
        } else {
            Err("The extension has no filesystem grant for this path.".into())
        }
    }
}

pub(in super::super) struct AttachmentAccess {
    scope: Scope,
    files: GuestFiles,
    authority: WorkerAuthority,
}

impl AttachmentAccess {
    pub(in super::super) fn new(scope: Scope, policy: &Policy, host: &HostContext) -> Self {
        let gate = GrantGate {
            read: policy.read_only.clone(),
            write: policy.read_write.clone(),
            scratch: scope.scratch.clone(),
        };
        Self {
            scope,
            files: GuestFiles {
                store: host.store.clone(),
                active: host.attachments.clone(),
            },
            authority: WorkerAuthority::new(policy.clone(), Some(Arc::new(gate))),
        }
    }

    pub(super) fn call(
        &self,
        door: Door,
        request: HostRequest,
        payload: Value,
        cancel: &CallbackCancel,
    ) -> Result<HostResult, HostFailure> {
        let call = match door.call(payload).ok_or(HostFailure)? {
            Ok(call) => call,
            Err(error) => return Ok(problem(error.message)),
        };
        let caller = Caller {
            session: self.scope.session.clone(),
            namespace: request.caller,
            call: Some(request.active_block),
        };
        if !self.scope.accepts(&caller) {
            return Err(HostFailure);
        }
        let authority = FileAuthority {
            scope: &self.scope,
            live: &self.authority,
        };
        let native = NativeFiles::new(&authority, &NativeRandom);
        let result = Tools::new(&native, &authority, &NativeRandom)
            .with_attachments(&self.files)
            .call_with_cancel(&caller, Ok(call), [cancel.signal()]);
        match result {
            Ok(answer) => reply(&answer)
                .map(|value| HostResult::Value { value })
                .map_err(|_| HostFailure),
            Err(error) => Ok(problem(error.message)),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn extension_attachment_door_cannot_name_another_owner_or_native_tool() {
        let payload = json!({"filename":"note.txt","base64":"SGk="});
        let Some(Ok(SessionCall::Attach(attach))) = Door::Attach.call(payload) else {
            panic!("the payload is a file");
        };
        assert_eq!(attach.source, Source::Bytes(b"Hi".to_vec()));
        assert_eq!(attach.filename.as_deref(), Some("note.txt"));
        for invalid in [
            json!({"path":"note.txt","base64":"SGk="}),
            json!({"path":"note.txt","session":"other"}),
            json!({"path":"note.txt","scope":"global"}),
            json!({"filename":"note.txt"}),
        ] {
            assert!(Door::Attach.call(invalid).is_none());
        }
        let damaged = Door::Attach.call(json!({"base64":"%"}));
        assert!(matches!(damaged, Some(Err(error)) if error.message.contains("base64")));
        assert!(Door::named("fs.read").is_none());
        let read = Door::Read.call(json!([3, null]));
        assert!(matches!(
            read,
            Some(Ok(SessionCall::ReadAttachment(target))) if target == Target::newest("3")
        ));
        assert!(Door::Get.call(json!(["note.txt", "1"])).is_none());
    }

    #[test]
    fn extension_file_gate_does_not_inherit_the_session_root() {
        let gate = GrantGate {
            read: vec!["/project/allowed".into()],
            write: vec![],
            scratch: Some("/scratch".into()),
        };
        assert!(
            gate.check(Access::Read, Path::new("/project/allowed/note"))
                .is_ok()
        );
        assert!(
            gate.check(Access::Write, Path::new("/project/allowed/note"))
                .is_err()
        );
        assert!(
            gate.check(Access::Read, Path::new("/project/allowed2/note"))
                .is_err()
        );
        assert!(
            gate.check(Access::Read, Path::new("/project/secret"))
                .is_err()
        );
        assert!(
            gate.check(Access::Write, Path::new("/scratch/note"))
                .is_ok()
        );
    }
}
