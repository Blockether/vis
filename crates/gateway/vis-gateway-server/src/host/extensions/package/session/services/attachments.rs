//! Use the same checked file and attachment ports as the active session block.

use super::{super::HostContext, problem};
use crate::{
    host::extensions::package::gateway_call::given,
    host::runtime::{FileGate, WorkerAuthority},
    server::NativeRandom,
    store::guest_files::GuestFiles,
};
use serde::Deserialize;
use serde_json::{Value, json};
use std::{
    path::{Path, PathBuf},
    sync::Arc,
};
use vis_guest::native::{CallbackCancel, HostFailure, HostRequest};
use vis_guest::{HostArguments, HostResult};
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

    fn arguments(self, payload: Value) -> Option<(&'static str, HostArguments)> {
        let (tool, args) = match self {
            Self::Attach => {
                let options = payload.as_object()?;
                if options.contains_key("path") == options.contains_key("base64")
                    || options.keys().any(|key| {
                        ![
                            "path",
                            "base64",
                            "filename",
                            "media_type",
                            "media_type_hint",
                            "kind",
                            "audience",
                            "label",
                        ]
                        .contains(&key.as_str())
                    })
                {
                    return None;
                }
                ("__vis_attach_page__", vec![payload])
            }
            Self::List => {
                if !payload.is_null() && !payload.is_string() {
                    return None;
                }
                ("list_attachments", vec![payload])
            }
            Self::Get | Self::Read | Self::Show => {
                let [target, version] = payload.as_array()?.as_slice() else {
                    return None;
                };
                let target = if target.is_string() {
                    target.clone()
                } else {
                    json!(target.as_i64()?.to_string())
                };
                if !version.is_null() && version.as_i64().is_none() {
                    return None;
                }
                let tool = match self {
                    Self::Get => "get_attachment",
                    Self::Read => "__vis_read_attachment__",
                    _ => "__vis_reinspect_attachment__",
                };
                (tool, vec![target, version.clone()])
            }
        };
        Some((
            tool,
            HostArguments {
                args,
                kwargs: None,
                tool_args: None,
                call_display: None,
                session: None,
            },
        ))
    }
}

/// The answer of `__vis_attach_page__`: a refusal, or a value that can be null.
#[derive(Deserialize)]
struct AttachReply {
    #[serde(rename = "__vis_file_error__")]
    error: Option<Refusal>,
    #[serde(default, deserialize_with = "given")]
    value: Option<Value>,
}

#[derive(Deserialize)]
struct Refusal {
    message: String,
}

impl AttachReply {
    fn read(reply: Value) -> Option<HostResult> {
        let Self { error, value } = serde_json::from_value(reply).ok()?;
        match error {
            Some(refusal) => Some(problem(refusal.message)),
            None => value.map(|value| HostResult::Value { value }),
        }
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
        let (tool, args) = door.arguments(payload).ok_or(HostFailure)?;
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
            .call_with_cancel(&caller, tool, args, [cancel.signal()]);
        match result {
            Some(HostResult::Value { value }) if matches!(door, Door::Attach) => {
                AttachReply::read(value)
            }
            result => result,
        }
        .ok_or(HostFailure)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn an_attach_answer_can_have_a_text_for_the_runtime_beside_its_value() {
        let read = AttachReply::read;
        for value in [json!({"id":"one"}), Value::Null] {
            let reply = read(json!({"__vis_print__":"Attached.","value":value}));
            assert!(matches!(reply, Some(HostResult::Value { value: read }) if read == value));
        }
        let refused =
            read(json!({"__vis_file_error__":{"kind":"ValueError","message":"No file."}}));
        assert!(matches!(refused, Some(HostResult::Error { error, .. }) if error == "No file."));
        assert!(read(json!({"__vis_print__":null})).is_none());
    }

    #[test]
    fn extension_attachment_door_cannot_name_another_owner_or_native_tool() {
        let payload = json!({"filename":"note.txt","base64":"SGk="});
        let (tool, args) = Door::Attach.arguments(payload.clone()).unwrap();
        assert_eq!(tool, "__vis_attach_page__");
        assert_eq!(args.args, [payload]);
        assert!(args.session.is_none());
        for invalid in [
            json!({"path":"note.txt","base64":"SGk="}),
            json!({"path":"note.txt","session":"other"}),
            json!({"path":"note.txt","scope":"global"}),
        ] {
            assert!(Door::Attach.arguments(invalid).is_none());
        }
        assert!(Door::named("fs.read").is_none());
        assert_eq!(
            Door::Read.arguments(json!([3, null])).unwrap().1.args,
            [json!("3"), Value::Null]
        );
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
