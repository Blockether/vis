//! The calls that the gateway answers itself: their names, arguments and help.

use super::Bindings;
use serde_json::Value;
use vis_contract::{open::Object, runtime::ToolBinding, services};
use vis_gateway_core::ApiError;

/// A call that the gateway answers itself.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum OwnCall {
    Run,
    Cancel,
    Changed,
    Ask,
    Answer,
    Report,
    Record,
    Publish,
    Read,
    Threads,
    Get,
    Members,
    Goal,
    Fold,
    ListSecrets,
    GetSecret,
    History,
    /// Hidden: `Text.read()` and large replies use it internally.
    HistoryText,
}

/// The declaration of a call.
pub(super) struct OwnTool {
    pub call: OwnCall,
    pub name: &'static str,
    required: &'static [&'static str],
    optional: &'static [&'static str],
    summary: &'static str,
    /// The arguments that take an ID.
    ids: Option<Ids>,
    is_built_in: bool,
}

/// Arguments that take an ID, and the fix for a value of another form.
struct Ids {
    keys: &'static [&'static str],
    form: IdForm,
    fix: &'static str,
}

#[derive(Clone, Copy)]
enum IdForm {
    Text,
    Entry,
}

impl IdForm {
    fn holds(self, value: &Value) -> bool {
        match self {
            Self::Text => value.is_string(),
            Self::Entry => value.as_i64().is_some(),
        }
    }

    const fn label(self) -> &'static str {
        match self {
            Self::Text => "an ID string",
            Self::Entry => "an integer entry ID",
        }
    }
}

/// Every call, in the order of the catalog.
pub(super) const TOOLS: &[OwnTool] = &[
    OwnTool {
        required: &["tasks"],
        ..OwnTool::new(
            OwnCall::Run,
            "council.run",
            "Start children from {\"title\": ..., \"task\": ..., \"role\": \"research|implement|verify\"}. The title is required: one short line that names the work for people. Returns one handle per child. To wait for earlier children, call again in the same turn with {\"title\": \"Summarize the checks\", \"task\": \"Summarize\", \"after\": [kids[0], kids[1]]} in tasks. The child starts when all listed tasks complete. A task that verifies the result of a child always names that child in after, also when it has already ended. Omit after for independent tasks. Pass handles to council.publish as ping.",
        )
    },
    OwnTool {
        required: &["task"],
        ids: Some(Ids {
            keys: &["task"],
            form: IdForm::Text,
            fix: "council.cancel takes a task ID or a session ID string. For a handle, pass the handle's id or use task.operation(handle, \"cancel\")",
        }),
        ..OwnTool::new(
            OwnCall::Cancel,
            "council.cancel",
            "Leader: stop a child by task ID (a18) or session ID.",
        )
    },
    OwnTool {
        optional: &["after"],
        ..OwnTool::new(
            OwnCall::Changed,
            "council.changed",
            "Watch child requests and pings to this session. Pass the batch cursor as after. Returns a watch handle.",
        )
    },
    OwnTool {
        required: &["question"],
        optional: &["reply_timeout"],
        ..OwnTool::new(
            OwnCall::Ask,
            "council.ask",
            "Ask the leader a question and wait for the answer.",
        )
    },
    OwnTool {
        required: &["session_id", "text"],
        ids: Some(Ids {
            keys: &["session_id"],
            form: IdForm::Text,
            fix: "council.answer takes the session ID string of a child; council.members lists them",
        }),
        ..OwnTool::new(
            OwnCall::Answer,
            "council.answer",
            "Answer the open question of a child.",
        )
    },
    OwnTool {
        required: &["text"],
        optional: &["outcome"],
        ..OwnTool::new(
            OwnCall::Report,
            "council.result",
            "Report the result of this child: one line, outcome passed or failed.",
        )
    },
    OwnTool {
        required: &["session_id"],
        ids: Some(Ids {
            keys: &["session_id"],
            form: IdForm::Text,
            fix: "council.record takes the session ID string of a child; council.members lists them",
        }),
        ..OwnTool::new(
            OwnCall::Record,
            "council.record",
            "Read the record of a child: status, result and answer.",
        )
    },
    OwnTool {
        required: &["content"],
        optional: &[
            "space_id",
            "thread_id",
            "title",
            "ping",
            "idempotency_key",
            "reply_required",
            "reply_to",
        ],
        ids: Some(Ids {
            keys: &["thread_id", "reply_to"],
            form: IdForm::Entry,
            fix: "council.publish takes entry IDs as integers, from council.read or council.threads. To reach a session, pass ping=[session_id] or ping=[handle]",
        }),
        ..OwnTool::new(
            OwnCall::Publish,
            "council.publish",
            "Post or reply. Use ping=kids or ping=[kids[0]] with handles from council.run, not tokens. Session IDs also work. For ended children wait on the returned `tasks`.",
        )
    },
    OwnTool {
        optional: &["space_id", "thread_id", "after", "limit"],
        ids: Some(Ids {
            keys: &["thread_id"],
            form: IdForm::Entry,
            fix: "council.read takes the integer thread_id that council.threads returns",
        }),
        ..OwnTool::new(
            OwnCall::Read,
            "council.read",
            "Read the messages of the Space, or of one thread.",
        )
    },
    OwnTool {
        optional: &["space_id", "after", "limit"],
        ..OwnTool::new(
            OwnCall::Threads,
            "council.threads",
            "List the threads of the Space.",
        )
    },
    OwnTool {
        required: &["entry_id"],
        optional: &["space_id"],
        ids: Some(Ids {
            keys: &["entry_id"],
            form: IdForm::Entry,
            fix: "council.get takes the integer entry_id that council.read and council.publish return",
        }),
        ..OwnTool::new(
            OwnCall::Get,
            "council.get",
            "Read one message with its replies.",
        )
    },
    OwnTool {
        optional: &["space_id"],
        ..OwnTool::new(
            OwnCall::Members,
            "council.members",
            "List the active sessions of the Space.",
        )
    },
    OwnTool {
        optional: &["status"],
        ..OwnTool::new(
            OwnCall::Goal,
            "update_goal",
            "Set the active goal to complete or blocked.",
        )
    },
    OwnTool {
        required: &["key"],
        optional: &["gist"],
        is_built_in: true,
        ..OwnTool::new(
            OwnCall::Fold,
            "fold_session",
            "Fold completed work. Pass a gist to keep a short summary.",
        )
    },
    OwnTool::new(
        OwnCall::ListSecrets,
        "secrets.list",
        "List the secrets of this session: name, kind, source, scope and hosts. No value comes back.",
    ),
    OwnTool {
        required: &["name"],
        ..OwnTool::new(
            OwnCall::GetSecret,
            "secrets.get",
            "Read the value of a secret in this block, for a local use. The block's printed output is masked.",
        )
    },
    OwnTool {
        optional: &["session_id", "turn", "from_turn", "to_turn", "search"],
        is_built_in: true,
        ..OwnTool::new(
            OwnCall::History,
            "read_session",
            "Read the history of this session, or of another by UUID or vis_session_id# marker.\n\
         read_session() lists turns with counts, request, answer and error. turn=N, or from_turn\n\
         and to_turn up to 10 turns, adds iterations and blocks; positions start at 1.\n\
         search=\"words\" lists matching lines.\n\
         Long texts are handles: print shows a preview, `await x.read()` gives the whole text.\n\
         A block lists its shells with their output; an iteration lists routing failures.",
        )
    },
    OwnTool {
        required: &["ref"],
        optional: &["from", "session_id"],
        is_built_in: true,
        ..OwnTool::new(
            OwnCall::HistoryText,
            "read_text",
            "Read one part of a read_session text handle.",
        )
    },
];

impl OwnTool {
    const fn new(call: OwnCall, name: &'static str, summary: &'static str) -> Self {
        Self {
            call,
            name,
            required: &[],
            optional: &[],
            summary,
            ids: None,
            is_built_in: false,
        }
    }

    pub(super) fn named(name: &str) -> Option<&'static Self> {
        TOOLS.iter().find(|tool| tool.name == name)
    }

    /// Whether a session with these bindings has the call.
    pub(super) const fn is_bound(&self, bindings: &Bindings) -> bool {
        match self.call {
            OwnCall::Publish
            | OwnCall::Read
            | OwnCall::Threads
            | OwnCall::Get
            | OwnCall::Members => bindings.council,
            OwnCall::Run
            | OwnCall::Cancel
            | OwnCall::Changed
            | OwnCall::Ask
            | OwnCall::Answer
            | OwnCall::Report
            | OwnCall::Record => bindings.subagents,
            OwnCall::Goal => bindings.goal,
            OwnCall::Fold => bindings.fold.is_some(),
            OwnCall::ListSecrets | OwnCall::GetSecret => true,
            OwnCall::History | OwnCall::HistoryText => bindings.history,
        }
    }

    pub(super) fn binding(&self) -> ToolBinding {
        ToolBinding {
            is_built_in: self.is_built_in,
            ..services::binding(self.name, self.required, self.optional, self.summary)
        }
    }

    /// Refuse a handle, a list or a text where an ID belongs.
    pub(super) fn check_ids(&self, args: &Object) -> Result<(), ApiError> {
        let Some(Ids { keys, form, fix }) = &self.ids else {
            return Ok(());
        };
        for key in *keys {
            let Some(value) = args.get(*key).filter(|value| !value.is_null()) else {
                continue;
            };
            if !form.holds(value) {
                return Err(super::refused(format!(
                    "\"{key}\" of {} takes {}, got {}. {fix}",
                    self.name,
                    form.label(),
                    type_words(value)
                )));
            }
        }
        Ok(())
    }
}

/// A value as a fault names it: its type, never the value that a caller wrote.
fn type_words(value: &Value) -> &'static str {
    match value {
        Value::Null => "null",
        Value::Bool(_) => "a boolean",
        Value::Number(n) if n.is_i64() || n.is_u64() => "an integer",
        Value::Number(_) => "a number",
        Value::String(_) => "a string",
        Value::Array(_) => "a list",
        Value::Object(_) => "an object",
    }
}
