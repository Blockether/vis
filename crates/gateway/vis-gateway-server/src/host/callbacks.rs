//! Move admitted worker calls onto the local gateway loop.

mod history;
pub(in crate::host) mod secrets;
#[cfg(any(target_os = "macos", target_os = "linux", windows, test))]
pub(in crate::host) mod session_peer;
mod tasks;

use serde_json::{Map, Value, json};
use std::{
    cell::RefCell,
    rc::{Rc, Weak},
    sync::Arc,
    time::Duration,
};

#[cfg(any(target_os = "macos", target_os = "linux", windows, test))]
use tokio::{
    sync::{Mutex, mpsc},
    task::JoinSet,
};
use vis_gateway_core::{
    ApiError, Gateway, agents, council, extensions::client::Binding, refs::Ref, store::SettingOwner,
};
#[cfg(test)]
use vis_guest::native::HostFailure;
use vis_guest::{
    HostArguments, HostResult,
    native::{CallbackCancel, HostCalls, HostRequest},
    runtime::ToolBinding,
};

const GOAL: &str = "update_goal";
const PACKAGE_FOLD: &str = "session.fold_session";
const CALLS: &[(&str, &[&str], &str)] = &[
    (
        "council.run",
        &["tasks"],
        "Start children from strings or {\"task\": ..., \"role\": \"research|implement|verify\", \"title\": ...}. Returns one handle per child. To wait for earlier children, call again in the same turn with {\"task\": \"Summarize\", \"after\": [kids[0], kids[1]]} in tasks. The child starts when all listed tasks complete. Omit after for independent tasks. Pass handles to council.publish as ping.",
    ),
    (
        "council.cancel",
        &["task"],
        "Leader: stop a child by task ID (a18) or session ID.",
    ),
    (
        "council.changed",
        &[],
        "Watch child requests and pings to this session. Pass the batch cursor as after. Returns a watch handle.",
    ),
    (
        "council.ask",
        &["question"],
        "Ask the leader a question and wait for the answer.",
    ),
    (
        "council.ask_budget",
        &["iterations", "reason"],
        "Ask the leader for more iterations.",
    ),
    (
        "council.ask_files",
        &["files", "reason"],
        "Ask the leader for access to files.",
    ),
    (
        "council.answer",
        &["session_id", "text"],
        "Answer the open question of a child.",
    ),
    (
        "council.extend",
        &["session_id", "iterations"],
        "Add iterations to the budget of a child.",
    ),
    (
        "council.grant",
        &["session_id", "files"],
        "Grant a child access to files.",
    ),
    (
        "council.deny",
        &["session_id", "reason"],
        "Refuse the open request of a child.",
    ),
    (
        "council.result",
        &["text", "outcome"],
        "Report the result of this child: one line, outcome passed or failed.",
    ),
    (
        "council.record",
        &["session_id"],
        "Read the record of a child: status, result and answer.",
    ),
    (
        "council.publish",
        &["content"],
        "Post or reply. Use ping=kids or ping=[kids[0]] with handles from council.run, not tokens. Session IDs also work. For ended children wait on the returned `tasks`.",
    ),
    (
        "council.read",
        &[],
        "Read the messages of the group, or of one thread.",
    ),
    ("council.threads", &[], "List the threads of the group."),
    (
        "council.get",
        &["entry_id"],
        "Read one message with its replies.",
    ),
    (
        "council.members",
        &[],
        "List the active sessions of the group.",
    ),
];

/// List the secrets of the session. No value comes back.
const LIST_SECRETS: &str = "secrets.list";
/// Read one value, inside the block that asked.
const GET_SECRET: &str = "secrets.get";
const SECRET_CALLS: &[(&str, &[&str], &str)] = &[
    (
        LIST_SECRETS,
        &[],
        "List the secrets of this session: name, kind, source, scope and hosts. No value comes back.",
    ),
    (
        GET_SECRET,
        &["name"],
        "Read the value of a secret in this block, for a local use. The block's printed output is masked.",
    ),
];

/// The secret calls that every runtime binds.
fn secret_call(name: &str) -> bool {
    SECRET_CALLS
        .iter()
        .any(|(call, _, _)| same_binding(name, call))
}

/// The bindings of the secret calls. They are not Council calls, so every session has them.
fn secret_bindings() -> Vec<ToolBinding> {
    let parameter = |name: &str, required: bool| json!({"name":name,"required":required});
    let binding = |tool: &str, parameters: Vec<Value>| ToolBinding {
        tool: tool.into(),
        contract: vis_guest::runtime::Object::from_iter([(
            "parameters".into(),
            Value::Array(parameters),
        )]),
        summary: SECRET_CALLS
            .iter()
            .find(|(call, _, _)| *call == tool)
            .map_or("", |(_, _, summary)| *summary)
            .into(),
        public_contract: None,
    };
    vec![
        binding(LIST_SECRETS, vec![]),
        binding(GET_SECRET, vec![parameter("name", true)]),
    ]
}

fn council_call(name: &str, council: bool, subagents: bool) -> bool {
    match name {
        "council.publish" | "council.read" | "council.threads" | "council.get"
        | "council.members" => council,
        _ => subagents && CALLS.iter().any(|(call, _, _)| *call == name),
    }
}

fn council_options(tool: &str) -> &'static [&'static str] {
    match tool {
        "council.ask" | "council.ask_budget" | "council.ask_files" => &["reply_timeout"],
        "council.result" => &["outcome"],
        "council.changed" => &["after"],
        "council.publish" => &[
            "group_id",
            "thread_id",
            "title",
            "ping",
            "idempotency_key",
            "reply_required",
            "reply_to",
            "files",
        ],
        _ => vis_guest::runtime::services::council_read_options(tool).unwrap_or_default(),
    }
}

pub(super) fn same_binding(left: &str, right: &str) -> bool {
    fn flat(value: &str) -> impl Iterator<Item = u8> + '_ {
        value.bytes().map(|byte| match byte {
            b'/' | b'.' | b'-' => b'_',
            byte => byte,
        })
    }
    flat(left).eq(flat(right))
}

pub(super) fn reserved(name: &str) -> bool {
    [
        GOAL,
        history::TOOL,
        history::TEXT_TOOL,
        PACKAGE_FOLD,
        vis_guest::native::SESSION_ASK_FORM,
    ]
    .iter()
    .chain(SECRET_CALLS.iter().map(|(call, _, _)| call))
    .chain(CALLS.iter().map(|(call, _, _)| call))
    .any(|call| same_binding(name, call))
        || name.starts_with("session.")
        || name.starts_with("session/")
}

#[derive(Default)]
pub(super) struct Bindings {
    pub history: bool,
    pub manual_history: Option<crate::store::guest_files::Active>,
    pub council: bool,
    pub subagents: bool,
    pub goal: bool,
    pub task_door: bool,
    pub fold: Option<FoldBinding>,
    pub mcp: Option<Vec<SettingOwner>>,
    /// One native binding per MCP tool the model may see, as `server.tool`.
    pub mcp_tools: Vec<McpTool>,
    /// The MCP roots of the session, each `{"uri","name"}`.
    pub mcp_roots: Vec<Value>,
    /// The model of the turn, for an MCP sampling request.
    pub mcp_sampling: Option<Rc<super::mcp::SamplingModel>>,
    pub installed: Option<Rc<super::extensions::Installed>>,
    pub handles: Rc<TaskHandles>,
    client: Option<Binding>,
    tools: Vec<ToolBinding>,
}

pub(super) use tasks::Handles as TaskHandles;

/// What an MCP binding calls.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(in crate::host) enum McpKind {
    /// `tools/call`.
    Tool,
    /// `prompts/get`.
    Prompt,
}

/// An MCP tool or prompt bound as a native call.
#[derive(Clone, Debug)]
pub(in crate::host) struct McpTool {
    /// The binding name, `server.tool` or `server.prompts.name`.
    pub id: String,
    /// The canonical MCP server name.
    pub server: String,
    /// The exact MCP tool or prompt name.
    pub tool: String,
    pub kind: McpKind,
    /// `{"name","kind","required"}` rows from the input schema.
    pub params: Vec<Value>,
    /// The first doc line.
    pub summary: String,
    /// The rest of the doc.
    pub detail: String,
    /// The keyword parameter that holds arguments without a parameter of their own.
    pub rest: Option<String>,
}

impl McpTool {
    fn declaration(&self) -> ToolBinding {
        ToolBinding {
            tool: self.id.clone(),
            contract: vis_guest::runtime::Object::from_iter([(
                "parameters".into(),
                Value::Array(self.params.clone()),
            )]),
            summary: format!("{}\n\n{}", self.summary, self.detail),
            public_contract: None,
        }
    }

    /// The MCP arguments of one call. Keywords in `rest` join the named ones.
    fn arguments(&self, args: HostArguments) -> Result<Value, ApiError> {
        let invalid = || {
            ApiError::new(
                400,
                "invalid-arguments",
                format!("Pass {} its MCP arguments by name.", self.id),
            )
        };
        if !args.args.is_empty() {
            return Err(invalid());
        }
        let mut named = args.kwargs.unwrap_or_default();
        if let Some(rest) = &self.rest
            && let Some(extra) = named.remove(rest)
        {
            let Value::Object(extra) = extra else {
                return Err(invalid());
            };
            for (key, value) in extra {
                if named.insert(key, value).is_some() {
                    return Err(invalid());
                }
            }
        }
        // Omitted keys stay absent. An explicit null can clear a remote field.
        Ok(Value::Object(named))
    }
}

pub(super) struct FoldBinding {
    pub store: crate::store::NativeStore,
    pub active: crate::store::guest_files::Active,
    pub audit: Rc<crate::turns::FoldAudit>,
    pub ledger: Rc<vis_engine::fold::Ledger>,
    pub block: Rc<crate::store::folds::BlockFolds>,
}

impl Bindings {
    pub fn from_client(gw: &Gateway, sid: &str) -> Self {
        let registry = &gw.services().client_extensions;
        let mut tools = Vec::new();
        for declaration in registry.declarations(sid) {
            for symbol in declaration["symbols"].as_array().into_iter().flatten() {
                let Some(tool) = symbol["name"].as_str() else {
                    continue;
                };
                tools.push(ToolBinding {
                    tool: tool.into(),
                    contract: symbol["contract"].as_object().cloned().unwrap_or_default(),
                    summary: symbol["doc"].as_str().unwrap_or_default().into(),
                    public_contract: None,
                });
            }
        }
        let client = registry.binding(sid);
        Self {
            client,
            tools,
            ..Self::default()
        }
    }

    /// The exact tool IDs bound in the session and admitted on its return path.
    fn extension_tools(&self) -> impl Iterator<Item = ToolBinding> + '_ {
        self.tools.iter().cloned().chain(
            self.installed
                .iter()
                .flat_map(|ext| ext.declarations())
                .filter(|row| {
                    !self
                        .tools
                        .iter()
                        .any(|client| same_binding(&client.tool, &row.tool))
                }),
        )
    }

    /// The installed exports are immutable for the life of this scope.
    /// Client and MCP tools can change independently of it.
    pub(super) fn fixed_exports(&self) -> Option<&Rc<super::extensions::Installed>> {
        if !self.tools.is_empty() || !self.mcp_tools.is_empty() {
            return None;
        }
        self.installed.as_ref()
    }

    pub fn declarations(&self) -> Vec<ToolBinding> {
        CALLS
            .iter()
            .filter(|(name, _, _)| council_call(name, self.council, self.subagents))
            .map(|(name, fields, summary)| (*name, *fields, *summary))
            .chain(self.goal.then_some((
                GOAL,
                &["status"][..],
                "Set the active goal to complete or blocked.",
            )))
            .chain(self.fold.is_some().then_some((
                PACKAGE_FOLD,
                &["key"][..],
                "Fold completed work. Pass a gist to keep a short summary.",
            )))
            .map(|(name, fields, summary)| {
                let parameters = Value::Array(
                    fields
                        .iter()
                        .filter(|field| !matches!(**field, "outcome"))
                        .map(|field| (*field, name != GOAL))
                        .chain(council_options(name).iter().map(|field| (*field, false)))
                        .map(|(field, required)| json!({"name":field,"required":required}))
                        .collect(),
                );
                let mut contract =
                    vis_guest::runtime::Object::from_iter([("parameters".into(), parameters)]);
                if name == PACKAGE_FOLD
                    && let Some(fields) = contract["parameters"].as_array_mut()
                {
                    fields.push(json!({"name":"gist","required":false}));
                }
                ToolBinding {
                    tool: name.into(),
                    contract,
                    summary: summary.into(),
                    public_contract: None,
                }
            })
            .chain(secret_bindings())
            .chain(self.history.then(history::binding))
            .chain(self.history.then(history::text_binding))
            .chain(self.extension_tools())
            .chain(self.mcp_tools.iter().map(McpTool::declaration))
            .collect()
    }
}

pub(super) async fn cancelled(cancel: &CallbackCancel) {
    while !cancel.is_cancelled() {
        tokio::time::sleep(Duration::from_millis(25)).await;
    }
}

/// The id of a Council Task handle: a subagent task `a2` or a watch `w1`.
fn task(id: &Value) -> Option<&str> {
    let id = id.as_str()?;
    matches!(Ref::parse(id)?, Ref::Agent(_) | Ref::Watch(_)).then_some(id)
}

fn arguments(name: &str, args: HostArguments) -> Result<Value, ApiError> {
    let positions = CALLS
        .iter()
        .chain(SECRET_CALLS)
        .find(|(call, _, _)| *call == name)
        .map_or(&[][..], |(_, keys, _)| *keys);
    if args.args.len() > positions.len() {
        let takes = if positions.is_empty() {
            "no positional arguments".to_owned()
        } else {
            format!(
                "at most {} positional arguments ({})",
                positions.len(),
                positions.join(", ")
            )
        };
        return Err(refused(format!(
            "{name} takes {takes}, got {}",
            args.args.len()
        )));
    }
    let mut fields = args.kwargs.unwrap_or_default();
    for (key, value) in positions.iter().zip(args.args) {
        if fields.insert((*key).into(), value).is_some() {
            return Err(refused(format!(
                "{name} received \"{key}\" twice, by position and by name. Pass it once"
            )));
        }
    }
    ids(name, &fields)?;
    Ok(Value::Object(fields))
}

fn refused(problem: impl std::fmt::Display) -> ApiError {
    ApiError::new(
        400,
        "invalid-request",
        format!("Invalid arguments: {problem}."),
    )
}

/// Council calls that read an ID, with the form they take and the fix for another form.
const COUNCIL_IDS: &[(&str, &[&str], &str, &str)] = &[
    (
        "council.cancel",
        &["task"],
        "text",
        "council.cancel takes a task ID or a session ID string. For a handle, pass the handle's id or use task.operation(handle, \"cancel\")",
    ),
    (
        "council.record",
        &["session_id"],
        "text",
        "council.record takes the session ID string of a child; council.members lists them",
    ),
    (
        "council.answer",
        &["session_id"],
        "text",
        "council.answer takes the session ID string of a child; council.members lists them",
    ),
    (
        "council.extend",
        &["session_id"],
        "text",
        "council.extend takes the session ID string of a child; council.members lists them",
    ),
    (
        "council.grant",
        &["session_id"],
        "text",
        "council.grant takes the session ID string of a child; council.members lists them",
    ),
    (
        "council.deny",
        &["session_id"],
        "text",
        "council.deny takes the session ID string of a child; council.members lists them",
    ),
    (
        "council.publish",
        &["thread_id", "reply_to"],
        "entry",
        "council.publish takes entry IDs as integers, from council.read or council.threads. To reach a session, pass ping=[session_id] or ping=[handle]",
    ),
    (
        "council.get",
        &["entry_id"],
        "entry",
        "council.get takes the integer entry_id that council.read and council.publish return",
    ),
    (
        "council.read",
        &["thread_id"],
        "entry",
        "council.read takes the integer thread_id that council.threads returns",
    ),
];

/// The ID arguments of `name`: a handle dict, a list or a string where an ID belongs.
fn ids(name: &str, fields: &Map<String, Value>) -> Result<(), ApiError> {
    let Some((_, keys, form, fix)) = COUNCIL_IDS.iter().find(|(call, _, _, _)| *call == name)
    else {
        return Ok(());
    };
    for key in *keys {
        let Some(value) = fields.get(*key).filter(|value| !value.is_null()) else {
            continue;
        };
        let held = match *form {
            "text" => value.is_string(),
            _ => value.as_i64().is_some(),
        };
        if !held {
            let expected = if *form == "text" {
                "an ID string"
            } else {
                "an integer entry ID"
            };
            return Err(refused(format!(
                "\"{key}\" of {name} takes {expected}, got {}. {fix}",
                json_type(value)
            )));
        }
    }
    Ok(())
}

/// A value as a fault names it: its type, never the value that a caller wrote.
fn json_type(value: &Value) -> &'static str {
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

struct Dispatch {
    gw: Weak<Gateway>,
    sid: String,
    activation: String,
    bindings: Bindings,
    // Serialize admission and scope checks for fold calls.
    fold: Mutex<()>,
}

struct Control<'a> {
    cancel: &'a CallbackCancel,
    waiting: &'a dyn Fn(bool),
    fold_span: Option<std::ops::Range<usize>>,
}

fn fold_failed() -> ApiError {
    ApiError::new(
        500,
        "vis/fold-checkpoint-rejected",
        "Cannot save the fold checkpoint.",
    )
}

fn fold_refusal(error: vis_engine::fold::FoldError) -> ApiError {
    let mut reply = ApiError::new(409, error.code, error.message);
    if let Some(key) = error.suggested_key {
        reply = reply.extra("suggested_key", key);
    }
    reply
}

async fn dispatch(
    gw: &Rc<Gateway>,
    sid: &str,
    activation: &str,
    name: &str,
    args: HostArguments,
    bindings: &Bindings,
    control: Control<'_>,
) -> Result<Value, ApiError> {
    if name == history::TOOL && bindings.history {
        return history::read(gw, sid, activation, bindings.manual_history.as_ref(), args).await;
    }
    if name == history::TEXT_TOOL && bindings.history {
        let manual = bindings.manual_history.as_ref();
        return history::read_text(gw, sid, activation, manual, args).await;
    }
    if name == PACKAGE_FOLD
        && let Some(binding) = &bindings.fold
    {
        let invocation = binding.active.form(sid);
        let guard = crate::store::folds::publication(&binding.ledger).await;
        let (run, iteration, _) = invocation
            .filter(|owner| binding.active.form(sid).as_ref() == Some(owner))
            .filter(|(run, _, _)| {
                !control.cancel.is_cancelled()
                    && run.turn_id == activation
                    && gw.services().turns.active_activation(sid, activation)
            })
            .ok_or_else(|| {
                ApiError::new(
                    409,
                    "inactive-session",
                    "Folding requires an active session block.",
                )
            })?;
        let mut args = args;
        let mut fields = args.kwargs.take().unwrap_or_default();
        let invalid = || {
            ApiError::new(
                400,
                "vis/fold-session-key",
                "fold_session takes a key and an optional gist.",
            )
        };
        if args.args.len() > 2
            || fields
                .keys()
                .any(|key| !matches!(key.as_str(), "key" | "gist"))
        {
            return Err(invalid());
        }
        for (key, value) in ["key", "gist"].into_iter().zip(args.args) {
            if fields.insert(key.into(), value).is_some() {
                return Err(invalid());
            }
        }
        let key = fields.remove("key").ok_or_else(invalid)?;
        let store = binding.store.clone();
        let gist = fields.remove("gist");
        let audit = binding.audit.clone();
        let before = binding.ledger.snapshot();
        return guard
            .publish(Some(binding.block.issued(control.fold_span)), async move {
                store
                    .fold_session(run, iteration, key, gist)
                    .await
                    .map_err(|_| fold_failed())?
                    .map(|(mut receipt, after)| {
                        audit.manual(&before, &after, &mut receipt);
                        (receipt, after)
                    })
                    .map_err(|error| {
                        audit.rejected(&before);
                        fold_refusal(error)
                    })
            })
            .await
            .map_err(|_| fold_failed())?
            .map(Value::String);
    }
    if name == GOAL && bindings.goal {
        let kwargs = args.kwargs.unwrap_or_default();
        let status = match args.args.as_slice() {
            [status] if kwargs.is_empty() => status.as_str(),
            [] if kwargs.len() == 1 => kwargs.get("status").and_then(Value::as_str),
            _ => None,
        }
        .ok_or_else(|| {
            ApiError::new(
                400,
                "invalid-request",
                "update_goal requires status exactly once, as a positional or keyword argument.",
            )
        })?;
        return gw
            .services()
            .turns
            .update_goal(sid.into(), activation.into(), status.into())
            .await;
    }
    if secret_call(name) {
        return secrets::call(gw, sid, activation, name, arguments(name, args)?).await;
    }
    let mcp = bindings.mcp_tools.iter().find(|tool| tool.id == name);
    let client = bindings.tools.iter().any(|tool| tool.tool == name);
    let extension = bindings.installed.as_ref().filter(|ext| ext.contains(name));
    if mcp.is_some() || client || extension.is_some() {
        if !gw.services().turns.active_activation(sid, activation) {
            return Err(ApiError::new(
                409,
                "inactive-session",
                "This callback requires the active session.",
            ));
        }
        if let Some(tool) = mcp {
            let owners = bindings.mcp.as_deref().ok_or_else(|| {
                ApiError::new(403, "mcp/forbidden", "MCP is not bound in the session.")
            })?;
            let arguments = tool.arguments(args)?;
            if tool.kind == McpKind::Prompt {
                return super::mcp::prompt_call(&gw.services().mcp, owners, tool, arguments).await;
            }
            let context = super::mcp::FormContext {
                gateway: Rc::downgrade(gw),
                sid,
                activation,
                cancel: control.cancel,
                roots: &bindings.mcp_roots,
                model: bindings.mcp_sampling.as_deref(),
            };
            return super::mcp::tool_call(&gw.services().mcp, owners, tool, arguments, context)
                .await;
        }
        if !client && let Some(extension) = extension {
            return extension.call(name, args).await;
        }
        return super::extensions::call(gw, bindings.client.as_ref(), name, args).await;
    }
    let mut args = arguments(name, args)?;
    if name == "council.run" && bindings.task_door {
        bindings.handles.resolve_specs(&mut args)?;
    }
    if name == "council.publish" {
        bindings.handles.resolve_children(&mut args, "ping")?;
        let inactive = || {
            ApiError::new(
                409,
                "inactive-session",
                "Council requires an active session block.",
            )
        };
        let (form, tool_call) = bindings
            .fold
            .as_ref()
            .and_then(|binding| binding.active.council_coordinates(sid, activation))
            .ok_or_else(inactive)?;
        let mut source = gw
            .services()
            .turns
            .council_source(sid, activation)
            .ok_or_else(inactive)?;
        let operation = gw.ports().random.uuid().ok_or_else(|| {
            ApiError::new(
                500,
                "internal-error",
                "Cannot allocate a Council operation id.",
            )
        })?;
        source["scope"]["next_form"] = form.into();
        source["tool_call_id"] = tool_call.into();
        source["operation_id"] = operation.into();
        let mut entry = council::publish_from_host(
            gw,
            sid,
            activation,
            args.as_object().cloned().unwrap_or_default(),
            source,
        )
        .await?;
        if bindings.task_door
            && let Some(tasks) = entry.get_mut("tasks").and_then(Value::as_array_mut)
        {
            for row in tasks {
                *row = owned(gw, bindings, child_task(row)?)?;
            }
        }
        return Ok(entry);
    }
    let response =
        agents::host_call_observed(gw, sid, activation, name, args, control.waiting).await?;
    match name {
        "council.run" => response
            .as_array()
            .into_iter()
            .flatten()
            .map(|row| owned(gw, bindings, child_task(row)?))
            .collect::<Result<_, _>>()
            .map(Value::Array),
        "council.changed" => owned(gw, bindings, response),
        _ => Ok(response),
    }
}

/// The handle row of one child attempt, from a run or publish result.
fn child_task(row: &Value) -> Result<Value, ApiError> {
    let failed = || ApiError::new(500, "tool-failed", "A Council result has no task id.");
    let id = row["id"].as_str().ok_or_else(failed)?;
    let handle = json!({"id":id,"kind":"subagent","name":format!("{id} council.run()"),
        "child_id":row["id"],"child_session_id":row["session_id"]});
    Ok(handle)
}

/// Register a Task with this guest and return its `{id, token}` handle.
fn owned(gw: &Gateway, bindings: &Bindings, row: Value) -> Result<Value, ApiError> {
    if !bindings.task_door {
        return Err(ApiError::new(
            403,
            "permission-denied",
            "Council Tasks need subagents in this session.",
        ));
    }
    let row = bindings.handles.issue(gw, row)?;
    Ok(json!({"id":row.get("id"),"token":row.get("restore_key")}))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn fold_conflict_includes_only_an_available_suggestion() {
        for suggested_key in [None, Some("t1/i2".to_owned())] {
            let reply = fold_refusal(vis_engine::fold::FoldError {
                code: "vis/fold-invalid-scope",
                message: "Invalid step".into(),
                suggested_key: suggested_key.clone(),
            });
            assert_eq!(reply.status, 409);
            let error = &reply.envelope()["error"];
            assert_eq!(error["type"], "vis/fold-invalid-scope");
            assert_eq!(error["message"], "Invalid step");
            assert_eq!(
                error.get("suggested_key"),
                suggested_key.map(Value::String).as_ref()
            );
        }
    }

    #[tokio::test]
    async fn cancelled_fold_waiter_still_publishes_before_the_next_revision() {
        tokio::task::LocalSet::new()
            .run_until(async {
                use crate::store::folds::publication;
                let ledger = Rc::new(vis_engine::fold::Ledger::default());
                let block = Rc::new(crate::store::folds::BlockFolds::default());
                let intent = |gist: &str| vis_engine::fold::Intent {
                    compaction: None,
                    issued_turn: 2,
                    issued_iteration: Some(1),
                    turns: [1].into(),
                    scopes: Default::default(),
                    gist: Some(gist.into()),
                };
                let snapshot = move |revision, gist: &str| {
                    vis_engine::fold::FoldSnapshot::new(revision, vec![intent(gist)])
                };
                let (queued, started) = tokio::sync::oneshot::channel();
                let (commit, saved) = tokio::sync::oneshot::channel();
                let waiter = publication(&ledger).await.publish(
                    Some(block.issued(Some(1..4))),
                    async move {
                        queued.send(()).unwrap();
                        saved.await.unwrap()
                    },
                );
                // Cancel before the detached save even runs. Settlement must wait.
                drop(waiter);
                started.await.unwrap();
                let mut settle = Box::pin(publication(&ledger));
                tokio::select! {
                    biased;
                    _ = &mut settle => panic!("settled before the callback committed"),
                    () = std::future::ready(()) => {}
                }
                commit
                    .send(Ok::<_, ApiError>(("first".into(), snapshot(1, "one"))))
                    .unwrap();
                let guard = settle.await;
                assert_eq!(ledger.revision(), 1);
                assert_eq!(*ledger.borrow(), vec![intent("one")]);
                assert_eq!(block.take(), (1, Some(1..4)));

                // A cancelled rescue must publish before the next callback too.
                let (commit, saved) = tokio::sync::oneshot::channel();
                let (queued, started) = tokio::sync::oneshot::channel();
                let rescue = guard.publish(None, async move {
                    queued.send(()).unwrap();
                    saved.await.unwrap()
                });
                started.await.unwrap();
                commit
                    .send(Ok::<_, ApiError>(("rescue".into(), snapshot(2, "two"))))
                    .unwrap();
                drop(rescue);
                let guard = publication(&ledger).await;
                assert_eq!(ledger.revision(), 2);
                assert_eq!(*ledger.borrow(), vec![intent("two")]);
                assert_eq!(block.count.get(), 0);

                guard
                    .publish(Some(block.issued(Some(1..4))), async move {
                        Ok::<_, ApiError>(("second".into(), snapshot(3, "three")))
                    })
                    .await
                    .unwrap()
                    .unwrap();
                assert_eq!(ledger.revision(), 3);
                assert_eq!(*ledger.borrow(), vec![intent("three")]);
                assert_eq!(block.count.get(), 1);

                let reply = publication(&ledger)
                    .await
                    .publish(Some(block.issued(Some(7..10))), async {
                        Ok::<_, ApiError>(("nothing to fold".into(), Default::default()))
                    })
                    .await
                    .unwrap()
                    .unwrap();
                assert_eq!(reply, "nothing to fold");
                assert_eq!(ledger.revision(), 3);
                assert_eq!(*ledger.borrow(), vec![intent("three")]);
                assert_eq!(block.count.get(), 1);

                let guard = publication(&ledger).await;
                let failed = guard.publish(Some(block.issued(Some(7..10))), async {
                    Err(fold_failed())
                });
                assert!(failed.await.unwrap().is_err());
                assert_eq!(ledger.revision(), 3);
                assert_eq!(block.count.get(), 1);

                assert_eq!(block.take(), (1, Some(1..4)));
                block.count.set(u64::MAX);
                publication(&ledger)
                    .await
                    .publish(Some(block.issued(Some(7..10))), async move {
                        Ok::<_, ApiError>(("last".into(), snapshot(4, "four")))
                    })
                    .await
                    .unwrap()
                    .unwrap();
                assert_eq!(ledger.revision(), 4);
                assert_eq!(*ledger.borrow(), vec![intent("four")]);
                assert_eq!(block.take(), (u64::MAX, None));
            })
            .await;
    }

    #[test]
    fn client_and_mcp_tools_bypass_fixed_exports() {
        let mut bindings = Bindings {
            installed: Some(Rc::default()),
            ..Bindings::default()
        };
        assert!(bindings.fixed_exports().is_some());
        bindings.tools.push(history::binding());
        assert!(bindings.fixed_exports().is_none());
        bindings.tools.clear();
        bindings.mcp_tools.push(McpTool {
            id: "fixture.echo".into(),
            server: "fixture".into(),
            tool: "echo".into(),
            kind: McpKind::Tool,
            params: vec![],
            summary: String::new(),
            detail: String::new(),
            rest: None,
        });
        assert!(bindings.fixed_exports().is_none());
    }

    #[test]
    fn mcp_keeps_explicit_nulls_in_named_and_extra_arguments() {
        let tool = McpTool {
            id: "fixture.update".into(),
            server: "fixture".into(),
            tool: "update".into(),
            kind: McpKind::Tool,
            params: vec![json!({"name":"owner","required":true})],
            summary: String::new(),
            detail: String::new(),
            rest: Some("extra".into()),
        };
        let args = HostArguments {
            args: vec![],
            kwargs: json!({"owner":null,"extra":{"assignee":null}})
                .as_object()
                .cloned(),
            session: None,
            tool_args: None,
            call_display: None,
        };
        assert_eq!(
            tool.arguments(args).unwrap(),
            json!({"owner":null,"assignee":null})
        );
    }

    fn message(error: ApiError) -> String {
        let envelope = error.envelope();
        envelope["error"]["message"]
            .as_str()
            .unwrap_or_default()
            .into()
    }

    fn call(name: &str, args: Value) -> Result<Value, ApiError> {
        arguments(
            name,
            HostArguments {
                args: vec![],
                kwargs: args.as_object().cloned(),
                session: None,
                tool_args: None,
                call_display: None,
            },
        )
    }

    #[test]
    fn a_handle_passed_as_a_council_id_names_the_id_it_takes() {
        let text = message(
            call(
                "council.cancel",
                json!({"task": {"id": "a1", "token": "t"}}),
            )
            .unwrap_err(),
        );
        assert!(
            text.contains("\"task\"") && text.contains("an ID string"),
            "{text}"
        );
        assert!(
            text.contains("a handle") && text.contains("task.operation"),
            "{text}"
        );
    }

    #[test]
    fn a_session_id_passed_as_a_thread_names_the_integer_entry_id() {
        let text = message(
            call(
                "council.publish",
                json!({"content": "reply", "thread_id": "child-session"}),
            )
            .unwrap_err(),
        );
        assert!(
            text.contains("\"thread_id\"") && text.contains("got a string"),
            "{text}"
        );
        assert!(text.contains("ping=[session_id]"), "{text}");
        let text = message(call("council.get", json!({"entry_id": "t12/i3"})).unwrap_err());
        assert!(
            text.contains("\"entry_id\"") && text.contains("an integer entry ID"),
            "{text}"
        );
    }

    #[test]
    fn an_id_of_the_right_form_passes_the_gateway() {
        assert!(
            call("council.cancel", json!({"task": "a18"})).is_ok(),
            "a task ID is text"
        );
        assert!(call("council.publish", json!({"content": "x", "thread_id": 12})).is_ok());
        assert!(call("council.publish", json!({"content": "x", "reply_to": null})).is_ok());
        assert!(call("council.get", json!({"entry_id": 7})).is_ok());
        assert!(call("council.read", json!({"after": "cursor:owner:3"})).is_ok());
    }

    #[test]
    fn too_many_positional_arguments_name_the_keys() {
        let text = message(
            arguments(
                "council.get",
                HostArguments {
                    args: vec![json!(1), json!(2)],
                    kwargs: None,
                    session: None,
                    tool_args: None,
                    call_display: None,
                },
            )
            .unwrap_err(),
        );
        assert!(
            text.contains("council.get takes at most 1 positional"),
            "{text}"
        );
        assert!(text.contains("entry_id"), "{text}");
    }

    #[test]
    fn a_positional_and_named_argument_name_the_doubled_key() {
        let text = message(
            arguments(
                "council.record",
                HostArguments {
                    args: vec![json!("child")],
                    kwargs: Some(Map::from_iter([("session_id".into(), json!("child"))])),
                    session: None,
                    tool_args: None,
                    call_display: None,
                },
            )
            .unwrap_err(),
        );
        assert!(text.contains("\"session_id\" twice"), "{text}");
    }

    #[test]
    fn child_tasks_become_owned_handles() {
        use vis_gateway_core::{
            Config, Ports,
            ports::Readiness,
            services::Services,
            testing::{CountedIds, InlineSpawner, ManualClock},
        };
        let gw = Gateway::with_services(
            Config::default(),
            Ports {
                clock: Rc::new(ManualClock::default()),
                random: Rc::new(CountedIds::default()),
                spawner: Rc::new(InlineSpawner),
            },
            Readiness::Ready,
            Services::default(),
        );
        let row = json!({"id":"a2","session_id":"child"});
        let denied = Bindings::default();
        assert!(owned(&gw, &denied, child_task(&row).unwrap()).is_err());
        let bindings = Bindings {
            task_door: true,
            ..Default::default()
        };
        let handle = owned(&gw, &bindings, child_task(&row).unwrap()).unwrap();
        assert_eq!(handle["id"], "a2");
        assert_eq!(handle.as_object().unwrap().len(), 2, "{handle}");
        let saved = bindings.handles.resolve(&handle).unwrap();
        assert_eq!(saved["child_session_id"], "child");
        let mut forged = handle;
        forged["token"] = "forged".into();
        assert!(bindings.handles.resolve(&forged).is_none());
    }

    #[test]
    fn package_exports_the_owned_council_task_door() {
        let requested = ["council.run", "council.cancel", "council.changed"];
        let bindings = Bindings {
            council: true,
            subagents: true,
            ..Default::default()
        };
        let package = bindings.declarations();
        let run = package
            .iter()
            .find(|row| row.tool == "council.run")
            .unwrap();
        assert!(run.summary.contains("\"after\""));
        assert!(
            run.summary.contains("\"task\"") && run.summary.contains("research|implement|verify")
        );
        assert!(
            package
                .iter()
                .all(|row| row.summary != "Council session service.")
        );
        assert!(
            requested
                .iter()
                .all(|tool| package.iter().any(|row| row.tool == *tool))
        );
        let denied = Bindings {
            council: true,
            ..Default::default()
        }
        .declarations();
        assert!(
            requested
                .iter()
                .all(|tool| !denied.iter().any(|row| row.tool == *tool))
        );
    }
}
