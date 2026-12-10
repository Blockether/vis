//! Move admitted worker calls onto the local gateway loop.

mod history;
#[expect(dead_code, reason = "native session activation is gated until phase 2")]
pub(in crate::host) mod session_peer;
mod tasks;

use serde_json::{Value, json};
use std::{
    cell::RefCell,
    rc::{Rc, Weak},
    sync::Arc,
    time::Duration,
};
use tokio::{
    sync::{Mutex, mpsc, oneshot},
    task::JoinSet,
};
use vis_core::{
    ApiError, Gateway, agents, council, extensions::client::Binding, store::SettingOwner,
};
use vis_guest::native::{CallbackCancel, HostCalls, HostFailure, HostRequest};
use vis_guest::runtime::{MAX_PENDING_HOST_CALLS, ToolBinding};
use vis_guest::{HostArguments, HostResult};

const TASK: &str = "council:";
const GOAL: &str = "update_goal";
const PACKAGE_FOLD: &str = "session.fold_session";
const CALLS: &[(&str, &[&str], &str)] = &[
    (
        "council.run",
        &["tasks"],
        "Start child tasks. tasks: a list of strings or {\"task\": ..., \"role\": \"research|implement|verify\", \"title\": ...}. Returns one Task per child; await it for the answer.",
    ),
    (
        "council.cancel",
        &["task"],
        "Stop one child by task ID (such as a18) or session ID. Only its leader can cancel it. A Task handle is not needed.",
    ),
    (
        "council.changed",
        &[],
        "Watch for child questions and requests. Returns a Task; pass the batch cursor as after.",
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
        "Publish a message or reply in a Council thread.",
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

fn council_call(name: &str, council: bool, subagents: bool) -> bool {
    match name {
        "council.publish" | "council.read" | "council.threads" | "council.get"
        | "council.members" => council,
        _ => subagents && CALLS.iter().any(|(call, _, _)| *call == name),
    }
}

const PACKAGE_MCP_CALL: &str = "session.mcp_call";

fn council_options(tool: &str) -> &'static [&'static str] {
    match tool {
        "council.ask" | "council.ask_budget" | "council.ask_files" => &["reply_timeout_s"],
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
        PACKAGE_FOLD,
        PACKAGE_MCP_CALL,
        vis_guest::native::SESSION_ASK_FORM,
    ]
    .iter()
    .chain(CALLS.iter().map(|(call, _, _)| call))
    .any(|call| same_binding(name, call))
        || name.starts_with("session.")
        || name.starts_with("session/")
        || name.starts_with("_task_")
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
    /// The MCP roots of the session, each `{"uri","name"}`.
    pub mcp_roots: Vec<Value>,
    /// The model of the turn, for an MCP sampling request.
    pub mcp_sampling: Option<Rc<super::mcp::SamplingModel>>,
    pub installed: Option<Rc<super::extensions::Installed>>,
    pub handles: Rc<TaskHandles>,
    pub ticker: Option<TaskTicker>,
    client: Option<Binding>,
    tools: Vec<ToolBinding>,
}

pub(super) use tasks::{Handles as TaskHandles, Ticker as TaskTicker};

pub(super) struct FoldBinding {
    pub store: crate::store::NativeStore,
    pub active: crate::store::guest_files::Active,
    pub ledger: Rc<RefCell<Vec<vis_engine::fold::Intent>>>,
    /// Folds that blocks completed since the session tool last read this count.
    pub count: Rc<std::cell::Cell<u64>>,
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

    #[cfg_attr(
        not(test),
        expect(dead_code, reason = "native session activation is gated until phase 2")
    )]
    pub(crate) fn session_declarations(&self) -> Vec<ToolBinding> {
        self.declarations()
            .into_iter()
            .filter(|row| row.tool != tasks::DOOR)
            .collect()
    }

    pub fn declarations(&self) -> Vec<ToolBinding> {
        CALLS
            .iter()
            .filter(|(name, _, _)| council_call(name, self.council, self.subagents))
            .map(|(name, fields, summary)| (*name, *fields, *summary))
            .chain(self.subagents.then_some((
                tasks::DOOR,
                &["operation", "requests"][..],
                "Operate on owned Council Tasks.",
            )))
            .chain(self.mcp.is_some().then_some((
                PACKAGE_MCP_CALL,
                &["server"][..],
                "Call an admitted MCP server.",
            )))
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
                if name == PACKAGE_MCP_CALL
                    && let Some(fields) = contract["parameters"].as_array_mut()
                {
                    fields.extend(
                        ["tool", "arguments", "exact"]
                            .map(|key| json!({"name":key,"required":false})),
                    );
                }
                ToolBinding {
                    tool: name.into(),
                    contract,
                    summary: summary.into(),
                    public_contract: None,
                }
            })
            .chain(self.history.then(history::binding))
            .chain(self.extension_tools())
            .collect()
    }
}

struct Call {
    name: String,
    args: HostArguments,
    cancel: CallbackCancel,
    answer: oneshot::Sender<HostResult>,
}

struct Bridge {
    calls: mpsc::Sender<Call>,
    history: bool,
    council: bool,
    subagents: bool,
    mcp: bool,
    task_door: bool,
    client_tools: Vec<String>,
    goal: bool,
    fold: bool,
}

impl HostCalls for Bridge {
    fn parks_session_eval(&self, request: &HostRequest) -> bool {
        let name = request.tool.as_str();
        super::input::claims(name)
            || (self.subagents
                && (matches!(
                    name,
                    "council.ask" | "council.ask_budget" | "council.ask_files"
                ) || (name == tasks::DOOR
                    && self.task_door
                    && request.arguments.kwargs.as_ref().is_some_and(|fields| {
                        fields.get("operation").is_some_and(|v| v == "await")
                    }))
                    || (matches!(name, "_task_await" | "_task_await_batch")
                        && self.claims(request))))
            || self.client_tools.iter().any(|tool| tool == name)
    }

    fn claims(&self, request: &HostRequest) -> bool {
        let name = request.tool.as_str();
        if super::input::claims(name) {
            return true;
        }
        if !self.subagents || !name.starts_with("_task_") {
            return false;
        }
        let first = request.arguments.args.first().unwrap_or(&Value::Null);
        if name == "_task_await_batch" {
            first.as_array().is_some_and(|batch| {
                !batch.is_empty() && batch.iter().all(|row| task(&row[0]).is_some())
            })
        } else {
            task(first).is_some()
        }
    }

    fn call(
        &self,
        request: HostRequest,
        cancel: CallbackCancel,
    ) -> Result<HostResult, HostFailure> {
        let name = request.tool.as_str();
        if cancel.is_cancelled()
            || !(self.claims(&request)
                || council_call(name, self.council, self.subagents)
                || (name == tasks::DOOR && self.task_door)
                || (self.history && name == history::TOOL)
                || (self.mcp && name == PACKAGE_MCP_CALL)
                || (self.goal && name == GOAL)
                || (self.fold && name == PACKAGE_FOLD)
                || self.client_tools.iter().any(|tool| tool == name))
        {
            return Err(HostFailure);
        }
        let (answer, result) = oneshot::channel();
        self.calls
            .try_send(Call {
                name: request.tool,
                args: request.arguments,
                cancel,
                answer,
            })
            .map_err(|_| HostFailure)?;
        result.blocking_recv().map_err(|_| HostFailure)
    }
}

pub(super) fn start(
    gw: Weak<Gateway>,
    sid: String,
    activation: String,
    bindings: Bindings,
) -> Arc<dyn HostCalls> {
    let bridge = (
        bindings.council,
        bindings.subagents,
        bindings.mcp.is_some(),
        bindings.extension_tools().map(|tool| tool.tool).collect(),
        bindings.goal,
        bindings.fold.is_some(),
        bindings.task_door,
        bindings.history,
    );
    let (send, mut recv) = mpsc::channel::<Call>(MAX_PENDING_HOST_CALLS);
    let target = Rc::new(Dispatch {
        gw,
        sid,
        activation,
        bindings,
        fold: Mutex::default(),
    });
    crate::server::spawn_local(Box::pin(async move {
        let mut active = JoinSet::new();
        loop {
            tokio::select! {
                _ = active.join_next(), if !active.is_empty() => {},
                call = recv.recv() => {
                    let Some(call) = call else { break };
                    let target = Rc::clone(&target);
                    active.spawn_local(async move { target.call(call).await });
                }
            }
        }
    }));
    Arc::new(Bridge {
        calls: send,
        council: bridge.0,
        subagents: bridge.1,
        mcp: bridge.2,
        client_tools: bridge.3,
        goal: bridge.4,
        fold: bridge.5,
        task_door: bridge.6,
        history: bridge.7,
    })
}

struct Dispatch {
    gw: Weak<Gateway>,
    sid: String,
    activation: String,
    bindings: Bindings,
    // Publish each fold ledger before another fold can replace it.
    fold: Mutex<()>,
}

impl Dispatch {
    async fn call(&self, call: Call) {
        let Call {
            name,
            args,
            cancel,
            answer,
        } = call;
        if cancel.is_cancelled() {
            return;
        }
        let value = if super::input::claims(&name) {
            super::input::dispatch(self.gw.clone(), &self.sid, args, &cancel).await
        } else {
            let Some(gw) = self.gw.upgrade() else { return };
            let dispatch = async {
                let _fold = if name == PACKAGE_FOLD {
                    Some(self.fold.lock().await)
                } else {
                    None
                };
                dispatch(
                    &gw,
                    &self.sid,
                    &self.activation,
                    &name,
                    args,
                    &self.bindings,
                    Control::unobserved(&cancel),
                )
                .await
            };
            tokio::select! {
                biased;
                () = cancelled(&cancel) => return,
                value = dispatch => value,
            }
        };
        if !cancel.is_cancelled() {
            let _ = answer.send(host_result(value));
        }
    }
}

fn host_result(value: Result<Value, ApiError>) -> HostResult {
    match value {
        Ok(value) => HostResult::Value { value },
        Err(error) => {
            let data = error.envelope();
            HostResult::Error {
                error: data["error"]["message"]
                    .as_str()
                    .unwrap_or("Host call failed.")
                    .into(),
                error_data: data["error"].as_object().cloned(),
                cancelled: None,
            }
        }
    }
}

pub(super) async fn cancelled(cancel: &CallbackCancel) {
    while !cancel.is_cancelled() {
        tokio::time::sleep(Duration::from_millis(25)).await;
    }
}

fn task(id: &Value) -> Option<&str> {
    id.as_str()?.strip_prefix(TASK).filter(|id| !id.is_empty())
}

fn task_mode(options: &Value) -> agents::GuestTask {
    if options["observation"] == false && options["leave"] != true {
        agents::GuestTask::Await
    } else {
        agents::GuestTask::State
    }
}

fn arguments(name: &str, args: HostArguments) -> Result<Value, ApiError> {
    let positions = CALLS
        .iter()
        .find(|(call, _, _)| *call == name)
        .map_or(&[][..], |(_, keys, _)| *keys);
    let invalid = || ApiError::new(400, "invalid-request", "Invalid Council arguments.");
    if args.args.len() > positions.len() {
        return Err(invalid());
    }
    let mut fields = args.kwargs.unwrap_or_default();
    for (key, value) in positions.iter().zip(args.args) {
        if fields.insert((*key).into(), value).is_some() {
            return Err(invalid());
        }
    }
    Ok(Value::Object(fields))
}

struct Control<'a> {
    cancel: &'a CallbackCancel,
    waiting: &'a dyn Fn(bool),
}

impl<'a> Control<'a> {
    fn unobserved(cancel: &'a CallbackCancel) -> Self {
        Self {
            cancel,
            waiting: &|_| {},
        }
    }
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
    if name == PACKAGE_FOLD
        && let Some(binding) = &bindings.fold
    {
        let (run, iteration) = binding
            .active
            .invocation(sid)
            .filter(|(run, _)| {
                run.turn_id == activation && gw.services().turns.active_activation(sid, activation)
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
        let (reply, ledger) = binding
            .store
            .fold_session(run, iteration, key, fields.remove("gist"))
            .await
            .map_err(|_| {
                ApiError::new(
                    500,
                    "vis/fold-checkpoint-rejected",
                    "Cannot save the fold checkpoint.",
                )
            })?
            .map_err(|error| {
                let mut reply = ApiError::new(409, error.code, error.message);
                if let Some(key) = error.suggested_key {
                    reply = reply.extra("suggested_key", key);
                }
                reply
            })?;
        binding.ledger.replace(ledger);
        binding.count.set(binding.count.get() + 1);
        return Ok(reply.into());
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
    let mcp = name == PACKAGE_MCP_CALL;
    let client = bindings.tools.iter().any(|tool| tool.tool == name);
    let extension = bindings.installed.as_ref().filter(|ext| ext.contains(name));
    if mcp || client || extension.is_some() {
        if !gw.services().turns.active_activation(sid, activation) {
            return Err(ApiError::new(
                409,
                "inactive-session",
                "This callback requires the active session.",
            ));
        }
        if mcp {
            let owners = bindings.mcp.as_deref().ok_or_else(|| {
                ApiError::new(403, "mcp/forbidden", "MCP is not bound in the session.")
            })?;
            let args = super::mcp::package_args(args)?;
            let context = super::mcp::FormContext {
                gateway: Rc::downgrade(gw),
                sid,
                activation,
                cancel: control.cancel,
                roots: &bindings.mcp_roots,
                model: bindings.mcp_sampling.as_deref(),
            };
            return super::mcp::guest_call(&gw.services().mcp, owners, args, context).await;
        }
        if !client && let Some(extension) = extension {
            return extension.call(name, args).await;
        }
        return super::extensions::call(gw, bindings.client.as_ref(), name, args).await;
    }
    if name == tasks::DOOR && bindings.task_door {
        return bindings
            .handles
            .call(gw, sid, activation, args, bindings.ticker.as_ref())
            .await;
    }
    if name.starts_with("_task_") {
        let first = args.args.first().unwrap_or(&Value::Null);
        if name == "_task_await_batch" {
            let mut rows = Vec::new();
            for row in first.as_array().into_iter().flatten() {
                if let Some(id) = task(&row[0]) {
                    rows.push(
                        agents::guest_task(gw, sid, activation, id, task_mode(&row[1])).await?,
                    );
                }
            }
            return Ok(Value::Array(rows));
        }
        if let Some(id) = task(first) {
            if name == "_task_cancel" {
                let result = agents::host_call(
                    gw,
                    sid,
                    activation,
                    "subagent.cancel",
                    json!({"task_id":id}),
                )
                .await?;
                return Ok(result["cancelled"].clone());
            }
            let mode = if name == "_task_snapshot" {
                agents::GuestTask::Snapshot
            } else {
                task_mode(args.args.get(1).unwrap_or(&Value::Null))
            };
            let result = agents::guest_task(gw, sid, activation, id, mode).await?;
            return Ok(match name {
                "_task_snapshot" => result["value"].clone(),
                "_task_state" => result["state"].clone(),
                "_task_cancelling" | "_task_uncancel" => json!(0),
                "_task_ack" | "_task_rename" => Value::Null,
                "_task_await" => result,
                _ => Value::Null,
            });
        }
    }
    let mut args = arguments(name, args)?;
    if name == "council.run" && bindings.task_door {
        bindings.handles.resolve_specs(&mut args)?;
    }
    if name == "council.publish" {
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
        return council::publish_from_host(
            gw,
            sid,
            activation,
            args.as_object().cloned().unwrap_or_default(),
            source,
        )
        .await;
    }
    let response =
        agents::host_call_observed(gw, sid, activation, name, args, control.waiting).await?;
    if name == "council.run" {
        let mut handles = Vec::new();
        for row in response.as_array().into_iter().flatten() {
            if let Some(id) = row["task_id"].as_str() {
                let handle = json!({"id":format!("{TASK}{id}"),"kind":"subagent","name":format!("Council {id}"),
                    "child_id":row["id"],"child_session_id":row["session_id"],"cancel_on_await":false});
                handles.push(if bindings.task_door {
                    bindings.handles.issue(gw, handle)?
                } else {
                    handle
                });
            }
        }
        Ok(json!({"__vis_subagent_tasks__":handles}))
    } else if name == "council.changed" {
        let mut handle = response;
        let id = handle["id"].as_str().unwrap_or_default();
        handle["id"] = format!("{TASK}{id}").into();
        handle["cancel_on_await"] = false.into();
        if bindings.task_door {
            handle = bindings.handles.issue(gw, handle)?;
        }
        Ok(json!({"__vis_host_task__":handle}))
    } else {
        Ok(response)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn package_exports_the_owned_council_task_door() {
        let requested = [
            "council.run",
            "council.cancel",
            "council.changed",
            "session.council_task_operation",
        ];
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
