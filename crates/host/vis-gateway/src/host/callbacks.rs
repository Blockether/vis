//! Move admitted worker calls onto the local gateway loop.

mod history;
pub(in crate::host) mod secrets;
#[cfg(any(target_os = "macos", target_os = "linux", windows, test))]
pub(in crate::host) mod session_peer;
mod tasks;

use serde_json::{Value, json};
use std::{
    cell::RefCell,
    rc::{Rc, Weak},
    sync::Arc,
    time::Duration,
};
#[cfg(test)]
use tokio::sync::oneshot;
#[cfg(any(target_os = "macos", target_os = "linux", windows, test))]
use tokio::{
    sync::{Mutex, mpsc},
    task::JoinSet,
};
use vis_core::{
    ApiError, Gateway, agents, council, extensions::client::Binding, store::SettingOwner,
};
#[cfg(test)]
use vis_guest::native::HostFailure;
use vis_guest::{
    HostArguments, HostResult,
    native::{CallbackCancel, HostCalls, HostRequest},
    runtime::ToolBinding,
};

const TASK: &str = "council:";
const GOAL: &str = "update_goal";
const PACKAGE_FOLD: &str = "session.fold_session";
const CALLS: &[(&str, &[&str], &str)] = &[
    (
        "council.run",
        &["tasks"],
        "Start new child tasks. tasks: a list of strings or {\"task\": ..., \"role\": \"research|implement|verify\", \"title\": ...}. Returns one Task per child; await it for the answer. To continue a child, use council.publish with ping.",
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
        "Publish a message or reply in a Council thread. A ping to your finished, failed or stopped child continues it with its context; tasks in the result are its new Task handles, as from council.run.",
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
/// Store a secret. The gateway then shows it to a model only as `[secret:NAME]`.
const SET_SECRET: &str = "secrets.set";
/// Forget a secret of the session. A secret from `vis.yml` stays.
const DELETE_SECRET: &str = "secrets.delete";
/// Read one value, inside the block that asked.
const GET_SECRET: &str = "secrets.get";
const SECRET_CALLS: &[(&str, &[&str], &str)] = &[
    (
        LIST_SECRETS,
        &[],
        "List the secrets of this session: name, kind, source, scope and hosts. No value comes back.",
    ),
    (
        SET_SECRET,
        &["name", "value", "kind", "scope", "hosts"],
        "Store a secret under a name. From then on a model sees only [secret:NAME], and the gateway puts the value into the tool calls of this session. hosts limits the call to those hosts. scope is session or global.",
    ),
    (
        DELETE_SECRET,
        &["name"],
        "Forget a secret of this session. A secret that comes from vis.yml stays.",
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
        binding(
            SET_SECRET,
            vec![
                parameter("name", true),
                parameter("value", true),
                parameter("kind", false),
                parameter("scope", false),
                parameter("hosts", false),
            ],
        ),
        binding(DELETE_SECRET, vec![parameter("name", true)]),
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

    pub fn declarations(&self) -> Vec<ToolBinding> {
        CALLS
            .iter()
            .filter(|(name, _, _)| council_call(name, self.council, self.subagents))
            .map(|(name, fields, summary)| (*name, *fields, *summary))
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
            .chain(secret_bindings())
            .chain(self.history.then(history::binding))
            .chain(self.extension_tools())
            .collect()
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

fn arguments(name: &str, args: HostArguments) -> Result<Value, ApiError> {
    let positions = CALLS
        .iter()
        .chain(SECRET_CALLS)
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

struct Dispatch {
    gw: Weak<Gateway>,
    sid: String,
    activation: String,
    bindings: Bindings,
    // Publish each fold ledger before another fold can replace it.
    fold: Mutex<()>,
}

struct Control<'a> {
    cancel: &'a CallbackCancel,
    waiting: &'a dyn Fn(bool),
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
    if secret_call(name) {
        return secrets::call(gw, sid, activation, name, arguments(name, args)?).await;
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
        "council.changed" => {
            let mut handle = response;
            let id = handle["id"].as_str().unwrap_or_default();
            handle["id"] = format!("{TASK}{id}").into();
            owned(gw, bindings, handle)
        }
        _ => Ok(response),
    }
}

/// The handle row of one child attempt, from a run or publish result.
fn child_task(row: &Value) -> Result<Value, ApiError> {
    let failed = || ApiError::new(500, "tool-failed", "A Council result has no task id.");
    let id = row["task_id"].as_str().ok_or_else(failed)?;
    let handle = json!({"id":format!("{TASK}{id}"),"kind":"subagent","name":format!("Council {id}"),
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
    fn child_tasks_become_owned_handles() {
        use vis_core::{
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
        let row = json!({"task_id":"t2","id":"a1","session_id":"child"});
        let denied = Bindings::default();
        assert!(owned(&gw, &denied, child_task(&row).unwrap()).is_err());
        let bindings = Bindings {
            task_door: true,
            ..Default::default()
        };
        let handle = owned(&gw, &bindings, child_task(&row).unwrap()).unwrap();
        assert_eq!(handle["id"], "council:t2");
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
