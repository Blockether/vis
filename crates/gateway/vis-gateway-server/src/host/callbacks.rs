//! Move admitted worker calls into gateway tasks.

mod calls;
mod history;
pub(in crate::host) mod secrets;
#[cfg(any(target_os = "macos", target_os = "linux", windows, test))]
pub(in crate::host) mod session_peer;
mod tasks;

use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::{
    sync::{Arc, LazyLock, Weak},
    time::Duration,
};

#[cfg(any(target_os = "macos", target_os = "linux", windows, test))]
use tokio::{
    sync::{Mutex, mpsc},
    task::JoinSet,
};
use vis_contract::{
    council::{CouncilCall, CouncilTask},
    foreign,
    ids::{AgentRef, SessionId},
    open::Object,
    package::Descriptor,
    runtime::{ToolBinding, ToolParameter},
};
use vis_gateway_core::{
    ApiError, Gateway, agents,
    extensions::{client::Binding, names_collide},
    refs::Ref,
    store::SettingOwner,
};
#[cfg(test)]
use vis_tools::worker::host::HostFailure;
use vis_tools::worker::host::{CallbackCancel, SessionCalls, SessionRequest};

use calls::OwnTool;

/// Each tool name that the gateway binds.
static OWN: LazyLock<Vec<String>> = LazyLock::new(|| {
    let services = super::runtime::bindings::with_session_services(Vec::new(), true);
    let services = services
        .into_iter()
        .chain(super::runtime::bindings::session_services(true));
    let calls = calls::TOOLS.iter().map(|tool| tool.call.name().to_owned());
    calls.chain(services.map(|binding| binding.tool)).collect()
});

/// The names that no tool of an extension or a client can have: the tools of Vis, and the
/// words and names of the session language. An MCP server with one of them gets `mcp_<name>`.
/// The manual lists them in `extension-api.md`.
pub(super) fn reserved_names(runtime: &Descriptor) -> Vec<String> {
    let mut names = OWN.clone();
    names.extend(["gather", "ctx"].map(str::to_owned));
    if let Some(runtime) = &super::runtime::interpreter::language(runtime).session {
        names.push(runtime.tool.name.clone());
        names.extend(runtime.reserved_names.iter().flatten().cloned());
        names.extend(runtime.keywords.iter().flatten().cloned());
    }
    names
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
    pub mcp_roots: Vec<vis_gateway_core::mcp::Root>,
    /// The model of the turn, for an MCP sampling request.
    pub mcp_sampling: Option<Arc<super::mcp::SamplingModel>>,
    pub installed: Option<Arc<super::extensions::Installed>>,
    pub handles: Arc<TaskHandles>,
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
    /// The arguments of the input schema.
    pub params: Vec<ToolParameter>,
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
            parameters: self.params.clone(),
            summary: format!("{}\n\n{}", self.summary, self.detail),
            is_built_in: false,
        }
    }

    /// The MCP arguments of one call. Keywords in `rest` join the named ones.
    fn arguments(&self, mut args: Object) -> Result<Value, ApiError> {
        let invalid = || {
            ApiError::new(
                400,
                "invalid-arguments",
                format!("Pass {} its MCP arguments by name.", self.id),
            )
        };
        if let Some(rest) = &self.rest
            && let Some(extra) = args.remove(rest)
        {
            let Value::Object(extra) = extra else {
                return Err(invalid());
            };
            for (key, value) in extra {
                if args.insert(key, value).is_some() {
                    return Err(invalid());
                }
            }
        }
        // Omitted keys stay absent. An explicit null can clear a remote field.
        Ok(Value::Object(args))
    }
}

pub(super) struct FoldBinding {
    pub store: crate::store::NativeStore,
    pub active: crate::store::guest_files::Active,
    pub audit: Arc<crate::turns::FoldAudit>,
    pub ledger: Arc<vis_engine::fold::Ledger>,
    pub block: Arc<crate::store::folds::BlockFolds>,
}

/// Who answers a call that the gateway routes.
#[derive(Clone, Copy)]
enum Route<'a> {
    Own(&'static OwnTool),
    Mcp(&'a McpTool),
    Installed(&'a super::extensions::Installed),
}

impl Bindings {
    fn route(&self, name: &str) -> Option<Route<'_>> {
        let own = OwnTool::named(name).filter(|tool| tool.is_bound(self));
        own.map(Route::Own)
            .or_else(|| {
                let mut tools = self.mcp_tools.iter();
                tools.find(|tool| tool.id == name).map(Route::Mcp)
            })
            .or_else(|| {
                let installed = self.installed.as_deref();
                let holder = installed.filter(|extensions| extensions.contains(name));
                holder.map(Route::Installed)
            })
    }

    pub fn from_client(gw: &Gateway, sid: &str) -> Self {
        let registry = &gw.services().client_extensions;
        let mut tools = Vec::new();
        for declaration in registry.declarations(sid).iter() {
            tools.extend(declaration.symbols.iter().map(|symbol| ToolBinding {
                tool: symbol.name.clone(),
                parameters: symbol.contract.parameters.iter().map(Into::into).collect(),
                summary: symbol.doc.clone(),
                is_built_in: false,
            }));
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
                        .any(|client| names_collide(&client.tool, &row.tool))
                }),
        )
    }

    /// The installed exports are immutable for the life of this scope.
    /// Client and MCP tools can change independently of it.
    pub(super) fn fixed_exports(&self) -> Option<&Arc<super::extensions::Installed>> {
        if !self.tools.is_empty() || !self.mcp_tools.is_empty() {
            return None;
        }
        self.installed.as_ref()
    }

    pub fn declarations(&self) -> Vec<ToolBinding> {
        let own = calls::TOOLS.iter().filter(|tool| tool.is_bound(self));
        own.map(OwnTool::binding)
            .chain(self.extension_tools())
            .chain(self.mcp_tools.iter().map(McpTool::declaration))
            .collect()
    }
}

/// The id of a Council Task handle: a subagent task `a2` or a watch `w1`.
fn task(id: &str) -> Option<&str> {
    matches!(Ref::parse(id)?, Ref::Agent(_) | Ref::Watch(_)).then_some(id)
}

fn refused(problem: impl std::fmt::Display) -> ApiError {
    ApiError::new(
        400,
        "invalid-request",
        format!("Invalid arguments: {problem}."),
    )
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

struct Dispatch {
    gw: Weak<Gateway>,
    sid: String,
    activation: String,
    bindings: Bindings,
    // Serialize admission and scope checks for fold calls.
    fold: Mutex<()>,
}

/// The handle of a watch of the Council.
#[derive(Serialize)]
struct WatchHandle {
    id: String,
    token: String,
}

/// The handle of one child attempt, from a run or publish result.
fn owned(
    gw: &Gateway,
    bindings: &Bindings,
    id: AgentRef,
    child: Option<SessionId>,
) -> Result<CouncilTask, ApiError> {
    Ok(CouncilTask {
        token: Some(issue(gw, bindings, &id.to_string(), child)?),
        ..CouncilTask::new(id)
    })
}

/// Register a Task with this guest and return the token of its handle.
fn issue(
    gw: &Gateway,
    bindings: &Bindings,
    id: &str,
    child: Option<SessionId>,
) -> Result<String, ApiError> {
    if !bindings.task_door {
        return Err(ApiError::new(
            403,
            "permission-denied",
            "Council Tasks need subagents in this session.",
        ));
    }
    bindings.handles.issue(gw, id, child)
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use vis_contract::services;

    #[test]
    fn the_manual_lists_each_reserved_name_of_vis() {
        let manual = include_str!("../../../../../resources/vis-docs/extension-api.md");
        let (_, list) = manual.split_once("### Reserved tool names").unwrap();
        let (list, _) = list.split_once("\n###").unwrap();
        let mut runtime = super::super::runtime::interpreter::LANGUAGE.clone();
        let session = runtime.session.as_mut().unwrap();
        session.reserved_names = Some(Vec::new());
        session.keywords = Some(Vec::new());
        let missing: Vec<_> = reserved_names(&runtime)
            .into_iter()
            .filter(|name| !list.contains(&format!("`{name}`")))
            .collect();
        assert_eq!(missing, Vec::<String>::new());
    }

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

    #[test]
    fn the_history_guide_names_each_argument_of_the_call() {
        let session = super::super::runtime::interpreter::LANGUAGE
            .session
            .as_ref();
        let guides = session
            .unwrap()
            .presentation
            .as_ref()
            .unwrap()
            .guides
            .as_ref();
        let guide = guides.unwrap().history.as_deref().unwrap();
        let call = OwnTool::named("read_session").unwrap().binding();
        for ToolParameter { name, .. } in call.parameters {
            let mut words = guide.split(|c: char| !(c.is_ascii_alphanumeric() || c == '_'));
            assert!(
                words.any(|word| word == name),
                "the guide does not name {name}"
            );
        }
    }

    #[tokio::test]
    async fn cancelled_fold_waiter_still_publishes_before_the_next_revision() {
        async {
            use crate::store::folds::publication;
            let ledger = Arc::new(vis_engine::fold::Ledger::default());
            let block = Arc::new(crate::store::folds::BlockFolds::default());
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
            let waiter =
                publication(&ledger)
                    .await
                    .publish(Some(block.issued(Some(1..4))), async move {
                        queued.send(()).unwrap();
                        saved.await.unwrap()
                    });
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
            assert_eq!(ledger.snapshot().intents(), [intent("one")]);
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
            assert_eq!(ledger.snapshot().intents(), [intent("two")]);
            assert_eq!(block.0.lock().0, 0);

            guard
                .publish(Some(block.issued(Some(1..4))), async move {
                    Ok::<_, ApiError>(("second".into(), snapshot(3, "three")))
                })
                .await
                .unwrap()
                .unwrap();
            assert_eq!(ledger.revision(), 3);
            assert_eq!(ledger.snapshot().intents(), [intent("three")]);
            assert_eq!(block.0.lock().0, 1);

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
            assert_eq!(ledger.snapshot().intents(), [intent("three")]);
            assert_eq!(block.0.lock().0, 1);

            let guard = publication(&ledger).await;
            let failed = guard.publish(Some(block.issued(Some(7..10))), async {
                Err(fold_failed())
            });
            assert!(failed.await.unwrap().is_err());
            assert_eq!(ledger.revision(), 3);
            assert_eq!(block.0.lock().0, 1);

            assert_eq!(block.take(), (1, Some(1..4)));
            block.0.set((u64::MAX, None));
            publication(&ledger)
                .await
                .publish(Some(block.issued(Some(7..10))), async move {
                    Ok::<_, ApiError>(("last".into(), snapshot(4, "four")))
                })
                .await
                .unwrap()
                .unwrap();
            assert_eq!(ledger.revision(), 4);
            assert_eq!(ledger.snapshot().intents(), [intent("four")]);
            assert_eq!(block.take(), (u64::MAX, None));
        }
        .await;
    }

    #[test]
    fn client_and_mcp_tools_bypass_fixed_exports() {
        let mut bindings = Bindings {
            installed: Some(Arc::default()),
            ..Bindings::default()
        };
        assert!(bindings.fixed_exports().is_some());
        bindings.tools.push(calls::TOOLS[0].binding());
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
            params: vec![ToolParameter::new("owner", true)],
            summary: String::new(),
            detail: String::new(),
            rest: Some("extra".into()),
        };
        let args = foreign::view(json!({"owner":null,"extra":{"assignee":null}}));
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

    fn call(name: &str, args: Value) -> Result<(), ApiError> {
        OwnTool::named(name)
            .unwrap()
            .check_ids(&foreign::view(args))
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
    fn a_council_call_takes_its_arguments_by_place_and_by_name() {
        use crate::host::runtime::catalog::Catalog;
        let bindings = Bindings {
            council: true,
            subagents: true,
            ..Default::default()
        };
        let catalog = Catalog::new(bindings.declarations()).unwrap();
        let bound = |name, positional: Value, named: Value| {
            let (Value::Array(positional), Value::Object(named)) = (positional, named) else {
                panic!("a list and a map");
            };
            let args = services::Arguments { positional, named };
            catalog
                .admit(name, args)
                .map(|args| json!(args))
                .map_err(message)
        };
        assert_eq!(
            bound(
                "council.result",
                json!(["All green"]),
                json!({"outcome":"passed"})
            ),
            Ok(json!({"text":"All green","outcome":"passed"}))
        );
        let extra = bound("council.get", json!([1, 2, 3]), json!({})).unwrap_err();
        assert!(
            extra.contains("3 arguments by position") && extra.contains("entry_id"),
            "{extra}"
        );
        let twice = bound(
            "council.record",
            json!(["child"]),
            json!({"session_id":"child"}),
        );
        assert!(twice.unwrap_err().contains("\"session_id\" given twice"));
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
                clock: Arc::new(ManualClock::default()),
                random: Arc::new(CountedIds::default()),
                spawner: Arc::new(InlineSpawner),
            },
            Readiness::Ready,
            Services::default(),
        );
        let (id, child) = (AgentRef::new(2).unwrap(), Some("child".into()));
        let denied = Bindings::default();
        assert!(owned(&gw, &denied, id, child.clone()).is_err());
        let bindings = Bindings {
            task_door: true,
            ..Default::default()
        };
        let handle = json!(owned(&gw, &bindings, id, child.clone()).unwrap());
        assert_eq!(handle["id"], "a2");
        assert_eq!(handle.as_object().unwrap().len(), 2, "{handle}");
        assert!(bindings.handles.owns(&foreign::view(&handle)));
        let again = owned(&gw, &bindings, id, child).unwrap();
        assert_eq!(json!(again), handle, "a follow-up run keeps the handle");
        let mut forged = handle;
        forged["token"] = "forged".into();
        assert!(!bindings.handles.owns(&foreign::view(&forged)));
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
