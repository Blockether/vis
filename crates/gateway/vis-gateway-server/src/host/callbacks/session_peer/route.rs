//! The calls that go to the gateway, to an MCP server or to an installed extension.

use super::{super::calls::OwnCall, *};
use vis_contract::{sessions::GoalEnd, shell::TaskHandle};
use vis_gateway_core::{
    agents::{Done, GuestAnswer},
    council,
};

/// The arguments of `fold_session`. The store checks them.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Fold {
    key: Value,
    #[serde(deserialize_with = "foreign::given")]
    gist: Option<Value>,
}

/// The arguments of `update_goal`.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Goal {
    #[serde(deserialize_with = "foreign::filled")]
    status: Option<String>,
}

/// A call of an active block, and where its answer goes.
pub(super) struct Routed<'a> {
    pub gw: &'a Arc<Gateway>,
    pub sid: &'a str,
    pub activation: &'a str,
    pub bindings: &'a Bindings,
    pub cancel: &'a CallbackCancel,
    pub waiting: &'a (dyn Fn(bool) + Sync),
    pub fold_span: Option<std::ops::Range<usize>>,
    pub frame: Frame,
}

type Answered = Result<Output, ApiError>;

impl Routed<'_> {
    pub(super) async fn answer(self, route: Route<'_>, name: &str, args: Object) -> Answered {
        match route {
            Route::Own(tool) => self.own(tool, args).await,
            Route::Mcp(tool) => self.mcp(tool, args).await.map(Output::Value),
            Route::Installed(extensions) => {
                self.require_active("This callback requires the active session.")?;
                let args = args.into();
                let own = extensions.own_timeout(name, &args);
                let turns = &self.gw.services().turns;
                let message = turns.wait_for_input(self.sid, self.activation);
                let call = extensions.call(name, args);
                let reply = on_own_time(self.waiting, own, message, call).await;
                reply.map(Output::Value)
            }
        }
    }

    fn require_active(&self, refusal: &str) -> Result<(), ApiError> {
        let turns = &self.gw.services().turns;
        turns
            .active_activation(self.sid, self.activation)
            .then_some(())
            .ok_or_else(|| ApiError::new(409, "inactive-session", refusal))
    }

    async fn mcp(&self, tool: &McpTool, args: Object) -> Answer {
        self.require_active("This callback requires the active session.")?;
        let owners = self.bindings.mcp.as_deref().ok_or_else(|| {
            ApiError::new(403, "mcp/forbidden", "MCP is not bound in the session.")
        })?;
        let arguments = tool.arguments(args)?;
        let registry = &self.gw.services().mcp;
        if tool.kind == McpKind::Prompt {
            return crate::host::mcp::prompt_call(registry, owners, tool, arguments).await;
        }
        let context = crate::host::mcp::FormContext {
            gateway: Arc::downgrade(self.gw),
            sid: self.sid,
            activation: self.activation,
            cancel: self.cancel,
            roots: &self.bindings.mcp_roots,
            model: self.bindings.mcp_sampling.as_deref(),
        };
        crate::host::mcp::tool_call(registry, owners, tool, arguments, context).await
    }

    async fn own(self, tool: &OwnTool, args: Object) -> Answered {
        let (gw, sid, activation) = (self.gw, self.sid, self.activation);
        let manual = self.bindings.manual_history.as_ref();
        match tool.call {
            OwnCall::History => {
                let reply = history::read(gw, sid, activation, manual, args).await?;
                history::keep(gw, sid, &reply, self.frame)
            }
            OwnCall::HistoryText => {
                let part = history::read_text(gw, sid, activation, manual, args).await?;
                self.frame.write(&part)
            }
            OwnCall::Fold => self.fold(args).await,
            OwnCall::Goal => {
                let Goal { status } = foreign::view(args);
                let status = status.ok_or_else(|| {
                    ApiError::new(400, "invalid-request", "update_goal requires a status.")
                })?;
                let status = GoalEnd::from_wire(&status).ok_or_else(|| {
                    let text = "Only complete or blocked may be declared by the model.";
                    ApiError::new(400, "invalid-request", text)
                })?;
                let turns = &gw.services().turns;
                let changed = turns.update_goal(sid.into(), activation.into(), status);
                self.frame.write(&changed.await?)
            }
            OwnCall::ListSecrets => {
                let list = secrets::list(gw, sid, activation).await?;
                self.frame.write(&list)
            }
            OwnCall::GetSecret => {
                let value = secrets::get(gw, sid, activation, args).await?;
                self.frame.write(&value)
            }
            OwnCall::Council(CouncilCall::Publish) => {
                tool.check_ids(&args)?;
                self.publish(args).await
            }
            OwnCall::Council(call) => {
                tool.check_ids(&args)?;
                self.council(call, args).await
            }
        }
    }

    async fn fold(self, args: Object) -> Answered {
        let (gw, sid, activation) = (self.gw, self.sid, self.activation);
        let binding = self.bindings.fold.as_ref().ok_or_else(fold_failed)?;
        let invocation = binding.active.form(sid);
        let guard = crate::store::folds::publication(&binding.ledger).await;
        let (run, iteration, _) = invocation
            .filter(|owner| binding.active.form(sid).as_ref() == Some(owner))
            .filter(|(run, _, _)| {
                !self.cancel.is_cancelled()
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
        let Fold { key, gist } = foreign::view(args);
        let store = binding.store.clone();
        let audit = binding.audit.clone();
        let before = binding.ledger.snapshot();
        let save = async move {
            store
                .fold_session(Arc::unwrap_or_clone(run), iteration, key, gist)
                .await
                .map_err(|_| fold_failed())?
                .map(|(receipt, after)| {
                    audit.manual(&before, &after);
                    (receipt, after)
                })
                .map_err(|error| {
                    audit.rejected(&before);
                    fold_refusal(error)
                })
        };
        let receipt = guard
            .publish(Some(binding.block.issued(self.fold_span)), save)
            .await
            .map_err(|_| fold_failed())??;
        self.frame.write(&receipt)
    }

    async fn publish(self, mut args: Object) -> Answered {
        let (gw, sid, bindings) = (self.gw, self.sid, self.bindings);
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
            .and_then(|binding| binding.active.council_coordinates(sid, self.activation))
            .ok_or_else(inactive)?;
        let turns = &gw.services().turns;
        let source = turns.council_source(sid, self.activation);
        let mut source = source.ok_or_else(inactive)?;
        let operation = gw.ports().random.uuid().ok_or_else(|| {
            ApiError::new(
                500,
                "internal-error",
                "Cannot allocate a Council operation id.",
            )
        })?;
        let mut message = council::Message::sent(&args)?;
        if let Some(scope) = &mut source.scope {
            scope.next_form = form;
        }
        source.tool_call_id = Some(tool_call);
        source.operation_id = Some(operation);
        message.source_ref = Some(source);
        message.activation_id = Some(self.activation.to_owned());
        let mut entry = council::publish(gw, sid, message).await?;
        if bindings.task_door {
            for task in entry.tasks.iter_mut().flatten() {
                *task = owned(gw, bindings, task.id, task.session_id.take())?;
            }
        }
        self.frame.write(&entry)
    }

    async fn council(self, call: CouncilCall, mut args: Object) -> Answered {
        let (gw, sid, bindings) = (self.gw, self.sid, self.bindings);
        if call == CouncilCall::Run && bindings.task_door {
            bindings.handles.resolve_specs(&mut args)?;
        }
        let answer = agents::host_call(gw, sid, self.activation, call, &args, self.waiting);
        match answer.await? {
            GuestAnswer::Team(Done::Started(tasks)) => {
                let tasks = tasks.into_iter();
                let tasks = tasks.map(|task| owned(gw, bindings, task.id, Some(task.session_id)));
                self.frame.write(&tasks.collect::<Result<Vec<_>, _>>()?)
            }
            GuestAnswer::Watch(watch) => {
                let token = issue(gw, bindings, &watch.id, None)?;
                self.frame.write(&TaskHandle {
                    id: watch.id,
                    token,
                })
            }
            answer => self.frame.write(&answer),
        }
    }
}

/// Stop the clock of the block while a tool works on a time limit of its own, as a wait
/// for a command does. The clock runs again when the tool is past that limit, or when a
/// message waits for the turn.
async fn on_own_time<T>(
    waiting: &(dyn Fn(bool) + Sync),
    own: Option<Duration>,
    message: impl Future<Output = ()>,
    call: impl Future<Output = T>,
) -> T {
    let Some(own) = own else { return call.await };
    let mut call = std::pin::pin!(call);
    waiting(true);
    let ended = tokio::select! {
        biased;
        reply = &mut call => Some(reply),
        () = message => None,
        () = tokio::time::sleep(own) => None,
    };
    waiting(false);
    match ended {
        Some(reply) => reply,
        None => call.await,
    }
}
