//! Run the direct peer behind the native tool actor, without a guest worker.

use super::super::{
    LazyWorker, Package, Scope, check_member_root, checkpoint::ledger, session_prompt,
};
use crate::host::runtime::catalog::{Catalog, CatalogCache};
use crate::host::{
    callbacks::{Bindings, session_peer as callbacks},
    project_work,
};
use crate::store::NativeStore;
use serde_json::Value;
use std::{
    io,
    sync::{
        Arc, Mutex, PoisonError, Weak,
        atomic::{AtomicBool, AtomicU64, Ordering},
        mpsc,
    },
    time::{Duration, Instant},
};
use vis_codec::{etag::sha256, lock::Lock};
use vis_contract::{
    env::Var,
    package::{Descriptor, PackageOperation, Role, Sha256},
    runtime::{BlockFault, Eval, Evaluation},
    session_peer::{Codec, InterruptReason, Limits, REUSE_TOOLS, Repair, Seal, context::Context},
    worker::{CallId, Fault, Operation},
};
use vis_gateway_core::store::SessionFacts;
use vis_store::{CheckpointCodec, CheckpointIdentity};
use vis_tools::native::RuntimeFactory;
use vis_tools::worker::host::{
    CommandPaths, LaunchPurpose, LaunchStdio, Launcher, SessionCalls, WorkerProcess,
    session_peer::supervise::{
        Call, CallHandler, CallReply, EvalKey, EvalReport, Launch, Offer, Session, SessionError,
    },
};
use vis_tools::worker::runtime::{Runtime, RuntimeFuture, RuntimeWorker};

const CONTROL_LIMIT: Duration = Duration::from_secs(10);
const STATE_LIMIT: Duration = Duration::from_secs(30);
const FOREGROUND: Duration = Duration::from_millis(vis_contract::services::FOREGROUND_MS);

fn sdk_deadline(name: &str) -> Duration {
    if name == vis_contract::services::SHELL_WAIT {
        FOREGROUND + vis_contract::services::shell::WAIT_MAX
    } else {
        FOREGROUND
    }
}
static NEXT_GENERATION: AtomicU64 = AtomicU64::new(1);

#[derive(Default)]
struct Relay(Mutex<Option<Arc<callbacks::Bridge>>>);

impl Relay {
    fn current(&self) -> Option<Arc<callbacks::Bridge>> {
        self.0
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .clone()
    }

    fn set(&self, bridge: Option<callbacks::Bridge>) {
        *self.0.lock().unwrap_or_else(PoisonError::into_inner) = bridge.map(Arc::new);
    }
}

impl CallHandler for Relay {
    fn invoke(&self, call: Call, reply: CallReply) {
        if let Some(bridge) = self.current() {
            CallHandler::invoke(bridge.as_ref(), call, reply);
        } else {
            reply.finish(Err(Fault::new(
                "stale-call",
                "The session has no active call scope.",
            )));
        }
    }

    fn cancel(&self, key: EvalKey, id: u64) {
        if let Some(bridge) = self.current() {
            CallHandler::cancel(bridge.as_ref(), key, id);
        }
    }
}

pub(in super::super) type Started = Arc<Lock<Option<Arc<Peer>>>>;

pub(in super::super) fn fenced_launcher(
    inner: Arc<dyn Launcher>,
    facts: &SessionFacts,
) -> Arc<dyn Launcher> {
    Arc::new(FencedLauncher {
        inner,
        facts: facts.clone(),
    })
}

struct FencedLauncher {
    inner: Arc<dyn Launcher>,
    facts: SessionFacts,
}

impl Launcher for FencedLauncher {
    fn spawn(
        &self,
        command: std::process::Command,
        purpose: LaunchPurpose,
        stdio: LaunchStdio,
    ) -> io::Result<Box<dyn WorkerProcess>> {
        // The supervisor calls this on its spawn thread. Project changes and
        // member withdrawal take the write lock; the hello exchange is outside it.
        project_work::hand_over(|| {
            if !project_work::current(&self.facts) {
                return Err(io::Error::new(
                    io::ErrorKind::PermissionDenied,
                    "The project of this session changed.",
                ));
            }
            // For a member this only checks the live seat; the earlier project
            // check handles store reads and the gateway owner's filesystem checks.
            if self.facts.is_member() {
                check_member_root(self.facts.binding())?;
            }
            self.inner.spawn(command, purpose, stdio)
        })
    }
}

pub(in super::super) fn factory(
    package: Arc<Package>,
    launcher: Arc<dyn Launcher>,
    scope: Scope,
) -> (RuntimeFactory, Started) {
    let started: Started = Arc::default();
    let slot = started.clone();
    let factory = Box::new(move |native| -> Box<dyn Runtime> {
        Box::new(RuntimeStart {
            package,
            launcher,
            native,
            scope,
            slot,
        })
    });
    (factory, started)
}

struct RuntimeStart {
    package: Arc<Package>,
    launcher: Arc<dyn Launcher>,
    native: Arc<dyn SessionCalls>,
    scope: Scope,
    slot: Started,
}

impl Runtime for RuntimeStart {
    #[expect(
        clippy::excessive_nesting,
        reason = "the blocking launch owns the confined command and starts its pipe peer"
    )]
    fn start(&self, descriptor: Descriptor, _: Role) -> RuntimeFuture<'_, Box<dyn RuntimeWorker>> {
        Box::pin(async move {
            let codec = codec(&descriptor).map_err(fault)?;
            let features = descriptor
                .session
                .and_then(|s| s.required_features)
                .unwrap_or_default();
            // Advertise only implementable features. The currently shipped peers require none.
            let offer = Offer {
                codec: codec.clone(),
                features: vec![REUSE_TOOLS.into()],
                required_features: features,
                limits: Limits::MAX,
            };
            let scratch = self
                .scope
                .scratch
                .clone()
                .ok_or_else(|| fault("Missing runtime scratch directory."))?;
            let root = self.scope.root.clone();
            let home = self.scope.home.clone();
            let launcher = self.launcher.clone();
            let package = self.package.clone();
            let relay = Arc::<Relay>::default();
            let calls = relay.clone();
            let generation = NEXT_GENERATION.fetch_add(1, Ordering::Relaxed);
            let session = blocking(move || {
                Session::launch(
                    Launch {
                        generation,
                        launcher,
                        run_dir: &scratch,
                        offer,
                        calls,
                        retired: Arc::new(|_| {}),
                    },
                    || session_command(&package, &root, &home, &scratch),
                )
            })
            .await
            .map_err(fault)?;
            let peer = Arc::new(Peer {
                session: Arc::new(session),
                relay,
                native: self.native.clone(),
                scope: self.scope.clone(),
                codec,
                revision: AtomicU64::new(0),
                interrupt_requested: AtomicBool::new(false),
                binding: Lock::new(None),
                catalogs: Lock::default(),
                configured: Lock::default(),
                generation,
            });
            self.slot.replace(Some(peer.clone()));
            let worker: Box<dyn RuntimeWorker> = Box::new(Worker(peer));
            Ok(worker)
        })
    }
}

pub(super) fn session_command(
    package: &Package,
    root: &std::path::Path,
    home: &std::path::Path,
    scratch: &std::path::Path,
) -> io::Result<std::process::Command> {
    let mut command = package.command(
        PackageOperation::Session,
        CommandPaths {
            scratch_dir: Some(scratch),
            package_dir: Some(package.root()),
        },
    )?;
    command
        .current_dir(root)
        .env(Var::Home, home)
        .env(Var::VisHome, scratch)
        .env(Var::TmpDir, scratch);
    // Windows expanduser reads USERPROFILE, not HOME. Set it before inheritance.
    #[cfg(windows)]
    command.env(Var::UserProfile, home);
    Ok(command)
}

pub(super) fn codec(descriptor: &Descriptor) -> io::Result<Codec> {
    use vis_contract::package::State;
    if let Some(session) = &descriptor.session
        && let State::Stored {
            format_id,
            format_version,
            ..
        } = &session.state
    {
        return Ok(Codec {
            id: format_id.clone(),
            version: *format_version,
        });
    }
    Err(io::Error::other("The session peer requires a state codec."))
}

pub(in super::super) struct Peer {
    session: Arc<Session>,
    relay: Arc<Relay>,
    native: Arc<dyn SessionCalls>,
    scope: Scope,
    codec: Codec,
    revision: AtomicU64,
    interrupt_requested: AtomicBool,
    binding: Lock<Option<Binding>>,
    catalogs: Lock<CatalogCache>,
    configured: Lock<Weak<Catalog>>,
    generation: u64,
}

#[derive(Clone)]
struct Binding {
    scope: callbacks::ScopeControl,
    catalog: Arc<Catalog>,
    current: Arc<dyn Fn() -> bool + Send + Sync>,
}

/// The worker is still the current one and its person still has access.
fn may_answer(lease: &crate::host::runtime::retained::Lease, owner: Option<&str>) -> bool {
    lease.current() && crate::turns::has_access(owner)
}

struct SdkReply {
    sender: tokio::sync::oneshot::Sender<Result<Value, vis_gateway_core::ApiError>>,
    native: bool,
}

impl callbacks::Reply for SdkReply {
    fn whole_attachments(&self) -> bool {
        true
    }
    fn live(&self) -> bool {
        !self.sender.is_closed()
    }
    fn waiting(&self, _: bool) {}
    fn finish(self: Box<Self>, result: Result<callbacks::Output, vis_gateway_core::ApiError>) {
        use serde::Deserialize;
        drop(self.sender.send(result.and_then(|out| match out {
            callbacks::Output::Value(value) => {
                if self.native
                    && value.is_object()
                    && let Ok(fault) = vis_contract::runtime::FileErrorEnvelope::deserialize(&value)
                {
                    return Err(vis_gateway_core::ApiError::new(
                        400,
                        "tool-failed",
                        fault.vis_file_error__.message,
                    ));
                }
                Ok(value)
            }
            callbacks::Output::Prepared(_) => Err(vis_gateway_core::ApiError::new(
                500,
                "internal-error",
                "Unexpected encoded reply.",
            )),
        })));
    }
}

struct PendingSdk {
    bridge: Arc<callbacks::Bridge>,
    ticket: callbacks::Ticket,
}
impl Drop for PendingSdk {
    fn drop(&mut self) {
        self.bridge.cancel(self.ticket, 1);
    }
}

impl Peer {
    /// A direct call gets a distinct generation. No guest receives this ticket.
    pub(in super::super) async fn sdk_tool(
        &self,
        block: CallId,
        mut call: vis_contract::extensions::SessionToolRequest,
    ) -> Result<Value, vis_gateway_core::ApiError> {
        let missing = || {
            vis_gateway_core::ApiError::new(
                409,
                "inactive-session",
                "The session tool binding expired.",
            )
        };
        let binding = self.binding.lock().clone().ok_or_else(missing)?;
        let bridge = self.relay.current().ok_or_else(missing)?;
        use vis_contract::services::Service;
        if let Some(service) = Service::from_sdk(&call.name) {
            call.name = service.name().into();
            if matches!(service, Service::Doc | Service::Apropos) {
                call.args.insert(0, binding.catalog.discovery()?);
            }
        }
        let ticket = callbacks::Ticket {
            generation: NEXT_GENERATION.fetch_add(1, Ordering::SeqCst),
            eval: 0,
            revision: self.revision.load(Ordering::SeqCst),
        };
        let _guard = ScopeGuard(binding.scope.clone());
        binding.scope.set(Some(callbacks::EvalScope {
            ticket,
            block,
            catalog: binding.catalog,
            current: binding.current,
            stopped: Arc::new(|| false),
        }));
        let pending = PendingSdk { bridge, ticket };
        let (sender, receiver) = tokio::sync::oneshot::channel();
        let deadline = sdk_deadline(&call.name);
        let native = Service::named(&call.name).is_some();
        pending.bridge.invoke(
            callbacks::Invoke {
                ticket,
                id: 1,
                tool: call.name,
                args: vis_contract::services::Arguments {
                    positional: call.args,
                    named: call.kwargs,
                },
                fold_span: None,
            },
            Box::new(SdkReply { sender, native }),
        );
        tokio::time::timeout(deadline, receiver)
            .await
            .map_err(|_| {
                vis_gateway_core::ApiError::new(408, "tool-timeout", "Session tool timed out.")
            })?
            .map_err(|_| missing())?
    }
}

impl Peer {
    pub(in super::super) fn interrupt(&self) {
        self.interrupt_requested.store(true, Ordering::SeqCst);
        drop(self.session.interrupt(InterruptReason::User));
    }

    pub(in super::super) fn interrupted(&self) -> bool {
        self.interrupt_requested.load(Ordering::SeqCst)
    }

    pub(in super::super) fn bind(
        &self,
        host: &LazyWorker,
        bindings: Bindings,
        declarations: Arc<crate::host::runtime::catalog::Declarations>,
        shell: bool,
    ) -> io::Result<()> {
        let catalog = self
            .catalogs
            .lock()
            .resolve(&bindings, declarations, shell)
            .map_err(|error| io::Error::other(error.envelope().to_string()))?;
        let lease = host.lease.clone();
        let owner = host.facts.session.owner_id.clone();
        let sid = host.facts.session.id.clone();
        let epoch = host.facts.project_epoch;
        let (bridge, scope) = callbacks::start(callbacks::Ports {
            gateway: host.gateway.clone(),
            session: self.scope.session.clone(),
            activation: host.activation.clone(),
            namespace: self.scope.namespace.clone(),
            bindings,
            native: self.native.clone(),
            view_owner: format!("{}-peer-{}", self.scope.namespace.0, self.generation),
        });
        host.live.replace(Some(session_prompt::tool_list(&catalog)));
        self.binding.replace(Some(Binding {
            scope,
            catalog,
            // A callback asks before its work and again before its reply.
            current: Arc::new(move || {
                crate::host::project_work::accepts(&sid, epoch)
                    && may_answer(&lease, owner.as_deref())
            }),
        }));
        self.relay.set(Some(bridge));
        Ok(())
    }

    pub(in super::super) fn unbind(&self) {
        self.binding.replace(None);
        self.relay.set(None);
    }

    pub(in super::super) async fn configure(&self, context: Context) -> io::Result<()> {
        let revision = self
            .revision
            .load(Ordering::SeqCst)
            .checked_add(1)
            .ok_or_else(|| io::Error::other("Session revision limit reached."))?;
        let catalog = self
            .binding
            .lock()
            .as_ref()
            .ok_or_else(|| io::Error::other("The session peer has no binding."))?
            .catalog
            .clone();
        // Only an acknowledged catalog in this process can be retained. A failed
        // or cancelled update forces the next configure to send all declarations.
        let previous = self.configured.take();
        let current = Arc::downgrade(&catalog);
        let tools =
            (!self.session.reuses_tools() || !previous.ptr_eq(&current)).then(|| catalog.tools());
        let session = self.session.clone();
        blocking(move || {
            let deadline = deadline(CONTROL_LIMIT);
            session.configure(revision, &context, tools.as_deref(), deadline)
        })
        .await?;
        self.configured.set(current);
        self.revision.store(revision, Ordering::SeqCst);
        Ok(())
    }

    async fn restore(
        &self,
        store: &NativeStore,
        generation: &mut ledger::Generation,
    ) -> io::Result<()> {
        let session = self.session.clone();
        let codec = self.codec.clone();
        generation
            .restore(store, move |state| {
                let seal = Seal {
                    bytes: u64::try_from(state.len()).map_err(io::Error::other)?,
                    sha256: Sha256(sha256(state)),
                };
                session
                    .restore(state, seal, &codec, deadline(STATE_LIMIT))
                    .map_err(io::Error::other)
            })
            .await
    }
}

pub(in super::super) struct Live {
    pub peer: Arc<Peer>,
    checkpoint: ledger::Generation,
}

impl Live {
    pub(in super::super) async fn start(peer: Arc<Peer>, host: &LazyWorker) -> io::Result<Self> {
        let facts = &host.facts.session;
        let identity = CheckpointIdentity {
            owner: facts.owner_id.as_deref().unwrap_or("local").into(),
            session: facts.id.clone(),
            runtime: facts.runtime_id.clone(),
        };
        let approved = ledger::ApprovedCodec {
            runtime: identity.runtime.clone(),
            codec: CheckpointCodec {
                id: peer.codec.id.clone(),
                version: peer.codec.version,
            },
        };
        let mut checkpoint =
            ledger::Generation::claim(&host.store, &host.home, identity, approved).await?;
        let restored = peer.restore(&host.store, &mut checkpoint).await;
        restored.map_err(|error| {
            io::Error::new(error.kind(), format!("restore session checkpoint: {error}"))
        })?;
        Ok(Self { peer, checkpoint })
    }

    pub(in super::super) fn before_eval(&mut self) -> io::Result<()> {
        self.peer.interrupt_requested.store(false, Ordering::SeqCst);
        self.checkpoint.before_eval()
    }

    pub(in super::super) async fn settle(
        &mut self,
        host: &LazyWorker,
        reusable: bool,
        capture_cancel: Option<&tokio::sync::Notify>,
    ) -> io::Result<()> {
        self.checkpoint.settled(reusable)?;
        if reusable {
            let peer = self.peer.session.clone();
            let abort = || self.peer.session.abort();
            let interrupt = capture_cancel.map(|signal| ledger::CaptureInterrupt {
                signal,
                abort: &abort,
            });
            let omissions = self
                .checkpoint
                .capture(
                    &host.store,
                    host.turn_id.clone().unwrap_or_default(),
                    interrupt,
                    move |sink| {
                        let limit = u64::try_from(peer.limits().state_bytes);
                        peer.capture(
                            sink,
                            limit.map_err(io::Error::other)?,
                            deadline(STATE_LIMIT),
                        )
                        .map(|captured| captured.omissions)
                        .map_err(io::Error::other)
                    },
                )
                .await?;
            if !omissions.is_empty() {
                glog!(session = host.facts.session.id; "Session checkpoint omitted {} bindings", omissions.len());
            }
        }
        Ok(())
    }
}

struct Worker(Arc<Peer>);

impl RuntimeWorker for Worker {
    fn abort(&self) {
        self.0.session.abort();
    }
    fn is_active(&self) -> bool {
        self.0.session.is_active()
    }
    fn request(&self, op: Operation) -> RuntimeFuture<'_, Value> {
        Box::pin(async move {
            if let Operation::Cancel { .. } = op {
                return self
                    .0
                    .session
                    .interrupt(InterruptReason::User)
                    .map(Value::Bool)
                    .map_err(fault);
            }
            Err(fault("This operation is not part of the session peer."))
        })
    }

    #[expect(
        clippy::excessive_nesting,
        reason = "ticket admission must run on the blocking lane before the eval starts"
    )]
    fn eval_with_repair(&self, eval: Eval) -> RuntimeFuture<'_, (Evaluation, Option<String>)> {
        Box::pin(async move {
            let binding = self
                .0
                .binding
                .lock()
                .clone()
                .ok_or_else(|| fault("Missing peer bindings."))?;
            let _guard = ScopeGuard(binding.scope.clone());
            let source = eval.source;
            let session = self.0.session.clone();
            let (ticket_tx, ticket_rx) = tokio::sync::oneshot::channel();
            let (admit_tx, admit_rx) = mpsc::sync_channel(1);
            let pending = blocking(move || {
                session
                    .eval_with(&source, None, FOREGROUND, move |key| {
                        ticket_tx
                            .send(key)
                            .map_err(|_| SessionError::Lost("eval scope closed".into()))?;
                        admit_rx
                            .recv_timeout(CONTROL_LIMIT)
                            .map_err(|_| SessionError::Lost("eval scope not installed".into()))
                    })
                    .map(|report| evaluate(report, source))
            });
            tokio::pin!(pending);
            let key = tokio::select! {
                key = ticket_rx => key.ok(),
                result = &mut pending => return result.map_err(fault),
            };
            if let Some(key) = key {
                // Cancellation can race ticket reservation on the blocking lane.
                // Fence the reserved ticket before allowing it to reach the writer.
                if self.0.interrupt_requested.load(Ordering::SeqCst) {
                    self.0.interrupt();
                }
                let peer = self.0.clone();
                binding.scope.set(Some(callbacks::EvalScope {
                    ticket: key.into(),
                    block: CallId(eval.block),
                    catalog: binding.catalog,
                    current: binding.current,
                    stopped: Arc::new(move || peer.interrupted()),
                }));
                admit_tx.send(()).unwrap_or_default();
            }
            pending.await.map_err(fault)
        })
    }
}

struct ScopeGuard(callbacks::ScopeControl);
impl Drop for ScopeGuard {
    fn drop(&mut self) {
        self.0.set(None);
    }
}

async fn blocking<T: Send + 'static>(
    run: impl FnOnce() -> Result<T, SessionError> + Send + 'static,
) -> io::Result<T> {
    crate::host::spawn_blocking(run)
        .await
        .map_err(io::Error::other)?
        .map_err(io::Error::other)
}

fn deadline(duration: Duration) -> Instant {
    let now = Instant::now();
    now.checked_add(duration).unwrap_or(now)
}

fn fault(error: impl std::fmt::Display) -> Fault {
    Fault::new("session-peer", error.to_string())
}

fn evaluate(report: EvalReport, source: String) -> (Evaluation, Option<String>) {
    let mut stdout: String = report
        .output
        .into_iter()
        .map(|output| output.text)
        .collect();
    if report.truncated {
        stdout.push_str("\n[Output truncated.]\n");
    }
    if report.incomplete {
        stdout.push_str("\n[Output incomplete.]\n");
    }
    let (display, fault, change) = match report.result {
        Ok(answer) => (answer.display, answer.fault, answer.repair),
        Err(lost) => (
            None,
            Some(BlockFault::new("session-peer", lost.to_string())),
            None,
        ),
    };
    if let Some(display) = display {
        append_display(&mut stdout, display);
    }
    let cancelled = report.cancelled.map(|reason| match reason {
        InterruptReason::Deadline => {
            BlockFault::new("deadline", "The block passed its time limit.")
        }
        InterruptReason::User | InterruptReason::Stop => {
            BlockFault::new("interrupted", "The block was interrupted.")
        }
    });
    let error = cancelled.or(fault);
    let repaired = change.and_then(|change| repair(source, &change));
    (
        Evaluation {
            stdout,
            error,
            settled: report.reusable,
        },
        repaired,
    )
}

fn append_display(stdout: &mut String, display: String) {
    if stdout.is_empty() {
        *stdout = display;
    } else {
        stdout.push_str(&display);
    }
}

fn repair(mut source: String, change: &Repair) -> Option<String> {
    let place = change.start..change.end;
    source.get(place.clone())?;
    source.replace_range(place, &change.text);
    Some(source)
}

#[cfg(test)]
mod evaluation_tests {
    use super::*;
    use serde_json::json;
    use vis_contract::{
        open::Object,
        session_peer::{Answer, AnswerKind, EvalAnswer},
    };

    /// The answer of a peer with these fields too.
    fn answer(more: Object) -> EvalAnswer {
        let mut fields = json!({"status":"error","reusable":true,"last_seq":0,"truncated":false});
        fields.as_object_mut().unwrap().extend(more);
        let Some(Answer::Eval(answer)) = AnswerKind::Eval.read(fields) else {
            panic!("no eval answer");
        };
        *answer
    }

    fn report(result: Result<EvalAnswer, SessionError>) -> EvalReport {
        EvalReport {
            result,
            cancelled: None,
            reusable: true,
            output: Vec::new(),
            truncated: false,
            incomplete: false,
        }
    }

    #[test]
    fn repair_checks_byte_boundaries_and_reuses_source() {
        let mut source = String::with_capacity(64);
        source.push_str("λ(");
        let buffer = source.as_ptr();
        let change = |start, end, text: &str| Repair {
            start,
            end,
            text: text.into(),
        };
        let repaired = repair(source, &change(3, 3, ")")).unwrap();
        assert_eq!(repaired, "λ()");
        assert_eq!(repaired.as_ptr(), buffer);
        for (source, start, end) in [("x", 1, 0), ("x", 0, 2), (repaired.as_str(), 1, 2)] {
            assert_eq!(repair(source.into(), &change(start, end, "")), None);
        }
    }

    #[test]
    fn a_fault_keeps_its_place_and_the_code_outside_the_block() {
        let fault = json!({"code": "syntax", "message": "ZeroDivisionError: division by zero",
            "span": {"start": 1, "end": 4},
            "outside": {"name": "helper", "text": "def helper(): 1 / 0", "start_line": 1, "line": 1}});
        let answer = answer(Object::from_iter([("fault".into(), fault)]));
        let read = evaluate(report(Ok(answer)), "".into()).0.error.unwrap();
        assert_eq!(read.code, "syntax");
        assert_eq!(read.message, "ZeroDivisionError: division by zero");
        assert_eq!(json!(read.span), json!({"start": 1, "end": 4}));
        assert_eq!(read.outside.unwrap().text, "def helper(): 1 / 0");
    }

    #[test]
    fn sdk_deadline_covers_a_full_shell_wait() {
        use vis_contract::services::{SHELL_WAIT, shell::WAIT_MAX};
        assert_eq!(
            super::sdk_deadline(SHELL_WAIT).checked_sub(WAIT_MAX),
            Some(super::FOREGROUND)
        );
        assert_eq!(super::sdk_deadline("grep"), super::FOREGROUND);
    }

    #[test]
    fn a_cancelled_block_says_why_and_a_lost_peer_too() {
        let lost = || Err(SessionError::Lost("gone".into()));
        let code = |report| evaluate(report, "".into()).0.error.unwrap().code;
        assert_eq!(code(report(lost())), "session-peer");
        let late = EvalReport {
            cancelled: Some(InterruptReason::Deadline),
            ..report(lost())
        };
        assert_eq!(code(late), "deadline");
    }

    #[test]
    fn display_only_reuses_the_peer_buffer() {
        let more = [
            ("display".into(), "λ".repeat(32768).into()),
            ("value".into(), 42.into()),
        ];
        let answer = answer(Object::from_iter(more));
        let display = answer.display.as_ref().unwrap().as_ptr();
        let (evaluation, repaired) = evaluate(report(Ok(answer)), "".into());
        assert_eq!(evaluation.stdout.as_ptr(), display);
        assert_eq!((evaluation.error, repaired), (None, None));
    }
}

#[cfg(all(test, feature = "identity-bootstrap"))]
mod access_tests {
    use crate::host::runtime::{member, retained::Cache};

    #[test]
    fn a_removed_person_gets_no_answer_from_a_running_block() {
        let cache = Cache::default();
        let (lease, _) = cache.checkout("s");
        let (bob, alice) = ("row-of-bob-in-a-running-block", "local");
        let seen = || [bob, alice].map(|owner| super::may_answer(&lease, Some(owner)));
        assert_eq!(seen(), [true, true]);
        member::end(bob);
        assert_eq!(seen(), [false, true]);
        // A worker that was replaced answers nobody.
        let _next = cache.checkout("s");
        assert_eq!(seen(), [false, false]);
    }
}
