use crate::native::{FileAuthority, Scope};
use crate::{
    Activity, AttachmentDraft, Attachments, Caller, Clock, Error, FileVerb, Listing, MediaInfo,
    Random, TaskNumber, Tools,
    native::{Launcher, NativeFiles, NativeProcesses, NativeSearch, ProcessLog},
};
use serde::Deserialize;
use serde_json::Value;
use std::{
    fmt,
    future::Future,
    io,
    sync::{
        Arc, Mutex,
        atomic::{AtomicBool, AtomicU64, Ordering},
        mpsc,
    },
    task::{Poll, Waker},
    thread,
};
use vis_codec::{future::BoxFuture, lock::Lock, signal::Signal};
use vis_contract::{
    activity::{Projection, Row, State},
    shell::ShellResult,
    steps::FaultDetail,
};
use vis_engine::{
    driver::{self, Invocation, Tools as _},
    transcript::ToolResult,
};
use vis_gateway_core::{
    ApiError,
    services::{ShellCall, WorkAnswer, WorkCall},
};
use vis_guest::jail::files::Authority;
use vis_guest::native::{CallbackCancel, HostCalls, HostFailure, HostRequest};
use vis_guest::{
    CallId, HostResult,
    runtime::{Descriptor, Eval, Evaluation, Fault, Object, Role, Runtime, RuntimeWorker},
};

mod shell_context;
pub use shell_context::ShellContext;

pub type RuntimeFactory = Box<dyn FnOnce(Arc<dyn HostCalls>) -> Box<dyn Runtime> + Send>;

/// The host supplies live authority and native service adapters. Read-only calls use the
/// callback threads. The dispatcher owns shell, edit and attachment state.
#[expect(
    missing_debug_implementations,
    reason = "trait object fields have no Debug"
)]
pub struct ToolPorts {
    pub authority: Arc<dyn Authority + Send + Sync>,
    pub random: Box<dyn Random + Send + Sync>,
    pub clock: Box<dyn Clock + Send + Sync>,
    pub shell: Option<(Box<dyn Launcher + Send>, std::path::PathBuf)>,
    pub bridge: Option<std::path::PathBuf>,
    pub shell_logs: Option<Box<ProcessLog>>,
    pub task_number: Option<Box<TaskNumber>>,
    pub shell_context: Option<ShellContext>,
    pub attachments: Option<Box<dyn Attachments + Send>>,
    /// A separate registry for bootstrap services and non-tool callbacks.
    pub other_callbacks: Option<Arc<dyn HostCalls>>,
    /// The skill view of the session. Without it, `doc` and `apropos` read
    /// every skill file and no package skill.
    pub skills: Option<crate::native::SkillGate>,
}

/// Data for the gateway's Activity publisher. Keep these records out of the
/// model reply; the publisher still checks the run when it writes them.
#[derive(Clone, Debug)]
pub enum ActivityRecord {
    Listing {
        listings: Vec<Listing>,
        patterns: Vec<Option<String>>,
    },
    /// The state of a command, and its output so far.
    Shell(Box<ShellResult>, String),
    /// One finished call of a file or search verb, as its Activity row.
    Row(Box<Row>),
}

impl ActivityRecord {
    /// The Activity row that a client shows for this record.
    fn row(&self) -> Row {
        match self {
            Self::Listing { listings, .. } => crate::activity_rows::listing(listings),
            Self::Shell(result, output) => crate::activity_rows::shell(result, output),
            Self::Row(row) => (**row).clone(),
        }
    }
}

// Host callbacks run on other threads. Only the evaluation future publishes
// their updates, in order, before returning the final block result.
#[derive(Default)]
struct PendingActivity {
    events: std::collections::VecDeque<ActivityRecord>,
    waiter: Option<Waker>,
}

#[derive(Default)]
struct BlockActivity(Vec<Row>);

impl BlockActivity {
    fn record(&mut self, event: &ActivityRecord) -> bool {
        let shell = matches!(event, ActivityRecord::Shell(..));
        let row = event.row();
        if shell
            && row.handle_id.is_some()
            && let Some(slot) = self
                .0
                .iter_mut()
                .find(|old| old.state == State::Running && old.handle_id == row.handle_id)
        {
            *slot = row;
        } else {
            self.0.push(row);
        }
        shell
    }

    fn finish(mut self) -> Option<Projection> {
        // A background launch can outlive the block. The launch succeeded,
        // but the process has no exit code yet. Its handle owns later waits.
        for row in &mut self.0 {
            if row.state == State::Running {
                row.state = State::Succeeded;
            }
        }
        crate::activity_rows::projection(self.0)
    }
}

impl PendingActivity {
    /// Run `evaluation` and publish the rows of the block while it runs. The evaluation goes on
    /// during a publication. The updates of that time go out together in the next one, so a
    /// block with hundreds of commands does not send all its rows for each of them.
    async fn follow<'a, T>(
        queue: &Mutex<Self>,
        evaluation: impl Future<Output = T>,
        mut publish: impl FnMut(Projection) -> BoxFuture<'a, ()>,
    ) -> (T, Option<Projection>) {
        let mut evaluation = std::pin::pin!(evaluation);
        let mut activity = BlockActivity::default();
        let mut result = None;
        let mut sending: Option<BoxFuture<'a, ()>> = None;
        let mut has_news = false;
        let value = std::future::poll_fn(|cx| {
            if result.is_none()
                && let Poll::Ready(value) = evaluation.as_mut().poll(cx)
            {
                result = Some(value);
            }
            {
                let mut pending = queue
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner);
                for event in pending.events.drain(..) {
                    has_news |= activity.record(&event);
                }
                pending.waiter = Some(cx.waker().clone());
            }
            loop {
                if let Some(publication) = &mut sending {
                    std::task::ready!(publication.as_mut().poll(cx));
                    sending = None;
                }
                if !std::mem::take(&mut has_news) {
                    return result.take().map_or(Poll::Pending, Poll::Ready);
                }
                sending = crate::activity_rows::projection(activity.0.clone()).map(&mut publish);
            }
        })
        .await;
        (value, activity.finish())
    }
}

struct Lease {
    id: CallId,
    revoked: Signal,
    activity: Mutex<PendingActivity>,
    attachments: Mutex<Vec<Value>>,
}
impl Lease {
    fn revoked(&self) -> bool {
        self.revoked.is_set()
    }
}

type Active = Arc<Mutex<Option<Arc<Lease>>>>;

enum Command {
    Call {
        lease: Arc<Lease>,
        caller: Caller,
        name: String,
        args: Box<vis_guest::HostArguments>,
        cancel: CallbackCancel,
        reply: mpsc::Sender<Option<HostResult>>,
    },
    Sdk(Box<Sdk>),
    ShutDown,
}

enum ActorCall {
    Shell(ShellCall),
    Work(WorkCall),
    SampleShells,
    ShellIdle,
    ShellRuns(String),
}

/// The answer to an [`ActorCall`].
enum ActorAnswer {
    Shell(Value),
    Work(WorkAnswer),
    Sampled,
    /// To `ShellIdle` and `ShellRuns`.
    Is(bool),
}

impl ActorAnswer {
    /// What the shell gave back to its caller.
    fn shell(self) -> Result<Value, ApiError> {
        if let Self::Shell(value) = self {
            Ok(value)
        } else {
            Err(unavailable())
        }
    }

    fn work(self) -> Result<WorkAnswer, ApiError> {
        if let Self::Work(answer) = self {
            Ok(answer)
        } else {
            Err(unavailable())
        }
    }
}

struct Sdk {
    call: ActorCall,
    reply: Arc<Mutex<Reply>>,
    cancelled: Signal,
}

#[derive(Default)]
struct Reply {
    answer: Option<Result<ActorAnswer, ApiError>>,
    waiter: Option<Waker>,
}

impl Drop for Sdk {
    fn drop(&mut self) {
        let waiter = {
            let mut reply = self
                .reply
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            if reply.answer.is_none() {
                reply.answer = Some(Err(unavailable()));
            }
            reply.waiter.take()
        };
        if let Some(waiter) = waiter {
            waiter.wake();
        }
    }
}

struct Host {
    scope: Scope,
    files: Arc<FileTools>,
    active: Active,
    commands: mpsc::Sender<Command>,
    other: Option<Arc<dyn HostCalls>>,
}

impl HostCalls for Host {
    fn call(
        &self,
        request: HostRequest,
        cancel: CallbackCancel,
    ) -> Result<HostResult, HostFailure> {
        if request.caller != self.scope.namespace || cancel.is_cancelled() {
            return Err(HostFailure);
        }
        let call = request.active_block.clone();
        let lease = self
            .active
            .lock()
            .map_err(|_| HostFailure)?
            .clone()
            .ok_or(HostFailure)?;
        if lease.revoked() || lease.id != call {
            return Err(HostFailure);
        }
        let caller = Caller {
            session: self.scope.session.clone(),
            namespace: request.caller.clone(),
            call: Some(call),
        };
        if let Some(other) = self.other.as_ref().filter(|other| other.claims(&request)) {
            return other.call(request, cancel);
        }
        if read_only(&request) {
            return self
                .files
                .call(&self.scope, &lease, &caller, request, &cancel);
        }
        let (reply, result) = mpsc::channel();
        self.commands
            .send(Command::Call {
                lease: Arc::clone(&lease),
                caller,
                name: request.tool.clone(),
                args: Box::new(request.arguments.clone()),
                cancel: cancel.clone(),
                reply,
            })
            .map_err(|_| HostFailure)?;
        match result.recv().map_err(|_| HostFailure)? {
            Some(result) => Ok(result),
            None if !lease.revoked() && !cancel.is_cancelled() => self
                .other
                .as_ref()
                .ok_or(HostFailure)?
                .call(request, cancel),
            None => Err(HostFailure),
        }
    }
}

#[derive(Default)]
struct Reports(Lock<Option<Arc<Lease>>>);
impl Reports {
    fn append(&self, record: ActivityRecord) {
        if let Some(lease) = self.0.lock().as_ref().filter(|x| !x.revoked()) {
            let waiter = {
                let mut pending = lease
                    .activity
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner);
                pending.events.push_back(record);
                pending.waiter.take()
            };
            if let Some(waiter) = waiter {
                waiter.wake();
            }
        }
    }
}
impl Activity for Reports {
    fn listing(&self, _caller: &Caller, listings: &[Listing], patterns: &[Option<String>]) {
        self.append(ActivityRecord::Listing {
            listings: listings.to_vec(),
            patterns: patterns.to_vec(),
        });
    }
    fn shell(&self, _caller: &Caller, result: &ShellResult, output: &str) {
        self.append(ActivityRecord::Shell(
            Box::new(result.clone()),
            output.into(),
        ));
    }
    fn call(&self, _caller: &Caller, row: Row) {
        self.append(ActivityRecord::Row(Box::new(row)));
    }
}

struct AttachmentOutput<'a>(&'a dyn Attachments, &'a Reports);
impl Attachments for AttachmentOutput<'_> {
    fn classify(&self, name: &str, data: &[u8], explicit: Option<&str>) -> MediaInfo {
        self.0.classify(name, data, explicit)
    }
    fn classify_with_hint(
        &self,
        name: &str,
        data: &[u8],
        explicit: Option<&str>,
        hint: Option<&str>,
    ) -> MediaInfo {
        self.0.classify_with_hint(name, data, explicit, hint)
    }
    fn record(
        &self,
        caller: &Caller,
        draft: AttachmentDraft,
    ) -> Result<(Value, Option<String>), Error> {
        let model = draft.audience != "user";
        let result = self.0.record(caller, draft)?;
        if model && let Some(lease) = self.1.0.lock().as_ref().filter(|x| !x.revoked()) {
            lease
                .attachments
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .push(result.0.clone());
        }
        Ok(result)
    }
    fn rows(&self, caller: &Caller, outside: bool) -> Result<Vec<Value>, Error> {
        self.0.rows(caller, outside)
    }
    fn bytes(&self, caller: &Caller, row: &Value) -> Result<Option<Vec<u8>>, Error> {
        self.0.bytes(caller, row)
    }
    fn reinspect(&self, caller: &Caller, row: &Value) -> Result<bool, Error> {
        self.0.reinspect(caller, row)
    }
    fn app(&self, caller: &Caller, value: &Value) -> Result<Value, Error> {
        self.0.app(caller, value)
    }
}

/// The verb of a file call. The arguments stay unread: an edit can be long.
#[derive(Deserialize)]
struct CalledVerb {
    tool: FileVerb,
}

/// Only callers of these verbs may use a per-call dispatcher. Page replay can
/// also run shell operations, so it stays on the stateful dispatcher.
fn read_only(request: &HostRequest) -> bool {
    match request.tool.as_str() {
        "show" | "grep" | "ls" | "doc" | "apropos" | "__vis_ls_page__" => true,
        "__vis_file_call__" => request
            .arguments
            .args
            .first()
            .and_then(|call| CalledVerb::deserialize(call).ok())
            .is_some_and(|call| matches!(call.tool, FileVerb::Show)),
        _ => false,
    }
}

struct FileTools {
    authority: Arc<dyn Authority + Send + Sync>,
    random: Box<dyn Random + Send + Sync>,
    clock: Box<dyn Clock + Send + Sync>,
    library: crate::native::NativeLibrary,
    pages: crate::Pages,
}

impl FileTools {
    fn call(
        &self,
        scope: &Scope,
        lease: &Arc<Lease>,
        caller: &Caller,
        request: HostRequest,
        cancel: &CallbackCancel,
    ) -> Result<HostResult, HostFailure> {
        let reports = Reports(Lock::new(Some(Arc::clone(lease))));
        self.with_tools(scope, &reports, |mut tools| {
            run_call(
                &mut tools,
                scope,
                lease,
                caller,
                &request.tool,
                request.arguments,
                cancel,
            )
        })
        .filter(|_| !lease.revoked() && !cancel.is_cancelled())
        .ok_or(HostFailure)
    }

    fn with_tools<R>(
        &self,
        scope: &Scope,
        reports: &Reports,
        run: impl FnOnce(Tools<'_>) -> R,
    ) -> R {
        let authority = FileAuthority {
            scope,
            live: self.authority.as_ref(),
        };
        let files = NativeFiles::new(&authority, self.random.as_ref());
        let search = NativeSearch::new(scope.root.clone(), &authority, &files, self.clock.as_ref());
        let mut tools = Tools::new(&files, &authority, self.random.as_ref())
            .with_display_home(&scope.home)
            .with_search(&search, self.clock.as_ref())
            .with_activity(reports)
            .with_library(&self.library);
        tools.pages = self.pages.clone();
        run(tools)
    }
}

struct StatefulPorts {
    shell: Option<(Box<dyn Launcher + Send>, std::path::PathBuf)>,
    bridge: Option<std::path::PathBuf>,
    shell_logs: Option<Box<ProcessLog>>,
    task_number: Option<Box<TaskNumber>>,
    attachments: Option<Box<dyn Attachments + Send>>,
}

impl ToolPorts {
    fn split(self, scope: &Scope) -> (Arc<FileTools>, StatefulPorts) {
        let files = Arc::new(FileTools {
            authority: self.authority,
            random: self.random,
            clock: self.clock,
            library: crate::native::NativeLibrary {
                manual: crate::native::manual_dir(),
                root: scope.root.clone(),
                home: scope.home.clone(),
                skills: self.skills,
            },
            pages: crate::Pages::default(),
        });
        let stateful = StatefulPorts {
            shell: self.shell,
            bridge: self.bridge,
            shell_logs: self.shell_logs,
            task_number: self.task_number,
            attachments: self.attachments,
        };
        (files, stateful)
    }
}

fn serve(
    scope: &Scope,
    files: &FileTools,
    ports: StatefulPorts,
    input: &mpsc::Receiver<Command>,
    context: Option<shell_context::Registration>,
) {
    let reports = Reports::default();
    files.with_tools(scope, &reports, |dispatcher| {
        serve_state(
            scope,
            ports,
            input,
            context,
            files.clock.as_ref(),
            &reports,
            dispatcher,
        );
    });
}

fn serve_state(
    scope: &Scope,
    ports: StatefulPorts,
    input: &mpsc::Receiver<Command>,
    context: Option<shell_context::Registration>,
    clock: &dyn Clock,
    reports: &Reports,
    dispatcher: Tools<'_>,
) {
    let processes = ports.shell.as_ref().map(|(launcher, path)| {
        NativeProcesses::new(launcher.as_ref(), path.clone())
            .with_bridge(ports.bridge)
            .with_resources(context.as_ref().map(shell_context::Registration::resources))
            .with_log_files(ports.shell_logs.as_deref())
    });
    let attachment = ports
        .attachments
        .as_deref()
        .map(|store| AttachmentOutput(store, reports));
    let dispatcher = if let Some(reserve) = ports.task_number.as_deref() {
        dispatcher.with_task_number(reserve)
    } else {
        dispatcher
    };
    let dispatcher = if let Some(processes) = &processes {
        dispatcher.with_processes(processes, clock)
    } else {
        dispatcher
    };
    let mut dispatcher = if let Some(attachment) = &attachment {
        dispatcher.with_attachments(attachment)
    } else {
        dispatcher
    };
    let sample = |dispatcher: &Tools<'_>, settle: bool| {
        if let (Some(context), Some(processes)) = (&context, &processes) {
            if settle {
                processes.settle();
            }
            context.record(|| crate::shell::context::collect(dispatcher, &scope.session));
        }
    };
    while let Ok(command) = input.recv() {
        let command = match command {
            Command::Sdk(sdk) => {
                if !sdk.cancelled.is_set() {
                    serve_sdk(&mut dispatcher, scope, &sdk, &sample, processes.as_ref());
                }
                continue;
            }
            command => command,
        };
        let Command::Call {
            lease,
            caller,
            name,
            args,
            cancel,
            reply,
        } = command
        else {
            break;
        };
        if lease.revoked() || cancel.is_cancelled() {
            continue;
        }
        reports.0.replace(Some(Arc::clone(&lease)));
        let result = run_call(
            &mut dispatcher,
            scope,
            &lease,
            &caller,
            &name,
            *args,
            &cancel,
        );
        reports.0.replace(None);
        if !lease.revoked() && !cancel.is_cancelled() {
            let _ = reply.send(result);
        }
    }
    sample(&dispatcher, true);
    drop(context);
    dispatcher.close();
}

fn serve_sdk(
    dispatcher: &mut Tools<'_>,
    scope: &Scope,
    sdk: &Sdk,
    sample: &impl Fn(&Tools<'_>, bool),
    processes: Option<&NativeProcesses<'_>>,
) {
    let caller = Caller {
        session: scope.session.clone(),
        namespace: scope.namespace.clone(),
        call: None,
    };
    let result = match &sdk.call {
        ActorCall::Shell(call) => dispatcher
            .sdk_shell(&caller, call.clone(), [sdk.cancelled.clone()])
            .map(ActorAnswer::Shell),
        ActorCall::ShellIdle => {
            let is_idle = processes.is_none_or(NativeProcesses::is_idle);
            Ok(ActorAnswer::Is(is_idle))
        }
        ActorCall::ShellRuns(id) => dispatcher.sdk_shell_runs(&caller, id).map(ActorAnswer::Is),
        ActorCall::SampleShells => {
            sample(dispatcher, false);
            Ok(ActorAnswer::Sampled)
        }
        ActorCall::Work(call) => {
            let result = dispatcher.managed_work(&scope.session, call.clone());
            if matches!(call, WorkCall::OwnerEnded) {
                sample(dispatcher, true);
            }
            result.map(ActorAnswer::Work)
        }
    };
    sdk.reply
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
        .answer = Some(result);
}

fn run_call(
    tools: &mut Tools<'_>,
    scope: &Scope,
    lease: &Arc<Lease>,
    caller: &Caller,
    name: &str,
    args: vis_guest::HostArguments,
    cancel: &CallbackCancel,
) -> Option<HostResult> {
    if lease.revoked() || cancel.is_cancelled() {
        return None;
    }
    let ends = [lease.revoked.clone(), cancel.signal()];
    tools
        .call_with_cancel(caller, name, args, ends)
        .map(|mut result| {
            crate::tilde_result(&mut result, &scope.home);
            result
        })
}

struct Dispatcher {
    commands: mpsc::Sender<Command>,
    thread: Option<thread::JoinHandle<()>>,
}
impl Drop for Dispatcher {
    fn drop(&mut self) {
        let _ = self.commands.send(Command::ShutDown);
        // Joining a host callback here could block a worker thread.
        // The channel closes the actor and the actor reaps the shell processes.
        self.thread.take();
    }
}

/// Implements the engine tool port for one admitted session and namespace.
pub struct Session {
    worker: Box<dyn RuntimeWorker>,
    dispatcher: Dispatcher,
    active: Active,
    stopped: AtomicBool,
    sequence: AtomicU64,
    session: String,
    tool_name: String,
    limits: Object,
}

impl fmt::Debug for Session {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("Session")
            .field("session", &self.session)
            .field("tool_name", &self.tool_name)
            .finish_non_exhaustive()
    }
}

impl Session {
    pub async fn start(
        scope: Scope,
        ports: ToolPorts,
        factory: RuntimeFactory,
        descriptor: Descriptor,
        tool_name: String,
        limits: Object,
    ) -> Result<Self, Fault> {
        let active = Active::default();
        let session = scope.session.clone();
        let (dispatcher, host) = Dispatcher::start(scope, ports, Arc::clone(&active))?;
        let worker = factory(host).start(descriptor, Role::Session).await?;
        Ok(Self {
            worker,
            dispatcher,
            active,
            stopped: AtomicBool::new(false),
            sequence: AtomicU64::new(0),
            session,
            tool_name,
            limits,
        })
    }

    pub fn is_stopped(&self) -> bool {
        self.stopped.load(Ordering::SeqCst)
    }

    /// Evaluate a block and report any source repair made by the peer.
    async fn evaluate(
        &self,
        block: String,
        source: String,
    ) -> Result<(Evaluation, Option<String>), Fault> {
        self.worker
            .eval_with_repair(Eval {
                block,
                source,
                limits: self.limits.clone(),
            })
            .await
    }

    /// Bind host declarations through the neutral worker port before the turn.
    pub fn worker(&self) -> &dyn RuntimeWorker {
        self.worker.as_ref()
    }

    /// The caller must be a live SDK principal for this exact session actor.
    /// Keep a separate actor per principal; do not share an SDK namespace.
    pub async fn sdk_shell(&self, call: ShellCall) -> Result<Value, ApiError> {
        self.actor_call(ActorCall::Shell(call)).await?.shell()
    }

    /// Use the exact session actor from the host registry.
    pub async fn managed_work(&self, call: WorkCall) -> Result<WorkAnswer, ApiError> {
        self.actor_call(ActorCall::Work(call)).await?.work()
    }

    async fn actor_call(&self, call: ActorCall) -> Result<ActorAnswer, ApiError> {
        if self.stopped.load(Ordering::SeqCst) {
            return Err(unavailable());
        }
        self.dispatcher.request(call).await
    }

    pub fn session_id(&self) -> &str {
        &self.session
    }

    fn stop_now(&self) {
        if !self.stopped.swap(true, Ordering::SeqCst) {
            let _ = self.dispatcher.commands.send(Command::ShutDown);
            self.worker.abort();
        }
    }
}

/// One caller's process registry, with no guest callback or guest runtime.
#[cfg(any(target_os = "macos", target_os = "linux", windows))]
#[expect(
    missing_debug_implementations,
    reason = "trait object fields have no Debug"
)]
pub struct ShellActor(Dispatcher);

#[cfg(any(target_os = "macos", target_os = "linux", windows))]
impl ShellActor {
    pub fn start(scope: Scope, ports: ToolPorts) -> io::Result<Self> {
        let (commands, input) = mpsc::channel();
        let context = ports
            .shell_context
            .as_ref()
            .map(|view| view.register(&scope.session, &commands, false));
        let (files, stateful) = ports.split(&scope);
        let thread = thread::Builder::new()
            .name("vis-sdk-shell".into())
            .spawn(move || {
                let scratch = scope.scratch.clone();
                serve(&scope, &files, stateful, &input, context);
                if let Some(path) = scratch {
                    let _ = std::fs::remove_dir_all(path);
                }
            })?;
        Ok(Self(Dispatcher {
            commands,
            thread: Some(thread),
        }))
    }

    /// Check process liveness on the actor thread, behind any queued calls.
    pub async fn is_idle(&self) -> bool {
        matches!(
            self.0.request(ActorCall::ShellIdle).await,
            Ok(ActorAnswer::Is(true))
        )
    }

    pub async fn shell(&self, call: ShellCall) -> Result<Value, ApiError> {
        self.0.request(ActorCall::Shell(call)).await?.shell()
    }

    /// Whether the process with this id still runs. This reads no output.
    pub async fn runs(&self, id: &str) -> Result<bool, ApiError> {
        let answer = self.0.request(ActorCall::ShellRuns(id.to_owned())).await?;
        Ok(matches!(answer, ActorAnswer::Is(true)))
    }

    pub async fn work(&self, call: WorkCall) -> Result<WorkAnswer, ApiError> {
        self.0.request(ActorCall::Work(call)).await?.work()
    }
}

impl Dispatcher {
    fn start(
        scope: Scope,
        mut ports: ToolPorts,
        active: Active,
    ) -> Result<(Self, Arc<Host>), Fault> {
        let (commands, input) = mpsc::channel();
        let context = ports
            .shell_context
            .as_ref()
            .map(|view| view.register(&scope.session, &commands, true));
        let other = ports.other_callbacks.take();
        let (files, stateful) = ports.split(&scope);
        let host = Arc::new(Host {
            scope: scope.clone(),
            files: Arc::clone(&files),
            active,
            commands: commands.clone(),
            other,
        });
        let thread = thread::Builder::new()
            .name("vis-tools-session".into())
            .spawn(move || serve(&scope, &files, stateful, &input, context))
            .map_err(io_fault)?;
        Ok((
            Self {
                commands,
                thread: Some(thread),
            },
            host,
        ))
    }

    async fn request(&self, call: ActorCall) -> Result<ActorAnswer, ApiError> {
        Self::ask(&self.commands, call).await
    }

    async fn ask(
        commands: &mpsc::Sender<Command>,
        call: ActorCall,
    ) -> Result<ActorAnswer, ApiError> {
        let reply = Arc::new(Mutex::new(Reply::default()));
        let cancelled = CancelOnDrop(Signal::default());
        commands
            .send(Command::Sdk(Box::new(Sdk {
                call,
                reply: Arc::clone(&reply),
                cancelled: cancelled.0.clone(),
            })))
            .map_err(|_| unavailable())?;
        std::future::poll_fn(move |cx| {
            let mut reply = reply
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            if let Some(answer) = reply.answer.take() {
                Poll::Ready(answer)
            } else {
                reply.waiter = Some(cx.waker().clone());
                Poll::Pending
            }
        })
        .await
    }
}

impl Drop for Session {
    fn drop(&mut self) {
        self.stop_now();
    }
}

struct InvocationGuard<'a> {
    session: &'a Session,
    lease: Arc<Lease>,
    finished: bool,
}
impl Drop for InvocationGuard<'_> {
    fn drop(&mut self) {
        self.lease.revoked.set();
        // Stop first: the next call then sees a busy or a stopped session.
        if !self.finished {
            self.session.stop_now();
        }
        *self
            .session
            .active
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = None;
    }
}

impl driver::Tools for Session {
    fn preflight(&self, invocation: &Invocation) -> Option<String> {
        if invocation.run.session_id != self.session || invocation.call.name != self.tool_name {
            return Some("This tool cannot run in this session.".into());
        }
        self.stopped
            .load(Ordering::SeqCst)
            .then(|| "The session worker was stopped.".into())
    }

    fn run(&self, invocation: Invocation) -> BoxFuture<'_, ToolResult> {
        self.run_with_activity(invocation, |_| Box::pin(async {}))
    }
}

impl Session {
    /// Start the lease of one call. A refusal says whether it is fatal.
    fn admit(&self, invocation: &Invocation) -> Result<Arc<Lease>, (&'static str, bool)> {
        // The number changes only under this lock, so two calls never share an ID.
        let mut active = self
            .active
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if active.is_some() {
            return Err(("The session worker is busy.", false));
        }
        let sequence = self
            .sequence
            .load(Ordering::SeqCst)
            .checked_add(1)
            .ok_or(("Tool call limit reached.", true))?;
        self.sequence.store(sequence, Ordering::SeqCst);
        let lease = Arc::new(Lease {
            // The shell names its logs after the block that started them.
            id: CallId(format!(
                "turn-{}-step-{}-form-{}-{sequence}",
                invocation.run.turn_id,
                invocation.iteration,
                invocation.index.saturating_add(1)
            )),
            revoked: Signal::default(),
            activity: Mutex::default(),
            attachments: Mutex::default(),
        });
        *active = Some(Arc::clone(&lease));
        Ok(lease)
    }

    pub fn run_with_activity<'a>(
        &'a self,
        invocation: Invocation,
        publish: impl Fn(Projection) -> BoxFuture<'a, ()> + Send + 'a,
    ) -> BoxFuture<'a, ToolResult> {
        Box::pin(async move {
            if let Some(error) = self.preflight(&invocation) {
                return failed(error, true);
            }
            let lease = match self.admit(&invocation) {
                Ok(lease) => lease,
                Err((error, fatal)) => return failed(error.into(), fatal),
            };
            let mut guard = InvocationGuard {
                session: self,
                lease: Arc::clone(&lease),
                finished: false,
            };
            let source = repair_source(invocation.call.input, &invocation.source);
            let (result, activity) = PendingActivity::follow(
                &lease.activity,
                self.evaluate(lease.id.0.clone(), invocation.source),
                publish,
            )
            .await;
            let (mut result, repaired) = match result {
                Ok(ran) => ran,
                Err(error) => return eval_failed(error),
            };
            let detail = result
                .error
                .as_ref()
                .and_then(|fault| fault_detail(fault, is_moved(&source, repaired.as_deref())));
            if let Some(repaired) = &repaired {
                result.stdout.insert_str(0, &repair_note(&source, repaired));
            }
            if !result.settled {
                return ToolResult {
                    is_repaired: repaired.is_some(),
                    ..unsettled(result, detail)
                };
            }
            guard.finished = true;
            drop(guard);
            ToolResult {
                is_repaired: repaired.is_some(),
                stdout: Some(result.stdout),
                is_timeout: result
                    .error
                    .as_ref()
                    .is_some_and(|fault| fault.code == "deadline"),
                result_detail: detail,
                error: result.error.map(|fault| fault.message),
                activity,
                attachments: std::mem::take(
                    &mut *lease
                        .attachments
                        .lock()
                        .unwrap_or_else(std::sync::PoisonError::into_inner),
                ),
                ..ToolResult::default()
            }
        })
    }
}

struct CancelOnDrop(Signal);
impl Drop for CancelOnDrop {
    fn drop(&mut self) {
        self.0.set();
    }
}

fn unavailable() -> ApiError {
    ApiError::new(
        503,
        "shell-unavailable",
        "The Bash session actor is not available.",
    )
}

// The engine already put the source in the call input under a runtime-specific key.
// Direct callers may omit it. Keep an exact original for the repair note either way.
fn repair_source(input: Value, source: &str) -> String {
    if let Value::Object(fields) = input {
        for (_, value) in fields {
            if let Value::String(text) = value
                && text == source
            {
                return text;
            }
        }
    }
    source.to_owned()
}

/// The line that opens the output of a block that the runtime repaired. The model
/// then knows that other source ran and can write complete code next time.
fn repair_note(source: &str, replacement: &str) -> String {
    let mut note = String::from("Vis repaired this block before running it.");
    if let Some(added) = replacement.strip_prefix(source) {
        note.push_str(&format!(" It added `{}` at the end.", added.trim()));
    }
    note.push('\n');
    note
}

/// The data of a fault that the model may see: the part of the block that failed, and the code
/// outside it.
fn fault_detail(fault: &Fault, is_moved: bool) -> Option<FaultDetail> {
    let FaultDetail { span, outside } = FaultDetail::deserialize(fault.data.as_ref()?).ok()?;
    let span = span.filter(|span| !is_moved && span.start <= span.end);
    (span.is_some() || outside.is_some()).then_some(FaultDetail { span, outside })
}

/// A span counts bytes of the code that ran. It fits the original code only if the repair
/// added text at its end.
fn is_moved(source: &str, repaired: Option<&str>) -> bool {
    repaired.is_some_and(|code| !code.starts_with(source))
}

fn unsettled(result: Evaluation, detail: Option<FaultDetail>) -> ToolResult {
    ToolResult {
        stdout: Some(result.stdout),
        is_timeout: result
            .error
            .as_ref()
            .is_some_and(|fault| fault.code == "timeout"),
        result_detail: detail,
        error: Some(result.error.map_or_else(
            || "The session worker did not settle the block.".into(),
            |fault| fault.message,
        )),
        fatal: true,
        ..ToolResult::default()
    }
}

/// A block whose worker did not stop after its deadline. The worker is gone, so
/// the next block starts a new one from the last saved state. The turn goes on.
const WORKER_TIMEOUT: &str = "The block passed its time limit and did not stop, so Vis \
     stopped its session worker. The next block starts a new worker from the state saved \
     after the last finished block: names set since then are gone, and the shells of the \
     stopped worker were stopped. Start long work in the background and wait for it in a \
     later block.";

fn eval_failed(error: Fault) -> ToolResult {
    if matches!(error.code.as_str(), "runtime-timeout" | "deadline") {
        return ToolResult {
            is_timeout: true,
            ..failed(WORKER_TIMEOUT.into(), false)
        };
    }
    failed(error.message, true)
}

fn failed(error: String, fatal: bool) -> ToolResult {
    ToolResult {
        error: Some(error),
        fatal,
        ..ToolResult::default()
    }
}

fn io_fault(error: io::Error) -> Fault {
    Fault {
        code: "tools_start".into(),
        message: error.to_string(),
        data: None,
    }
}

#[cfg(test)]
mod evaluation_tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn shell_updates_wake_the_block_and_keep_the_same_rows_through_output() {
        use serde_json::json;
        use std::sync::atomic::Ordering;
        use std::task::{Context, Wake};
        use vis_contract::shell::ShellStatus;

        #[derive(Default)]
        struct Signal(AtomicBool);
        impl Wake for Signal {
            fn wake(self: Arc<Self>) {
                self.0.store(true, Ordering::Release);
            }
        }
        let signal = Arc::new(Signal::default());
        let waker = Waker::from(signal.clone());
        let mut cx = Context::from_waker(&waker);
        let lease = Arc::new(Lease {
            id: CallId("block".into()),
            revoked: Default::default(),
            activity: Mutex::default(),
            attachments: Mutex::default(),
        });
        let reports = Reports(Lock::new(Some(lease.clone())));
        let views = Lock::new(Vec::new());
        let done = AtomicBool::new(false);
        let evaluation = std::future::poll_fn(|_| {
            if done.load(Ordering::SeqCst) {
                Poll::Ready("block output")
            } else {
                Poll::Pending
            }
        });
        let mut run = std::pin::pin!(PendingActivity::follow(
            &lease.activity,
            evaluation,
            |view| {
                views.lock().push(json!(view));
                Box::pin(async {})
            }
        ));
        assert!(run.as_mut().poll(&mut cx).is_pending());
        let event = |id, status| {
            let result = crate::shell_tests::result(id, "cargo test", status);
            reports.append(ActivityRecord::Shell(Box::new(result), String::new()));
        };
        event("a", ShellStatus::Running);
        assert!(signal.0.load(Ordering::Acquire));
        assert!(run.as_mut().poll(&mut cx).is_pending());
        assert_eq!(views.lock()[0]["counts"]["running"], 1);
        event("b", ShellStatus::Running);
        event("b", ShellStatus::Exited);
        assert!(run.as_mut().poll(&mut cx).is_pending());
        assert_eq!(views.lock()[1]["rows"][0]["state"], "running");
        assert_eq!(views.lock()[1]["rows"][1]["state"], "succeeded");
        event("a", ShellStatus::Exited);
        done.store(true, Ordering::SeqCst);
        let Poll::Ready((output, Some(receipt))) = run.as_mut().poll(&mut cx) else {
            panic!("missing block result");
        };
        let receipt = json!(receipt);
        assert_eq!(output, "block output");
        let views = views.lock();
        assert_eq!(views.len(), 3);
        assert_eq!(receipt, views[2]);
        assert_eq!(receipt["counts"]["succeeded"], 2);
        assert_eq!(receipt["counts"]["running"], 0);
        assert_eq!(receipt["rows"][0]["id"], views[0]["rows"][0]["id"]);
        assert_eq!(receipt["rows"][1]["id"], views[1]["rows"][1]["id"]);
        for view in views.iter() {
            vis_testkit::assert_schema("activity", "projection", view);
        }
    }

    /// A block started 656 commands. Each change sent all rows again and the block waited.
    #[test]
    fn a_slow_publication_does_not_hold_the_block_and_joins_later_updates() {
        use std::sync::atomic::AtomicUsize;
        use std::task::Context;
        use vis_contract::shell::ShellStatus;

        let mut cx = Context::from_waker(Waker::noop());
        let lease = Arc::new(Lease {
            id: CallId("block".into()),
            revoked: Default::default(),
            activity: Mutex::default(),
            attachments: Mutex::default(),
        });
        let reports = Reports(Lock::new(Some(lease.clone())));
        let polls = AtomicUsize::new(0);
        let is_sent = Arc::new(AtomicBool::new(false));
        let done = AtomicBool::new(false);
        let counts = Lock::new(Vec::new());
        let evaluation = std::future::poll_fn(|_| {
            polls.fetch_add(1, Ordering::SeqCst);
            if done.load(Ordering::SeqCst) {
                Poll::Ready(())
            } else {
                Poll::Pending
            }
        });
        let mut run = std::pin::pin!(PendingActivity::follow(
            &lease.activity,
            evaluation,
            |view| {
                counts.lock().push(view.rows.len());
                let is_sent = is_sent.clone();
                Box::pin(std::future::poll_fn(move |_| {
                    if is_sent.load(Ordering::SeqCst) {
                        Poll::Ready(())
                    } else {
                        Poll::Pending
                    }
                }))
            }
        ));
        let start = |id: usize| {
            let result = crate::shell_tests::result(&id.to_string(), "ls", ShellStatus::Running);
            reports.append(ActivityRecord::Shell(Box::new(result), String::new()));
        };
        start(0);
        assert!(run.as_mut().poll(&mut cx).is_pending());
        let before = polls.load(Ordering::SeqCst);
        (1..=100).for_each(start);
        assert!(run.as_mut().poll(&mut cx).is_pending());
        assert!(
            polls.load(Ordering::SeqCst) > before,
            "the publication held the block"
        );
        assert_eq!(*counts.lock(), [1]);
        is_sent.store(true, Ordering::SeqCst);
        assert!(run.as_mut().poll(&mut cx).is_pending());
        assert_eq!(*counts.lock(), [1, 101]);
        done.store(true, Ordering::SeqCst);
        let Poll::Ready(((), Some(receipt))) = run.as_mut().poll(&mut cx) else {
            panic!("missing block result");
        };
        assert_eq!(receipt.rows.len(), 101);
    }

    #[test]
    fn fault_detail_keeps_only_the_known_places() {
        let place = |data: serde_json::Value, is_moved| {
            let fault = Fault {
                code: "eval-error".into(),
                message: "pos-marker".into(),
                data: Some(data),
            };
            fault_detail(&fault, is_moved)
        };
        let outside = json!({"name": "helper", "text": "f()", "start_line": 1, "line": 1});
        let both =
            json!({"span": {"start": 22, "end": 54}, "outside": outside, "other": "not exposed"});
        assert_eq!(
            json!(place(both.clone(), false)),
            json!({"span": {"start": 22, "end": 54}, "outside": outside})
        );
        // The code outside the block is right even when the span no longer fits.
        assert_eq!(json!(place(both, true)), json!({"outside": outside}));
        assert_eq!(place(json!({"span": {"start": 2, "end": 1}}), false), None);
        assert!(is_moved("x = (1", Some("x = 1")));
        assert!(!is_moved("x = (1", Some("x = (1)")) && !is_moved("x", None));
    }

    #[test]
    fn repair_note_names_the_added_suffix() {
        let source = "print(sum([1,\n 1";
        assert_eq!(
            repair_note(source, &format!("{source}\n]))")),
            "Vis repaired this block before running it. It added `]))` at the end.\n"
        );
        assert_eq!(
            repair_note("x = (1", "x = 1"),
            "Vis repaired this block before running it.\n"
        );
    }

    #[test]
    fn a_worker_timeout_is_model_input_and_other_faults_end_the_turn() {
        let fault = |code: &str| Fault {
            code: code.into(),
            message: "Guest fault".into(),
            data: None,
        };
        let result = eval_failed(fault("runtime-timeout"));
        assert!(result.is_timeout);
        assert!(!result.fatal, "a timeout must not end the turn");
        assert_eq!(result.error.as_deref(), Some(WORKER_TIMEOUT));
        let other = eval_failed(fault("runtime-stopped"));
        assert!(other.fatal);
        assert!(!other.is_timeout);
        assert_eq!(other.error.as_deref(), Some("Guest fault"));
    }

    #[test]
    fn unsettled_runtime_fault_keeps_the_message_and_marks_only_timeouts() {
        for (code, timeout) in [("timeout", true), ("other", false)] {
            let ran = Evaluation {
                stdout: "Before the fault".into(),
                value: None,
                error: Some(Fault {
                    code: code.into(),
                    message: "Guest fault".into(),
                    data: None,
                }),
                settled: false,
            };
            let result = unsettled(ran, None);
            assert_eq!(result.stdout.as_deref(), Some("Before the fault"));
            assert_eq!(result.error.as_deref(), Some("Guest fault"));
            assert_eq!(result.is_timeout, timeout);
            assert!(result.fatal);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::{path::Path, time::Duration};
    use vis_guest::{FrameId, HostArguments, Namespace, jail::files::Identity};

    struct Slow;
    impl Authority for Slow {
        fn policy(&self) -> vis_policy::Policy {
            vis_policy::Policy::default()
        }
        fn held(&self, _: &Path, _: Option<Identity>) -> bool {
            false
        }
        fn gate(&self, _: vis_policy::Access, _: &Path) -> Result<(), String> {
            thread::sleep(Duration::from_millis(100));
            Ok(())
        }
    }
    impl Random for Slow {
        fn fill(&self, bytes: &mut [u8]) -> bool {
            static NEXT: std::sync::atomic::AtomicU8 = std::sync::atomic::AtomicU8::new(0);
            bytes.fill(NEXT.fetch_add(1, Ordering::Relaxed));
            true
        }
    }
    impl Clock for Slow {
        fn wall_ms(&self) -> u64 {
            0
        }
        fn monotonic_ms(&self) -> u64 {
            0
        }
        fn sleep(&self, _: u64) -> vis_gateway_core::ports::BoxFuture<'_, ()> {
            Box::pin(std::future::pending())
        }
    }

    fn slow_ports() -> ToolPorts {
        ToolPorts {
            authority: Arc::new(Slow),
            random: Box::new(Slow),
            clock: Box::new(Slow),
            shell: None,
            bridge: None,
            shell_logs: None,
            task_number: None,
            shell_context: None,
            attachments: None,
            other_callbacks: None,
            skills: None,
        }
    }

    struct Quiet;
    impl RuntimeWorker for Quiet {
        fn abort(&self) {}
        fn request(
            &self,
            _: vis_guest::runtime::Operation,
        ) -> vis_guest::runtime::RuntimeFuture<'_, Value> {
            Box::pin(std::future::pending())
        }
    }

    #[test]
    fn two_calls_never_share_an_id() {
        use vis_codec::lock::Lock;
        use vis_engine::driver::Run;
        let session = Session {
            worker: Box::new(Quiet),
            dispatcher: Dispatcher {
                commands: mpsc::channel().0,
                thread: None,
            },
            active: Active::default(),
            stopped: AtomicBool::new(false),
            sequence: AtomicU64::new(0),
            session: "session".into(),
            tool_name: "run".into(),
            limits: Object::new(),
        };
        let call = Invocation {
            run: Run {
                session_id: "session".into(),
                turn_id: "turn".into(),
                run_id: "run".into(),
            },
            iteration: 1,
            index: 0,
            call: serde_json::from_value(
                serde_json::json!({"id": "call", "name": "run", "input": null}),
            )
            .unwrap(),
            source: String::new(),
            provider: None,
        };
        let ids = Lock::new(std::collections::BTreeSet::new());
        let run = |(): &()| {
            let Ok(lease) = session.admit(&call) else {
                return;
            };
            drop(InvocationGuard {
                session: &session,
                lease: Arc::clone(&lease),
                finished: true,
            });
            assert!(ids.lock().insert(lease.id.0.clone()), "an ID came twice");
        };
        vis_gateway_core::testing::race(|| (), run, run, |()| ());
        assert!(ids.lock().len() > 3000);
    }

    #[test]
    fn slow_file_calls_in_one_block_overlap() {
        use std::{sync::Barrier, time::Instant};

        let root = std::env::current_dir().unwrap().canonicalize().unwrap();
        let scope = Scope {
            session: "session".into(),
            namespace: Namespace("worker".into()),
            root: root.clone(),
            scratch: None,
            home: root,
        };
        let lease = Arc::new(Lease {
            id: CallId("eval".into()),
            revoked: Signal::default(),
            activity: Mutex::default(),
            attachments: Mutex::default(),
        });
        let ports = slow_ports();
        let (dispatcher, host) =
            Dispatcher::start(scope, ports, Arc::new(Mutex::new(Some(lease)))).unwrap();
        let call = |id| {
            host.call(
                HostRequest {
                    caller: host.scope.namespace.clone(),
                    active_block: CallId("eval".into()),
                    id: FrameId::new(id).unwrap(),
                    tool: "show".into(),
                    arguments: HostArguments {
                        session: None,
                        args: vec!["Cargo.toml".into()],
                        kwargs: None,
                        tool_args: None,
                        call_display: None,
                    },
                },
                CallbackCancel::default(),
            )
            .unwrap()
        };
        let start = Instant::now();
        assert!(matches!(call(1), HostResult::Value { .. }));
        let single = start.elapsed();
        const CALLS: usize = 12;
        let gate = Barrier::new(CALLS + 1);
        let batch = thread::scope(|scope| {
            let calls: Vec<_> = (0..CALLS)
                .map(|id| {
                    let (gate, call) = (&gate, &call);
                    scope.spawn(move || {
                        gate.wait();
                        call(id as u64 + 2)
                    })
                })
                .collect();
            let start = Instant::now();
            gate.wait();
            for call in calls {
                assert!(matches!(call.join().unwrap(), HostResult::Value { .. }));
            }
            start.elapsed()
        });
        drop(host);
        drop(dispatcher);
        assert!(
            batch < single * 3,
            "{CALLS} calls took {batch:?}; one took {single:?}"
        );
    }
}
