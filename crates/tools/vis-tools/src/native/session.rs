use crate::native::{FileAuthority, Scope};
use crate::{
    Activity, AttachmentDraft, Attachments, Caller, Clock, Error, Listing, MediaInfo, Random,
    TaskNumber, Tools,
    native::{Launcher, NativeFiles, NativeProcesses, NativeSearch, ProcessLog},
};
use serde_json::Value;
use std::{
    cell::{Cell, RefCell},
    fmt,
    future::Future,
    io,
    sync::{
        Arc, Mutex,
        atomic::{AtomicBool, Ordering},
        mpsc,
    },
    task::{Poll, Waker},
    thread,
};
use vis_core::{
    ApiError,
    services::{ShellCall, WorkCall},
};
use vis_engine::{
    driver::{self, Invocation, Run},
    transcript::ToolResult,
};
use vis_guest::jail::files::Authority;
use vis_guest::native::{CallbackCancel, HostCalls, HostFailure, HostRequest};
use vis_guest::{
    CallId, HostResult,
    runtime::{
        CHECK_SOURCE, CHUNKED_SESSION, Capabilities, Descriptor, Eval, EvalRequest, Evaluation,
        Fault, Object, Problem, Role, Runtime, RuntimeWorker, SOURCE_BYTES, SourceInput,
    },
};

mod shell_context;
pub use shell_context::ShellContext;

pub type RuntimeFactory = Box<dyn FnOnce(Arc<dyn HostCalls>) -> Box<dyn Runtime>>;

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
    Shell(Value),
    /// One finished call of a file or search verb, as its Activity row.
    Row(Value),
}

impl ActivityRecord {
    /// The Activity row that a client shows for this record.
    fn row(&self) -> Value {
        match self {
            Self::Listing { listings, .. } => crate::activity_rows::listing(listings),
            Self::Shell(snapshot) => crate::activity_rows::shell(snapshot),
            Self::Row(row) => row.clone(),
        }
    }
}

struct Lease {
    id: CallId,
    revoked: AtomicBool,
    activity: Mutex<Vec<ActivityRecord>>,
    attachments: Mutex<Vec<Value>>,
}
impl Lease {
    fn revoked(&self) -> bool {
        self.revoked.load(Ordering::Acquire)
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
}

struct Sdk {
    call: ActorCall,
    reply: Arc<Mutex<Reply>>,
    cancelled: Arc<AtomicBool>,
}

#[derive(Default)]
struct Reply {
    answer: Option<Result<Value, ApiError>>,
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
    fn parks_session_eval(&self, request: &HostRequest) -> bool {
        request.tool == "session.shell_wait"
            || self
                .other
                .as_ref()
                .is_some_and(|host| host.parks_session_eval(request))
    }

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
        if matches!(
            request.tool.as_str(),
            "__vis_host_shell__" | "__vis_host_jailed_shell__" | "__vis_host_shell_task__"
        ) {
            // An extension door needs a separate admission, not a guest tool name.
            return Err(HostFailure);
        }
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
struct Reports(RefCell<Option<Arc<Lease>>>);
impl Reports {
    fn append(&self, record: ActivityRecord) {
        if let Some(lease) = self.0.borrow().as_ref().filter(|x| !x.revoked()) {
            lease
                .activity
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .push(record);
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
    fn shell(&self, _caller: &Caller, snapshot: &Value) {
        self.append(ActivityRecord::Shell(snapshot.clone()));
    }
    fn call(&self, _caller: &Caller, row: Value) {
        self.append(ActivityRecord::Row(row));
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
        if model && let Some(lease) = self.1.0.borrow().as_ref().filter(|x| !x.revoked()) {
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

/// Only callers of these verbs may use a per-call dispatcher. Page replay can
/// also run shell operations, so it stays on the stateful dispatcher.
fn read_only(request: &HostRequest) -> bool {
    match request.tool.as_str() {
        "show" | "grep" | "ls" | "doc" | "apropos" | "__vis_ls_page__" => true,
        "__vis_file_call__" => request
            .arguments
            .args
            .first()
            .is_some_and(|args| args["tool"] == "show"),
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
        let reports = Reports(RefCell::new(Some(Arc::clone(lease))));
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
                if !sdk.cancelled.load(Ordering::Acquire) {
                    serve_sdk(&mut dispatcher, scope, &sdk, &sample);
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
) {
    let caller = Caller {
        session: scope.session.clone(),
        namespace: scope.namespace.clone(),
        call: None,
    };
    let cancelled = Arc::clone(&sdk.cancelled);
    let result = match &sdk.call {
        ActorCall::Shell(call) => dispatcher.sdk_shell(&caller, call.clone(), move || {
            cancelled.load(Ordering::Acquire)
        }),
        ActorCall::SampleShells => {
            sample(dispatcher, false);
            Ok(Value::Null)
        }
        ActorCall::Work(call) => {
            let result = dispatcher.managed_work(&scope.session, call.clone());
            if matches!(call, WorkCall::OwnerEnded) {
                sample(dispatcher, true);
            }
            result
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
    let (check, flag) = (Arc::clone(lease), cancel.clone());
    tools
        .call_with_cancel(caller, name, args, move || {
            check.revoked() || flag.is_cancelled()
        })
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
        // Joining a host callback here could block the local engine thread.
        // The channel closes the actor and the actor reaps the shell processes.
        self.thread.take();
    }
}

type Publish = dyn Fn(&Run, Vec<ActivityRecord>);

/// Implements the engine tool port for one admitted session and namespace.
pub struct Session {
    worker: Box<dyn RuntimeWorker>,
    dispatcher: Dispatcher,
    active: Active,
    stopped: Cell<bool>,
    sequence: Cell<u64>,
    session: String,
    tool_name: String,
    limits: Object,
    package: Option<Capabilities>,
    publish: Box<Publish>,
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
        publish: impl Fn(&Run, Vec<ActivityRecord>) + 'static,
    ) -> Result<Self, Fault> {
        let active = Active::default();
        let session = scope.session.clone();
        let (dispatcher, host) = Dispatcher::start(scope, ports, Arc::clone(&active))?;
        let worker = factory(host).start(descriptor, Role::Session).await?;
        Ok(Self {
            worker,
            dispatcher,
            active,
            stopped: Cell::new(false),
            sequence: Cell::new(0),
            session,
            tool_name,
            limits,
            package: None,
            publish: Box::new(publish),
        })
    }

    /// Enable package source checks and transfer after the host negotiates hello.
    pub fn use_package(&mut self, capabilities: Capabilities) {
        self.package = Some(capabilities);
    }

    pub fn package_capabilities(&self) -> Option<&Capabilities> {
        self.package.as_ref()
    }

    pub fn is_stopped(&self) -> bool {
        self.stopped.get()
    }

    async fn source_input(
        &self,
        capabilities: &Capabilities,
        source: String,
    ) -> Result<SourceInput, Fault> {
        if source.len() <= 1_048_576 {
            return Ok(SourceInput::Inline { source });
        }
        if source.len() > SOURCE_BYTES as usize || !capabilities.supports(CHUNKED_SESSION) {
            return Err(Fault {
                code: "source-too-large".into(),
                message: "The source exceeds the session runtime limit.".into(),
                data: None,
            });
        }
        let source_ref =
            vis_guest::native::transfer::upload_source(self.worker(), capabilities, &source)
                .await?;
        Ok(SourceInput::Transfer { source_ref })
    }

    /// Evaluate a block. The second value is the source that ran when the runtime repaired it.
    async fn evaluate(
        &self,
        block: String,
        mut source: String,
    ) -> Result<(Evaluation, Option<String>), Fault> {
        let Some(cap) = &self.package else {
            return self
                .worker
                .eval_with_repair(Eval {
                    block,
                    source,
                    limits: self.limits.clone(),
                })
                .await;
        };
        let original = source.clone();
        if cap.supports(CHECK_SOURCE) {
            let input = self.source_input(cap, source.clone()).await?;
            let check = self.worker.check_source_input(input).await?;
            if !check.problems.is_empty() {
                let message = check
                    .problems
                    .into_iter()
                    .map(|problem| match problem {
                        Problem::Message(text) => text,
                        Problem::Fault(fault) => fault.message,
                    })
                    .collect::<Vec<_>>()
                    .join("\n");
                return Ok((
                    Evaluation {
                        stdout: String::new(),
                        value: None,
                        error: Some(Fault {
                            code: "source-rejected".into(),
                            message,
                            data: None,
                        }),
                        settled: true,
                    },
                    None,
                ));
            }
            if let Some(seal) = check.source_ref {
                source = vis_guest::native::transfer::read_source(self.worker(), cap, seal).await?;
            } else if let Some(replacement) = check.source {
                source = replacement;
            }
        }
        let repaired = (source != original).then(|| source.clone());
        let input = self.source_input(cap, source).await?;
        self.worker
            .eval_input(EvalRequest {
                block,
                input,
                limits: self.limits.clone(),
            })
            .await
            .map(|evaluation| (evaluation, repaired))
    }

    /// Bind host declarations through the neutral worker port before the turn.
    pub fn worker(&self) -> &dyn RuntimeWorker {
        self.worker.as_ref()
    }

    /// The caller must be a live SDK principal for this exact session actor.
    /// Keep a separate actor per principal; do not share an SDK namespace.
    pub async fn sdk_shell(&self, call: ShellCall) -> Result<Value, ApiError> {
        self.actor_call(ActorCall::Shell(call)).await
    }

    /// Use the exact session actor from the host registry.
    pub async fn managed_work(&self, call: WorkCall) -> Result<Value, ApiError> {
        self.actor_call(ActorCall::Work(call)).await
    }

    async fn actor_call(&self, call: ActorCall) -> Result<Value, ApiError> {
        if self.stopped.get() {
            return Err(unavailable());
        }
        self.dispatcher.request(call).await
    }

    pub fn session_id(&self) -> &str {
        &self.session
    }

    fn stop_now(&self) {
        if !self.stopped.replace(true) {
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

    pub async fn shell(&self, call: ShellCall) -> Result<Value, ApiError> {
        self.0.request(ActorCall::Shell(call)).await
    }

    pub async fn work(&self, call: WorkCall) -> Result<Value, ApiError> {
        self.0.request(ActorCall::Work(call)).await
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

    async fn request(&self, call: ActorCall) -> Result<Value, ApiError> {
        Self::ask(&self.commands, call).await
    }

    async fn ask(commands: &mpsc::Sender<Command>, call: ActorCall) -> Result<Value, ApiError> {
        let reply = Arc::new(Mutex::new(Reply::default()));
        let cancelled = CancelOnDrop(Arc::new(AtomicBool::new(false)));
        commands
            .send(Command::Sdk(Box::new(Sdk {
                call,
                reply: Arc::clone(&reply),
                cancelled: Arc::clone(&cancelled.0),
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
        self.lease.revoked.store(true, Ordering::Release);
        *self
            .session
            .active
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = None;
        if !self.finished {
            self.session.stop_now();
        }
    }
}

impl driver::Tools for Session {
    fn preflight(&self, invocation: &Invocation) -> Option<String> {
        if invocation.run.session_id != self.session || invocation.call.name != self.tool_name {
            return Some("This tool cannot run in this session.".into());
        }
        self.stopped
            .get()
            .then(|| "The session worker was stopped.".into())
    }

    fn run(
        &self,
        invocation: Invocation,
    ) -> std::pin::Pin<Box<dyn Future<Output = ToolResult> + '_>> {
        Box::pin(async move {
            if let Some(error) = self.preflight(&invocation) {
                return failed(error, true);
            }
            let Some(sequence) = self.sequence.get().checked_add(1) else {
                return failed("Tool call limit reached.".into(), true);
            };
            let lease = Arc::new(Lease {
                id: CallId(format!("tool-{sequence}")),
                revoked: AtomicBool::new(false),
                activity: Mutex::default(),
                attachments: Mutex::default(),
            });
            {
                let mut active = self
                    .active
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner);
                if active.is_some() {
                    return failed("The session worker is busy.".into(), false);
                }
                *active = Some(Arc::clone(&lease));
            }
            self.sequence.set(sequence);
            let mut guard = InvocationGuard {
                session: self,
                lease: Arc::clone(&lease),
                finished: false,
            };
            let source = invocation.source.clone();
            let result = self.evaluate(lease.id.0.clone(), invocation.source).await;
            let (mut result, repaired) = match result {
                Ok((result, repaired)) if result.settled => (result, repaired),
                Ok((mut result, Some(repaired))) => {
                    result
                        .stdout
                        .insert_str(0, &repair_note(&source, &repaired));
                    return ToolResult {
                        is_repaired: true,
                        ..unsettled(result)
                    };
                }
                Ok((result, None)) => return unsettled(result),
                Err(error) => return eval_failed(error),
            };
            guard.finished = true;
            drop(guard);
            let records = std::mem::take(
                &mut *lease
                    .activity
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner),
            );
            // The final Activity of the block: the engine shows it and keeps it for replay.
            let activity =
                crate::activity_rows::projection(records.iter().map(ActivityRecord::row).collect());
            if !records.is_empty() {
                (self.publish)(&invocation.run, records);
            }
            if let Some(repaired) = &repaired {
                result.stdout.insert_str(0, &repair_note(&source, repaired));
            }
            ToolResult {
                is_repaired: repaired.is_some(),
                stdout: Some(result.stdout),
                is_timeout: result
                    .error
                    .as_ref()
                    .is_some_and(|fault| fault.code == "deadline"),
                result_detail: result.error.as_ref().and_then(fault_detail),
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

struct CancelOnDrop(Arc<AtomicBool>);
impl Drop for CancelOnDrop {
    fn drop(&mut self) {
        self.0.store(true, Ordering::Release);
    }
}

fn unavailable() -> ApiError {
    ApiError::new(
        503,
        "shell-unavailable",
        "The Bash session actor is not available.",
    )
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

fn fault_detail(fault: &Fault) -> Option<Value> {
    let span = fault.data.as_ref()?.get("span")?;
    let start = span.get("start")?.as_u64()?;
    let end = span.get("end")?.as_u64()?;
    (start <= end).then(|| serde_json::json!({"span": {"start": start, "end": end}}))
}

fn unsettled(result: Evaluation) -> ToolResult {
    ToolResult {
        stdout: Some(result.stdout),
        is_timeout: result
            .error
            .as_ref()
            .is_some_and(|fault| fault.code == "timeout"),
        result_detail: result.error.as_ref().and_then(fault_detail),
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

    #[test]
    fn fault_detail_keeps_only_the_source_span() {
        let evaluation = |span| Evaluation {
            stdout: "before-error\n".into(),
            value: None,
            error: Some(Fault {
                code: "eval-error".into(),
                message: "pos-marker".into(),
                data: Some(serde_json::json!({"span": span, "other": "not exposed"})),
            }),
            settled: false,
        };
        let span = serde_json::json!({"start": 22, "end": 54});
        let result = unsettled(evaluation(span.clone()));
        assert_eq!(result.stdout.as_deref(), Some("before-error\n"));
        assert_eq!(result.error.as_deref(), Some("pos-marker"));
        assert_eq!(
            result.result_detail,
            Some(serde_json::json!({"span": span}))
        );
        assert!(
            unsettled(evaluation(serde_json::json!({"start": 2, "end": 1})))
                .result_detail
                .is_none()
        );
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
            let result = unsettled(Evaluation {
                stdout: "Before the fault".into(),
                value: None,
                error: Some(Fault {
                    code: code.into(),
                    message: "Guest fault".into(),
                    data: None,
                }),
                settled: false,
            });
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
        fn sleep(&self, _: u64) -> vis_core::ports::LocalBoxFuture<'_, ()> {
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
            revoked: AtomicBool::new(false),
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

    #[test]
    fn shell_wait_parks_the_eval_without_a_gateway_bridge() {
        let namespace = Namespace("worker".into());
        let scope = Scope {
            session: "session".into(),
            namespace: namespace.clone(),
            root: Default::default(),
            scratch: None,
            home: Default::default(),
        };
        let (_dispatcher, host) =
            Dispatcher::start(scope, slow_ports(), Active::default()).unwrap();
        let mut request = HostRequest {
            caller: namespace,
            active_block: CallId("eval".into()),
            id: FrameId::new(1).unwrap(),
            tool: "session.shell_wait".into(),
            arguments: HostArguments {
                session: None,
                args: vec![],
                kwargs: None,
                tool_args: None,
                call_display: None,
            },
        };
        assert!(host.parks_session_eval(&request));
        request.tool = "session.shell_operation".into();
        assert!(!host.parks_session_eval(&request));
    }
}
