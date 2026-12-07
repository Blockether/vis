//! The browser host transports typed session runtime frames over a leased socket.
mod activity;
mod artifacts;
mod files;
mod views;
use js_sys::{Array, Function, Promise};
use serde_json::{Map, Value, json};
use std::{
    cell::{Cell, RefCell},
    collections::VecDeque,
    num::NonZeroU64,
    rc::{Rc, Weak},
};
use vis_core::{ApiError, Gateway, views::Owner};
use vis_engine::{
    driver::{Invocation, Tools},
    transcript::ToolResult,
};
use vis_guest::{
    codec::{Decoder, Framing, encode},
    runtime::{self, Frame, Operation, Reply, Role, RuntimeFuture, RuntimeWorker},
};
use vis_providers::{canonical::ToolDefinition, ports::LocalFuture};
use wasm_bindgen::{JsCast, JsError, JsValue, closure::Closure};
use wasm_bindgen_futures::{JsFuture, future_to_promise};

const MAX_FRAME: usize = 1024 * 1024;
// Leave one of the four package leases free for a new session.
const IDLE_LEASES: usize = 3;
type IdleSessions = Rc<RefCell<VecDeque<(String, Socket)>>>;

#[derive(Clone)]
pub(crate) struct Config {
    pub tool: runtime::package::Tool,
    pub open: Option<Function>,
    pub council: bool,
    pub language: Option<String>,
    package: Option<Installed>,
}

#[derive(Clone)]
struct Installed {
    pin: String,
    card: Value,
    prompts: runtime::package::Prompts,
    context_intro: Option<String>,
    idle: IdleSessions,
}

pub(crate) fn browser_descriptor(bytes: &[u8]) -> Result<runtime::Descriptor, JsError> {
    runtime::package::parse_descriptor(bytes)
        .ok()
        .filter(|d| d.browser.is_some())
        .ok_or_else(|| JsError::new("Invalid browser runtime descriptor."))
}

impl Config {
    pub fn new(
        tool: &str,
        open: Option<Function>,
        language: Option<String>,
    ) -> Result<Self, JsError> {
        let tool: runtime::package::Tool =
            serde_json::from_str(tool).map_err(|_| JsError::new("Invalid session tool."))?;
        let name = |value: &str| {
            !value.is_empty()
                && value.len() <= 64
                && value
                    .bytes()
                    .all(|b| b.is_ascii_alphanumeric() || b == b'_' || b == b'-')
        };
        if !name(&tool.name)
            || !name(&tool.source_parameter)
            || tool.description.len() > 4096
            || language.as_deref().is_some_and(|language| !name(language))
        {
            return Err(JsError::new("Invalid session tool."));
        }
        Ok(Self {
            tool,
            open,
            council: false,
            language,
            package: None,
        })
    }

    pub fn from_package(manifest: &[u8], digest: String, lease: Function) -> Result<Self, JsError> {
        let d = browser_descriptor(manifest)?;
        let digest = runtime::Sha256::try_from(digest).map_err(JsError::new)?;
        let session = d
            .session
            .filter(|s| matches!(s.state, runtime::package::State::Ephemeral { .. }));
        let session = session
            .filter(|_| d.browser.is_some_and(|b| b.launch.session.is_some()))
            .ok_or_else(|| {
                JsError::new("The browser package needs an ephemeral session launch.")
            })?;
        let card = json!({"id":d.id,"display_name":d.display_name,"language":d.language,"version":d.version,
            "guest_protocol":d.protocol_version,"tool_name":session.tool.name,"persistence":"ephemeral","available":true});
        Ok(Self {
            tool: session.tool,
            open: Some(lease),
            council: false,
            language: Some(d.id),
            package: Some(Installed {
                pin: format!("{}/{}", d.version, digest.as_str()),
                card,
                prompts: session.prompts,
                context_intro: session
                    .presentation
                    .and_then(|presentation| presentation.context_intro),
                idle: Rc::default(),
            }),
        })
    }

    pub(crate) fn release_session(&self, sid: &str) {
        if let Some(package) = &self.package {
            package.idle.borrow_mut().retain(|(id, _)| id != sid);
        }
    }

    fn take_peer(&self, sid: &str) -> Option<Socket> {
        let mut idle = self.package.as_ref()?.idle.borrow_mut();
        let index = idle.iter().position(|(id, _)| id == sid)?;
        idle.remove(index)
            .map(|(_, socket)| socket)
            .filter(Socket::is_open)
    }

    fn keep_peer(&self, sid: &str, mut peer: Socket) -> Option<Socket> {
        peer.host = None;
        if let Some(package) = &self.package
            && peer.retain
        {
            let mut idle = package.idle.borrow_mut();
            if idle.len() == IDLE_LEASES {
                idle.pop_front();
            }
            idle.push_back((sid.into(), peer));
            return None;
        }
        Some(peer)
    }

    pub fn pin(&self) -> Option<&str> {
        self.package.as_ref().map(|package| package.pin.as_str())
    }

    pub fn card(&self) -> Option<Value> {
        self.package.as_ref().map(|package| package.card.clone())
    }

    pub fn display_language(&self) -> Option<String> {
        self.package
            .as_ref()
            .and_then(|package| package.card["language"].as_str().map(str::to_owned))
            .or_else(|| self.language.clone())
    }

    pub fn applies_to(&self, id: &str, pin: Option<&str>) -> bool {
        self.language.as_deref() == Some(id) && self.pin() == pin
    }

    pub fn prompt_runtime(&self, id: &str) -> vis_engine::prompt::Runtime {
        let mut prompt = vis_engine::prompt::Runtime {
            id: id.into(),
            display_name: id.into(),
            tool_name: self.tool.name.clone(),
            core: Default::default(),
            sandbox_tag: String::new(),
            sandbox_body: String::new(),
            presentation: Default::default(),
        };
        if let Some(package) = &self.package {
            prompt.display_name = package.card["display_name"].as_str().unwrap_or(id).into();
            prompt.core = [package.prompts.core.clone(), package.prompts.core.clone()];
            prompt.sandbox_tag = "sandbox-shims".into();
            prompt
                .sandbox_body
                .clone_from(&package.prompts.capabilities);
            prompt
                .presentation
                .context_intro
                .clone_from(&package.context_intro);
        }
        prompt
    }

    /// A direct block gets a separate lease, without model or host callbacks.
    pub(crate) async fn run_block(
        &self,
        sid: String,
        source: String,
    ) -> Result<(String, bool), ApiError> {
        let result = async {
            let (socket, hello) = lease(self.open.as_ref()).await?;
            if hello.supports("browser_direct_context") {
                socket
                    .request(Operation::BindData {
                        slots: runtime::Object::from_iter([(
                            "session_context".into(),
                            json!({"session":{"id":sid},"filesystem_roots":[]}),
                        )]),
                    })
                    .await?;
            }
            socket
                .request(Operation::BindTools {
                    add: vec![],
                    remove: vec![],
                })
                .await?;
            socket
                .eval(runtime::Eval {
                    block: "direct".into(),
                    source,
                    limits: Default::default(),
                })
                .await
        }
        .await
        .map_err(|_| crate::virtual_workspace::runtime_unavailable())?;
        let mut output = result.stdout;
        output.truncate(output.trim_end().len());
        let error = result.error.or_else(|| (!result.settled).then(unavailable));
        let failed = error.is_some();
        if let Some(error) = error {
            if !output.is_empty() {
                output.push('\n');
            }
            output.push_str(&error.message);
        }
        Ok((output, failed))
    }
}

async fn lease(open: Option<&Function>) -> Result<(Socket, runtime::Capabilities), runtime::Fault> {
    let socket = Socket::open(open.ok_or_else(unavailable)?)?;
    let hello = socket
        .hello(runtime::Hello {
            protocol_version: runtime::PROTOCOL_VERSION,
            role: Role::Session,
            limits: Default::default(),
        })
        .await?;
    if hello.protocol_version != runtime::PROTOCOL_VERSION {
        return Err(unavailable());
    }
    Ok((socket, hello))
}

pub(super) struct RemoteTools {
    config: Option<Config>,
    session: Map<String, Value>,
    goal: Rc<super::goal::GoalTurn>,
    host: RuntimeHost,
    peer: RefCell<Option<Socket>>,
    outputs: RefCell<super::attachments::Pending>,
    activity: RefCell<Option<Rc<activity::Scope>>>,
}

impl RemoteTools {
    pub fn new(
        config: Option<Config>,
        session: Map<String, Value>,
        gateway: Weak<Gateway>,
        store: crate::SqliteStore,
        sid: String,
        activation: Option<String>,
        goal: Rc<super::goal::GoalTurn>,
    ) -> Self {
        Self {
            config,
            session,
            goal: goal.clone(),
            host: RuntimeHost {
                gateway,
                sid,
                activation,
                input: false,
                store,
                files: false,
                views: None,
                activity: None,
                goal: Some(goal),
                output: None,
                block: None,
            },
            peer: RefCell::default(),
            outputs: RefCell::default(),
            activity: RefCell::default(),
        }
    }
    pub(super) fn take_outputs(&self) -> Vec<super::attachments::Published> {
        self.outputs.borrow_mut().take()
    }

    pub fn definition(&self) -> Option<ToolDefinition> {
        let tool = &self.config.as_ref()?.tool;
        Some(ToolDefinition {
            name: tool.name.clone(),
            description: Some(tool.description.clone()),
            schema: json!({"type":"object","properties":{(&tool.source_parameter):{"type":"string"}},
                "required":[tool.source_parameter],"additionalProperties":false}),
        })
    }
    pub fn source_key(&self) -> String {
        self.config
            .as_ref()
            .map_or_else(|| "code".into(), |c| c.tool.source_parameter.clone())
    }

    async fn bind_session(&self, socket: &mut Socket) -> Result<(), runtime::Fault> {
        if socket.context {
            let mut session = self.session.clone();
            self.goal.patch_fields(&mut session);
            if socket.last_session.as_ref() != Some(&session) {
                socket
                    .request(Operation::BindData {
                        slots: runtime::Object::from_iter([(
                            "session_context".into(),
                            json!({"session":session,"filesystem_roots":[]}),
                        )]),
                    })
                    .await?;
                socket.last_session = Some(session);
            }
        }
        Ok(())
    }

    fn host_for(&self, peer: &Socket) -> RuntimeHost {
        let mut host = self.host.clone();
        host.input = peer.input;
        host.views.clone_from(&peer.views);
        host.files = peer.files;
        if !peer.council {
            host.activation = None;
        }
        if !peer.goals {
            host.goal = None;
        }
        host
    }

    async fn ready_peer(&self) -> Result<Socket, runtime::Fault> {
        let config = self.config.as_ref().ok_or_else(unavailable)?;
        let cached = self
            .peer
            .borrow_mut()
            .take()
            .filter(Socket::is_open)
            .or_else(|| config.take_peer(&self.host.sid));
        if let Some(peer) = cached {
            return Ok(peer);
        }
        let (mut socket, hello) = lease(config.open.as_ref()).await?;
        socket.input = hello.supports("browser_input_views");
        socket.council = hello.supports("browser_council");
        socket.goals = hello.supports("browser_goals");
        socket.outputs = hello.supports("browser_tool_attachments");
        socket.retain = hello.supports("browser_session_memory");
        socket.context = hello.supports(runtime::SESSION_CONTEXT);
        socket.format_source = hello.supports(runtime::FORMAT_SOURCE);
        self.bind_session(&mut socket).await?;
        // Grant only services implemented by this host and accepted by the peer.
        socket.bound_services = hello.supports("browser_host_bindings");
        socket.files = socket.bound_services && hello.supports("browser_workspace_services");
        let mut add = Vec::new();
        if socket.bound_services && socket.input {
            add.push(runtime::services::input_binding());
        }
        if socket.files {
            add.extend(files::bindings());
            add.extend(runtime::services::read_bindings());
            add.extend(runtime::services::council_read_bindings());
        }
        if socket.bound_services && hello.supports("browser_inline_views") {
            socket.views = Some(views::Lease::new(
                self.host.gateway.clone(),
                self.host.sid.clone(),
            ));
            add.push(runtime::services::live_binding());
        }
        socket.artifacts = socket.bound_services
            && socket.outputs
            && hello.supports("browser_attachment_services");
        if socket.artifacts {
            add.extend(artifacts::bindings());
        }
        socket.activity = socket.bound_services && hello.supports("browser_activity");
        if socket.activity {
            add.push(runtime::services::activity_binding());
        }
        socket
            .request(Operation::BindTools {
                add,
                remove: vec![],
            })
            .await?;
        Ok(socket)
    }

    async fn evaluate(
        &self,
        call: Invocation,
    ) -> Result<(runtime::Evaluation, Vec<Value>, Option<Value>), runtime::Fault> {
        let config = self.config.as_ref().ok_or_else(unavailable)?;
        let mut peer = self.ready_peer().await?;
        self.bind_session(&mut peer).await?;
        let label = format!("{}:{}:{}", call.run.turn_id, call.iteration, call.index);
        let mut host = self.host_for(&peer);
        let activity = peer.activity.then(|| activity::Scope::new(&call));
        host.activity.clone_from(&activity);
        self.activity.replace(activity.clone());
        if peer.bound_services {
            host.block = Some(label.clone());
        }
        if peer.outputs
            || host.input
            || host.files
            || host.views.is_some()
            || host.activity.is_some()
            || host.activation.is_some()
            || host.goal.is_some()
        {
            peer.host = Some(host);
        }
        let output = Rc::new(RefCell::new(super::attachments::Pending::default()));
        if peer.outputs
            && let Some(host) = &mut peer.host
        {
            host.output = Some(OutputScope {
                block: label.clone(),
                call: call.call.id,
                limits: self.outputs.borrow().remaining(),
                output: output.clone(),
                sdk: peer.artifacts,
            });
        }
        let result = peer
            .eval(runtime::Eval {
                block: label,
                source: call.source,
                limits: Default::default(),
            })
            .await?;
        let mut descriptors = Vec::new();
        if result.settled {
            descriptors = self.outputs.borrow_mut().append(output.take());
            if self.host.store.has_session(&self.host.sid).await {
                self.peer.replace(config.keep_peer(&self.host.sid, peer));
            }
        }
        let picture = activity.and_then(|scope| {
            scope.picture(if result.error.is_some() {
                "failed"
            } else {
                "succeeded"
            })
        });
        Ok((result, descriptors, picture))
    }
}

impl Tools for RemoteTools {
    fn preflight(&self, _: &Invocation) -> Option<String> {
        self.config
            .as_ref()
            .and_then(|c| c.open.as_ref())
            .is_none()
            .then(|| unavailable().message)
    }
    fn display_source(&self, call: &Invocation) -> LocalFuture<'_, Option<String>> {
        let source = call.source.clone();
        Box::pin(async move {
            if source.len() > MAX_FRAME {
                return None;
            }
            let peer = self.ready_peer().await.ok()?;
            let display = if peer.format_source {
                peer.request(Operation::FormatSource { source })
                    .await
                    .ok()
                    .and_then(|value| value.get("source")?.as_str().map(str::to_owned))
            } else {
                None
            };
            // Evaluation uses this same lease. Format does not grant host calls.
            if peer.is_open() {
                self.peer.replace(Some(peer));
            }
            display
        })
    }
    fn cancelled_activity(
        &self,
        run: &vis_engine::driver::Run,
        iteration: u64,
        index: usize,
    ) -> Option<Value> {
        self.activity
            .take()
            .filter(|scope| scope.matches(run, iteration, index))?
            .picture("cancelled")
    }
    fn run(&self, call: Invocation) -> LocalFuture<'_, ToolResult> {
        Box::pin(async move {
            match self.evaluate(call).await {
                Ok((result, attachments, activity)) if result.settled => ToolResult {
                    stdout: Some(result.stdout),
                    error: result.error.map(|fault| fault.message),
                    attachments,
                    activity,
                    ..ToolResult::default()
                },
                Ok((result, _, _)) => ToolResult {
                    stdout: Some(result.stdout),
                    is_timeout: result
                        .error
                        .as_ref()
                        .is_some_and(|fault| fault.code == "timeout"),
                    error: Some(
                        result
                            .error
                            .map_or_else(|| unavailable().message, |fault| fault.message),
                    ),
                    fatal: true,
                    ..ToolResult::default()
                },
                Err(_) => ToolResult {
                    error: Some(unavailable().message),
                    fatal: true,
                    ..ToolResult::default()
                },
            }
        })
    }
}

fn unavailable() -> runtime::Fault {
    runtime::Fault {
        code: "runtime-unavailable".into(),
        message: "runtime unavailable".into(),
        data: None,
    }
}

#[derive(Clone)]
struct RuntimeHost {
    gateway: Weak<Gateway>,
    sid: String,
    activation: Option<String>,
    input: bool,
    store: crate::SqliteStore,
    files: bool,
    views: Option<Rc<views::Lease>>,
    activity: Option<Rc<activity::Scope>>,
    goal: Option<Rc<super::goal::GoalTurn>>,
    output: Option<OutputScope>,
    block: Option<String>,
}

#[derive(Clone)]
struct OutputScope {
    block: String,
    call: String,
    limits: (usize, usize),
    output: Rc<RefCell<super::attachments::Pending>>,
    sdk: bool,
}

impl RuntimeHost {
    async fn dispatch(self, text: String, stopped: Promise) -> Result<JsValue, JsValue> {
        let Frame::Request(runtime::Request {
            id,
            op:
                Operation::HostCall {
                    service,
                    mut payload,
                    call,
                },
        }) = read_frame(&text).map_err(|_| JsValue::UNDEFINED)?
        else {
            return Err(JsValue::UNDEFINED);
        };
        let result = if !payload.is_object()
            || self.block.as_ref().is_some_and(|block| *block != call.0)
        {
            Err(host_unavailable())
        } else if service == "attachments.publish"
            && let Some(scope) = &self.output
            && call.0 == scope.block
        {
            scope
                .output
                .borrow_mut()
                .accept(&scope.call, payload, scope.limits)
                .ok_or_else(|| runtime::Fault {
                    code: "invalid-attachment".into(),
                    message: "The inline attachment is invalid or exceeds its limit.".into(),
                    data: None,
                })
        } else if artifacts::claims(&service)
            && let Some(scope) = &self.output
            && call.0 == scope.block
            && scope.sdk
        {
            artifacts::call(&self.store, &self.sid, scope, &service, payload).await
        } else if service == "hitl.ask"
            && self.input
            && let Some(views) = self.gateway.upgrade().map(|gw| gw.views().clone())
        {
            // Use the bound session. Never accept a session ID or validator from the peer.
            let timeout = payload["timeout_ms"]
                .as_u64()
                .unwrap_or(55_000)
                .clamp(1, 55_000);
            payload["timeout_ms"] = json!(timeout);
            views
                .ask_input(
                    self.gateway,
                    &self.sid,
                    Owner::Guest,
                    payload,
                    Box::pin(async {
                        let _ = JsFuture::from(stopped).await;
                    }),
                )
                .await
                .map_err(|_| runtime::Fault {
                    code: "invalid-input-view".into(),
                    message: "The input View could not be opened.".into(),
                    data: None,
                })
        } else if service == runtime::services::ACTIVITY_PUBLISH
            && let Some(scope) = &self.activity
            && let Some(gw) = self.gateway.upgrade()
        {
            let presentation = payload
                .get_mut("presentation")
                .map_or(Value::Null, Value::take);
            scope.publish(&gw, presentation).await
        } else if service == runtime::services::SESSION_LIVE
            && let Some(views) = &self.views
        {
            let request = payload.get_mut("request").map_or(Value::Null, Value::take);
            views.call(request).await
        } else if service == runtime::services::SESSION_SETTING
            && self.files
            && let Some(gw) = self.gateway.upgrade()
            && let Some(key) = payload.get("id").and_then(Value::as_str)
        {
            vis_core::session_setting(&gw, &self.sid, key)
                .await
                .map_err(api_fault)
        } else if service == runtime::services::SESSION_READ && self.files {
            use vis_core::store::Store;
            self.store.session_get(self.sid.clone()).await.ok().flatten().map(|facts| {
                let session = facts.session;
                json!({"id":session.id,"title":session.title,"goal":session.goal,"runtime_id":session.runtime_id})
            }).ok_or_else(host_unavailable)
        } else if files::claims(&service) && self.files {
            files::call(&self.store, &self.sid, &service, payload).await
        } else if service == "update_goal"
            && let Some(goal) = &self.goal
        {
            goal.update(payload).await
        } else if runtime::services::council_read_options(&service).is_some()
            && self.files
            && let Some(gw) = self.gateway.upgrade()
        {
            vis_core::agents::host_council_read(&gw, &self.sid, &service, payload)
                .await
                .map_err(api_fault)
        } else if super::team::remote_call(&service)
            && let (Some(gateway), Some(activation)) = (self.gateway.upgrade(), &self.activation)
        {
            let stop = JsFuture::from(stopped);
            let run =
                vis_core::agents::host_call(&gateway, &self.sid, activation, &service, payload);
            futures_util::pin_mut!(stop, run);
            use futures_util::future::{Either, select};
            match select(run, stop).await {
                Either::Left((result, _)) => result.map_err(|error| runtime::Fault {
                    code: "council-refused".into(),
                    message: "The Council operation was refused.".into(),
                    data: Some(json!({"status":error.status})),
                }),
                Either::Right(_) => Err(host_unavailable()),
            }
        } else {
            Err(host_unavailable())
        };
        let reply = match result {
            Ok(value) => Reply::Value { id, value },
            Err(error) => Reply::Error { id, error },
        };
        serde_json::to_string(&reply)
            .map(JsValue::from)
            .map_err(|_| JsValue::UNDEFINED)
    }
}

fn field<'a>(value: &'a Value, key: &str) -> &'a Value {
    value.get(key).unwrap_or(&Value::Null)
}

fn api_fault(error: ApiError) -> runtime::Fault {
    if error.status >= 500 {
        return host_unavailable();
    }
    let body = error.envelope();
    let detail = field(&body, "error");
    runtime::Fault {
        code: field(detail, "type")
            .as_str()
            .unwrap_or("invalid-request")
            .into(),
        message: field(detail, "message")
            .as_str()
            .unwrap_or("The host refused this request.")
            .into(),
        data: None,
    }
}

fn host_unavailable() -> runtime::Fault {
    runtime::Fault {
        code: "host-service-unavailable".into(),
        message: "This remote runtime service is not available.".into(),
        data: None,
    }
}

fn read_frame(text: &str) -> Result<Frame, runtime::Fault> {
    if text.len() > MAX_FRAME {
        return Err(unavailable());
    }
    let mut decoder = Decoder::new(Framing::Lines, Some(MAX_FRAME));
    let mut frames = Vec::new();
    decoder
        .push::<Frame>(text.as_bytes(), |frame| frames.push(frame))
        .map_err(|_| unavailable())?;
    frames.extend(decoder.finish::<Frame>().map_err(|_| unavailable())?);
    let [frame] = <[Frame; 1]>::try_from(frames).map_err(|_| unavailable())?;
    Ok(frame)
}

struct Socket {
    call: Function,
    host: Option<RuntimeHost>,
    context: bool,
    format_source: bool,
    outputs: bool,
    input: bool,
    files: bool,
    views: Option<Rc<views::Lease>>,
    activity: bool,
    artifacts: bool,
    council: bool,
    goals: bool,
    retain: bool,
    bound_services: bool,
    last_session: Option<Map<String, Value>>,
    close: Function,
    is_open: Option<Function>,
    id: Cell<u64>,
}
impl Socket {
    fn open(callback: &Function) -> Result<Self, runtime::Fault> {
        let pair: Array = callback
            .call0(&JsValue::UNDEFINED)
            .map_err(|_| unavailable())?
            .dyn_into()
            .map_err(|_| unavailable())?;
        let call = pair.get(0).dyn_into().map_err(|_| unavailable())?;
        let close = pair.get(1).dyn_into().map_err(|_| unavailable())?;
        Ok(Self {
            call,
            close,
            is_open: pair.get(2).dyn_into().ok(),
            id: Cell::new(0),
            host: None,
            context: false,
            format_source: false,
            outputs: false,
            input: false,
            files: false,
            views: None,
            activity: false,
            artifacts: false,
            council: false,
            goals: false,
            retain: false,
            bound_services: false,
            last_session: None,
        })
    }

    fn is_open(&self) -> bool {
        self.is_open.as_ref().is_none_or(|check| {
            check
                .call0(&JsValue::UNDEFINED)
                .ok()
                .and_then(|v| v.as_bool())
                == Some(true)
        })
    }
}
impl Drop for Socket {
    fn drop(&mut self) {
        self.abort();
    }
}
impl RuntimeWorker for Socket {
    fn abort(&self) {
        let _ = self.close.call0(&JsValue::UNDEFINED);
    }
    fn request(&self, op: Operation) -> RuntimeFuture<'_, Value> {
        Box::pin(async move {
            let id = self
                .id
                .get()
                .checked_add(1)
                .and_then(NonZeroU64::new)
                .ok_or_else(unavailable)?;
            self.id.set(id.get());
            let host = self
                .host
                .clone()
                .filter(|_| matches!(op, Operation::Eval(_)))
                .map(|host| {
                    Closure::<dyn Fn(String, Promise) -> Promise>::new(move |text, stopped| {
                        future_to_promise(host.clone().dispatch(text, stopped))
                    })
                });
            let bytes =
                encode(&runtime::Request { id, op }, Framing::Lines).map_err(|_| unavailable())?;
            if bytes.len() > MAX_FRAME {
                return Err(unavailable());
            }
            let line = String::from_utf8(bytes).map_err(|_| unavailable())?;
            let next = self
                .call
                .call2(
                    &JsValue::UNDEFINED,
                    &line.into(),
                    host.as_ref()
                        .map_or(&JsValue::UNDEFINED, |host| host.as_ref()),
                )
                .map_err(|_| unavailable())?;
            let text = JsFuture::from(Promise::resolve(&next))
                .await
                .map_err(|_| unavailable())?
                .as_string()
                .ok_or_else(unavailable)?;
            match read_frame(&text)? {
                Frame::Reply(Reply::Value {
                    id: received,
                    value,
                }) if received == id => Ok(value),
                Frame::Reply(Reply::Error {
                    id: received,
                    error,
                }) if received == id => Err(error),
                _ => Err(unavailable()),
            }
        })
    }
}
