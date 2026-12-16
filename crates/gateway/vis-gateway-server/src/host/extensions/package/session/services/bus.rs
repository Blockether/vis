//! Keep package bus operations on the gateway loop.

use super::{gateway_stream, speech};
use crate::host::extensions::package::sdk_response;
use serde_json::Value;
use std::{
    rc::{Rc, Weak},
    sync::{
        Arc, Mutex, PoisonError,
        atomic::{AtomicBool, Ordering},
    },
};
use tokio::sync::{mpsc, oneshot};
use vis_codec::base64::base64_decode;
use vis_gateway_core::{
    ApiError, Gateway,
    events::ExtensionSignalOwner,
    services::{ExtensionShell, ShellCall},
};
use vis_guest::native::{CallbackCancel, HostFailure};
use vis_guest::{CallId, HostResult};

#[derive(Clone, Copy)]
pub(super) enum Door {
    Publish,
    Subscribe,
    SdkRequest,
    AttachmentUpload,
    ModelList,
    Notify,
    ContextDetached,
    Speech(speech::Door),
    SpeechWorkflow,
    GatewayStream(gateway_stream::Door),
}

struct Binding {
    name: String,
    peer: String,
    session: Option<String>,
    shell: Arc<Mutex<ExtensionShell>>,
}

struct Request {
    door: Door,
    call: Option<CallId>,
    payload: Value,
    cancel: CallbackCancel,
    closed: std::sync::Weak<AtomicBool>,
    generation: std::sync::Weak<AtomicBool>,
    reply: oneshot::Sender<HostResult>,
}

impl Request {
    fn current(&self) -> bool {
        !self.cancel.is_cancelled() && generation_current(&self.generation)
    }
}

fn generation_current(flag: &std::sync::Weak<AtomicBool>) -> bool {
    flag.upgrade()
        .is_some_and(|flag| !flag.load(Ordering::Acquire))
}

enum Event {
    Call(Request),
    Close {
        call: Option<CallId>,
        shutdown: bool,
    },
}

#[derive(Clone)]
pub(in super::super) struct Bus {
    send: mpsc::UnboundedSender<Event>,
    call_owned: Arc<AtomicBool>,
    peer_closed: Arc<Mutex<Arc<AtomicBool>>>,
    gateway_stream: Arc<AtomicBool>,
    installed_services: bool,
    shell: Arc<Mutex<ExtensionShell>>,
}

impl Bus {
    pub(in super::super) fn start(
        gw: Weak<Gateway>,
        name: String,
        peer: String,
        session: Option<String>,
        installed_services: bool,
        shell: ExtensionShell,
    ) -> Self {
        // The worker pump admits no more than eight callbacks per active call.
        let (send, mut recv) = mpsc::unbounded_channel::<Event>();
        let shell = Arc::new(Mutex::new(shell));
        let shared = shell.clone();
        crate::server::spawn_local(Box::pin(async move {
            let binding = Rc::new(Binding {
                name,
                peer,
                session,
                shell: shared,
            });
            let streams = gateway_stream::Streams::default();
            while let Some(event) = recv.recv().await {
                let request = match event {
                    Event::Call(request) => request,
                    Event::Close { call, shutdown } => {
                        streams.close_call(call.as_ref());
                        if let Some(gateway) = gw.upgrade() {
                            gateway.close_extension_signals(
                                &binding.peer,
                                call.as_ref().map(|id| id.0.as_str()),
                            );
                        }
                        if shutdown {
                            return;
                        }
                        continue;
                    }
                };
                let Some(gateway) = gw.upgrade() else { break };
                if !request.current() {
                    continue;
                }
                let (binding, streams) = (binding.clone(), streams.clone());
                // A long poll does not block a publish, a close, or call cleanup.
                crate::server::spawn_local(Box::pin(async move {
                    if !request.current() {
                        return;
                    }
                    let current: Rc<dyn Fn() -> bool> = {
                        let generation = request.generation.clone();
                        let cancel = request.cancel.clone();
                        Rc::new(move || generation_current(&generation) && !cancel.is_cancelled())
                    };
                    if matches!(request.door, Door::SpeechWorkflow) {
                        // Let the workflow delete its job after cancellation.
                        let reply = speech::workflow::call(
                            &gateway,
                            &request.payload,
                            Some(&request.cancel),
                        )
                        .await;
                        let _ = request.reply.send(reply);
                        return;
                    }
                    let result = async {
                        let Binding {
                            name,
                            peer,
                            session,
                            shell,
                        } = binding.as_ref();
                        let scope = session.as_deref();
                        if let Door::GatewayStream(door) = request.door {
                            let scope = match gateway.extension_session(scope?, current.clone()) {
                                Ok(scope) => scope,
                                Err(error) => return Some(service_error(error)),
                            };
                            return Some(
                                streams
                                    .call(scope, request.call?, door, request.payload)
                                    .await,
                            );
                        }
                        if let Door::ContextDetached = request.door {
                            let detached = scope.is_some_and(|sid| gateway.team().is_detached(sid));
                            return Some(HostResult::Value {
                                value: Value::Bool(detached),
                            });
                        }
                        if let Door::Speech(door) = request.door {
                            return Some(door.call(&gateway, scope, request.payload).await);
                        }
                        let sdk = matches!(request.door, Door::SdkRequest);
                        let result = async {
                            match request.door {
                                Door::Notify => gateway
                                    .extension_notice(name, scope, request.payload)
                                    .await
                                    .map(|row| (200, row)),
                                Door::ModelList => model_list(&gateway, request.payload)
                                    .await
                                    .map(|row| (200, row)),
                                Door::AttachmentUpload => {
                                    let sid = scope.ok_or_else(denied)?;
                                    let upload = attachment_upload(request.payload)?;
                                    gateway
                                        .stage_session_upload(sid, &upload)
                                        .await
                                        .map(|row| (201, row))
                                }
                                Door::SdkRequest if shell_route(&request.payload) => {
                                    let sid = scope.ok_or_else(denied)?;
                                    let call = shell_call(&request.payload, sid)?;
                                    let caller = shell
                                        .lock()
                                        .unwrap_or_else(PoisonError::into_inner)
                                        .clone();
                                    gateway
                                        .services()
                                        .shell
                                        .extension_shell(sid.to_owned(), caller, call)
                                        .await
                                        .map(|row| (200, row))
                                }
                                Door::SdkRequest if inference_route(&request.payload) => {
                                    let sid = scope.ok_or_else(denied)?;
                                    let mut req =
                                        agent_request(&request.payload, sid)?.owned_stdio();
                                    req.headers.insert(
                                        "x-vis-protocol",
                                        gateway.protocol()["protocol"].to_string(),
                                    );
                                    req.headers.insert("content-type", "application/json");
                                    forward_json(&gateway, req).await
                                }
                                Door::SdkRequest if audit_route(&request.payload) => {
                                    let sid = scope.ok_or_else(denied)?;
                                    forward(&gateway, agent_request(&request.payload, sid)?).await
                                }
                                Door::SdkRequest if own_session_read(&request.payload, scope) => {
                                    let sid = scope.ok_or_else(denied)?;
                                    let route = request
                                        .payload
                                        .get("route")
                                        .and_then(Value::as_str)
                                        .ok_or_else(invalid)?;
                                    let scope = gateway.extension_session(sid, current.clone())?;
                                    let answer = scope
                                        .read(route)
                                        .await
                                        .unwrap_or_else(|error| error.response());
                                    session_answer(json_answer(answer)?)
                                }
                                Door::SdkRequest if request.payload["route"] != "/v1/events" => {
                                    let (sid, upload) = sdk_upload(request.payload, scope)?;
                                    gateway
                                        .stage_session_upload(sid, &upload)
                                        .await
                                        .map(|row| (201, row))
                                }
                                _ => {
                                    let payload = if sdk {
                                        sdk_payload(request.payload, scope)?
                                    } else {
                                        request.payload
                                    };
                                    gateway
                                        .extension_signal(
                                            ExtensionSignalOwner {
                                                name,
                                                peer,
                                                session: scope,
                                                call: request.call.as_ref().map(|id| id.0.as_str()),
                                                closed: Some(request.closed),
                                            },
                                            !matches!(request.door, Door::Subscribe),
                                            payload,
                                        )
                                        .await
                                        .map(|row| (200, row))
                                }
                            }
                        }
                        .await;
                        Some(if sdk {
                            HostResult::Value {
                                value: sdk_response(result),
                            }
                        } else {
                            result.map_or_else(service_error, |(_, value)| HostResult::Value {
                                value,
                            })
                        })
                    };
                    let mut result = std::pin::pin!(result);
                    let reply = tokio::select! {
                        biased;
                        () = async {
                            while current() {
                                tokio::time::sleep(std::time::Duration::from_millis(25)).await;
                            }
                        } => return,
                        reply = std::future::poll_fn(|cx| {
                            if current() { result.as_mut().poll(cx) } else { std::task::Poll::Ready(None) }
                        }) => reply,
                    };
                    if let Some(reply) = reply
                        && current()
                    {
                        let _ = request.reply.send(reply);
                    }
                }));
            }
            streams.close_call(None);
            if let Some(gateway) = gw.upgrade() {
                gateway.close_extension_signals(&binding.peer, None);
            }
        }));
        Self {
            send,
            call_owned: Arc::new(AtomicBool::new(false)),
            peer_closed: Arc::default(),
            gateway_stream: Arc::new(AtomicBool::new(false)),
            installed_services,
            shell,
        }
    }

    /// Add the host grants of an approved package to its SDK Shell processes.
    pub(in super::super) fn grant(&self, read: Vec<String>, read_write: Vec<String>) {
        let mut shell = self.shell.lock().unwrap_or_else(PoisonError::into_inner);
        shell.read.extend(read);
        shell.read_write.extend(read_write);
    }

    pub(in super::super) fn set_call_owned(&self, owned: bool) {
        self.call_owned.store(owned, Ordering::Release);
    }

    pub(in super::super) fn set_gateway_stream(&self, agreed: bool) {
        self.gateway_stream.store(agreed, Ordering::Release);
    }

    pub(super) fn streams_enabled(&self) -> bool {
        self.gateway_stream.load(Ordering::Acquire)
    }

    pub(super) fn installed_services_enabled(&self) -> bool {
        self.installed_services
    }

    pub(super) fn close(&self, call: Option<CallId>) {
        let shutdown = call.is_none();
        let flag = self
            .peer_closed
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        if shutdown {
            flag.store(true, Ordering::Release);
        }
        let _ = self.send.send(Event::Close { call, shutdown });
    }

    /// Revoke the old generation's streams without dropping the package's grants.
    pub(super) fn reset(&self) {
        let mut flag = self
            .peer_closed
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        flag.store(true, Ordering::Release);
        drop(self.send.send(Event::Close {
            call: None,
            shutdown: false,
        }));
        *flag = Arc::default();
    }

    pub(super) fn call(
        &self,
        door: Door,
        call: CallId,
        payload: Value,
        cancel: CallbackCancel,
    ) -> Result<HostResult, HostFailure> {
        let (reply, result) = oneshot::channel();
        let stream = matches!(door, Door::GatewayStream(_));
        if (stream && !self.streams_enabled())
            || (matches!(door, Door::Speech(_) | Door::SpeechWorkflow)
                && !self.installed_services_enabled())
        {
            return Err(HostFailure);
        }
        let owned = stream || self.call_owned.load(Ordering::Acquire);
        let flag = self
            .peer_closed
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        let closed = if owned {
            cancel.weak_flag()
        } else {
            Arc::downgrade(&flag)
        };
        self.send
            .send(Event::Call(Request {
                door,
                call: owned.then_some(call),
                payload,
                cancel,
                closed,
                generation: Arc::downgrade(&flag),
                reply,
            }))
            .map_err(|_| HostFailure)?;
        drop(flag);
        result.blocking_recv().map_err(|_| HostFailure)
    }
}

async fn model_list(gateway: &Gateway, filters: Value) -> Result<Value, ApiError> {
    let fields = filters.as_object().ok_or_else(invalid)?;
    if !fields.iter().all(|(key, value)| match key.as_str() {
        "provider" => value.is_string(),
        "is_available" => value.is_boolean(),
        _ => false,
    }) {
        return Err(invalid());
    }
    let mut catalog = gateway
        .services()
        .providers
        .provider(
            vis_gateway_core::services::ProviderOp::Catalog,
            None,
            None,
            Value::Null,
        )
        .await?;
    let rows = catalog
        .get_mut("models")
        .and_then(Value::as_array_mut)
        .ok_or_else(|| {
            ApiError::new(
                500,
                "internal-error",
                "The gateway returned an invalid model catalog.",
            )
        })?;
    rows.retain(|row| fields.iter().all(|(k, v)| row.get(k) == Some(v)));
    Ok(Value::Array(std::mem::take(rows)))
}

fn service_error(error: ApiError) -> HostResult {
    let envelope = error.envelope();
    HostResult::Error {
        error: envelope["error"]["message"]
            .as_str()
            .unwrap_or("The extension signal request failed.")
            .into(),
        error_data: envelope["error"].as_object().cloned(),
        cancelled: None,
    }
}

/// Run local inference or read the catalogs. Extensions cannot install models.
fn inference_route(frame: &Value) -> bool {
    let Some(fields) = frame.as_object() else {
        return false;
    };
    match (frame["method"].as_str(), frame["route"].as_str()) {
        (Some("GET"), Some("/v1/decisions/models" | "/v1/generate/models")) => fields.len() == 2,
        (Some("POST"), Some("/v1/systemone" | "/v1/generate")) => {
            fields.len() == 3 && (frame["body"].is_object() || frame["body_json"].is_string())
        }
        _ => false,
    }
}

/// A session Shell route: `/v1/sessions/<sid>/shell[/...]`.
fn shell_route(frame: &Value) -> bool {
    frame["route"]
        .as_str()
        .and_then(|route| route.strip_prefix("/v1/sessions/"))
        .and_then(|tail| tail.split_once('/'))
        .is_some_and(|(_, tail)| matches!(tail.split('/').next(), Some("shell" | "bash")))
}

/// Read a Shell route of the extension's bound session as a Shell call.
fn shell_call(frame: &Value, sid: &str) -> Result<ShellCall, ApiError> {
    let route = frame["route"].as_str().unwrap_or_default();
    let (session, tail) = route
        .strip_prefix("/v1/sessions/")
        .and_then(|tail| tail.split_once('/'))
        .ok_or_else(invalid)?;
    if session != sid {
        let message = "Use the extension's bound session.";
        return Err(ApiError::new(403, "forbidden-session", message).public(message));
    }
    let body = || -> Result<Value, ApiError> {
        match (frame.get("body"), frame.get("body_json")) {
            (Some(body), _) => Ok(body.clone()),
            (None, Some(raw)) => {
                serde_json::from_str(raw.as_str().ok_or_else(invalid)?).map_err(|_| invalid())
            }
            (None, None) => Ok(Value::Object(Default::default())),
        }
    };
    let query = |name: &str| {
        frame["query"]
            .as_str()
            .unwrap_or_default()
            .split('&')
            .filter_map(|pair| pair.split_once('='))
            .find_map(|(key, value)| (key == name).then(|| value.to_owned()))
    };
    let method = frame["method"]
        .as_str()
        .unwrap_or_default()
        .to_ascii_uppercase();
    ShellCall::route(&method, tail, query, body)
}

/// A bound extension can read its own session record and public context.
fn own_session_read(frame: &Value, session: Option<&str>) -> bool {
    let text = |key| frame.get(key).and_then(Value::as_str);
    let route = text("route").and_then(|route| route.strip_prefix("/v1/sessions/"));
    text("method") == Some("GET")
        && session.is_some_and(|sid| {
            route
                .and_then(|path| path.strip_prefix(sid))
                .is_some_and(|tail| matches!(tail, "" | "/context" | "/prompt"))
        })
        && frame.as_object().is_some_and(|fields| {
            fields
                .keys()
                .all(|key| ["method", "route", "query"].contains(&key.as_str()))
        })
}

/// A bound runtime or extension reaches the prompt audit of a session: its own, or the
/// session that it audits. The route checks which.
fn audit_route(frame: &Value) -> bool {
    let text = |key| frame.get(key).and_then(Value::as_str);
    let audit = |route: &str| {
        route
            .strip_prefix("/v1/sessions/")
            .and_then(|tail| tail.split_once('/'))
            .is_some_and(|(sid, tail)| {
                !sid.is_empty() && (tail == "prompt-audit" || tail.starts_with("prompt-audit/"))
            })
    };
    matches!(text("method"), Some("GET" | "POST"))
        && frame.as_object().is_some_and(|fields| {
            fields.keys().all(|key| {
                ["method", "route", "query", "body", "body_json"].contains(&key.as_str())
            })
        })
        && text("route").is_some_and(audit)
}

/// Forward a guarded call of the bound session, marked as a call of an agent.
fn agent_request(frame: &Value, sid: &str) -> Result<vis_gateway_core::Request, ApiError> {
    let method = frame["method"].as_str().ok_or_else(invalid)?;
    let route = frame["route"].as_str().ok_or_else(invalid)?;
    let body = match (frame.get("body"), frame.get("body_json")) {
        (Some(body), _) => Some(serde_json::to_vec(body).map_err(|_| invalid())?),
        (None, Some(raw)) => {
            let row = serde_json::from_str::<Value>(raw.as_str().ok_or_else(invalid)?)
                .map_err(|_| invalid())?;
            Some(serde_json::to_vec(&row).map_err(|_| invalid())?)
        }
        (None, None) => None,
    };
    let mut request = body.map_or_else(
        || vis_gateway_core::Request::new(method, route).owned_stdio(),
        |bytes| vis_gateway_core::Request::new(method, route).with_body(bytes),
    );
    if let Some(query) = frame.get("query").and_then(Value::as_str) {
        request.raw_query = Some(query.to_owned());
    }
    request.headers.insert("x-vis-caller", "agent");
    request
        .headers
        .insert("x-vis-caller-session", sid.to_owned());
    Ok(request)
}

/// Forward a request admitted by the guards above and read its JSON answer.
async fn forward_json(
    gateway: &Gateway,
    req: vis_gateway_core::Request,
) -> Result<(u16, Value), ApiError> {
    json_answer(gateway.handle(req).await)
}

fn json_answer(reply: vis_gateway_core::Response) -> Result<(u16, Value), ApiError> {
    let failed = || ApiError::new(502, "invalid-reply", "The gateway did not return JSON.");
    let vis_gateway_core::Body::Bytes(bytes) = reply.body else {
        return Err(failed());
    };
    let value: Value = serde_json::from_slice(&bytes).map_err(|_| failed())?;
    Ok((reply.status, value))
}

async fn forward(
    gateway: &Gateway,
    req: vis_gateway_core::Request,
) -> Result<(u16, Value), ApiError> {
    session_answer(forward_json(gateway, req).await?)
}

fn session_answer((status, value): (u16, Value)) -> Result<(u16, Value), ApiError> {
    if (200..300).contains(&status) {
        Ok((status, value))
    } else {
        let message = value
            .get("error")
            .and_then(|error| error.get("message"))
            .and_then(Value::as_str)
            .unwrap_or("Cannot read the session.");
        Err(ApiError::new(status, "session-read", message.to_owned()))
    }
}

fn denied() -> ApiError {
    ApiError::new(
        403,
        "permission-denied",
        "The extension may only publish signals or upload to its session through this service.",
    )
}

/// The refusal of an SDK gateway request. It names the method and route.
fn denied_route(frame: &Value) -> ApiError {
    let message = format!(
        "An installed extension cannot call {} {}. It can publish signals, upload to its \
         session and read its session.",
        frame.get("method").and_then(Value::as_str).unwrap_or("?"),
        frame.get("route").and_then(Value::as_str).unwrap_or("?")
    );
    ApiError::new(403, "permission-denied", message.clone()).public(message)
}

fn invalid() -> ApiError {
    ApiError::new(400, "invalid-request", "Check the SDK request arguments.")
}

// The package SDK sends events.publish as a gateway request. Use the
// extension identity and the calling session, not a second router.
fn sdk_payload(frame: Value, session: Option<&str>) -> Result<Value, ApiError> {
    let row = frame.as_object().ok_or_else(invalid)?;
    if frame["method"] != "POST"
        || frame["route"] != "/v1/events"
        || row
            .keys()
            .any(|key| !["method", "route", "body", "body_json"].contains(&key.as_str()))
    {
        return Err(denied());
    }
    let mut body: Value = match (row.get("body"), row.get("body_json")) {
        (None, Some(raw)) => {
            serde_json::from_str(raw.as_str().ok_or_else(invalid)?).map_err(|_| invalid())?
        }
        (Some(body), None) => body.clone(),
        _ => return Err(invalid()),
    };
    let fields = body.as_object_mut().ok_or_else(invalid)?;
    if fields
        .remove("session")
        .is_some_and(|sid| sid.as_str() != session || session.is_none())
    {
        return Err(denied());
    }
    if fields
        .keys()
        .any(|key| !["topic", "data", "scope"].contains(&key.as_str()))
    {
        return Err(invalid());
    }
    Ok(body)
}

fn sdk_upload(
    frame: Value,
    session: Option<&str>,
) -> Result<(&str, vis_gateway_core::Request), ApiError> {
    let sid = session.ok_or_else(denied)?;
    let fields = frame.as_object().ok_or_else(invalid)?;
    if frame["method"] != "POST"
        || frame["route"]
            .as_str()
            .and_then(|route| route.strip_prefix("/v1/sessions/"))
            .and_then(|tail| tail.strip_suffix("/attachments"))
            != Some(sid)
        || fields
            .keys()
            .any(|key| !["method", "route", "query", "content"].contains(&key.as_str()))
    {
        return Err(denied_route(&frame));
    }
    let query = frame["query"].as_str().ok_or_else(invalid)?;
    let content = frame["content"]
        .as_str()
        .and_then(base64_decode)
        .ok_or_else(invalid)?;
    let mut request = vis_gateway_core::Request::new("POST", "").with_body(content);
    request.raw_query = Some(query.into());
    Ok((sid, request))
}

fn attachment_upload(payload: Value) -> Result<vis_gateway_core::Request, ApiError> {
    use std::fmt::Write;
    if payload.as_object().is_none_or(|fields| fields.len() != 3) {
        return Err(invalid());
    }
    let mut query = String::new();
    for key in ["filename", "media_type"] {
        let value = payload
            .get(key)
            .and_then(Value::as_str)
            .ok_or_else(invalid)?;
        if !query.is_empty() {
            query.push('&');
        }
        query.push_str(key);
        query.push('=');
        for byte in value.bytes() {
            let _ = write!(query, "%{byte:02X}");
        }
    }
    let content = payload["base64"]
        .as_str()
        .and_then(base64_decode)
        .ok_or_else(invalid)?;
    let mut upload = vis_gateway_core::Request::new("POST", "").with_body(content);
    upload.raw_query = Some(query);
    Ok(upload)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[tokio::test(flavor = "current_thread")]
    async fn reset_fences_queued_call_owned_requests() {
        tokio::task::LocalSet::new()
            .run_until(async {
                use vis_gateway_core::{
                    Config, Ports,
                    ports::Readiness,
                    testing::{CountedIds, InlineSpawner, ManualClock},
                };
                let gateway = Rc::new(Gateway::new(
                    Config::default(),
                    Ports {
                        clock: Rc::new(ManualClock::default()),
                        random: Rc::new(CountedIds::default()),
                        spawner: Rc::new(InlineSpawner),
                    },
                    Readiness::Ready,
                ));
                let bus = Bus::start(
                    Rc::downgrade(&gateway),
                    "test".into(),
                    "peer".into(),
                    Some("session".into()),
                    false,
                    ExtensionShell::default(),
                );
                let cancel = CallbackCancel::default();
                let enqueue = || {
                    let (reply, result) = oneshot::channel();
                    bus.send
                        .send(Event::Call(Request {
                            door: Door::ContextDetached,
                            call: Some(CallId("call".into())),
                            payload: Value::Null,
                            closed: cancel.weak_flag(),
                            generation: Arc::downgrade(&bus.peer_closed.lock().unwrap()),
                            cancel: cancel.clone(),
                            reply,
                        }))
                        .unwrap();
                    result
                };
                let old = enqueue();
                bus.reset();
                assert!(old.await.is_err());
                assert!(matches!(
                    enqueue().await.unwrap(),
                    HostResult::Value {
                        value: Value::Bool(false)
                    }
                ));
                crate::server::stop_detached().await;
            })
            .await;
    }

    #[test]
    fn inference_routes_allow_scoring_but_not_loading_or_custom_headers() {
        let mut frame = json!({"method":"POST","route":"/v1/systemone","body":{"state":"hello","task":"intent"}});
        assert!(inference_route(&frame));
        assert!(inference_route(
            &json!({"method":"GET","route":"/v1/decisions/models"})
        ));
        assert!(inference_route(
            &json!({"method":"GET","route":"/v1/generate/models"})
        ));
        assert!(inference_route(
            &json!({"method":"POST","route":"/v1/generate","body_json":"{}"})
        ));
        frame["route"] = json!("/v1/generate");
        assert!(inference_route(&frame));
        frame["headers"] = json!({});
        assert!(!inference_route(&frame));
        for route in [
            "/v1/decisions/models/d1-3B/load",
            "/v1/systemone?x",
            "/v1/generate?x",
            "/v1/generate/models",
            "/v1/decisions/models",
        ] {
            assert!(!inference_route(
                &json!({"method":"POST","route":route,"body":{}})
            ));
        }
    }

    #[test]
    fn a_package_can_read_only_its_own_session() {
        // User report: the vis-review hook failed with Gateway HTTP 403.
        let read = |route: &str| serde_json::json!({"method": "GET", "route": route});
        assert!(own_session_read(&read("/v1/sessions/own"), Some("own")));
        assert!(own_session_read(
            &read("/v1/sessions/own/context"),
            Some("own")
        ));
        // User report: prompt_audit.snapshot() failed with Gateway HTTP 403.
        assert!(own_session_read(
            &read("/v1/sessions/own/prompt"),
            Some("own")
        ));
        for route in [
            "/v1/sessions/other/context",
            "/v1/sessions/owner/context",
            "/v1/sessions/other/prompt",
            "/v1/sessions/own/context/../turns",
        ] {
            assert!(!own_session_read(&read(route), Some("own")), "{route}");
        }
        assert!(!own_session_read(&read("/v1/sessions/other"), Some("own")));
        assert!(!own_session_read(
            &read("/v1/sessions/own/turns"),
            Some("own")
        ));
        assert!(!own_session_read(&read("/v1/sessions/own"), None));
        let post = serde_json::json!({"method": "POST", "route": "/v1/sessions/own", "body": {}});
        assert!(!own_session_read(&post, Some("own")));
    }

    #[test]
    fn a_runtime_reaches_the_prompt_audit_of_a_session() {
        // User report: the prompt audit ran in a bound extension and needed writes.
        let call = |method: &str, route: &str| serde_json::json!({"method":method,"route":route});
        for route in [
            "/v1/sessions/own/prompt-audit",
            "/v1/sessions/own/prompt-audit/decisions",
            "/v1/sessions/own/prompt-audit/decisions/abc/resolve",
            "/v1/sessions/own/prompt-audit/accept",
            "/v1/sessions/own/prompt-audit/auditor",
            "/v1/sessions/own/prompt-audit/send",
            "/v1/sessions/other/prompt-audit",
        ] {
            assert!(audit_route(&call("GET", route)), "{route}");
            assert!(audit_route(&call("POST", route)), "{route}");
        }
        assert!(!audit_route(&call(
            "DELETE",
            "/v1/sessions/own/prompt-audit"
        )));
        assert!(!audit_route(&call("GET", "/v1/sessions/own/prompt")));
        assert!(!audit_route(&call("GET", "/v1/sessions/own")));
        assert!(!audit_route(&call("GET", "/v1/sessions//prompt-audit")));
        let leaked = serde_json::json!({
            "method": "POST",
            "route": "/v1/sessions/own/prompt-audit/send",
            "session": "other",
        });
        assert!(!audit_route(&leaked));
    }

    #[test]
    fn an_audit_call_carries_the_caller_session() {
        let frame = serde_json::json!({
            "method": "POST",
            "route": "/v1/sessions/own/prompt-audit/decisions",
            "body": {"variant":"alpha/leader/interactive","key":"vis | Rules","verdict":"keep"},
        });
        let request = agent_request(&frame, "own").unwrap();
        assert_eq!(request.method, "POST");
        assert_eq!(request.path, "/v1/sessions/own/prompt-audit/decisions");
        assert_eq!(request.headers.get("x-vis-caller"), Some("agent"));
        assert_eq!(request.headers.get("x-vis-caller-session"), Some("own"));
    }
    use serde_json::json;

    #[test]
    fn an_installed_worker_reaches_shell_only_in_its_bound_session() {
        let frame = |method: &str, route: &str, extra: Value| {
            let mut row = json!({"method":method,"route":route});
            row.as_object_mut()
                .unwrap()
                .extend(extra.as_object().cloned().unwrap_or_default());
            row
        };
        let start = frame(
            "POST",
            "/v1/sessions/own/shell",
            json!({"body_json":"{\"command\":\"true\",\"is_jailed\":true}"}),
        );
        assert!(shell_route(&start));
        assert!(!shell_route(&frame(
            "POST",
            "/v1/sessions/own/attachments",
            json!({})
        )));
        assert!(
            matches!(shell_call(&start, "own"), Ok(ShellCall::Start(body)) if body.command == "true")
        );
        let other = shell_call(&start, "theirs").unwrap_err();
        assert_eq!(
            (other.status, other.envelope()["error"]["type"].clone()),
            (403, json!("forbidden-session"))
        );
        assert_eq!(
            shell_call(
                &frame(
                    "GET",
                    "/v1/sessions/own/shell/b1",
                    json!({"query":"wait_ms=250"})
                ),
                "own"
            )
            .unwrap(),
            ShellCall::Read {
                id: "b1".into(),
                wait_ms: 250
            }
        );
        assert_eq!(
            shell_call(
                &frame("POST", "/v1/sessions/own/shell/b1/stop", json!({})),
                "own"
            )
            .unwrap(),
            ShellCall::Stop { id: "b1".into() }
        );
        let bad = frame(
            "POST",
            "/v1/sessions/own/shell",
            json!({"body":{"command":"true","sudo":true}}),
        );
        assert_eq!(shell_call(&bad, "own").unwrap_err().status, 400);
        let route = frame("DELETE", "/v1/sessions/own/shell/b1", json!({}));
        assert_eq!(shell_call(&route, "own").unwrap_err().status, 405);
    }

    #[test]
    fn worker_upload_does_not_take_a_session_or_extra_query_parameters() {
        let request = json!({"filename":"α + &=.txt", "media_type":"text/plain", "base64":"SGk="});
        let upload = attachment_upload(request.clone()).unwrap();
        assert_eq!(upload.query_str("filename").as_deref(), Some("α + &=.txt"));
        assert_eq!(
            upload.query_str("media_type").as_deref(),
            Some("text/plain")
        );
        assert_eq!(
            vis_gateway_core::testing::ready(upload.body_bytes()).unwrap(),
            b"Hi"
        );
        let mut wrong = request.clone();
        wrong["session_id"] = json!("other");
        assert!(attachment_upload(wrong).is_err());
        wrong = request;
        wrong["base64"] = json!("?");
        assert!(attachment_upload(wrong).is_err());
    }

    #[test]
    fn sdk_upload_uses_the_bound_session_without_http_authority() {
        let mut frame = json!({"method":"POST","route":"/v1/sessions/own/attachments",
                               "query":"filename=brief+note.txt&media_type=text%2Fplain",
                               "content":"SGk="});
        let (sid, upload) = sdk_upload(frame.clone(), Some("own")).unwrap();
        assert_eq!(sid, "own");
        assert_eq!(
            upload.query_str("filename").as_deref(),
            Some("brief note.txt")
        );
        assert_eq!(
            upload.query_str("media_type").as_deref(),
            Some("text/plain")
        );
        for session in [None, Some("other")] {
            assert_eq!(sdk_upload(frame.clone(), session).unwrap_err().status, 403);
        }
        frame["headers"] = json!({"authorization":"untrusted"});
        assert_eq!(
            sdk_upload(frame.clone(), Some("own")).unwrap_err().status,
            403
        );
        frame.as_object_mut().unwrap().remove("headers");
        frame["content"] = json!("?");
        assert_eq!(sdk_upload(frame, Some("own")).unwrap_err().status, 400);
    }

    #[test]
    fn sdk_door_admits_only_publish_for_its_session() {
        let post = |body: Value| json!({"method":"POST","route":"/v1/events","body_json":body.to_string()});
        let body = json!({"topic":"tasks.done","scope":"session","session":"own","data":{}});
        let payload = post(body.clone());
        let expected = json!({"topic":"tasks.done","scope":"session","data":{}});
        assert_eq!(sdk_payload(payload.clone(), Some("own")).unwrap(), expected);
        assert_eq!(sdk_payload(payload, Some("other")).unwrap_err().status, 403);
        let mut wrong = post(body);
        wrong["route"] = json!("/v1/models");
        assert_eq!(sdk_payload(wrong, Some("own")).unwrap_err().status, 403);
        let body = json!({"delivered":1});
        let response = sdk_response(Ok((200, body.clone())));
        assert_eq!(
            vis_codec::base64::base64_decode(response["content"].as_str().unwrap()).unwrap(),
            body.to_string().as_bytes()
        );
        vis_testkit::assert_schema(
            "extension-host",
            "gateway-request_service",
            &json!({"payload":post(expected),"result":response}),
        );
    }
}
