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
use vis_core::{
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
    reply: oneshot::Sender<HostResult>,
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
                if request.cancel.is_cancelled() {
                    continue;
                }
                let (binding, streams) = (binding.clone(), streams.clone());
                // A long poll does not block a publish, a close, or call cleanup.
                crate::server::spawn_local(Box::pin(async move {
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
                            return Some(
                                streams
                                    .call(&gateway, scope?, request.call?, door, request.payload)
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
                                Door::SdkRequest if own_session_read(&request.payload, scope) => {
                                    session_read(
                                        &gateway,
                                        request
                                            .payload
                                            .get("route")
                                            .and_then(Value::as_str)
                                            .ok_or_else(invalid)?,
                                    )
                                    .await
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
                    let reply = tokio::select! {
                        biased;
                        () = crate::host::callbacks::cancelled(&request.cancel) => return,
                        reply = result => reply,
                    };
                    if let Some(reply) = reply {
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
            vis_core::services::ProviderOp::Catalog,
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
    let query = || {
        frame["query"]
            .as_str()
            .unwrap_or_default()
            .split('&')
            .filter_map(|pair| pair.split_once('='))
            .map(|(k, v)| (k.to_owned(), v.to_owned()))
            .collect::<Vec<_>>()
    };
    let method = frame["method"]
        .as_str()
        .unwrap_or_default()
        .to_ascii_uppercase();
    let parts: Vec<&str> = tail.split('/').collect();
    Ok(match (method.as_str(), parts.as_slice()) {
        ("POST", ["shell" | "bash"]) => {
            let body = body()?;
            let keys = [
                "command",
                "is_jailed",
                "cwd",
                "env",
                "stdin",
                "is_tty",
                "args",
                "id",
                "allow_read_write",
                "timeout",
            ];
            if !body
                .as_object()
                .is_some_and(|row| row.keys().all(|key| keys.contains(&key.as_str())))
                || !body["command"]
                    .as_str()
                    .is_some_and(|text| !text.is_empty())
                || body.get("is_jailed").is_some_and(|v| !v.is_boolean())
            {
                return Err(invalid());
            }
            ShellCall::Start(body)
        }
        ("GET", ["shell" | "bash"]) => ShellCall::List,
        ("GET", ["shell" | "bash", id]) => ShellCall::Read {
            id: (*id).into(),
            wait_ms: query()
                .iter()
                .find_map(|(k, v)| (k == "wait_ms").then(|| v.parse().ok()).flatten())
                .unwrap_or_default(),
        },
        ("GET", ["shell" | "bash", id, "log"]) => ShellCall::Logs {
            id: (*id).into(),
            options: query()
                .into_iter()
                .filter_map(|(key, value)| {
                    let key = match key.as_str() {
                        "start" => "offset".to_owned(),
                        "lines" | "limit" => key,
                        _ => return None,
                    };
                    Some((key, Value::from(value.parse::<u64>().ok()?)))
                })
                .collect(),
        },
        ("POST", ["shell" | "bash", id, "input"]) => ShellCall::Input {
            id: (*id).into(),
            text: body()?["text"].as_str().ok_or_else(invalid)?.into(),
        },
        ("POST", ["shell" | "bash", id, "stop"]) => ShellCall::Stop { id: (*id).into() },
        _ => {
            let message = "This Shell operation is not available.";
            return Err(ApiError::new(405, "forbidden-route", message).public(message));
        }
    })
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

/// Forward a read admitted by `own_session_read`.
async fn session_read(gateway: &Gateway, route: &str) -> Result<(u16, Value), ApiError> {
    let mut req = vis_core::Request::new("GET", route).owned_stdio();
    req.headers.insert(
        "x-vis-protocol",
        gateway
            .protocol()
            .get("protocol")
            .map(Value::to_string)
            .unwrap_or_default(),
    );
    let reply = gateway.handle(req).await;
    let failed = || {
        ApiError::new(
            502,
            "invalid-reply",
            "The gateway did not return a session.",
        )
    };
    let vis_core::Body::Bytes(bytes) = reply.body else {
        return Err(failed());
    };
    let value: Value = serde_json::from_slice(&bytes).map_err(|_| failed())?;
    if (200..300).contains(&reply.status) {
        Ok((reply.status, value))
    } else {
        let message = value
            .get("error")
            .and_then(|error| error.get("message"))
            .and_then(Value::as_str)
            .unwrap_or("Cannot read the session.");
        Err(ApiError::new(
            reply.status,
            "session-read",
            message.to_owned(),
        ))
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

fn sdk_upload(frame: Value, session: Option<&str>) -> Result<(&str, vis_core::Request), ApiError> {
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
    let mut request = vis_core::Request::new("POST", "").with_body(content);
    request.raw_query = Some(query.into());
    Ok((sid, request))
}

fn attachment_upload(payload: Value) -> Result<vis_core::Request, ApiError> {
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
    let mut upload = vis_core::Request::new("POST", "").with_body(content);
    upload.raw_query = Some(query);
    Ok(upload)
}

#[cfg(test)]
mod tests {
    use super::*;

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
            matches!(shell_call(&start, "own"), Ok(ShellCall::Start(body)) if body["command"] == "true")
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
            vis_core::testing::ready(upload.body_bytes()).unwrap(),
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
