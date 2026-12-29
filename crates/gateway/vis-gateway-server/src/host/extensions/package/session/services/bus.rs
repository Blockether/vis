//! Run package bus operations in gateway tasks.

use super::{gateway_stream, refusal, shells::Shells, speech};
use crate::{
    client::{PROTOCOL, escaped},
    host::extensions::package::gateway_call::{
        GatewayCall, denied, given, invalid, json_answer, sdk_response, session_answer, shaped,
    },
};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::sync::{
    Arc, Mutex, PoisonError, Weak,
    atomic::{AtomicBool, Ordering},
};
use tokio::sync::{mpsc, oneshot};
use vis_codec::signal::{Signal, WeakSignal, first};
use vis_contract::{
    base64::base64_decode,
    provider::{CatalogModel, ModelsCatalog},
    turns::Upload as Staged,
    worker::{CallId, StreamService},
};
use vis_gateway_core::{
    ApiError, Gateway, Header,
    events::{ExtensionSignalOwner, Notice, SignalReply},
    services::{ExtensionShell, ProviderAnswer, ProviderOp, ProviderTarget, ShellCall, ShellReply},
};
use vis_tools::worker::HostResult;
use vis_tools::worker::HostValue;
use vis_tools::worker::host::{CallbackCancel, HostFailure};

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
    GatewayStream(StreamService),
}

struct Binding {
    name: String,
    peer: String,
    session: Option<String>,
    shell: Arc<Mutex<ExtensionShell>>,
    shells: Arc<Shells>,
}

/// What the gateway answers to a request of the SDK.
#[derive(Serialize)]
#[serde(untagged)]
enum SdkAnswer {
    Shell(ShellReply),
    Upload(Staged),
    Signal(SignalReply),
    /// The JSON of a gateway route.
    Json(Value),
}

impl Binding {
    fn session(&self) -> Result<&str, ApiError> {
        self.session.as_deref().ok_or_else(denied)
    }

    /// The answer of a door. Without one the call ends as a host failure.
    async fn answer(
        &self,
        gateway: &Gateway,
        streams: &gateway_stream::Streams,
        request: &mut Request,
    ) -> Option<HostResult> {
        let scope = self.session.as_deref();
        let payload = std::mem::take(&mut request.payload);
        let result = match request.door {
            Door::GatewayStream(door) => {
                let current = request.current_later();
                let scope = match gateway.extension_session(scope?, current.clone()) {
                    Ok(scope) => scope,
                    Err(error) => return Some(refusal(&error)),
                };
                let call = request.call.clone()?;
                return Some(streams.call(scope, call, door, payload, &*current).await);
            }
            Door::Speech(door) => return Some(door.call(gateway, scope, payload).await),
            // The caller runs this door before the others.
            Door::SpeechWorkflow => return None,
            Door::ContextDetached => {
                let detached = scope.is_some_and(|sid| gateway.team().is_detached(sid));
                Ok(HostValue::new(detached))
            }
            Door::SdkRequest => {
                let answer = self.sdk(gateway, request, payload).await;
                Ok(HostValue::new(sdk_response(answer)))
            }
            Door::Notify => match Notice::of_extension(&payload) {
                Ok(notice) => {
                    let sent = gateway.extension_notice(&self.name, scope, notice).await;
                    sent.map(HostValue::new)
                }
                Err(error) => Err(error),
            },
            Door::ModelList => model_list(gateway, payload).await,
            Door::AttachmentUpload => self.upload(gateway, payload).await,
            Door::Publish | Door::Subscribe => {
                let publish = matches!(request.door, Door::Publish);
                let reply = self.signal(gateway, request, publish, payload).await;
                reply.map(HostValue::new)
            }
        };
        Some(result.map_or_else(|error| refusal(&error), |value| HostResult::Value { value }))
    }

    async fn upload(&self, gateway: &Gateway, payload: Value) -> Result<HostValue, ApiError> {
        let sid = self.session()?;
        let upload = shaped::<Upload>(payload).ok_or_else(invalid)?.request()?;
        let saved = gateway.stage_session_upload(sid, &upload).await?;
        Ok(HostValue::new(saved))
    }

    async fn signal(
        &self,
        gateway: &Gateway,
        request: &Request,
        publish: bool,
        payload: Value,
    ) -> Result<SignalReply, ApiError> {
        let owner = ExtensionSignalOwner {
            name: &self.name,
            peer: &self.peer,
            session: self.session.as_deref(),
            call: request.call.as_ref().map(|id| id.0.as_str()),
            closed: Some(request.closed.clone()),
        };
        gateway.extension_signal(owner, publish, payload).await
    }

    /// Run a gateway request of the SDK, if a worker can send it.
    async fn sdk(
        &self,
        gateway: &Gateway,
        request: &Request,
        payload: Value,
    ) -> Result<(u16, SdkAnswer), ApiError> {
        let json = |(status, body)| (status, SdkAnswer::Json(body));
        let call = GatewayCall::read(payload)?;
        if call.is_signal() {
            let payload = call.into_signal(self.session.as_deref())?;
            let reply = self.signal(gateway, request, true, payload).await?;
            return Ok((200, SdkAnswer::Signal(reply)));
        }
        let sid = self.session()?;
        if call.is_shell() {
            let call = call.shell(sid)?;
            let caller = self
                .shell
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .clone();
            if matches!(&call, ShellCall::Start(start) if start.timeout.is_some()) {
                let origin = request.origin.clone();
                let reply = self.shells.start(origin, caller, call).await?;
                return Ok((200, SdkAnswer::Shell(reply)));
            }
            let host = &gateway.services().shell;
            let reply = host.extension_shell(sid.to_owned(), caller, call).await?;
            return Ok((200, SdkAnswer::Shell(reply)));
        }
        if call.is_inference() {
            let mut req = call.into_request(sid)?.owned_stdio();
            req.headers.insert(Header::Protocol, PROTOCOL.to_string());
            req.headers.insert(Header::ContentType, "application/json");
            return json_answer(gateway.handle(req).await).map(json);
        }
        if call.is_audit() {
            let answer = gateway.handle(call.into_request(sid)?).await;
            return session_answer(answer).map(json);
        }
        if call.is_own_session_read(sid) {
            let scope = gateway.extension_session(sid, request.current_later())?;
            let answer = scope.read(&call.route).await;
            let answer = answer.unwrap_or_else(|error| error.response());
            return session_answer(answer).map(json);
        }
        let upload = call.into_upload(sid)?;
        let row = gateway.stage_session_upload(sid, &upload).await?;
        Ok((201, SdkAnswer::Upload(row)))
    }
}

struct Request {
    door: Door,
    /// The call that owns the request, if the worker tells that.
    call: Option<CallId>,
    /// The call that sent the request.
    origin: CallId,
    payload: Value,
    cancel: CallbackCancel,
    closed: WeakSignal,
    generation: WeakSignal,
    reply: oneshot::Sender<HostResult>,
}

impl Request {
    fn current(&self) -> bool {
        !self.cancel.is_cancelled() && !self.generation.is_set()
    }

    /// The same test for a call that takes parts of the request.
    fn current_later(&self) -> Arc<dyn Fn() -> bool + Send + Sync> {
        let (generation, cancel) = (self.generation.clone(), self.cancel.clone());
        Arc::new(move || !generation.is_set() && !cancel.is_cancelled())
    }

    /// Ends when the request is no longer current.
    fn ended(&self) -> impl Future<Output = ()> + use<> {
        first([self.generation.wait(), self.cancel.cancelled()])
    }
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
    peer_closed: Arc<Mutex<Signal>>,
    gateway_stream: Arc<AtomicBool>,
    installed_services: bool,
    shell: Arc<Mutex<ExtensionShell>>,
    shells: Arc<Shells>,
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
        let shells = Shells::new(gw.clone(), session.clone());
        let started = shells.clone();
        crate::server::spawn(Box::pin(async move {
            let binding = Arc::new(Binding {
                name,
                peer,
                session,
                shell: shared,
                shells: started,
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
                crate::server::spawn(Box::pin(async move {
                    if !request.current() {
                        return;
                    }
                    let mut request = request;
                    if matches!(request.door, Door::SpeechWorkflow) {
                        // Let the workflow delete its job after cancellation.
                        let (payload, cancel) = (request.payload, &request.cancel);
                        let reply = speech::workflow::call(&gateway, payload, Some(cancel)).await;
                        let _ = request.reply.send(reply);
                        return;
                    }
                    let (current, ended) = (request.current_later(), request.ended());
                    let reply = {
                        let mut result =
                            std::pin::pin!(binding.answer(&gateway, &streams, &mut request));
                        tokio::select! {
                            biased;
                            () = ended => return,
                            reply = std::future::poll_fn(|cx| {
                                if current() { result.as_mut().poll(cx) } else { std::task::Poll::Ready(None) }
                            }) => reply,
                        }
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
            shells,
        }
    }

    /// The timed shells that the calls of this worker start.
    pub(in super::super) fn shells(&self) -> Arc<Shells> {
        self.shells.clone()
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
            flag.set();
        }
        let _ = self.send.send(Event::Close { call, shutdown });
    }

    /// Revoke the old generation's streams without dropping the package's grants.
    pub(super) fn reset(&self) {
        let mut flag = self
            .peer_closed
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        flag.set();
        drop(self.send.send(Event::Close {
            call: None,
            shutdown: false,
        }));
        *flag = Signal::default();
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
            cancel.downgrade()
        } else {
            flag.downgrade()
        };
        self.send
            .send(Event::Call(Request {
                door,
                call: owned.then(|| call.clone()),
                origin: call,
                payload,
                cancel,
                closed,
                generation: flag.downgrade(),
                reply,
            }))
            .map_err(|_| HostFailure)?;
        drop(flag);
        result.blocking_recv().map_err(|_| HostFailure)
    }
}

/// The payload of `model-list_service`: the models to keep.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ModelFilter {
    #[serde(default, deserialize_with = "given")]
    provider: Option<String>,
    #[serde(default, deserialize_with = "given")]
    is_available: Option<bool>,
}

impl ModelFilter {
    fn keeps(&self, model: &CatalogModel) -> bool {
        let provider = self.provider.as_ref();
        let is_available = self.is_available;
        provider.is_none_or(|provider| *provider == model.provider)
            && is_available.is_none_or(|is_available| is_available == model.is_available)
    }
}

async fn model_list(gateway: &Gateway, payload: Value) -> Result<HostValue, ApiError> {
    let filter: ModelFilter = shaped(payload).ok_or_else(invalid)?;
    let answer = gateway
        .services()
        .providers
        .provider(ProviderOp::Catalog, ProviderTarget::default())
        .await?;
    let ProviderAnswer::Catalog(ModelsCatalog { mut models, .. }) = answer else {
        let message = "The gateway returned an invalid model catalog.";
        return Err(ApiError::new(500, "internal-error", message));
    };
    models.retain(|model| filter.keeps(model));
    Ok(HostValue::new(models))
}

/// The payload of `attachment-upload_service`.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Upload {
    filename: String,
    media_type: String,
    base64: String,
}

impl Upload {
    fn request(&self) -> Result<vis_gateway_core::Request, ApiError> {
        let content = base64_decode(&self.base64).ok_or_else(invalid)?;
        let mut upload = vis_gateway_core::Request::new("POST", "").with_body(content);
        upload.raw_query = Some(format!(
            "filename={}&media_type={}",
            escaped(&self.filename),
            escaped(&self.media_type)
        ));
        Ok(upload)
    }
}

#[cfg(test)]
mod reset_tests;

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use vis_gateway_core::QueryKey;

    fn upload(payload: Value) -> Option<vis_gateway_core::Request> {
        shaped::<Upload>(payload)?.request().ok()
    }

    #[test]
    fn worker_upload_does_not_take_a_session_or_extra_query_parameters() {
        let request = json!({"filename":"α + &=.txt", "media_type":"text/plain", "base64":"SGk="});
        let sent = upload(request.clone()).unwrap();
        assert_eq!(
            sent.query_str(QueryKey::Filename).as_deref(),
            Some("α + &=.txt")
        );
        assert_eq!(
            sent.query_str(QueryKey::MediaType).as_deref(),
            Some("text/plain")
        );
        assert_eq!(
            vis_gateway_core::testing::ready(sent.body_bytes()).unwrap(),
            b"Hi"
        );
        let mut wrong = request.clone();
        wrong["session_id"] = json!("other");
        assert!(upload(wrong).is_none());
        wrong = request;
        wrong["base64"] = json!("?");
        assert!(upload(wrong).is_none());
    }

    #[test]
    fn a_model_filter_takes_only_its_two_keys() {
        let model = vis_gateway_core::testing::catalog_model("one", "m", true);
        let keeps = |filter: Value| shaped::<ModelFilter>(filter).map(|row| row.keeps(&model));
        assert_eq!(keeps(json!({})), Some(true));
        assert_eq!(
            keeps(json!({"provider":"one","is_available":true})),
            Some(true)
        );
        assert_eq!(keeps(json!({"provider":"two"})), Some(false));
        assert_eq!(keeps(json!({"is_available":false})), Some(false));
        for wrong in [
            json!({"name":"m"}),
            json!({"provider":null}),
            json!({"is_available":"true"}),
            json!(["one", true]),
            Value::Null,
        ] {
            assert_eq!(keeps(wrong), None);
        }
    }
}
