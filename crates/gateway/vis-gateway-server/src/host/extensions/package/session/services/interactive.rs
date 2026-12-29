//! Move a worker's View and input requests into gateway tasks.

use super::{
    Relay,
    activity::Activity,
    input::{Inputs, Secrets},
    refusal,
};
use crate::host::extensions::package::gateway_call::shaped;
use serde::{Deserialize, Serialize};
use serde_json::{Map, Value};
use std::sync::{Arc, Weak};
use tokio::sync::{mpsc, oneshot};
use vis_contract::{foreign, view::InputValue, worker::CallId};
use vis_gateway_core::{
    ApiError, Gateway,
    views::{ExtensionViewBinding, FormOpening, Owner},
};
use vis_tools::worker::HostResult;
use vis_tools::worker::HostValue;
use vis_tools::worker::host::{CallbackCancel, HostFailure};

/// The answer of `ask_service` in `extension-host.json`.
#[derive(Serialize)]
struct Asked {
    status: AskStatus,
    value: Option<InputValue>,
}

#[derive(Serialize)]
#[serde(rename_all = "snake_case")]
enum AskStatus {
    Answered,
    Cancelled,
}

impl Asked {
    const fn new(status: AskStatus, value: Option<InputValue>) -> Self {
        Self { status, value }
    }
}

#[derive(Clone, Copy)]
pub(super) enum Door {
    Activity,
    Live,
    Form,
    Ask,
    Input,
}

struct Call {
    door: Door,
    payload: Value,
    block: CallId,
    cancel: CallbackCancel,
    reply: oneshot::Sender<HostResult>,
}

enum Cleanup {
    Call(CallId),
    Reset,
    Stop,
}

pub(in super::super) struct Interactive {
    calls: mpsc::Sender<Call>,
    close: mpsc::UnboundedSender<Cleanup>,
    pub(super) secrets: Secrets,
}

impl Interactive {
    pub(in super::super) fn start(
        gw: Weak<Gateway>,
        sid: String,
        owner: String,
        relay: Arc<Relay>,
        binding: Arc<dyn ExtensionViewBinding>,
        activity: Arc<Activity>,
    ) -> Self {
        let (calls, mut recv) = mpsc::channel::<Call>(8);
        let (close, mut next_close) = mpsc::unbounded_channel::<Cleanup>();
        let secrets = Secrets::default();
        let input_secrets = secrets.clone();
        crate::server::spawn(Box::pin(async move {
            let mut inputs = Arc::new(Inputs::new(input_secrets.clone()));
            loop {
                tokio::select! {
                    biased;
                    cleanup = next_close.recv() => {
                        if clean(cleanup.unwrap_or(Cleanup::Stop), &mut inputs, &input_secrets, &gw, &sid, &relay).await {
                            break;
                        }
                    }
                    request = recv.recv() => {
                        let Some(call) = request else { inputs.close(&gw, &sid, &relay, None).await; relay.disconnected(&gw, &sid).await; break; };
                        if call.cancel.is_cancelled() { continue; }
                        let binding = binding.clone();
                        let activity = activity.clone();
                        let (gw, sid, owner, relay, inputs) = (gw.clone(), sid.clone(), owner.clone(), relay.clone(), inputs.clone());
                        crate::server::spawn(Box::pin(async move {
                            let result = if matches!(call.door, Door::Activity) {
                                activity.publish(&call.block, call.payload).await
                            } else if matches!(call.door, Door::Input) {
                                inputs.service(&gw, (&sid, &owner), &relay, &call.block, call.payload, &call.cancel).await.map(HostValue::new)
                            } else {
                                run(&gw, &sid, &owner, &relay, binding, call.door, call.payload, &call.cancel).await
                            };
                            let reply = match result {
                                Ok(value) => HostResult::Value { value },
                                Err(error) => refusal(&error),
                            };
                            let _ = call.reply.send(reply);
                        }));
                    }
                }
            }
        }));
        Self {
            calls,
            close,
            secrets,
        }
    }

    pub(super) fn close(&self, call: Option<&CallId>) {
        self.secrets.close(call);
        let _ = self
            .close
            .send(call.cloned().map_or(Cleanup::Stop, Cleanup::Call));
    }

    pub(super) fn reset(&self) {
        self.secrets.close(None);
        drop(self.close.send(Cleanup::Reset));
    }

    pub(super) fn call(
        &self,
        door: Door,
        block: CallId,
        payload: Value,
        cancel: CallbackCancel,
    ) -> Result<HostResult, HostFailure> {
        let (reply, result) = oneshot::channel();
        self.calls
            .try_send(Call {
                door,
                block,
                payload,
                cancel,
                reply,
            })
            .map_err(|_| HostFailure)?;
        result.blocking_recv().map_err(|_| HostFailure)
    }
}

async fn clean(
    cleanup: Cleanup,
    inputs: &mut Arc<Inputs>,
    secrets: &Secrets,
    gateway: &Weak<Gateway>,
    sid: &str,
    relay: &Relay,
) -> bool {
    let call = match &cleanup {
        Cleanup::Call(call) => Some(call),
        Cleanup::Reset | Cleanup::Stop => None,
    };
    inputs.close(gateway, sid, relay, call).await;
    match cleanup {
        Cleanup::Call(_) => false,
        Cleanup::Reset => {
            *inputs = Arc::new(Inputs::new(secrets.clone()));
            if let Some(gateway) = gateway.upgrade() {
                relay.close_inline(&gateway, sid).await;
            }
            false
        }
        Cleanup::Stop => {
            relay.disconnected(gateway, sid).await;
            true
        }
    }
}

fn invalid() -> ApiError {
    ApiError::new(400, "invalid-request", "Invalid extension input request.")
}

/// The payload of `ask_service` in `extension-host.json`: one question to the person.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Question {
    prompt: String,
    title: Option<String>,
    is_confirmation: Option<bool>,
    is_masked: Option<bool>,
    timeout_ms: Option<u64>,
}

impl Question {
    fn read(payload: Value) -> Result<Self, ApiError> {
        shaped(payload)
            .filter(|question: &Self| !question.prompt.trim().is_empty())
            .ok_or_else(invalid)
    }

    fn confirms(&self) -> bool {
        self.is_confirmation == Some(true)
    }

    /// The same question as a form with one field.
    fn form(&self) -> FormOpening {
        let kind = if self.confirms() {
            "checkbox"
        } else if self.is_masked == Some(true) {
            "password"
        } else {
            "plaintext"
        };
        let title = self.title.as_deref().unwrap_or("Input needed").to_owned();
        let field = Field {
            kind,
            id: ANSWER,
            label: &self.prompt,
        };
        let form = FormOpening::new(title, [field]);
        match self.timeout_ms {
            Some(timeout) => form.timeout_ms(timeout),
            None => form,
        }
    }
}

/// The id of the one field of a question.
const ANSWER: &str = "value";

/// The one field of a question.
#[derive(Serialize)]
struct Field<'a> {
    #[serde(rename = "type")]
    kind: &'static str,
    id: &'static str,
    label: &'a str,
}

/// The keys of a live View call that choose its owner. The View registry checks the rest.
#[derive(Default, Deserialize)]
#[serde(default)]
struct LiveOwner {
    on_event: Option<Value>,
    hooks: Option<Value>,
    #[serde(deserialize_with = "foreign::string")]
    view_id: Option<String>,
}

/// A form of a worker. The host knows the session, so the worker can only repeat it.
#[derive(Deserialize)]
struct OwnForm {
    #[serde(default, deserialize_with = "foreign::given")]
    session_id: Option<Value>,
    #[serde(flatten)]
    form: Map<String, Value>,
}

impl LiveOwner {
    fn is_generation(&self, gateway: &Gateway) -> bool {
        let view = self.view_id.as_deref();
        self.on_event.is_some()
            || self.hooks.is_some()
            || view.is_some_and(|id| gateway.views().has_extension_generation(id))
    }
}

#[allow(clippy::too_many_arguments)]
async fn run(
    gw: &Weak<Gateway>,
    sid: &str,
    owner: &str,
    relay: &Relay,
    binding: Arc<dyn ExtensionViewBinding>,
    door: Door,
    mut payload: Value,
    cancel: &CallbackCancel,
) -> Result<HostValue, ApiError> {
    let gateway = gw
        .upgrade()
        .ok_or_else(|| ApiError::new(503, "engine-unavailable", "The gateway stopped."))?;
    if matches!(door, Door::Live) {
        let live = foreign::view::<LiveOwner>(&payload);
        if !sid.is_empty() && !live.is_generation(&gateway) {
            return relay.live(&gateway, sid, owner, payload).await;
        }
        let session = (!sid.is_empty()).then_some(sid);
        let views = gateway.views();
        let answer = views.extension_live(&gateway, session, owner, binding, payload);
        return answer.await.map(HostValue::new);
    }
    if sid.is_empty() {
        return Err(invalid());
    }
    let question = matches!(door, Door::Ask)
        .then(|| Question::read(payload.take()))
        .transpose()?;
    let form = if let Some(question) = &question {
        question.form()
    } else {
        let OwnForm { session_id, form } = shaped(payload).ok_or_else(invalid)?;
        if session_id.is_some_and(|given| given != sid) {
            return Err(invalid());
        }
        FormOpening::exact(form).ok_or_else(invalid)?
    };
    let views = gateway.views().clone();
    drop(gateway);
    let answer = views
        .ask_input(
            gw.clone(),
            sid,
            Owner::Extension(owner.into()),
            form,
            Box::pin(async {
                cancel.cancelled().await;
                if let Some(gw) = gw.upgrade() {
                    relay.after_turn(&gw, sid).await;
                }
            }),
        )
        .await?;
    let Some(question) = question else {
        return Ok(HostValue::new(answer));
    };
    if !answer.is_submitted {
        return Ok(HostValue::new(Asked::new(AskStatus::Cancelled, None)));
    }
    let mut value = answer.values.and_then(|mut values| values.remove(ANSWER)?);
    if question.confirms() {
        value = Some(InputValue::Flag(value == Some(InputValue::Flag(true))));
    }
    Ok(HostValue::new(Asked::new(AskStatus::Answered, value)))
}
