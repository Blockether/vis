//! Move a worker's View and input requests onto the local gateway loop.

use super::{
    Relay,
    activity::Activity,
    input::{Inputs, Secrets},
};
use serde_json::{Value, json};
use std::sync::{Arc, Weak};
use tokio::sync::{mpsc, oneshot};
use vis_gateway_core::{
    ApiError, Gateway,
    views::{ExtensionViewBinding, Owner},
};
use vis_guest::native::{CallbackCancel, HostFailure};
use vis_guest::{CallId, HostResult};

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
        crate::server::spawn_local(Box::pin(async move {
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
                        crate::server::spawn_local(Box::pin(async move {
                            let result = if matches!(call.door, Door::Activity) {
                                activity.publish(&call.block, call.payload).await
                            } else if matches!(call.door, Door::Input) {
                                inputs.service(&gw, (&sid, &owner), &relay, &call.block, call.payload, &call.cancel).await
                            } else {
                                run(&gw, &sid, &owner, &relay, binding, call.door, call.payload, &call.cancel).await
                            };
                            let reply = match result {
                                Ok(value) => HostResult::Value { value },
                                Err(error) => {
                                    let envelope = error.envelope();
                                    HostResult::Error {
                                        error: envelope["error"]["message"].as_str().unwrap_or("The extension service failed.").into(),
                                        error_data: envelope["error"].as_object().cloned(),
                                        cancelled: None,
                                    }
                                }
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

fn ask_body(payload: &Value) -> Result<(Value, bool), ApiError> {
    let fields = payload.as_object().ok_or_else(invalid)?;
    if fields.keys().any(|key| {
        ![
            "title",
            "prompt",
            "is_confirmation",
            "is_masked",
            "timeout_ms",
        ]
        .contains(&key.as_str())
    }) || ["is_confirmation", "is_masked"].iter().any(|key| {
        fields
            .get(*key)
            .is_some_and(|v| !v.is_null() && !v.is_boolean())
    }) {
        return Err(invalid());
    }
    let prompt = payload["prompt"]
        .as_str()
        .filter(|s| !s.trim().is_empty())
        .ok_or_else(invalid)?;
    let title = payload["title"].as_str().unwrap_or("Input needed");
    let confirmation = payload["is_confirmation"] == true;
    let ty = if confirmation {
        "checkbox"
    } else if payload["is_masked"] == true {
        "password"
    } else {
        "plaintext"
    };
    let body = json!({"title":title,"nodes":[{"type":ty,"id":"value","label":prompt}],"timeout_ms":payload["timeout_ms"]});
    Ok((body, confirmation))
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
) -> Result<Value, ApiError> {
    let gateway = gw
        .upgrade()
        .ok_or_else(|| ApiError::new(503, "engine-unavailable", "The gateway stopped."))?;
    if matches!(door, Door::Live) {
        let explicit = !payload["on_event"].is_null()
            || !payload["hooks"].is_null()
            || payload["view_id"]
                .as_str()
                .is_some_and(|id| gateway.views().has_extension_generation(id));
        if !sid.is_empty() && !explicit {
            return relay.live(&gateway, sid, owner, payload).await;
        }
        return gateway
            .views()
            .extension_live(
                &gateway,
                (!sid.is_empty()).then_some(sid),
                owner,
                binding,
                payload,
            )
            .await;
    }
    if sid.is_empty() {
        return Err(invalid());
    }
    let (body, confirmation) = if matches!(door, Door::Ask) {
        ask_body(&payload)?
    } else {
        let fields = payload.as_object_mut().ok_or_else(invalid)?;
        if fields
            .remove("session_id")
            .is_some_and(|value| value != sid)
            || fields.keys().any(|key| {
                ![
                    "title",
                    "description",
                    "nodes",
                    "submit_label",
                    "cancel_label",
                    "is_cancellable",
                    "timeout_ms",
                ]
                .contains(&key.as_str())
            })
        {
            return Err(invalid());
        }
        (payload, false)
    };
    let views = gateway.views().clone();
    drop(gateway);
    let answer = views
        .ask_input(
            gw.clone(),
            sid,
            Owner::Extension(owner.into()),
            body,
            Box::pin(async {
                crate::host::callbacks::cancelled(cancel).await;
                if let Some(gw) = gw.upgrade() {
                    relay.after_turn(&gw, sid).await;
                }
            }),
        )
        .await?;
    if !matches!(door, Door::Ask) {
        return Ok(answer);
    }
    if answer["is_submitted"] != true {
        return Ok(json!({"status":"cancelled","value":null}));
    }
    let value = &answer["values"]["value"];
    Ok(
        json!({"status":"answered","value":if confirmation { json!(value == true) } else { value.clone() }}),
    )
}
