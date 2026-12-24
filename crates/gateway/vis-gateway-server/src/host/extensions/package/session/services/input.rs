//! Match input receipts and masked answers to the admitted worker call.

use super::Relay;
use serde_json::{Value, json};
use std::{
    collections::{BTreeMap, BTreeSet},
    sync::{Arc, Mutex, Weak},
};
use vis_codec::lock::Lock;
use vis_gateway_core::{
    ApiError, Gateway,
    views::{InputDelivery, Owner, WorkerReceipt},
};
use vis_guest::CallId;
use vis_guest::native::CallbackCancel;

struct Owned {
    call: Option<CallId>,
    input: WorkerReceipt,
}

/// Open requests of one worker connection.
const MAX_INPUTS: usize = 64;

#[derive(Default)]
struct Receipts {
    rows: BTreeMap<String, Arc<Owned>>,
    is_closed: bool,
}

pub(super) struct Inputs {
    receipts: Lock<Receipts>,
    secrets: Secrets,
}

fn invalid() -> ApiError {
    ApiError::new(400, "invalid-request", "Invalid extension input request.")
}

fn stopped() -> ApiError {
    ApiError::new(
        410,
        "input-not-found",
        "This call does not own that input request.",
    )
}

impl Inputs {
    pub(super) fn new(secrets: Secrets) -> Self {
        Self {
            receipts: Lock::default(),
            secrets,
        }
    }

    pub(super) async fn close(
        &self,
        gateway: &Weak<Gateway>,
        sid: &str,
        relay: &Relay,
        call: Option<&CallId>,
    ) {
        let closed = self.take(call);
        if !closed.is_empty()
            && let Some(gw) = gateway.upgrade()
        {
            relay.after_turn(&gw, sid).await;
            for receipt in closed {
                let _ = receipt.input.close(&gw, true).await;
            }
        }
    }

    /// Take the receipts of `call`. Without a call, take each one and accept no more.
    fn take(&self, call: Option<&CallId>) -> Vec<Arc<Owned>> {
        let mut receipts = self.receipts.lock();
        receipts.is_closed |= call.is_none();
        receipts
            .rows
            .extract_if(.., |_, row| call.is_none() || row.call.as_ref() == call)
            .map(|(_, row)| row)
            .collect()
    }

    /// Keep an open request, or give it back when nobody will close it later: the
    /// connection or its call ended, or there are too many. A call is cancelled
    /// before its receipts are taken.
    pub(super) fn register(
        &self,
        call: Option<CallId>,
        input: WorkerReceipt,
        cancel: &CallbackCancel,
    ) -> Result<String, WorkerReceipt> {
        let mut receipts = self.receipts.lock();
        if receipts.is_closed || cancel.is_cancelled() || receipts.rows.len() >= MAX_INPUTS {
            return Err(input);
        }
        let id = input.id();
        receipts
            .rows
            .insert(id.clone(), Arc::new(Owned { call, input }));
        Ok(id)
    }

    pub(super) async fn service(
        &self,
        gateway: &Weak<Gateway>,
        caller: (&str, &str),
        relay: &Relay,
        call: &CallId,
        mut payload: Value,
        cancel: &CallbackCancel,
    ) -> Result<Value, ApiError> {
        let (sid, owner) = caller;
        let gw = gateway.upgrade().ok_or_else(stopped)?;
        if self.receipts.lock().is_closed || cancel.is_cancelled() {
            return Err(stopped());
        }
        let fields = payload.as_object_mut().ok_or_else(invalid)?;
        let op = fields.shift_remove("op").ok_or_else(invalid)?;
        let Some(op) = op.as_str() else {
            return Err(invalid());
        };
        if op == "open" {
            if self.receipts.lock().rows.len() >= MAX_INPUTS {
                return Err(invalid());
            }
            let request = fields.shift_remove("request").ok_or_else(invalid)?;
            if request.as_object().is_none_or(|row| {
                row.keys().any(|key| {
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
            }) {
                return Err(invalid());
            }
            let validators = fields.shift_remove("validators");
            if !fields.is_empty()
                || validators
                    .as_ref()
                    .is_some_and(|v| !v.is_object() || !relay.can_validate())
            {
                return Err(invalid());
            }
            let receipt = gw
                .views()
                .open_worker_input(
                    &gw,
                    sid,
                    Owner::Extension(owner.into()),
                    request,
                    validators.as_ref().unwrap_or(&Value::Null),
                )
                .await?;
            let owner = (validators.is_some() || relay.call_owned_input()).then(|| call.clone());
            return match self.register(owner, receipt, cancel) {
                Ok(id) => Ok(json!({"id":id})),
                Err(receipt) => {
                    relay.after_turn(&gw, sid).await;
                    let _ = receipt.close(&gw, true).await;
                    Err(stopped())
                }
            };
        }
        let id = fields.shift_remove("id").ok_or_else(invalid)?;
        let id = id.as_str().ok_or_else(invalid)?;
        let receipt = self
            .receipts
            .lock()
            .rows
            .get(id)
            .filter(|receipt| receipt.call.as_ref().is_none_or(|owner| owner == call))
            .cloned()
            .ok_or_else(stopped)?;
        let input = &receipt.input;
        let clock = &*gw.ports().clock;
        match op {
            "poll" => {
                let wait = fields
                    .shift_remove("wait_ms")
                    .map_or(Some(0), |v| v.as_u64().filter(|n| *n <= 60_000));
                let wait = wait.filter(|_| fields.is_empty()).ok_or_else(invalid)?;
                let delivery = tokio::select! {
                    biased;
                    _ = crate::host::callbacks::cancelled(cancel) => return Err(stopped()),
                    delivery = input.poll(clock, wait) => delivery,
                };
                if delivery.value.get("is_submitted").is_some() {
                    let mut receipts = self.receipts.lock();
                    if receipts
                        .rows
                        .get(id)
                        .is_some_and(|row| Arc::ptr_eq(row, &receipt))
                    {
                        receipts.rows.remove(id);
                    } else {
                        return Err(stopped());
                    }
                }
                self.secrets.deliver(call, cancel, delivery)
            }
            "cancel" if fields.is_empty() => {
                Ok(json!({"is_cancelled": input.close(&gw, false).await?}))
            }
            "validate" if relay.can_validate() => {
                let validation_id = fields.shift_remove("validation_id").ok_or_else(invalid)?;
                let verdict = fields.shift_remove("verdict").ok_or_else(invalid)?;
                let validation_id = validation_id
                    .as_str()
                    .filter(|_| fields.is_empty())
                    .ok_or_else(invalid)?;
                if verdict.as_str().is_some_and(|v| v.chars().count() > 4096) {
                    return Err(invalid());
                }
                // A verdict goes only to its form. Do not copy any masked text into an error.
                let verdict = if self.secrets.is_masked(call, &verdict) {
                    Value::Bool(false)
                } else {
                    verdict
                };
                input.validate(clock, validation_id, &verdict)
            }
            _ => Err(invalid()),
        }
    }
}

#[derive(Default)]
struct CallSecrets {
    masked: BTreeSet<String>,
    handles: BTreeMap<String, String>,
}

#[derive(Clone, Default)]
pub(super) struct Secrets(Arc<Mutex<BTreeMap<String, CallSecrets>>>);

impl Secrets {
    fn deliver(
        &self,
        call: &CallId,
        cancel: &CallbackCancel,
        delivery: InputDelivery,
    ) -> Result<Value, ApiError> {
        let InputDelivery {
            value,
            masked,
            handles,
        } = delivery;
        if masked.is_empty() && handles.is_empty() {
            return Ok(value);
        }
        let mut calls = self.0.lock().map_err(|_| stopped())?;
        if cancel.is_cancelled() {
            return Err(stopped());
        }
        let row = calls.entry(call.0.clone()).or_default();
        if row.masked.len() + row.handles.len() + masked.len() + handles.len() > 512 {
            return Err(ApiError::new(
                400,
                "input-limit",
                "Too many masked answers in one call.",
            ));
        }
        row.masked.extend(masked);
        row.handles.extend(handles);
        Ok(value)
    }

    pub(super) fn is_masked(&self, call: &CallId, value: &Value) -> bool {
        fn contains(value: &Value, matched: &impl Fn(&str) -> bool) -> bool {
            match value {
                Value::String(s) => matched(s),
                Value::Array(values) => values.iter().any(|v| contains(v, matched)),
                Value::Object(values) => values
                    .iter()
                    .any(|(key, value)| matched(key) || contains(value, matched)),
                _ => false,
            }
        }
        self.0
            .lock()
            .ok()
            .and_then(|calls| {
                calls.get(&call.0).map(|row| {
                    contains(value, &|text| {
                        row.masked
                            .iter()
                            .any(|secret| !secret.is_empty() && text.contains(secret))
                    })
                })
            })
            .unwrap_or_default()
    }

    pub(super) fn reveal(&self, call: &CallId, handle: &str) -> Option<String> {
        let mut calls = self.0.lock().ok()?;
        let row = calls.get_mut(&call.0)?;
        let secret = row.handles.get(handle)?.clone();
        row.masked.insert(secret.clone());
        Some(secret)
    }

    pub(super) fn forget(&self, call: &CallId, handle: &str) -> bool {
        self.0
            .lock()
            .ok()
            .and_then(|mut calls| calls.get_mut(&call.0)?.handles.remove(handle))
            .is_some()
    }

    pub(super) fn close(&self, call: Option<&CallId>) {
        if let Ok(mut calls) = self.0.lock() {
            if let Some(call) = call {
                calls.remove(&call.0);
            } else {
                calls.clear();
            }
        }
    }
}
