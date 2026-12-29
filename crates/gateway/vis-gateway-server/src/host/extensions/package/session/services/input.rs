//! Match input receipts and masked answers to the admitted worker call.

use super::Relay;
use crate::host::extensions::package::gateway_call::{given, shaped};
use serde::{Deserialize, Serialize, de::IgnoredAny};
use serde_json::{Map, Value};
use std::{
    collections::{BTreeMap, BTreeSet},
    sync::{Arc, Mutex, Weak},
};
use vis_codec::lock::Lock;
use vis_contract::worker::CallId;
use vis_gateway_core::{
    ApiError, Gateway,
    views::{InputDelivery, InputNews, Owner, WorkerReceipt},
};
use vis_tools::worker::host::CallbackCancel;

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

/// The payload of `input-cancel_service` in `extension-host.json`.
#[derive(Deserialize)]
#[serde(tag = "op", rename_all = "snake_case", deny_unknown_fields)]
enum InputCall {
    Open(Opening),
    Poll {
        id: String,
        #[serde(default)]
        wait_ms: u64,
    },
    Cancel {
        id: String,
    },
    Validate {
        id: String,
        validation_id: String,
        verdict: Value,
    },
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Opening {
    request: Map<String, Value>,
    #[serde(default, deserialize_with = "given")]
    validators: Option<Map<String, Value>>,
}

/// The answer of `input-cancel_service`.
#[derive(Serialize)]
#[serde(untagged)]
pub(super) enum InputReply {
    Opened { id: String },
    News(InputNews),
    Cancelled { is_cancelled: bool },
    Validated { is_validated: bool },
}

/// Whether a payload answers a validation. Such an answer can hold a masked text.
pub(super) fn is_verdict(payload: &Value) -> bool {
    matches!(
        InputCall::deserialize(payload),
        Ok(InputCall::Validate { .. })
    )
}

/// Whether a request of a worker has only keys of `sdk_input_request` in `gateway.json`. The
/// View registry checks their values.
pub(super) fn is_form(request: &Map<String, Value>) -> bool {
    #[expect(dead_code, reason = "only the names count")]
    #[derive(Deserialize)]
    #[serde(deny_unknown_fields)]
    struct Form {
        title: Option<IgnoredAny>,
        description: Option<IgnoredAny>,
        nodes: Option<IgnoredAny>,
        submit_label: Option<IgnoredAny>,
        cancel_label: Option<IgnoredAny>,
        is_cancellable: Option<IgnoredAny>,
        timeout_ms: Option<IgnoredAny>,
    }
    Form::deserialize(request).is_ok()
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
        payload: Value,
        cancel: &CallbackCancel,
    ) -> Result<InputReply, ApiError> {
        let gw = gateway.upgrade().ok_or_else(stopped)?;
        if self.receipts.lock().is_closed || cancel.is_cancelled() {
            return Err(stopped());
        }
        match shaped(payload).ok_or_else(invalid)? {
            InputCall::Open(opening) => self.open(&gw, caller, relay, call, opening, cancel).await,
            InputCall::Poll { id, wait_ms } if wait_ms <= 60_000 => {
                let receipt = self.owned(&id, call)?;
                let clock = &*gw.ports().clock;
                let delivery = tokio::select! {
                    biased;
                    _ = cancel.cancelled() => return Err(stopped()),
                    delivery = receipt.input.poll(clock, wait_ms) => delivery,
                };
                if delivery.news.is_answer() {
                    self.settle(&id, &receipt)?;
                }
                self.secrets.deliver(call, cancel, delivery)
            }
            InputCall::Cancel { id } => {
                let receipt = self.owned(&id, call)?;
                let is_cancelled = receipt.input.close(&gw, false).await?;
                Ok(InputReply::Cancelled { is_cancelled })
            }
            InputCall::Validate {
                id,
                validation_id,
                verdict,
            } if relay.can_validate() => {
                let receipt = self.owned(&id, call)?;
                if verdict.as_str().is_some_and(|v| v.chars().count() > 4096) {
                    return Err(invalid());
                }
                // A verdict goes only to its form. Do not copy any masked text into an error.
                let verdict = if self.secrets.is_masked(call, &verdict) {
                    Value::Bool(false)
                } else {
                    verdict
                };
                let clock = &*gw.ports().clock;
                receipt.input.validate(clock, &validation_id, &verdict)?;
                Ok(InputReply::Validated { is_validated: true })
            }
            InputCall::Poll { .. } | InputCall::Validate { .. } => Err(invalid()),
        }
    }

    async fn open(
        &self,
        gw: &Gateway,
        (sid, owner): (&str, &str),
        relay: &Relay,
        call: &CallId,
        opening: Opening,
        cancel: &CallbackCancel,
    ) -> Result<InputReply, ApiError> {
        let Opening {
            request,
            validators,
        } = opening;
        if self.receipts.lock().rows.len() >= MAX_INPUTS
            || !is_form(&request)
            || (validators.is_some() && !relay.can_validate())
        {
            return Err(invalid());
        }
        let is_owned = validators.is_some() || relay.call_owned_input();
        let owner = Owner::Extension(owner.into());
        let receipt = gw
            .views()
            .open_worker_input(gw, sid, owner, request.into(), validators.as_ref())
            .await?;
        match self.register(is_owned.then(|| call.clone()), receipt, cancel) {
            Ok(id) => Ok(InputReply::Opened { id }),
            Err(receipt) => {
                relay.after_turn(gw, sid).await;
                drop(receipt.close(gw, true).await);
                Err(stopped())
            }
        }
    }

    /// The open request with this id, if the call can use it.
    fn owned(&self, id: &str, call: &CallId) -> Result<Arc<Owned>, ApiError> {
        let receipts = self.receipts.lock();
        let receipt = receipts.rows.get(id).cloned();
        receipt
            .filter(|receipt| receipt.call.as_ref().is_none_or(|owner| owner == call))
            .ok_or_else(stopped)
    }

    /// Give an answered request up once.
    fn settle(&self, id: &str, receipt: &Arc<Owned>) -> Result<(), ApiError> {
        let mut receipts = self.receipts.lock();
        let row = receipts.rows.get(id);
        if !row.is_some_and(|row| Arc::ptr_eq(row, receipt)) {
            return Err(stopped());
        }
        receipts.rows.remove(id);
        Ok(())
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
    ) -> Result<InputReply, ApiError> {
        let InputDelivery {
            news,
            masked,
            handles,
        } = delivery;
        if masked.is_empty() && handles.is_empty() {
            return Ok(InputReply::News(news));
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
        Ok(InputReply::News(news))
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
