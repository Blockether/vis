//! One bounded validator mailbox per worker-owned form receipt.

mod coerce;

use super::{
    Entry, EntryRef, Owner, ViewRegistry, id, invalid_patch,
    operator::{flatten, known_field, secret},
};
use crate::{ApiError, Gateway, ports::Clock};
use serde_json::{Map, Value, json};
use std::collections::BTreeMap;
use vis_codec::lock::Lock;

const VALIDATE_MS: u64 = 10_000;
const REQUEST_BYTES: usize = 256 * 1024;

struct Pending {
    data: Value,
    issued: bool,
    verdict: Option<Option<String>>,
}

struct Round {
    deadline: u64,
    pending: Option<Pending>,
}

pub(super) struct Input {
    fields: Vec<Value>,
    counts: BTreeMap<String, u8>,
    round: Lock<Option<Round>>,
    handles: Lock<Vec<(String, String)>>,
}

impl std::fmt::Debug for Input {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("WorkerInput { .. }")
    }
}

/// The host keeps this receipt in the opening worker and call's private map.
#[derive(Debug)]
pub struct WorkerReceipt(EntryRef);

impl Drop for WorkerReceipt {
    fn drop(&mut self) {
        self.input().handles.take();
    }
}

/// Delivery to that owner only. Do not copy secret values into public events or errors.
pub struct InputDelivery {
    pub value: Value,
    pub masked: Vec<String>,
    pub handles: Vec<(String, String)>,
}

impl std::fmt::Debug for InputDelivery {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("InputDelivery { .. }")
    }
}

impl ViewRegistry {
    pub async fn open_worker_input(
        &self,
        gw: &Gateway,
        sid: &str,
        owner: Owner,
        body: Value,
        validators: &Value,
    ) -> Result<WorkerReceipt, ApiError> {
        self.open_input_entry(gw, sid, owner, body, Some(validators))
            .await
            .map(WorkerReceipt)
    }
}

impl WorkerReceipt {
    pub fn id(&self) -> String {
        self.0.id().to_owned()
    }

    #[expect(
        clippy::expect_used,
        reason = "open_worker_input makes each receipt from an entry with worker input"
    )]
    fn input(&self) -> &Input {
        self.0.worker_input.as_ref().expect("worker receipt")
    }

    pub async fn poll(&self, clock: &dyn Clock, wait_ms: u64) -> InputDelivery {
        let entry = &self.0;
        let input = self.input();
        let deadline = clock.monotonic_ms().saturating_add(wait_ms.min(60_000));
        loop {
            let serial = entry.feed.signal.serial();
            if let Some(answer) = entry.result() {
                // A form that closed under a submission gives no secret away.
                let handles = (answer["is_submitted"] == true).then(|| input.handles.take());
                return InputDelivery {
                    value: answer,
                    masked: vec![],
                    handles: handles.unwrap_or_default(),
                };
            }
            let now = clock.monotonic_ms();
            if let Some(pending) = input
                .round
                .lock()
                .as_mut()
                .filter(|round| round.deadline > now)
                .and_then(|round| round.pending.as_mut())
                .filter(|pending| !pending.issued)
            {
                pending.issued = true;
                let masked = input.masked(&pending.data["values"]);
                return InputDelivery {
                    value: json!({"validation":pending.data}),
                    masked,
                    handles: vec![],
                };
            }
            let remaining = deadline.saturating_sub(now);
            if remaining == 0 {
                return InputDelivery {
                    value: Value::Null,
                    masked: vec![],
                    handles: vec![],
                };
            }
            entry.feed.signal.wait(serial, clock, remaining).await;
        }
    }

    pub fn validate(
        &self,
        clock: &dyn Clock,
        id: &str,
        verdict: &Value,
    ) -> Result<Value, ApiError> {
        let inactive = || invalid_patch("The input validation is no longer pending.");
        if !self.0.is_open() {
            return Err(inactive());
        }
        let mut state = self.input().round.lock();
        let pending = state
            .as_mut()
            .filter(|round| round.deadline > clock.monotonic_ms())
            .and_then(|round| round.pending.as_mut())
            .filter(|pending| {
                pending.issued && pending.verdict.is_none() && pending.data["id"] == id
            })
            .ok_or_else(inactive)?;
        let redact = |message: &str| {
            if self
                .input()
                .masked(&pending.data["values"])
                .iter()
                .any(|secret| message.contains(secret))
            {
                "The answer is not valid.".into()
            } else {
                message.into()
            }
        };
        let message = match verdict {
            Value::Null | Value::Bool(true) => None,
            Value::Bool(false) => Some("The answer is not valid.".into()),
            Value::String(text) if text.chars().count() <= 4096 => {
                Some(if text.trim().is_empty() {
                    "The answer is not valid.".into()
                } else {
                    redact(text)
                })
            }
            _ => {
                return Err(invalid_patch(
                    "An input verdict must be null, true, false, or short text.",
                ));
            }
        };
        pending.verdict = Some(message);
        self.0.feed.signal.notify();
        Ok(json!({"is_validated":true}))
    }

    pub async fn close(&self, gw: &Gateway, force: bool) -> Result<bool, ApiError> {
        if !force && self.0.record.lock().view["is_cancellable"] == false {
            return Ok(false);
        }
        gw.views()
            .settle_input(
                gw,
                &self.0,
                if force { "interrupted" } else { "cancelled" },
                None,
            )
            .await
    }
}

struct Submission<'a>(&'a Input);
impl Drop for Submission<'_> {
    fn drop(&mut self) {
        self.0.end();
    }
}

impl Input {
    pub(super) fn new(spec: &Value, nodes: &mut Value) -> Result<Self, ApiError> {
        let fields: Vec<_> = flatten(nodes)
            .into_iter()
            .filter(|node| known_field(node))
            .cloned()
            .collect();
        let mut counts = BTreeMap::new();
        if !spec.is_null() {
            let invalid =
                || invalid_patch("Name 1 to 64 input fields with 1 to 8 validators each.");
            let spec = spec
                .as_object()
                .filter(|s| (1..=64).contains(&s.len()))
                .ok_or_else(invalid)?;
            for (name, count) in spec {
                let count = count
                    .as_u64()
                    .filter(|v| (1..=8).contains(v))
                    .ok_or_else(invalid)?;
                if name.trim().is_empty()
                    || name.chars().count() > 256
                    || !fields.iter().any(|field| field["id"] == name.as_str())
                {
                    return Err(invalid());
                }
                counts.insert(name.clone(), count as u8);
            }
        }
        fn mask(nodes: &mut Value) {
            if let Some(nodes) = nodes.as_array_mut() {
                for node in nodes {
                    let masked = secret(node);
                    if let Some(row) = node.as_object_mut() {
                        row.shift_remove("is_secret");
                        if masked {
                            row.shift_remove("default");
                            row.shift_remove("value");
                        }
                        if let Some(children) = row.get_mut("children") {
                            mask(children);
                        }
                    }
                }
            }
        }
        mask(nodes);
        Ok(Self {
            fields,
            counts,
            round: Lock::default(),
            handles: Lock::default(),
        })
    }

    pub(super) fn end(&self) {
        self.round.take();
    }

    fn masked(&self, values: &Value) -> Vec<String> {
        self.fields
            .iter()
            .filter(|field| secret(field))
            .filter_map(|field| values[field["id"].as_str()?].as_str())
            .filter(|value| !value.is_empty())
            .map(str::to_owned)
            .collect()
    }

    pub(super) async fn submit(
        &self,
        gw: &Gateway,
        views: &ViewRegistry,
        entry: &Entry,
        raw: &Value,
        mut answer: Value,
    ) -> Result<Value, ApiError> {
        let refused = |mut answer: Value, reason: &str, errors: Map<String, Value>| {
            answer["is_accepted"] = false.into();
            answer["reason"] = reason.into();
            if !errors.is_empty() {
                answer["errors"] = errors.into()
            }
            answer
        };
        let clock = &*gw.ports().clock;
        let deadline = clock.monotonic_ms().saturating_add(VALIDATE_MS);
        let is_busy = {
            let mut round = self.round.lock();
            let is_busy = round.is_some();
            round.get_or_insert(Round {
                deadline,
                pending: None,
            });
            is_busy
        };
        if is_busy {
            let errors = self
                .fields
                .iter()
                .filter_map(|field| field["id"].as_str())
                .find(|key| self.counts.contains_key(*key))
                .map(|key| (key.into(), json!("Another submission is being validated.")))
                .into_iter()
                .collect();
            return Ok(refused(answer, "invalid", errors));
        }
        let _release = Submission(self);
        let mut values = Map::new();
        let mut errors = Map::new();
        for field in &self.fields {
            let Some(key) = field["id"].as_str() else {
                continue;
            };
            let raw = raw
                .get(key)
                .or_else(|| field.get("default"))
                .unwrap_or(&Value::Null);
            match coerce::value(field, raw) {
                Ok(value) => {
                    values.insert(key.into(), value);
                }
                Err(mut message) => {
                    if secret(field)
                        && let Some(s) = raw.as_str().filter(|s| !s.is_empty())
                        && message.contains(s)
                    {
                        message = "The answer is not valid.".into();
                    }
                    errors.insert(key.into(), message.into());
                }
            }
        }
        let mut values = Value::Object(values);
        for field in &self.fields {
            let Some(key) = field["id"].as_str() else {
                continue;
            };
            if errors.contains_key(key) {
                continue;
            }
            for index in 0..self.counts.get(key).copied().unwrap_or_default() {
                if !entry.is_open() || !views.current(entry) {
                    return Ok(refused(answer, "closed", Map::new()));
                }
                if let Some(message) = self
                    .run_validator(gw, entry, key, index, &values, deadline)
                    .await?
                {
                    if !entry.is_open() || !views.current(entry) {
                        return Ok(refused(answer, "closed", Map::new()));
                    }
                    errors.insert(key.into(), message.into());
                    break;
                }
            }
        }
        if !errors.is_empty() {
            return Ok(refused(answer, "invalid", errors));
        }
        if !entry.is_open() || !views.current(entry) {
            return Ok(refused(answer, "closed", Map::new()));
        }
        let mut handles = Vec::new();
        for field in self.fields.iter().filter(|field| secret(field)) {
            let Some(key) = field["id"].as_str() else {
                continue;
            };
            if let Some(text) = values[key].as_str() {
                let handle = format!("vis-secret:{}", id(gw)?);
                handles.push((handle.clone(), text.to_owned()));
                values[key] = handle.into();
            }
        }
        self.handles.replace(handles);
        answer["is_accepted"] = views
            .settle_input(gw, entry, "submitted", Some(values))
            .await?
            .into();
        Ok(answer)
    }

    async fn run_validator(
        &self,
        gw: &Gateway,
        entry: &Entry,
        key: &str,
        index: u8,
        values: &Value,
        deadline: u64,
    ) -> Result<Option<String>, ApiError> {
        let data =
            json!({"id":id(gw)?,"field":key,"index":index,"value":values[key],"values":values});
        if serde_json::to_vec(&data).map_or(true, |v| v.len() > REQUEST_BYTES) {
            return Ok(Some("The values exceed the validation size limit.".into()));
        }
        {
            let mut state = self.round.lock();
            let Some(round) = state.as_mut() else {
                return Ok(Some("The form is closed.".into()));
            };
            round.pending = Some(Pending {
                data,
                issued: false,
                verdict: None,
            });
        }
        entry.feed.signal.notify();
        let clock = &*gw.ports().clock;
        loop {
            let serial = entry.feed.signal.serial();
            if !entry.is_open() {
                return Ok(Some("The form is closed.".into()));
            }
            let verdict = self.round.lock().as_mut().and_then(|round| {
                if round.pending.as_ref()?.verdict.is_some() {
                    round.pending.take()?.verdict
                } else {
                    None
                }
            });
            if let Some(verdict) = verdict {
                return Ok(verdict);
            }
            let remaining = deadline.saturating_sub(clock.monotonic_ms());
            if remaining == 0 {
                return Ok(Some("The validator did not reply in time.".into()));
            }
            entry.feed.signal.wait(serial, clock, remaining).await;
        }
    }
}
