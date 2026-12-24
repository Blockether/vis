use super::{
    Edit, Entry, EntryRef, Owner, SECRET_PREFIX, ViewGuestAction, ViewRecord, ViewRegistry, id,
    invalid, invalid_patch,
    materialize::{log_window, matches, node, nonblank},
    publish, publish_at, publish_opened, status,
};
use crate::{ApiError, Gateway, services::ApiFuture};
use serde_json::{Value, json};
use std::{
    collections::BTreeMap,
    sync::{Arc, Weak},
};
use vis_events::Kind;

#[derive(Debug)]
pub(super) struct Validation {
    fields: Vec<String>,
    pub(super) picture_seq: u64,
    deadline: u64,
    errors: Option<Value>,
}

struct ValidationTicket<'a> {
    entry: &'a Entry,
    id: String,
}

impl Drop for ValidationTicket<'_> {
    fn drop(&mut self) {
        let mut feed = self.entry.feed.state.lock();
        feed.validations.remove(&self.id);
        feed.events.retain(|v| v["request_id"] != self.id);
    }
}

fn gateway_stopped() -> ApiError {
    ApiError::new(503, "engine-unavailable", "The gateway stopped.")
}

pub(super) fn known_field(node: &Value) -> bool {
    matches!(
        node["type"].as_str(),
        Some(
            "checkbox"
                | "datetime"
                | "multiline"
                | "otp"
                | "password"
                | "plaintext"
                | "range"
                | "select"
                | "toggle"
        )
    )
}

pub(super) fn secret(node: &Value) -> bool {
    matches!(node["type"].as_str(), Some("password" | "otp")) || node["is_secret"] == true
}

fn invalid_action(entry: &Entry, why: impl Into<String>) -> ApiError {
    invalid("vis/view-invalid-action", why).extra("view_id", entry.id())
}

fn submission_scope<'a>(nodes: &'a Value, current: &'a Value, id: &str) -> Option<&'a Value> {
    nodes.as_array()?.iter().find_map(|node| {
        if node["id"] == id {
            Some(current)
        } else {
            let children = &node["children"];
            let current = if matches!(
                node["type"].as_str(),
                Some("flex" | "grid" | "section" | "collapsible" | "dialog")
            ) {
                children
            } else {
                current
            };
            submission_scope(children, current, id)
        }
    })
}

fn find_receipt<'a>(view: &'a Value, key: &str) -> Option<&'a Value> {
    view["submissions"]
        .as_array()?
        .iter()
        .find(|row| row["idempotency_key"] == key)
}

fn record_receipt(entry: &Entry, receipt: &Value, answer: &mut Value) {
    answer["submission"] = receipt.clone();
    answer["seq"] = json!(entry.sequence());
    if let Some(node) = receipt.get("node_id") {
        answer["node_id"] = node.clone();
    }
}

pub(super) fn flatten(items: &Value) -> Vec<&Value> {
    fn walk<'a>(items: &'a Value, rows: &mut Vec<&'a Value>) {
        if let Some(items) = items.as_array() {
            for entry in items {
                rows.push(entry);
                walk(&entry["children"], rows);
            }
        }
    }
    let mut rows = Vec::new();
    walk(items, &mut rows);
    rows
}

pub(super) fn capture_logs(row: &mut ViewRecord, ops: Option<&[Value]>) {
    fn logs(nodes: &mut Value, rows: &mut BTreeMap<String, Vec<(String, Value)>>) {
        let Some(nodes) = nodes.as_array_mut() else {
            return;
        };
        for node in nodes {
            if node["type"] == "log"
                && let Some(id) = node["id"].as_str().map(str::to_owned)
            {
                let lines = pairs(&node["lines"], node["line_tones"].as_array(), &Value::Null);
                rows.entry(id).or_insert(lines);
                log_window(node);
            }
            if let Some(children) = node.get_mut("children") {
                logs(children, rows);
            }
        }
    }
    fn pairs(lines: &Value, tones: Option<&Vec<Value>>, tone: &Value) -> Vec<(String, Value)> {
        lines
            .as_array()
            .into_iter()
            .flatten()
            .enumerate()
            .filter_map(|(i, l)| {
                Some((
                    l.as_str()?.to_owned(),
                    tones.and_then(|ts| ts.get(i)).unwrap_or(tone).clone(),
                ))
            })
            .collect()
    }
    let ViewRecord {
        view, logs: rows, ..
    } = row;
    if let Some(ops) = ops {
        for op in ops {
            if let Some(id) = op["node_id"].as_str() {
                match op["op"].as_str() {
                    Some("append") if op["lines"].is_array() => rows
                        .entry(id.into())
                        .or_default()
                        .extend(pairs(&op["lines"], None, &op["tone"])),
                    Some("clear") if rows.contains_key(id) => {
                        rows.insert(id.into(), Vec::new());
                    }
                    Some("remove-node") => {
                        rows.remove(id);
                    }
                    _ => (),
                }
            }
        }
    }
    logs(&mut view["nodes"], rows);
}

impl Entry {
    pub(crate) fn log(&self, id: &str, from: u64, limit: u64, query: &str) -> Value {
        let row = self.record.lock();
        let empty = Vec::new();
        let all = row.logs.get(id).unwrap_or(&empty);
        let needle = query.to_lowercase();
        let mut lines = Vec::new();
        let mut tones = Vec::new();
        let mut numbers = Vec::new();
        let mut count = 0u64;
        for (i, (line, tone)) in all.iter().enumerate() {
            if !needle.is_empty() && !line.to_lowercase().contains(&needle) {
                continue;
            }
            if count >= from && count < from.saturating_add(limit) {
                numbers.push(i + 1);
                lines.push(line);
                tones.push(tone);
            }
            count += 1;
        }
        let mut out = json!({"node_id":id,"from":from,"matched":count,"total":all.len(),"lines":lines,"line_numbers":numbers});
        if tones.iter().any(|t| !t.is_null()) {
            out["line_tones"] = json!(tones);
        }
        if !query.is_empty() {
            let next = from.saturating_add(limit);
            out["page_offsets"] = json!([
                (from != 0).then(|| from.saturating_sub(limit)),
                (next < count).then_some(next)
            ]);
        }
        out
    }
}

fn finish_input(entry: &Entry, reason: &str, values: Option<Value>) -> bool {
    let answer = json!({"is_submitted":reason == "submitted","request_id":entry.id(),"reason":reason,
        "values":values.unwrap_or_else(|| json!({}))});
    {
        let mut row = entry.record.lock();
        if row.result.is_some() {
            return false;
        }
        row.result = Some(answer);
    }
    if let Some(input) = &entry.worker_input {
        input.end();
    }
    entry.feed.signal.notify();
    true
}

impl ViewRegistry {
    pub fn open_input<'a>(
        &'a self,
        gw: &'a Gateway,
        sid: &'a str,
        owner: Owner,
        body: Value,
    ) -> ApiFuture<'a, Value> {
        Box::pin(async move {
            self.open_input_entry(gw, sid, owner, body, None)
                .await
                .map(|entry| json!({"request_id":entry.id()}))
        })
    }

    pub(super) async fn open_input_entry(
        &self,
        gw: &Gateway,
        sid: &str,
        owner: Owner,
        body: Value,
        validators: Option<&Value>,
    ) -> Result<EntryRef, ApiError> {
        let mut nodes = super::materialize::normalize_nodes(&body["nodes"], false)?;
        super::logic::check(&Value::Null, &nodes).map_err(invalid_patch)?;
        let input = validators
            .map(|spec| super::worker_input::Input::new(spec, &mut nodes))
            .transpose()?;
        let title =
            nonblank(&body["title"]).ok_or_else(|| invalid_patch("an input View needs a title"))?;
        let id = id(gw)?;
        let now = gw.ports().clock.wall_ms();
        let timeout = body["timeout_ms"].as_u64().unwrap_or(300_000);
        let mut view = json!({"id":id,"session_id":sid,"title":title,"nodes":nodes,"submit_label":body["submit_label"].as_str().unwrap_or("Submit"),
            "cancel_label":body["cancel_label"].as_str().unwrap_or("Cancel"),"is_cancellable":body["is_cancellable"].as_bool().unwrap_or(true),"timeout_ms":timeout,"created_at":now});
        if let Some(desc) = nonblank(&body["description"]) {
            view["description"] = json!(desc);
        }
        let mut origin = json!({"session_id":sid});
        if let Some(title) = gw
            .services()
            .store
            .session_get(sid.to_owned())
            .await?
            .and_then(|row| row.session.title)
            .filter(|title| !title.trim().is_empty())
        {
            origin["title"] = json!(title);
        }
        view["origin"] = origin;
        if !matches("input_view", &view) {
            return Err(invalid_patch(
                "the input View fields do not match the contract",
            ));
        }
        let row = ViewRecord {
            owner,
            view: view.clone(),
            result: None,
            reload: None,
            logs: BTreeMap::new(),
        };
        let mut entry = Entry::new(row, true);
        entry.worker_input = input;
        let entry = Arc::new(entry);
        self.entries.lock().retain(|_, e| {
            !e.is_input
                || e.is_open()
                || e.record.lock().view["created_at"]
                    .as_u64()
                    .is_some_and(|at| now.saturating_sub(at) <= 300_000)
        });
        self.entries.lock().insert(id.clone(), entry.clone());
        if let Err(error) = publish_opened(gw, &entry, view).await {
            self.entries.lock().remove(&id);
            return Err(error);
        }
        if timeout != 0 {
            let target = Arc::downgrade(&entry);
            let clock = gw.ports().clock.clone();
            let events = Arc::downgrade(&gw.services().events);
            let deadline = clock.monotonic_ms().saturating_add(timeout);
            gw.ports().spawner.spawn(Box::pin(async move {
                clock
                    .sleep(deadline.saturating_sub(clock.monotonic_ms()))
                    .await;
                if let Some(entry) = target.upgrade()
                    && finish_input(&entry, "timeout", None)
                    && let Some(events) = events.upgrade()
                {
                    let _ = publish_at(
                        &*events,
                        &entry,
                        Kind::ViewClose,
                        json!({"result":{"reason":"timeout"}}),
                        clock.wall_ms(),
                    )
                    .await;
                }
            }));
        }
        Ok(entry)
    }

    /// Wait for a live guest's Input View. An interruption closes that View, not
    /// any other request in the session. The answer is never a journal record.
    pub fn ask_input<'a>(
        &'a self,
        gw: Weak<Gateway>,
        sid: &'a str,
        owner: Owner,
        body: Value,
        interrupted: crate::ports::BoxFuture<'a, ()>,
    ) -> ApiFuture<'a, Value> {
        self.ask_input_observed(gw, sid, owner, body, interrupted, Box::new(|_| {}))
    }

    /// Report a wait only when the owned input receipt is live and not settled.
    pub fn ask_input_observed<'a>(
        &'a self,
        gw: Weak<Gateway>,
        sid: &'a str,
        owner: Owner,
        body: Value,
        interrupted: crate::ports::BoxFuture<'a, ()>,
        waiting: Box<dyn Fn(bool) + Send + Sync + 'a>,
    ) -> ApiFuture<'a, Value> {
        Box::pin(async move {
            let (opened, clock) = {
                let gateway = gw.upgrade().ok_or_else(gateway_stopped)?;
                let opened = self.open_input(&gateway, sid, owner.clone(), body).await?;
                (opened, gateway.ports().clock.clone())
            };
            let lost = || ApiError::new(500, "internal-error", "The input View was not stored.");
            let entry = opened["request_id"]
                .as_str()
                .and_then(|id| self.input_owned(sid, id, &owner))
                .ok_or_else(lost)?;
            let result = wait_input(&entry, &*clock, interrupted, &*waiting).await;
            if let Some(result) = result {
                return Ok(result);
            }
            if let Some(gw) = gw.upgrade() {
                self.cancel_input(&gw, &entry).await?;
            } else {
                finish_input(&entry, "interrupted", None);
            }
            entry.result().ok_or_else(|| {
                ApiError::new(500, "internal-error", "The input View has no result.")
            })
        })
    }

    pub(super) fn settle_input<'a>(
        &'a self,
        gw: &'a Gateway,
        entry: &'a Entry,
        reason: &'a str,
        values: Option<Value>,
    ) -> ApiFuture<'a, bool> {
        Box::pin(async move {
            let finished = finish_input(entry, reason, values);
            if finished {
                publish(
                    gw,
                    entry,
                    Kind::ViewClose,
                    json!({"result":{"reason":reason}}),
                )
                .await?;
            }
            Ok(finished)
        })
    }

    pub(crate) async fn input_answer(
        &self,
        gw: &Gateway,
        entry: &Entry,
        ms: u64,
    ) -> Result<Value, ApiError> {
        let clock = &*gw.ports().clock;
        let serial = entry.feed.signal.serial();
        // The form's monotonic timer ends the request. A receipt only waits for it.
        if ms > 0 && entry.is_open() {
            entry.feed.signal.wait(serial, clock, ms).await;
        }
        Ok(json!({"answer":entry.result()}))
    }

    pub(crate) async fn cancel_input(
        &self,
        gw: &Gateway,
        entry: &Entry,
    ) -> Result<Value, ApiError> {
        self.settle_input(gw, entry, "interrupted", None).await?;
        Ok(json!({}))
    }

    pub(crate) fn input_owned(&self, sid: &str, id: &str, owner: &Owner) -> Option<EntryRef> {
        self.get(Some(sid), id)
            .filter(|e| e.is_input && e.is_owned(owner))
    }

    pub(crate) fn action<'a>(
        &'a self,
        gw: &'a Gateway,
        entry: &'a Entry,
        body: Value,
    ) -> ApiFuture<'a, Value> {
        Box::pin(async move {
            let Some(name) = nonblank(&body["action"]) else {
                return Err(invalid_action(entry, "an action must name :action"));
            };
            if !matches("operator_action", &body) {
                return Err(invalid_action(
                    entry,
                    match name {
                        "submit" if !body["values"].is_object() => {
                            "submit values must be an object"
                        }
                        "select" if !body["item_ids"].is_array() => {
                            "select item_ids must be an array"
                        }
                        "change" if body.get("value").is_none() => {
                            "change needs a value — null clears the input"
                        }
                        _ => "check the fields of the operator action",
                    },
                ));
            }
            let mut answer = json!({"action":name,"view_id":entry.id(),"is_accepted":true});
            let refuse = |reason: &str| json!({"action":name,"view_id":entry.id(),"is_accepted":false,"reason":reason});
            if !entry.is_open() {
                return Ok(refuse("closed"));
            }
            if name == "connect" && entry.is_app() && entry.is_extension_owned() {
                return if self.reconnect_extension(gw, entry).await? {
                    Ok(answer)
                } else {
                    Ok(refuse("disconnected"))
                };
            }
            if entry.is_stale() {
                return Ok(refuse("disconnected"));
            }
            let is_app = entry.is_app();
            let node_id = nonblank(&body["node_id"]);
            let view = entry.picture();
            let nodes = &view["nodes"];
            // A press in an `each` copy names the template and the copy: the each and its key.
            let copy = body.get("copy").filter(|c| c.is_object());
            let is_copy = copy.is_some();
            if is_copy && name != "activate" {
                return Err(invalid_action(entry, "only activate takes copy"));
            }
            let target = match (node_id, copy) {
                (Some(id), Some(c)) => super::logic::copy_template(
                    nodes,
                    c.get("each_id").and_then(Value::as_str).unwrap_or_default(),
                    id,
                ),
                (Some(id), None) => node(nodes, id),
                (None, _) => None,
            };
            let now = gw.ports().clock.wall_ms();
            let supported = match name {
                "submit" => entry.is_input || is_app || node_id.is_some(),
                "cancel" => entry.is_input,
                "interrupt" => !entry.is_input && !is_app,
                "draft" | "shortcut" | "connect" => is_app,
                _ => !entry.is_input,
            };
            if !supported {
                return Ok(refuse("unsupported"));
            }
            if name == "submit"
                && let Some(key) = nonblank(&body["idempotency_key"])
            {
                if key.len() < 8
                    || key.len() > 128
                    || !key
                        .bytes()
                        .all(|b| b.is_ascii_alphanumeric() || b"._:-".contains(&b))
                {
                    return Err(invalid_action(
                        entry,
                        "submit idempotency_key is not a valid key",
                    ));
                }
                if let Some(old) = find_receipt(&view, key) {
                    record_receipt(entry, old, &mut answer);
                    return Ok(answer);
                }
            }
            let base = body["base_seq"].as_u64().filter(|_| is_app);
            if (is_app || name == "reorder")
                && body["base_seq"]
                    .as_u64()
                    .is_some_and(|base| view["seq"] != base)
            {
                return Ok(refuse("conflict"));
            }
            match name {
                "cancel" => {
                    if view["is_cancellable"] == false {
                        return Ok(refuse("not_cancellable"));
                    }
                    if !self.settle_input(gw, entry, "cancelled", None).await? {
                        return Ok(refuse("closed"));
                    }
                }
                "interrupt" => {
                    self.close(
                        gw,
                        entry,
                        &json!({"reason":"interrupted","note":body["note"]}),
                        true,
                    )
                    .await?;
                }
                "submit" => {
                    let button = target
                        .filter(|node| node["type"] == "button" && node["action"] == "submit");
                    if !is_app && !entry.is_input && button.is_none() {
                        return Err(invalid_action(
                            entry,
                            "submit requires the node_id of a submit button",
                        ));
                    }
                    if button.is_some_and(|node| node["is_disabled"] == true) {
                        return Ok(refuse("disabled"));
                    }
                    if let Some(input) = &entry.worker_input {
                        return input.submit(gw, self, entry, &body["values"], answer).await;
                    }
                    let nodes = &view["nodes"];
                    let scope = if let Some(id) = node_id {
                        if button.is_some() {
                            submission_scope(nodes, nodes, id)
                        } else if is_app {
                            Some(&Value::Null)
                        } else {
                            Some(nodes)
                        }
                    } else {
                        Some(nodes)
                    };
                    let fields = flatten(scope.unwrap_or(nodes))
                        .into_iter()
                        .filter(|n| known_field(n))
                        .collect::<Vec<_>>();
                    let mut values = serde_json::Map::new();
                    for field in &fields {
                        let Some(id) = field["id"].as_str() else {
                            continue;
                        };
                        if let Some(value) = body["values"]
                            .get(id)
                            .or_else(|| field.get("value"))
                            .or_else(|| field.get("default"))
                        {
                            values.insert(id.to_owned(), value.clone());
                        }
                    }
                    let values = Value::Object(values);
                    if fields.iter().any(|field| {
                        field["is_required"] == true
                            && field["id"]
                                .as_str()
                                .is_some_and(|id| values[id].is_null() || values[id] == "")
                    }) {
                        return Ok(refuse("missing_values"));
                    }
                    if !entry.is_input
                        && fields.iter().any(|field| {
                            secret(field)
                                && field["id"]
                                    .as_str()
                                    .is_some_and(|id| values.get(id).is_some())
                        })
                    {
                        // A secret handle needs the host. Never copy a secret into a View event or row.
                        return Ok(refuse("unsupported"));
                    }
                    if entry.is_input {
                        // Only the asking caller sees the opaque handles. The close event has no values.
                        let mut values = values;
                        let mut secrets = Vec::new();
                        for field in fields.iter().filter(|field| secret(field)) {
                            let Some(value) =
                                values.get_mut(field["id"].as_str().unwrap_or_default())
                            else {
                                continue;
                            };
                            if value.is_null() {
                                continue;
                            }
                            let Value::String(plaintext) = value else {
                                return Ok(refuse("invalid_values"));
                            };
                            if plaintext.trim().is_empty() {
                                *value = Value::Null;
                            } else {
                                let handle = format!("{SECRET_PREFIX}{}", id(gw)?);
                                secrets.push((handle.clone(), core::mem::take(plaintext)));
                                *value = handle.into();
                            }
                        }
                        self.stash_secrets(secrets);
                        let is_first = self
                            .settle_input(gw, entry, "submitted", Some(values))
                            .await?;
                        return Ok(if is_first { answer } else { refuse("closed") });
                    }
                    if let Some(outcome) = self.guest(gw, entry, &body).await? {
                        return Ok(outcome);
                    }
                    if let Some(reason) = self.submit_refusal(entry, &view) {
                        return Ok(refuse(reason));
                    }
                    let checked = {
                        let keys = entry.validators.lock();
                        fields
                            .iter()
                            .filter_map(|field| {
                                let key =
                                    field["name"].as_str().or_else(|| field["id"].as_str())?;
                                keys.iter().any(|id| id == key).then(|| key.to_owned())
                            })
                            .collect::<Vec<_>>()
                    };
                    if !checked.is_empty() {
                        let ticket = ValidationTicket { entry, id: id(gw)? };
                        let clock = &*gw.ports().clock;
                        let deadline = clock.monotonic_ms().saturating_add(5_000);
                        entry.feed.state.lock().validations.insert(
                            ticket.id.clone(),
                            Validation {
                                fields: checked.clone(),
                                picture_seq: view["seq"].as_u64().unwrap_or_default(),
                                deadline,
                                errors: None,
                            },
                        );
                        let mut event = json!({"request_id":ticket.id,"values":values});
                        if let Some(node) = node_id {
                            event["node_id"] = json!(node);
                        }
                        entry.event("validate", event, now);
                        loop {
                            let serial = entry.feed.signal.serial();
                            if self.current(entry)
                                && entry.is_open()
                                && let Some(key) = nonblank(&body["idempotency_key"])
                                && let Some(old) = find_receipt(&entry.picture(), key)
                            {
                                record_receipt(entry, old, &mut answer);
                                return Ok(answer);
                            }
                            if let Some(reason) = self.submit_refusal(entry, &view) {
                                return Ok(refuse(reason));
                            }
                            let errors = entry
                                .feed
                                .state
                                .lock()
                                .validations
                                .get_mut(&ticket.id)
                                .and_then(|row| row.errors.take());
                            let left = deadline.saturating_sub(clock.monotonic_ms());
                            if left == 0 || errors.is_some() {
                                let errors = errors.unwrap_or_else(|| json!({node_id.or(checked.first().map(String::as_str)).unwrap_or_default():"The app did not answer. Try again."}));
                                if errors.as_object().is_some_and(|m| !m.is_empty()) {
                                    let mut refused = refuse("invalid");
                                    refused["errors"] = errors;
                                    return Ok(refused);
                                }
                                break;
                            }
                            entry.feed.signal.wait(serial, clock, left).await;
                        }
                    }
                    let mut ops = Vec::new();
                    if let Some(button) = button {
                        ops.push(json!({"op":"set","node_id":button["id"],"clicks":button["clicks"].as_u64().unwrap_or_default().saturating_add(1)}));
                    }
                    ops.extend(fields.iter().filter(|field| !secret(field)).map(|field| {
                        let id = field["id"].as_str().unwrap_or_default();
                        json!({"op":"set-value","node_id":id,"value":values[id]})
                    }));
                    let edit = self.submit_live(gw, entry, &body, &view, values, ops, &mut answer);
                    if let Some(reason) = edit.await? {
                        return Ok(refuse(reason));
                    }
                }
                "change" => {
                    let Some(target) = target.filter(|n| known_field(n)) else {
                        return Ok(refuse("unknown_node"));
                    };
                    if secret(target) {
                        return Ok(refuse("unsupported"));
                    }
                    let Some(id) = node_id else {
                        return Ok(refuse("unknown_node"));
                    };
                    let seq = self.edit_node(gw, entry, id, base, |_| Edit {
                        ops: vec![json!({"op":"set-value","node_id":id,"value":body["value"]})],
                        event: Some(("change", json!({"node_id":id,"value":body["value"]}))),
                    });
                    match seq.await? {
                        Ok(seq) => answer["seq"] = json!(seq),
                        Err(reason) => return Ok(refuse(reason)),
                    }
                    answer["node_id"] = json!(id);
                }
                "select" => {
                    let Some(target) = target else {
                        return Ok(refuse("unknown_node"));
                    };
                    if !matches!(target["type"].as_str(), Some("table" | "canvas")) {
                        return Ok(refuse("unsupported"));
                    }
                    let Some(id) = node_id else {
                        return Ok(refuse("unknown_node"));
                    };
                    let item_ids = body["item_ids"].clone();
                    let seq = self.edit_node(gw, entry, id, base, |_| Edit {
                        ops: vec![json!({"op":"set","node_id":id,"selected_ids":item_ids})],
                        event: Some(("select", json!({"node_id":id,"item_ids":item_ids}))),
                    });
                    if let Err(reason) = seq.await? {
                        return Ok(refuse(reason));
                    }
                    answer["node_id"] = json!(id);
                    answer["item_ids"] = item_ids;
                }
                "activate" => {
                    let Some(target) = target else {
                        return Ok(refuse("unknown_node"));
                    };
                    if target["is_disabled"] == true {
                        return Ok(refuse("disabled"));
                    }
                    if !super::logic::sends_press(target) {
                        return Ok(refuse("unsupported"));
                    }
                    if let Some(outcome) = self.guest(gw, entry, &body).await? {
                        return Ok(outcome);
                    }
                    let Some(id) = node_id else {
                        return Ok(refuse("unknown_node"));
                    };
                    let press = super::logic::press_event(id, copy);
                    if is_copy || !target["clicks"].is_u64() {
                        entry.event("activate", press, now);
                    } else {
                        let seq = self.edit_node(gw, entry, id, None, |node| {
                            let clicks = node["clicks"].as_u64().unwrap_or_default();
                            Edit {
                                ops: vec![json!({"op":"set","node_id":id,"clicks":clicks.saturating_add(1)})],
                                event: Some(("activate", press)),
                            }
                        });
                        if let Err(reason) = seq.await? {
                            return Ok(refuse(reason));
                        }
                    }
                    answer["node_id"] = json!(id);
                }
                "reorder" => {
                    return match super::logic::reorder(target, node_id, &body) {
                        Ok(event) => self.reorder(gw, entry, &body, event, answer).await,
                        Err(reason) => Ok(refuse(reason)),
                    };
                }
                "shortcut" => {
                    let key = &body["key"];
                    let Some(binding) = view["shortcuts"]
                        .as_array()
                        .into_iter()
                        .flatten()
                        .find(|s| &s["key"] == key)
                    else {
                        return Ok(refuse("unbound"));
                    };
                    if let Some(outcome) = self.guest(gw, entry, &body).await? {
                        return Ok(outcome);
                    }
                    let mut event = json!({"key":key});
                    if let Some(action) = binding.get("action") {
                        event["action"] = action.clone();
                    }
                    if let Some(node) = binding.get("node_id") {
                        event["node_id"] = node.clone();
                    }
                    entry.event("shortcut", event, now);
                    answer["key"] = key.clone();
                }
                "draft" => {
                    if target.is_none() {
                        return Ok(refuse("unknown_node"));
                    }
                    let thread = nonblank(&body["thread_id"])
                        .map(str::to_owned)
                        .map_or_else(|| id(gw), Ok)?;
                    let mut event = json!({"node_id":node_id,"thread_id":thread,"is_removed":body["body"].is_null()});
                    if let Some(item) = body.get("item_id") {
                        event["item_id"] = item.clone();
                    }
                    entry.event("draft", event, now);
                    answer["thread_id"] = json!(thread);
                }
                "connect" => {
                    if let Some(outcome) = self.guest(gw, entry, &body).await? {
                        return Ok(outcome);
                    }
                    return Ok(refuse("disconnected"));
                }
                _ => return Ok(refuse("unsupported")),
            }
            Ok(answer)
        })
    }

    /// Change the node `id` for a person and record the event. The refusal says
    /// why the node cannot change. `base` is the sequence that the person saw.
    async fn edit_node(
        &self,
        gw: &Gateway,
        entry: &Entry,
        id: &str,
        base: Option<u64>,
        make: impl FnOnce(&Value) -> Edit + Send,
    ) -> Result<Result<u64, &'static str>, ApiError> {
        let mut refusal = "closed";
        let seq = self
            .edit(gw, entry, |view| {
                if base.is_some_and(|base| view["seq"] != base) {
                    refusal = "conflict";
                    return Ok(None);
                }
                let Some(target) = node(&view["nodes"], id) else {
                    refusal = "unknown_node";
                    return Ok(None);
                };
                Ok(Some(make(target)))
            })
            .await?;
        Ok(seq.ok_or(refusal))
    }

    fn submit_refusal(&self, entry: &Entry, picture: &Value) -> Option<&'static str> {
        if !self.current(entry) {
            Some("stale")
        } else if !entry.is_open() {
            Some("closed")
        } else if entry.is_stale() {
            Some("disconnected")
        } else if picture["seq"].as_u64() != Some(entry.sequence()) {
            Some("stale")
        } else {
            None
        }
    }

    /// Give a checked reorder to a guest owner, or record its event.
    async fn reorder(
        &self,
        gw: &Gateway,
        entry: &Entry,
        body: &Value,
        event: Value,
        mut answer: Value,
    ) -> Result<Value, ApiError> {
        if let Some(outcome) = self.guest(gw, entry, body).await? {
            return Ok(outcome);
        }
        if let (Some(m), Some(id)) = (answer.as_object_mut(), event.get("node_id")) {
            m.insert("node_id".into(), id.clone());
        }
        entry.event("reorder", event, gw.ports().clock.wall_ms());
        Ok(answer)
    }

    async fn guest(
        &self,
        gw: &Gateway,
        entry: &Entry,
        action: &Value,
    ) -> Result<Option<Value>, ApiError> {
        let owner = entry.record.lock().owner.clone();
        let call = ViewGuestAction {
            owner,
            session: entry.sid(),
            view_id: entry.id().to_owned(),
            action: action.clone(),
        };
        gw.services().views.action(call).await
    }

    /// Record a checked submission. The value is the reason of a refusal.
    #[expect(
        clippy::too_many_arguments,
        reason = "one submission needs the request, its picture and its checked values"
    )]
    async fn submit_live(
        &self,
        gw: &Gateway,
        entry: &Entry,
        request: &Value,
        picture: &Value,
        values: Value,
        mut ops: Vec<Value>,
        ans: &mut Value,
    ) -> Result<Option<&'static str>, ApiError> {
        let now = gw.ports().clock.wall_ms();
        let mut event = json!({"values":values});
        if let Some(node_id) = request.get("node_id") {
            event["node_id"] = node_id.clone();
            ans["node_id"] = node_id.clone();
        }
        let mut receipt = Value::Null;
        if entry.is_app() {
            let submission_id = id(gw)?;
            let key = nonblank(&request["idempotency_key"]).unwrap_or(&submission_id);
            let fields = values
                .as_object()
                .into_iter()
                .flatten()
                .map(|(id, value)| json!({"node_id":id,"value":value}))
                .collect::<Vec<_>>();
            receipt = json!({"id":submission_id,"idempotency_key":key,"status":"accepted","created_at":now,"updated_at":now,"values":fields,"comments":[]});
            for k in ["node_id", "revision"] {
                if let Some(v) = request.get(k) {
                    receipt[k] = v.clone();
                }
            }
            ops.push(json!({"op":"submission","submission":receipt}));
            event["submission_id"] = json!(submission_id);
        }
        let mut refusal = Some("closed");
        let seq = self
            .edit(gw, entry, |view| {
                if let Some(old) = receipt["idempotency_key"]
                    .as_str()
                    .and_then(|key| find_receipt(view, key))
                {
                    receipt = old.clone();
                    refusal = None;
                    return Ok(None);
                }
                if view["seq"] != picture["seq"] {
                    refusal = Some("stale");
                    return Ok(None);
                }
                Ok(Some(Edit {
                    ops,
                    event: Some(("submit", event)),
                }))
            })
            .await?;
        if seq.is_none() && refusal.is_some() {
            return Ok(refusal);
        }
        if entry.is_app() {
            ans["submission"] = receipt;
            ans["seq"] = json!(seq.unwrap_or_else(|| entry.sequence()));
        }
        Ok(None)
    }

    pub(crate) fn validate(
        &self,
        gw: &Gateway,
        entry: &Entry,
        body: &Value,
    ) -> Result<Value, ApiError> {
        let key = nonblank(&body["request_id"])
            .ok_or_else(|| invalid_patch("request_id must name a validation"))?;
        let is_open = self.current(entry) && entry.is_open();
        let (is_stale, seq) = (entry.is_stale(), entry.sequence());
        let now = gw.ports().clock.monotonic_ms();
        let mut feed = entry.feed.state.lock();
        let accepted = if is_open
            && !is_stale
            && let Some(row) = feed
                .validations
                .get_mut(key)
                .filter(|v| v.errors.is_none() && v.picture_seq == seq && now < v.deadline)
        {
            let errors = body["errors"]
                .as_object()
                .into_iter()
                .flatten()
                .filter_map(|(id, msg)| {
                    let message = msg.as_str().filter(|msg| !msg.trim().is_empty())?;
                    row.fields.contains(id).then(|| {
                        (
                            id.clone(),
                            json!(message.chars().take(500).collect::<String>()),
                        )
                    })
                })
                .collect();
            row.errors = Some(Value::Object(errors));
            true
        } else {
            false
        };
        drop(feed);
        if accepted {
            entry.feed.signal.notify();
        }
        Ok(json!({"view_id":entry.id(),"is_open":is_open,"is_accepted":accepted}))
    }

    pub(crate) fn submission<'a>(
        &'a self,
        gw: &'a Gateway,
        entry: &'a Entry,
        body: &'a Value,
    ) -> ApiFuture<'a, Value> {
        Box::pin(async move {
            if !entry.is_app() {
                return Err(invalid_patch("submission is only for an app"));
            }
            let now = gw.ports().clock.wall_ms();
            let mut row = Value::Null;
            let make = |view: &Value| {
                let is_moved;
                (row, is_moved) = move_submission(view, body, now)?;
                Ok(is_moved.then(|| vec![json!({"op":"submission","submission":row})].into()))
            };
            let seq = self.edit(gw, entry, make).await?;
            if row.is_null() {
                return Ok(status(entry));
            }
            let mut answer = json!({"view_id":entry.id(),"is_open":true,"submission":row});
            if let Some(seq) = seq {
                answer["seq"] = json!(seq);
            }
            Ok(answer)
        })
    }

    pub(crate) fn reply<'a>(
        &'a self,
        gw: &'a Gateway,
        entry: &'a Entry,
        body: &'a Value,
    ) -> ApiFuture<'a, Value> {
        Box::pin(async move {
            if !entry.is_app() {
                return Err(invalid_patch("reply is only for an app"));
            }
            if !entry.is_open() {
                return Ok(status(entry));
            }
            let mut action = body.clone();
            action["action"] = json!("reply");
            if let Some(reply) = self.guest(gw, entry, &action).await? {
                return Ok(reply);
            }
            let node_id = body["node_id"].as_str().unwrap_or_default();
            let message_id = id(gw)?;
            let now = gw.ports().clock.wall_ms();
            let author = entry.record.lock().owner.name();
            let message = json!({"id":message_id,"author":{"kind":"extension","name":author.unwrap_or_else(|| "Vis".into())},"body":body["body"],"created_at":now});
            let mut answer = json!({"view_id":entry.id(),"is_open":true,"node_id":node_id,"thread_id":node_id,"message_id":message_id});
            let make = |view: &Value| {
                let (ops, submission) = reply_ops(entry.id(), view, body, message, now)?;
                if let Some(submission) = submission {
                    answer["submission"] = submission;
                }
                Ok(Some(ops.into()))
            };
            let seq = self.edit(gw, entry, make).await?;
            let Some(seq) = seq else {
                return Ok(status(entry));
            };
            answer["seq"] = json!(seq);
            Ok(answer)
        })
    }
}

/// The submission that `body` names after its step, and whether it moved.
fn move_submission(view: &Value, body: &Value, now: u64) -> Result<(Value, bool), ApiError> {
    let mut row = submission_row(view, &body["submission_id"])
        .ok_or_else(|| invalid_patch("no such submission"))?;
    let steps = ["accepted", "delivered", "processing", "answered", "failed"];
    let from = steps.iter().position(|v| row["status"] == *v).unwrap_or(0);
    let to = steps
        .iter()
        .position(|v| body["status"] == *v)
        .ok_or_else(|| invalid_patch("status must name a submission status"))?;
    if from == to {
        return Ok((row, false));
    }
    if from >= 3 || from > to {
        return Err(invalid_patch("the submission cannot move to that status"));
    }
    row["status"] = body["status"].clone();
    row["updated_at"] = json!(now);
    if let Some(note) = nonblank(&body["note"]) {
        row["note"] = json!(note);
    }
    Ok((row, true))
}

fn submission_row(view: &Value, id: &Value) -> Option<Value> {
    let rows = view["submissions"].as_array()?;
    rows.iter().find(|row| row["id"] == *id).cloned()
}

/// The ops that add `message` to a thread, and the submission that it answers.
fn reply_ops(
    app: &str,
    view: &Value,
    body: &Value,
    mut message: Value,
    now: u64,
) -> Result<(Vec<Value>, Option<Value>), ApiError> {
    let node_id = body["node_id"].as_str().unwrap_or_default();
    let target = node(&view["nodes"], node_id)
        .ok_or_else(|| invalid_patch(format!("app {app} has no node {node_id}")))?;
    if target["type"] != "thread"
        || body.get("thread_id").is_some()
        || body.get("item_id").is_some()
        || body.get("anchor").is_some()
    {
        return Err(invalid_patch(
            "reply needs a thread node or a supported thread reference",
        ));
    }
    let mut submission = nonblank(&body["submission_id"])
        .map(|id| {
            submission_row(view, &json!(id))
                .ok_or_else(|| invalid_patch(format!("app {app} has no submission {id}")))
        })
        .transpose()?;
    let mut receipt = None;
    if let Some(row) = &mut submission {
        message["submission_id"] = row["id"].clone();
        if row["status"] != "answered" && row["status"] != "failed" {
            row["status"] = json!("answered");
            row["updated_at"] = json!(now);
            receipt = Some(json!({"op":"submission","submission":row}));
        }
    }
    let mut messages = target["messages"].clone();
    if let Some(list) = messages.as_array_mut() {
        list.push(message);
    }
    let mut ops =
        vec![json!({"op":"thread","node_id":node_id,"thread":{"id":node_id,"messages":messages}})];
    ops.extend(receipt);
    Ok((ops, submission))
}

async fn wait_input(
    entry: &Entry,
    clock: &dyn crate::ports::Clock,
    mut interrupted: crate::ports::BoxFuture<'_, ()>,
    waiting: &(dyn Fn(bool) + Sync),
) -> Option<Value> {
    let response = async {
        loop {
            let serial = entry.feed.signal.serial();
            if let Some(answer) = entry.result() {
                return answer;
            }
            entry.feed.signal.wait(serial, clock, 30_000).await;
        }
    };
    let mut response = std::pin::pin!(response);
    let mut parked = false;
    let result = std::future::poll_fn(|cx| {
        if interrupted.as_mut().poll(cx).is_ready() {
            return std::task::Poll::Ready(None);
        }
        let result = response.as_mut().poll(cx);
        if result.is_pending() && !parked {
            parked = true;
            waiting(true);
        }
        result.map(Some)
    })
    .await;
    if parked {
        waiting(false);
    }
    result
}
