//! What a person does with an open view.

use super::{
    Edit, Ending, Entry, ViewRegistry, id, invalid, logic,
    materialize::matches,
    node::{Kind, Node, find, flatten, submit_scope},
    nonblank,
    ops::{Op, Verb},
    sent::{Sent, fields},
};
use crate::{ApiError, Gateway};
use serde::Deserialize;
use serde_json::{Value, json};
use std::collections::BTreeMap;
use vis_contract::{
    nullable::Nullable,
    open::Object,
    view::{
        EachCopy, LiveView, OperatorAction, OperatorActionActivate, OperatorActionChange,
        OperatorActionDraft, OperatorActionSubmit, SettlementReason, Submission, SubmissionStatus,
        SubmissionValue, ViewEvent, ViewEventKind, ViewOutcome, ViewRefusal,
    },
};

/// How long an app can check the values of a submission.
const VALIDATE_MS: u64 = 5_000;

/// Why an action did not happen. A refusal is an answer, not an error.
pub(super) enum Stop {
    Refused(ViewRefusal),
    /// The app found faults: a message for each input.
    Invalid(BTreeMap<String, String>),
    Failed(ApiError),
}

pub(super) type Step<T> = Result<T, Stop>;

impl From<ViewRefusal> for Stop {
    fn from(reason: ViewRefusal) -> Self {
        Self::Refused(reason)
    }
}

impl From<ApiError> for Stop {
    fn from(error: ApiError) -> Self {
        Self::Failed(error)
    }
}

/// The action that an answer repeats.
pub(super) struct Asked {
    action: &'static str,
    view_id: String,
}

impl Asked {
    pub(super) fn of(action: &OperatorAction, view_id: &str) -> Self {
        let action = match action {
            OperatorAction::Submit(_) => "submit",
            OperatorAction::Cancel => "cancel",
            OperatorAction::Select { .. } => "select",
            OperatorAction::Interrupt(_) => "interrupt",
            OperatorAction::Activate(_) => "activate",
            OperatorAction::Reorder { .. } => "reorder",
            OperatorAction::Change(_) => "change",
            OperatorAction::Draft(_) => "draft",
            OperatorAction::Shortcut { .. } => "shortcut",
            OperatorAction::Connect => "connect",
        };
        let view_id = view_id.to_owned();
        Self { action, view_id }
    }

    pub(super) fn accepted(&self) -> ViewOutcome {
        self.answer(true)
    }

    fn answer(&self, is_accepted: bool) -> ViewOutcome {
        let mut outcome = ViewOutcome::new(is_accepted);
        outcome.action = Some(self.action.to_owned());
        outcome.view_id = Some(self.view_id.clone());
        outcome
    }

    pub(super) fn outcome(&self, step: Step<ViewOutcome>) -> Result<ViewOutcome, ApiError> {
        let (reason, errors) = match step {
            Ok(outcome) => return Ok(outcome),
            Err(Stop::Failed(error)) => return Err(error),
            Err(Stop::Refused(reason)) => (reason, None),
            Err(Stop::Invalid(errors)) => (ViewRefusal::Invalid, Some(errors)),
        };
        let mut outcome = self.answer(false);
        outcome.reason = Nullable::Value(reason);
        outcome.errors = errors.filter(|errors| !errors.is_empty());
        Ok(outcome)
    }
}

fn invalid_action(view_id: &str, why: &str) -> ApiError {
    invalid("vis/view-invalid-action", why).extra("view_id", view_id)
}

/// The action in the body of a request. A wrong body gets the reason that helps most.
pub(super) fn read_action(view_id: &str, body: Value) -> Result<OperatorAction, ApiError> {
    #[derive(Default, Deserialize)]
    #[serde(default)]
    struct Body {
        action: Sent<String>,
        values: Sent<Object>,
        item_ids: Sent<Vec<Value>>,
        value: Sent<Value>,
    }
    if matches("operator_action", &body)
        && let Ok(action) = OperatorAction::deserialize(&body)
    {
        return Ok(action);
    }
    let body: Body = fields(body);
    let why = match body.action.text() {
        None => "an action must name :action",
        Some("submit") if body.values.value().is_none() => "submit values must be an object",
        Some("select") if body.item_ids.value().is_none() => "select item_ids must be an array",
        Some("change") if body.value.is_absent() => "change needs a value — null clears the input",
        Some(_) => "check the fields of the operator action",
    };
    Err(invalid_action(view_id, why))
}

/// The key of a submission. A client sends the same one again when it got no answer.
pub(super) fn submit_key<'a>(
    view_id: &str,
    request: &'a OperatorActionSubmit,
) -> Result<Option<&'a str>, ApiError> {
    let Some(key) = request.idempotency_key.as_deref().and_then(nonblank) else {
        return Ok(None);
    };
    let is_plain = |byte: u8| byte.is_ascii_alphanumeric() || b"._:-".contains(&byte);
    if (8..=128).contains(&key.len()) && key.bytes().all(is_plain) {
        Ok(Some(key))
    } else {
        let why = "submit idempotency_key is not a valid key";
        Err(invalid_action(view_id, why))
    }
}

/// The sent value of each input, else the one that its node has.
pub(super) fn given_values(inputs: &[Node<'_>], sent: &BTreeMap<String, Value>) -> Object {
    let values = inputs.iter().filter_map(|node| {
        let id = node.id()?;
        let value = sent.get(id).or(node.value()).or(node.default())?;
        Some((id.to_owned(), value.clone()))
    });
    values.collect()
}

/// True when a required input is empty.
pub(super) fn is_missing(inputs: &[Node<'_>], values: &Object) -> bool {
    let is_empty = |value: Option<&Value>| value.is_none_or(|v| v.is_null() || *v == "");
    let required = inputs.iter().filter(|node| node.is_required());
    let mut ids = required.filter_map(|node| node.id());
    ids.any(|id| is_empty(values.get(id)))
}

pub(super) fn find_receipt<'a>(view: &'a LiveView, key: &str) -> Option<&'a Submission> {
    let mut rows = view.submissions.iter().flatten();
    rows.find(|row| row.idempotency_key == key)
}

/// One action on one picture of a live view.
struct Act<'a> {
    views: &'a ViewRegistry,
    gw: &'a Gateway,
    entry: &'a Entry,
    view: LiveView,
    outcome: ViewOutcome,
}

impl ViewRegistry {
    pub(crate) async fn action(
        &self,
        gw: &Gateway,
        entry: &Entry,
        body: Value,
    ) -> Result<ViewOutcome, ApiError> {
        let action = read_action(entry.id(), body)?;
        let asked = Asked::of(&action, entry.id());
        // An action holds the picture of the view. Keep it out of the futures of the callers.
        let act = Box::pin(self.act(gw, entry, action, asked.accepted()));
        asked.outcome(act.await)
    }

    async fn act(
        &self,
        gw: &Gateway,
        entry: &Entry,
        action: OperatorAction,
        outcome: ViewOutcome,
    ) -> Step<ViewOutcome> {
        if !entry.is_open() {
            return Err(ViewRefusal::Closed.into());
        }
        let is_app = entry.is_app();
        let is_connect = matches!(action, OperatorAction::Connect);
        if is_connect && is_app && entry.is_extension_owned() {
            return if self.reconnect_extension(gw, entry).await? {
                Ok(outcome)
            } else {
                Err(ViewRefusal::Disconnected.into())
            };
        }
        if entry.is_stale() {
            return Err(ViewRefusal::Disconnected.into());
        }
        let act = Act {
            views: self,
            gw,
            entry,
            view: entry.picture(),
            outcome,
        };
        match action {
            OperatorAction::Submit(request) if is_app || request.node_id.is_some() => {
                act.submit(request).await
            }
            OperatorAction::Interrupt(request) if !is_app => {
                let mut ending = Ending::of(SettlementReason::Interrupted);
                ending.note = request
                    .note
                    .as_deref()
                    .and_then(nonblank)
                    .map(str::to_owned);
                self.close(gw, entry, ending, true).await?;
                Ok(act.outcome)
            }
            OperatorAction::Change(request) => act.change(request).await,
            OperatorAction::Select { node_id, item_ids } => act.select(node_id, item_ids).await,
            OperatorAction::Activate(request) => act.activate(request).await,
            OperatorAction::Reorder {
                node_id,
                item_id,
                before_id,
                base_seq,
            } => act.reorder(node_id, &item_id, before_id.as_deref(), base_seq),
            OperatorAction::Shortcut { key } if is_app => act.shortcut(key),
            OperatorAction::Draft(request) if is_app => act.draft(request),
            // Only the owner of an extension app can come back.
            OperatorAction::Connect if is_app => Err(ViewRefusal::Disconnected.into()),
            OperatorAction::Submit(_)
            | OperatorAction::Interrupt(_)
            | OperatorAction::Shortcut { .. }
            | OperatorAction::Draft(_)
            | OperatorAction::Connect
            | OperatorAction::Cancel => Err(ViewRefusal::Unsupported.into()),
        }
    }

    /// Why the submission of the picture `seq` cannot go on.
    fn submit_refusal(&self, entry: &Entry, seq: u64) -> Step<()> {
        let refusal = if !self.current(entry) {
            ViewRefusal::Stale
        } else if !entry.is_open() {
            ViewRefusal::Closed
        } else if entry.is_stale() {
            ViewRefusal::Disconnected
        } else if seq != entry.sequence() {
            ViewRefusal::Stale
        } else {
            return Ok(());
        };
        Err(refusal.into())
    }
}

impl<'a> Act<'a> {
    fn now(&self) -> u64 {
        self.gw.ports().clock.wall_ms()
    }

    /// Refuse an action on a picture that is not the last one.
    fn based_on(&self, seq: Option<u64>) -> Step<()> {
        if seq.is_some_and(|seq| seq != self.view.seq) {
            Err(ViewRefusal::Conflict.into())
        } else {
            Ok(())
        }
    }

    fn target(&self, id: &str) -> Step<Node<'_>> {
        find(&self.view.nodes, id).ok_or_else(|| ViewRefusal::UnknownNode.into())
    }

    /// Change the node `id` for a person and record the event. The value is the new sequence.
    /// `base` is the sequence that the person saw.
    async fn edit_node(
        &self,
        id: &str,
        base: Option<u64>,
        make: impl FnOnce(Node<'_>) -> Edit + Send,
    ) -> Step<u64> {
        let mut refusal = ViewRefusal::Closed;
        let edit = |view: &LiveView| {
            if base.is_some_and(|base| view.seq != base) {
                refusal = ViewRefusal::Conflict;
                return Ok(None);
            }
            let Some(target) = find(&view.nodes, id) else {
                refusal = ViewRefusal::UnknownNode;
                return Ok(None);
            };
            Ok(Some(make(target)))
        };
        let seq = self.views.edit(self.gw, self.entry, edit).await?;
        seq.ok_or_else(|| refusal.into())
    }

    async fn change(mut self, request: OperatorActionChange) -> Step<ViewOutcome> {
        let base = request.base_seq.filter(|_| self.view.is_app());
        self.based_on(base)?;
        let id = request.node_id;
        let target = self.target(&id)?;
        if !target.kind().is_field() {
            return Err(ViewRefusal::UnknownNode.into());
        }
        if target.is_secret() {
            return Err(ViewRefusal::Unsupported.into());
        }
        let mut event = ViewEvent::of(ViewEventKind::Change);
        event.node_id = Some(id.clone());
        event.value = request.value.clone().into();
        let value = request.value.unwrap_or_default();
        let op = Op::node(Verb::SetValue, &id, [("value", value)]);
        let edit = |_: Node<'_>| Edit {
            ops: vec![op],
            event: Some(event),
        };
        self.outcome.seq = Some(self.edit_node(&id, base, edit).await?);
        self.outcome.node_id = Some(id);
        Ok(self.outcome)
    }

    async fn select(mut self, id: String, item_ids: Vec<String>) -> Step<ViewOutcome> {
        let kind = self.target(&id)?.kind();
        if !matches!(kind, Kind::Table | Kind::Canvas) {
            return Err(ViewRefusal::Unsupported.into());
        }
        let mut event = ViewEvent::of(ViewEventKind::Select);
        event.node_id = Some(id.clone());
        event.item_ids = Some(item_ids.clone());
        let op = Op::node(Verb::Set, &id, [("selected_ids", json!(item_ids))]);
        let edit = |_: Node<'_>| Edit {
            ops: vec![op],
            event: Some(event),
        };
        self.edit_node(&id, None, edit).await?;
        self.outcome.node_id = Some(id);
        self.outcome.item_ids = Some(item_ids);
        Ok(self.outcome)
    }

    /// A press in an `each` copy names the template and the copy: the each and its key.
    async fn activate(mut self, request: OperatorActionActivate) -> Step<ViewOutcome> {
        let OperatorActionActivate { node_id: id, copy } = request;
        let target = match &copy {
            Some(copy) => logic::copy_template(&self.view.nodes, copy, &id),
            None => find(&self.view.nodes, &id),
        };
        let target = target.ok_or(ViewRefusal::UnknownNode)?;
        if target.is_disabled() {
            return Err(ViewRefusal::Disabled.into());
        }
        if !target.sends_press() {
            return Err(ViewRefusal::Unsupported.into());
        }
        let is_counted = copy.is_none() && target.clicks().is_some();
        let event = press(&id, copy);
        if is_counted {
            let edit = |node: Node<'_>| Edit {
                ops: vec![click(node, &id)],
                event: Some(event),
            };
            self.edit_node(&id, None, edit).await?;
        } else {
            self.entry.event(event, self.now());
        }
        self.outcome.node_id = Some(id);
        Ok(self.outcome)
    }

    fn reorder(
        mut self,
        id: String,
        item: &str,
        before: Option<&str>,
        base: u64,
    ) -> Step<ViewOutcome> {
        self.based_on(Some(base))?;
        let target = find(&self.view.nodes, &id);
        let event = logic::reorder(target, &id, item, before)?;
        self.entry.event(event, self.now());
        self.outcome.node_id = Some(id);
        Ok(self.outcome)
    }

    fn shortcut(mut self, key: String) -> Step<ViewOutcome> {
        let mut shortcuts = self.view.shortcuts.iter().flatten();
        let bound = shortcuts.find(|shortcut| shortcut.key == key);
        let bound = bound.ok_or(ViewRefusal::Unbound)?;
        let mut event = ViewEvent::of(ViewEventKind::Shortcut);
        event.action.clone_from(&bound.action);
        event.node_id.clone_from(&bound.node_id);
        event.key = Some(key.clone());
        self.entry.event(event, self.now());
        self.outcome.key = Some(key);
        Ok(self.outcome)
    }

    fn draft(mut self, request: OperatorActionDraft) -> Step<ViewOutcome> {
        self.based_on(request.base_seq)?;
        self.target(&request.node_id)?;
        let thread = request.thread_id.as_deref().and_then(nonblank);
        let thread = match thread {
            Some(id) => id.to_owned(),
            None => id(self.gw)?,
        };
        let mut event = ViewEvent::of(ViewEventKind::Draft);
        event.node_id = Some(request.node_id);
        event.thread_id = Some(thread.clone());
        event.item_id = request.item_id;
        event.is_removed = Some(request.body.is_none());
        self.entry.event(event, self.now());
        self.outcome.thread_id = Some(thread);
        Ok(self.outcome)
    }

    async fn submit(self, request: OperatorActionSubmit) -> Step<ViewOutcome> {
        let key = submit_key(self.entry.id(), &request)?;
        if let Some(old) = key.and_then(|key| find_receipt(&self.view, key)) {
            let old = old.clone();
            return Ok(self.received(old));
        }
        let is_app = self.view.is_app();
        self.based_on(request.base_seq.filter(|_| is_app))?;
        let nodes = &self.view.nodes;
        let node = request.node_id.as_deref().and_then(|id| find(nodes, id));
        let button = node.filter(|node| node.is_submit_button());
        if !is_app && button.is_none() {
            let why = "submit requires the node_id of a submit button";
            return Err(invalid_action(self.entry.id(), why).into());
        }
        if button.is_some_and(Node::is_disabled) {
            return Err(ViewRefusal::Disabled.into());
        }
        let scope = match button.and_then(Node::id) {
            Some(id) => submit_scope(nodes, id).unwrap_or(nodes),
            None if request.node_id.is_none() => nodes,
            // Another node sends no inputs.
            None => &[],
        };
        let mut inputs = flatten(scope);
        inputs.retain(|node| node.kind().is_field());
        let values = given_values(&inputs, &request.values);
        if is_missing(&inputs, &values) {
            return Err(ViewRefusal::MissingValues.into());
        }
        let is_sent = |node: &Node<'_>| node.id().is_some_and(|id| values.contains_key(id));
        if inputs.iter().any(|node| node.is_secret() && is_sent(node)) {
            // A secret handle needs the host. Never copy a secret into a View event or row.
            return Err(ViewRefusal::Unsupported.into());
        }
        self.views.submit_refusal(self.entry, self.view.seq)?;
        let checked = self.checked_inputs(&inputs);
        if !checked.is_empty()
            && let Some(old) = self.validate(&request, key, checked, &values).await?
        {
            return Ok(self.received(old));
        }
        let mut ops = Vec::new();
        if let Some(button) = button
            && let Some(id) = button.id()
        {
            ops.push(click(button, id));
        }
        for node in inputs.iter().filter(|node| !node.is_secret()) {
            let id = node.id().unwrap_or_default();
            let value = values.get(id).cloned().unwrap_or_default();
            ops.push(Op::node(Verb::SetValue, id, [("value", value)]));
        }
        self.record(request, values, ops).await
    }

    /// The outcome of a submission that the app has.
    fn received(mut self, receipt: Submission) -> ViewOutcome {
        self.outcome.seq = Some(self.entry.sequence());
        self.outcome.node_id.clone_from(&receipt.node_id);
        self.outcome.submission = Some(receipt);
        self.outcome
    }

    /// The names of `inputs` that the app checks itself.
    fn checked_inputs(&self, inputs: &[Node<'_>]) -> Vec<String> {
        let names = self.entry.validators.lock();
        let inputs = inputs.iter().filter_map(|node| node.name());
        let checked = inputs.filter(|name| names.iter().any(|known| known == name));
        checked.map(str::to_owned).collect()
    }

    /// Let the app check `values`. The value is the receipt of the same submission, when the app
    /// got it on another way in the meantime.
    async fn validate(
        &self,
        request: &OperatorActionSubmit,
        key: Option<&str>,
        checked: Vec<String>,
        values: &Object,
    ) -> Step<Option<Submission>> {
        let entry = self.entry;
        let clock = &*self.gw.ports().clock;
        let deadline = clock.monotonic_ms().saturating_add(VALIDATE_MS);
        let first = request.node_id.clone().or_else(|| checked.first().cloned());
        let ticket = Ticket {
            entry,
            id: id(self.gw)?,
        };
        let validation = Validation {
            fields: checked,
            picture_seq: self.view.seq,
            deadline,
            errors: None,
        };
        let id = ticket.id.clone();
        entry.feed.state.lock().validations.insert(id, validation);
        let mut event = ViewEvent::of(ViewEventKind::Validate);
        event.request_id = Some(ticket.id.clone());
        event.values = Some(values.clone());
        event.node_id.clone_from(&request.node_id);
        entry.event(event, self.now());
        loop {
            let serial = entry.feed.signal.serial();
            if let Some(key) = key
                && self.views.current(entry)
                && entry.is_open()
                && let Some(old) = find_receipt(&entry.record.lock().view, key)
            {
                return Ok(Some(old.clone()));
            }
            self.views.submit_refusal(entry, self.view.seq)?;
            let errors = ticket.errors();
            let left = deadline.saturating_sub(clock.monotonic_ms());
            if let Some(errors) = errors {
                return if errors.is_empty() {
                    Ok(None)
                } else {
                    Err(Stop::Invalid(errors))
                };
            }
            if left == 0 {
                let text = "The app did not answer. Try again.".to_owned();
                let errors = [(first.unwrap_or_default(), text)];
                return Err(Stop::Invalid(errors.into()));
            }
            entry.feed.signal.wait(serial, clock, left).await;
        }
    }

    /// Record a checked submission with the changes `ops` of the picture.
    async fn record(
        mut self,
        request: OperatorActionSubmit,
        values: Object,
        mut ops: Vec<Op>,
    ) -> Step<ViewOutcome> {
        let mut event = ViewEvent::of(ViewEventKind::Submit);
        event.node_id.clone_from(&request.node_id);
        let is_app = self.view.is_app();
        let receipt = is_app.then(|| self.receipt(&request, &values));
        let mut receipt = receipt.transpose()?;
        if let Some(new) = &receipt {
            event.submission_id = Some(new.id.clone());
            ops.push(Op::submission(new.clone())?);
        }
        event.values = Some(values);
        let mut refusal = Some(ViewRefusal::Closed);
        let seen = self.view.seq;
        let edit = |view: &LiveView| {
            let key = receipt.as_ref().map(|new| new.idempotency_key.as_str());
            if let Some(old) = key.and_then(|key| find_receipt(view, key)) {
                receipt = Some(old.clone());
                refusal = None;
                return Ok(None);
            }
            if view.seq != seen {
                refusal = Some(ViewRefusal::Stale);
                return Ok(None);
            }
            let event = Some(event);
            Ok(Some(Edit { ops, event }))
        };
        let seq = self.views.edit(self.gw, self.entry, edit).await?;
        if seq.is_none()
            && let Some(refusal) = refusal
        {
            return Err(refusal.into());
        }
        self.outcome.node_id = request.node_id;
        if receipt.is_some() {
            self.outcome.seq = Some(seq.unwrap_or_else(|| self.entry.sequence()));
            self.outcome.submission = receipt;
        }
        Ok(self.outcome)
    }

    fn receipt(
        &self,
        request: &OperatorActionSubmit,
        values: &Object,
    ) -> Result<Submission, ApiError> {
        let id = id(self.gw)?;
        let key = request.idempotency_key.as_deref().and_then(nonblank);
        let key = key.unwrap_or(&id).to_owned();
        let now = self.now();
        let mut receipt = Submission::new(id, key, SubmissionStatus::Accepted, now, now);
        let values = values.iter().map(|(id, value)| SubmissionValue {
            node_id: id.clone(),
            value: Some(value.clone()).filter(|value| !value.is_null()),
        });
        receipt.values = Some(values.collect());
        receipt.comments = Some(Vec::new());
        receipt.node_id.clone_from(&request.node_id);
        receipt.revision.clone_from(&request.revision);
        Ok(receipt)
    }
}

fn press(id: &str, copy: Option<EachCopy>) -> ViewEvent {
    let mut event = ViewEvent::of(ViewEventKind::Activate);
    event.node_id = Some(id.to_owned());
    event.copy = copy;
    event
}

/// Count a press of the button `id`.
fn click(button: Node<'_>, id: &str) -> Op {
    let clicks = button.clicks().unwrap_or_default().saturating_add(1);
    Op::node(Verb::Set, id, [("clicks", json!(clicks))])
}

/// The question of a submission to its app.
#[derive(Debug)]
pub(super) struct Validation {
    pub(super) fields: Vec<String>,
    pub(super) picture_seq: u64,
    pub(super) deadline: u64,
    pub(super) errors: Option<BTreeMap<String, String>>,
}

/// Forget the question when the submission ends.
struct Ticket<'a> {
    entry: &'a Entry,
    id: String,
}

impl Ticket<'_> {
    /// The answer of the app.
    fn errors(&self) -> Option<BTreeMap<String, String>> {
        let mut state = self.entry.feed.state.lock();
        state.validations.get_mut(&self.id)?.errors.take()
    }
}

impl Drop for Ticket<'_> {
    fn drop(&mut self) {
        let mut feed = self.entry.feed.state.lock();
        feed.validations.remove(&self.id);
        feed.events
            .retain(|event| event.request_id.as_ref() != Some(&self.id));
    }
}
