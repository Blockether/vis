//! What a person does with an open view.

use super::{
    Desk, Edit, Ending, Entry, ViewRegistry,
    comments::{COMMENTS, Place, Saved, post_drafts, save_draft, thread_nodes},
    delivery::tell_agent,
    id, invalid, logic,
    node::{find, flatten, submit_scope},
    nonblank,
    ops::Op,
    sent::{Sent, fields},
};
use crate::{ApiError, Gateway, rules::Shape};
use serde::Deserialize;
use serde_json::Value;
use std::collections::BTreeMap;
use vis_contract::{
    nullable::Nullable,
    open::{Named, Object},
    view::{
        Component, ComponentWord, EachCopy, InputValue, LiveOpSet, LiveView, OperatorAction,
        OperatorActionActivate, OperatorActionChange, OperatorActionDraft, OperatorActionSubmit,
        SettlementReason, Submission, SubmissionComment, SubmissionStatus, SubmissionValue,
        ViewEvent, ViewEventKind, ViewOutcome, ViewRefusal,
    },
};

/// How long an app can check the values of a submission.
const VALIDATE_MS: u64 = 5_000;

/// Why an action did not happen. A refusal is an answer, not an error.
pub(super) enum Stop {
    Refused(ViewRefusal),
    /// Faults of the values: a message for each input.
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
    invalid("vis/view-invalid-action", why).detail(|error| error.view_id = Some(view_id.into()))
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
    if Shape::OperatorAction.fits(&body)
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

/// The values of a form or of an app, in the order of its inputs.
pub(super) type Values = Named<Option<InputValue>>;

/// The sent value of each input, else the one that its node has.
pub(super) fn given_values(
    inputs: &[&Component],
    sent: &BTreeMap<String, Option<InputValue>>,
) -> Values {
    let values = inputs.iter().filter_map(|node| {
        let id = node.id();
        let value = match sent.get(id) {
            Some(value) => value.clone(),
            None => node.shown_value().given()?,
        };
        Some((id.to_owned(), value))
    });
    values.collect()
}

/// True when a required input is empty.
pub(super) fn is_missing(inputs: &[&Component], values: &Values) -> bool {
    let is_empty = |value: Option<&Option<InputValue>>| {
        let value = value.and_then(Option::as_ref);
        value.is_none_or(|value| value.as_text() == Some(""))
    };
    let mut required = inputs.iter().filter(|node| node.is_required());
    required.any(|node| is_empty(values.get(node.id())))
}

/// Refuse a value for a secret field: the message tells the author of the view what to do.
/// A secret handle needs the host. Never copy a secret into a View event or row.
fn refuse_secrets<'a>(fields: impl IntoIterator<Item = &'a Component>) -> Step<()> {
    let secrets = fields.into_iter().filter(|field| field.is_private());
    let faults = secrets.map(|field| {
        let name = field.label().unwrap_or_else(|| field.id());
        let why = format!(
            "A live view cannot take the secret of the field \"{name}\". \
             The extension must ask for it with hitl.ask."
        );
        (field.id().to_owned(), why)
    });
    let faults: BTreeMap<_, _> = faults.collect();
    if faults.is_empty() {
        Ok(())
    } else {
        Err(Stop::Invalid(faults))
    }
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
        if entry.is_stale() && !(is_app && waits_for_owner(&action)) {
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
                act.interrupt(request.note.as_deref()).await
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
            OperatorAction::Draft(request) if is_app => act.draft(request).await,
            OperatorAction::Connect if is_app => act.connect().await,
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

    fn target(&self, id: &str) -> Step<&Component> {
        find(&self.view.nodes, id).ok_or_else(|| ViewRefusal::UnknownNode.into())
    }

    /// Change the node `id` for a person and record the event. The value is the new sequence.
    /// `base` is the sequence that the person saw.
    async fn edit_node(
        &self,
        id: &str,
        base: Option<u64>,
        make: impl FnOnce(&Component) -> Edit + Send,
    ) -> Step<u64> {
        let mut refusal = ViewRefusal::Closed;
        let edit = |view: &LiveView| {
            if self.entry.is_written(id, base) {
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
        let id = request.node_id;
        let target = self.target(&id)?;
        if !target.word().is_field() {
            return Err(ViewRefusal::UnknownNode.into());
        }
        refuse_secrets([target])?;
        let mut event = ViewEvent::of(ViewEventKind::Change);
        event.node_id = Some(id.clone());
        event.value = request.value.clone().into();
        let op = Op::value(&id, request.value);
        let edit = |_: &Component| Edit {
            ops: vec![op],
            event: Some(event),
        };
        self.outcome.seq = Some(self.edit_node(&id, base, edit).await?);
        self.outcome.node_id = Some(id);
        Ok(self.outcome)
    }

    async fn select(mut self, id: String, item_ids: Vec<String>) -> Step<ViewOutcome> {
        let kind = self.target(&id)?.word();
        if !matches!(kind, ComponentWord::Table | ComponentWord::Canvas) {
            return Err(ViewRefusal::Unsupported.into());
        }
        let mut event = ViewEvent::of(ViewEventKind::Select);
        event.node_id = Some(id.clone());
        event.item_ids = Some(item_ids.clone());
        let op = Op::set(LiveOpSet {
            selected_ids: Some(item_ids.clone()),
            ..LiveOpSet::new(id.clone())
        });
        let edit = |_: &Component| Edit {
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
            let edit = |node: &Component| Edit {
                ops: vec![click(node)],
                event: Some(event),
            };
            self.edit_node(&id, None, edit).await?;
        } else {
            self.entry.event(&Desk::of(self.gw), event);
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
        self.entry.event(&Desk::of(self.gw), event);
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
        self.entry.event(&Desk::of(self.gw), event);
        self.outcome.key = Some(key);
        Ok(self.outcome)
    }

    /// Call the owner back. Only the one of an extension app can come.
    async fn connect(self) -> Step<ViewOutcome> {
        let is_back = self.entry.is_extension_owned()
            && self.views.reconnect_extension(self.gw, self.entry).await?;
        if is_back {
            Ok(self.outcome)
        } else {
            Err(ViewRefusal::Disconnected.into())
        }
    }

    async fn interrupt(self, note: Option<&str>) -> Step<ViewOutcome> {
        let mut ending = Ending::of(SettlementReason::Interrupted);
        ending.note = note.and_then(nonblank).map(str::to_owned);
        self.views.close(self.gw, self.entry, ending, true).await?;
        Ok(self.outcome)
    }

    async fn draft(mut self, request: OperatorActionDraft) -> Step<ViewOutcome> {
        let id = request.node_id;
        let place = Place {
            thread_id: request.thread_id,
            anchor: request.anchor,
            item_id: request.item_id,
        };
        let new_id = super::id(self.gw)?;
        let mut refusal = ViewRefusal::Closed;
        let mut saved = Saved::default();
        let mut seen = None;
        let make = |view: &LiveView| {
            let Some(node) = find(&view.nodes, &id) else {
                refusal = ViewRefusal::UnknownNode;
                return Ok(None);
            };
            if is_revised(&[node], request.revision.as_deref()) {
                refusal = ViewRefusal::StaleRevision;
                return Ok(None);
            }
            if self.entry.is_written(&id, request.base_seq) {
                refusal = ViewRefusal::Conflict;
                return Ok(None);
            }
            saved = save_draft(node, &place, request.body.as_deref(), new_id)
                .map_err(|why| invalid_action(self.entry.id(), &why))?;
            seen = Some(view.seq);
            let Some(op) = saved.op.take() else {
                return Ok(None);
            };
            let mut event = ViewEvent::of(ViewEventKind::Draft);
            event.node_id = Some(id.clone());
            event.thread_id.clone_from(&saved.thread_id);
            event.item_id.clone_from(&place.item_id);
            event.is_removed = Some(request.body.is_none());
            Ok(Some(Edit {
                ops: vec![op],
                event: Some(event),
            }))
        };
        let seq = self.views.edit(self.gw, self.entry, make).await?;
        self.outcome.seq = Some(seq.or(seen).ok_or(refusal)?);
        self.outcome.thread_id = saved.thread_id;
        self.outcome.node_id = Some(id);
        Ok(self.outcome)
    }

    async fn submit(self, request: OperatorActionSubmit) -> Step<ViewOutcome> {
        let key = submit_key(self.entry.id(), &request)?;
        if let Some(old) = key.and_then(|key| find_receipt(&self.view, key)) {
            let old = old.clone();
            return Ok(self.received(old));
        }
        let is_app = self.view.is_app();
        let Taken {
            button,
            inputs,
            threads,
        } = Taken::of(&self.view, &request);
        if !is_app && button.is_none() {
            let why = "submit requires the node_id of a submit button";
            return Err(invalid_action(self.entry.id(), why).into());
        }
        if button.is_some_and(Component::is_disabled) {
            return Err(ViewRefusal::Disabled.into());
        }
        if is_app {
            check_picture(self.entry, &request, &inputs, &threads)?;
        }
        let values = given_values(&inputs, &request.values);
        if is_missing(&inputs, &values) {
            return Err(ViewRefusal::MissingValues.into());
        }
        let is_sent = |node: &Component| values.get(node.id()).is_some();
        refuse_secrets(inputs.iter().copied().filter(|node| is_sent(node)))?;
        let checked = self.checked_inputs(&inputs);
        // The owner of an app gets the submission later, but only a running owner checks it.
        if self.entry.is_stale() && (!is_app || !checked.is_empty()) {
            return Err(ViewRefusal::Disconnected.into());
        }
        self.views.submit_refusal(self.entry, self.view.seq)?;
        if !checked.is_empty()
            && let Some(old) = self.validate(&request, key, checked, &values).await?
        {
            return Ok(self.received(old));
        }
        let mut ops = sent_ops(button, &inputs, &values);
        if !is_app {
            return self.record(request, values, ops, None).await;
        }
        let id = id(self.gw)?;
        let posted = post_drafts(&threads, &id, self.now(), || super::id(self.gw))?;
        ops.extend(posted.ops);
        let receipt = self.receipt(&request, id, &values, &posted.comments);
        let sent = Some((receipt, posted.comments));
        self.record(request, values, ops, sent).await
    }

    /// The outcome of a submission that the app has.
    fn received(mut self, receipt: Submission) -> ViewOutcome {
        self.outcome.seq = Some(self.entry.sequence());
        self.outcome.node_id.clone_from(&receipt.node_id);
        self.outcome.submission = Some(receipt);
        self.outcome
    }

    /// The names of `inputs` that the app checks itself.
    fn checked_inputs(&self, inputs: &[&Component]) -> Vec<String> {
        let names = self.entry.validators.lock();
        let inputs = inputs.iter().map(|node| node.field_name());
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
        values: &Values,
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
        entry.event(&Desk::of(self.gw), event);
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
            if entry.is_stale() {
                return Err(ViewRefusal::Disconnected.into());
            }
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

    /// Record a checked submission with the changes `ops` of the picture. An app keeps the
    /// receipt `sent`, and its owner gets each comment.
    async fn record(
        mut self,
        request: OperatorActionSubmit,
        values: Values,
        mut ops: Vec<Op>,
        sent: Option<(Submission, Vec<SubmissionComment>)>,
    ) -> Step<ViewOutcome> {
        let mut event = ViewEvent::of(ViewEventKind::Submit);
        event.node_id.clone_from(&request.node_id);
        let (mut receipt, comments) = sent.unzip();
        event.comments = comments;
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
        if let Some(sent) = receipt.as_ref().filter(|_| seq.is_some()) {
            tell_agent(self.gw, self.entry, sent);
        }
        if receipt.is_some() {
            self.outcome.seq = Some(seq.unwrap_or_else(|| self.entry.sequence()));
            self.outcome.submission = receipt;
        }
        Ok(self.outcome)
    }

    fn receipt(
        &self,
        request: &OperatorActionSubmit,
        id: String,
        values: &Values,
        comments: &[SubmissionComment],
    ) -> Submission {
        let key = request.idempotency_key.as_deref().and_then(nonblank);
        let key = key.unwrap_or(&id).to_owned();
        let now = self.now();
        let mut receipt = Submission::new(id, key, SubmissionStatus::Accepted, now, now);
        let values = values.iter().map(|(id, value)| SubmissionValue {
            node_id: id.to_owned(),
            value: value.clone(),
        });
        receipt.values = Some(values.collect());
        receipt.comments = Some(comments.iter().take(COMMENTS).cloned().collect());
        receipt.node_id.clone_from(&request.node_id);
        receipt.revision.clone_from(&request.revision);
        receipt
    }
}

/// True for what a person can do with an app while its owner is away.
const fn waits_for_owner(action: &OperatorAction) -> bool {
    use OperatorAction::{Connect, Draft, Submit};
    matches!(action, Connect | Draft(_) | Submit(_))
}

/// What a submission takes from the picture.
struct Taken<'a> {
    button: Option<&'a Component>,
    inputs: Vec<&'a Component>,
    /// The nodes whose drafts a Send of an app posts.
    threads: Vec<&'a Component>,
}

impl<'a> Taken<'a> {
    fn of(view: &'a LiveView, request: &OperatorActionSubmit) -> Self {
        let nodes = &view.nodes;
        let node = request.node_id.as_deref().and_then(|id| find(nodes, id));
        let button = node.filter(|node| node.is_submit_button());
        let scope = match button.map(Component::id) {
            Some(id) => submit_scope(nodes, id).unwrap_or(nodes),
            None if request.node_id.is_none() => nodes,
            // Another node sends no inputs.
            None => &[],
        };
        let commented = node.filter(|node| node.word().has_threads());
        let mut threads = commented.map_or_else(|| thread_nodes(scope), |node| vec![node]);
        if !view.is_app() {
            threads.clear();
        }
        let mut inputs = flatten(scope);
        inputs.retain(|node| node.word().is_field());
        Self {
            button,
            inputs,
            threads,
        }
    }
}

/// Refuse a Send of what the person did not see.
fn check_picture(
    entry: &Entry,
    request: &OperatorActionSubmit,
    inputs: &[&Component],
    threads: &[&Component],
) -> Result<(), ViewRefusal> {
    if is_revised(threads, request.revision.as_deref()) {
        return Err(ViewRefusal::StaleRevision);
    }
    let mut sent = inputs.iter().chain(threads);
    if sent.any(|node| entry.is_written(node.id(), request.base_seq)) {
        return Err(ViewRefusal::Conflict);
    }
    Ok(())
}

/// The click on the button and the values of the inputs.
fn sent_ops(button: Option<&Component>, inputs: &[&Component], values: &Values) -> Vec<Op> {
    let clicked = button.map(click);
    let shown = inputs.iter().filter(|node| !node.is_private());
    let values = shown.map(|node| {
        let value = values.get(node.id()).cloned();
        Op::value(node.id(), value.flatten())
    });
    clicked.into_iter().chain(values).collect()
}

/// True when no diff of `nodes` shows the version that the person reviewed.
fn is_revised(nodes: &[&Component], reviewed: Option<&str>) -> bool {
    let shown = nodes.iter().filter_map(|node| {
        if let Component::Diff(diff) = node {
            diff.new_revision.as_deref()
        } else {
            None
        }
    });
    let mut shown = shown.peekable();
    reviewed.is_some_and(|reviewed| shown.peek().is_some() && shown.all(|new| new != reviewed))
}

fn press(id: &str, copy: Option<EachCopy>) -> ViewEvent {
    let mut event = ViewEvent::of(ViewEventKind::Activate);
    event.node_id = Some(id.to_owned());
    event.copy = copy;
    event
}

/// Count a press of `button`.
fn click(button: &Component) -> Op {
    let clicks = button.clicks().unwrap_or_default().saturating_add(1);
    Op::set(LiveOpSet {
        clicks: Some(clicks),
        ..LiveOpSet::new(button.id().to_owned())
    })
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
