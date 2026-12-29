//! Forms: a view that asks a person once and closes with the answer. A form is never stored.

use super::{
    Owner, ViewRegistry,
    doors::are_objects,
    id, invalid_patch, logic, materialize,
    node::{find, flatten, submit_scope},
    operator::{Asked, Step, Values, given_values, is_missing, read_action, submit_key},
    sent::{Sent, fields},
    worker_input::Input,
};
use crate::{
    ApiError, Gateway,
    ports::{BoxFuture, Clock},
    rules::Shape,
    services::ApiFuture,
    signal::Signal,
};
use serde::{Deserialize, Serialize, de::IgnoredAny};
use serde_json::{Value, json};
use std::{
    collections::BTreeMap,
    sync::{Arc, Weak},
};
use vis_codec::lock::Lock;
use vis_contract::{
    event::{Payload, ViewClosed, ViewOpened},
    open::Object,
    view::{
        Component, InputAnswer, InputCreated, InputOrigin, InputReason, InputResult, InputValue,
        InputView, OperatorAction, OperatorActionSubmit, ViewOutcome, ViewRefusal,
    },
};

/// How long the owner of a closed form can read its answer.
const RECEIPT_MS: u64 = 300_000;

#[derive(Debug)]
pub(crate) struct Form {
    pub(super) view: InputView,
    sid: String,
    owner: Owner,
    answer: Lock<Option<InputAnswer>>,
    pub(super) signal: Signal,
    /// The fields and the checks of a worker that asks.
    pub(super) input: Option<Input>,
}

/// What an owner sends to ask a person.
#[derive(Debug, Default, PartialEq, Deserialize)]
#[serde(default)]
pub struct FormOpening {
    pub(crate) title: Sent<String>,
    pub(crate) description: Sent<String>,
    pub(crate) nodes: Sent<Vec<Value>>,
    pub(crate) submit_label: Sent<String>,
    pub(crate) cancel_label: Sent<String>,
    pub(crate) is_cancellable: Sent<bool>,
    pub(crate) timeout_ms: Sent<u64>,
    /// The keys that a form does not have.
    #[serde(flatten)]
    others: BTreeMap<String, IgnoredAny>,
}

impl FormOpening {
    /// A form that Vis makes itself. Its nodes get their defaults later.
    pub fn new(title: String, nodes: impl IntoIterator<Item: Serialize>) -> Self {
        let nodes: Vec<_> = nodes.into_iter().map(|node| json!(node)).collect();
        Self {
            title: title.into(),
            nodes: nodes.into(),
            ..Self::default()
        }
    }

    /// The form of a program. A field of another shape counts as one without a value.
    #[must_use]
    pub fn read(body: Value) -> Self {
        fields(body)
    }

    /// The form of a program that may send only the fields of a form.
    #[must_use]
    pub fn exact(body: Object) -> Option<Self> {
        let opening = Self::read(body.into());
        opening.others.is_empty().then_some(opening)
    }

    #[must_use]
    pub fn labels(mut self, submit: &str, cancel: &str) -> Self {
        self.submit_label = submit.to_owned().into();
        self.cancel_label = cancel.to_owned().into();
        self
    }

    #[must_use]
    pub fn description(mut self, text: &str) -> Self {
        self.description = text.to_owned().into();
        self
    }

    #[must_use]
    pub fn timeout_ms(mut self, timeout: u64) -> Self {
        self.timeout_ms = timeout.into();
        self
    }

    /// The bounds of an SDK request.
    pub(crate) fn is_strict(&self) -> bool {
        let labels = [&self.description, &self.submit_label, &self.cancel_label];
        let timeout = self.timeout_ms.value();
        self.others.is_empty()
            && self.title.value().is_some_and(|title| !title.is_empty())
            && are_objects(&self.nodes)
            && labels
                .iter()
                .all(|label| label.is_absent() || label.text().is_some())
            && (self.is_cancellable.is_absent() || self.is_cancellable.value().is_some())
            && (self.timeout_ms.is_absent() || timeout.is_some_and(|ms| i64::try_from(*ms).is_ok()))
    }
}

fn gateway_stopped() -> ApiError {
    ApiError::new(503, "engine-unavailable", "The gateway stopped.")
}

impl Form {
    pub(crate) fn id(&self) -> &str {
        &self.view.id
    }

    pub(crate) fn is_open(&self) -> bool {
        self.answer.lock().is_none()
    }

    pub(super) fn answer(&self) -> Option<InputAnswer> {
        self.answer.lock().clone()
    }

    /// Close the form with its only answer. The value is false when it has one.
    fn finish(&self, reason: InputReason, values: Values) -> bool {
        let is_submitted = reason == InputReason::Submitted;
        let mut answer = InputAnswer::new(is_submitted, reason, self.view.id.clone());
        answer.values = Some(values);
        {
            let mut held = self.answer.lock();
            if held.is_some() {
                return false;
            }
            *held = Some(answer);
        }
        if let Some(input) = &self.input {
            input.end();
        }
        self.signal.notify();
        true
    }

    /// Tell the clients that the form closed. Its answer goes only to its owner.
    async fn publish_closed(
        &self,
        events: &dyn crate::services::Events,
        reason: InputReason,
        now: u64,
    ) -> Result<(), ApiError> {
        let closed = ViewClosed::Input {
            view_id: self.view.id.clone(),
            result: InputResult { reason },
        };
        events
            .publish_view(
                Some(&self.sid),
                now,
                Payload::ViewClose(closed.into()),
                true,
            )
            .await
    }

    /// Wait for the answer. `None` when `interrupted` ends first.
    async fn wait(
        &self,
        clock: &dyn Clock,
        mut interrupted: BoxFuture<'_, ()>,
        waiting: &(dyn Fn(bool) + Sync),
    ) -> Option<InputAnswer> {
        let response = async {
            loop {
                let serial = self.signal.serial();
                if let Some(answer) = self.answer() {
                    return answer;
                }
                self.signal.wait(serial, clock, 30_000).await;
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
}

impl ViewRegistry {
    pub fn open_input<'a>(
        &'a self,
        gw: &'a Gateway,
        sid: &'a str,
        owner: Owner,
        opening: FormOpening,
    ) -> ApiFuture<'a, InputCreated> {
        Box::pin(async move {
            let form = self.open_form(gw, sid, owner, opening, None).await?;
            Ok(InputCreated {
                request_id: form.id().to_owned(),
            })
        })
    }

    /// Show a form. `validators` are those of a worker that checks the fields itself.
    pub(crate) async fn open_form(
        &self,
        gw: &Gateway,
        sid: &str,
        owner: Owner,
        opening: FormOpening,
        validators: Option<&Object>,
    ) -> Result<Arc<Form>, ApiError> {
        let nodes = opening.nodes.into_value().unwrap_or_default();
        let mut nodes = materialize::normalize_nodes(nodes, false)?;
        logic::check(None, &nodes).map_err(invalid_patch)?;
        let input = validators.map(|spec| Input::new(spec, &mut nodes));
        let title = opening.title.text().map(str::to_owned);
        let label = |label: Sent<String>, or: &str| label.into_value().unwrap_or_else(|| or.into());
        let mut view = InputView {
            id: String::new(),
            title: title.ok_or_else(|| invalid_patch("an input View needs a title"))?,
            description: opening.description.text().map(str::to_owned),
            source: None,
            nodes,
            submit_label: label(opening.submit_label, "Submit"),
            cancel_label: label(opening.cancel_label, "Cancel"),
            is_cancellable: opening.is_cancellable.into_value().unwrap_or(true),
            timeout_ms: opening.timeout_ms.into_value().unwrap_or(300_000),
            session_id: Some(sid.into()),
            created_at: gw.ports().clock.wall_ms(),
            origin: None,
        };
        let input = input.transpose()?;
        view.id = id(gw)?;
        let session = gw.services().store.session_get(sid.to_owned()).await?;
        let mut origin = InputOrigin::new(sid.into());
        origin.title = session.and_then(|row| row.session.title);
        origin.title = origin.title.filter(|title| !title.trim().is_empty());
        view.origin = Some(origin);
        if !Shape::InputView.fits(&json!(view)) {
            return Err(invalid_patch(
                "the input View fields do not match the contract",
            ));
        }
        let form = Arc::new(Form {
            view,
            sid: sid.to_owned(),
            owner,
            answer: Lock::default(),
            signal: Signal::default(),
            input,
        });
        self.show_form(gw, &form).await?;
        Ok(form)
    }

    async fn show_form(&self, gw: &Gateway, form: &Arc<Form>) -> Result<(), ApiError> {
        let now = form.view.created_at;
        {
            let mut forms = self.forms.lock();
            forms.retain(|_, form| {
                form.is_open() || now.saturating_sub(form.view.created_at) <= RECEIPT_MS
            });
            forms.insert(form.id().to_owned(), form.clone());
        }
        let events = &*gw.services().events;
        let opened = ViewOpened::Input {
            view_id: form.view.id.clone(),
            view: form.view.clone(),
        };
        let time = || gw.ports().clock.wall_ms();
        let mut shown = events
            .publish_view(
                Some(&form.sid),
                time(),
                Payload::ViewOpen(opened.into()),
                true,
            )
            .await;
        // The form can close first. A client that got the close before the form keeps it open.
        if shown.is_ok()
            && let Some(answer) = form.answer()
        {
            shown = form.publish_closed(events, answer.reason, time()).await;
        }
        if shown.is_err() {
            self.forms.lock().remove(form.id());
        } else if form.view.timeout_ms != 0 {
            end_in_time(gw, form);
        }
        shown
    }

    /// Wait for a live guest's Input View. An interruption closes that View, not
    /// any other request in the session. The answer is never a journal record.
    pub fn ask_input<'a>(
        &'a self,
        gw: Weak<Gateway>,
        sid: &'a str,
        owner: Owner,
        opening: FormOpening,
        interrupted: BoxFuture<'a, ()>,
    ) -> ApiFuture<'a, InputAnswer> {
        self.ask_input_observed(gw, sid, owner, opening, interrupted, Box::new(|_| {}))
    }

    /// Report a wait only when the owned input receipt is live and not settled.
    pub fn ask_input_observed<'a>(
        &'a self,
        gw: Weak<Gateway>,
        sid: &'a str,
        owner: Owner,
        opening: FormOpening,
        interrupted: BoxFuture<'a, ()>,
        waiting: Box<dyn Fn(bool) + Send + Sync + 'a>,
    ) -> ApiFuture<'a, InputAnswer> {
        Box::pin(async move {
            let (form, clock) = {
                let gateway = gw.upgrade().ok_or_else(gateway_stopped)?;
                let form = self.open_form(&gateway, sid, owner, opening, None);
                (form.await?, gateway.ports().clock.clone())
            };
            if let Some(answer) = form.wait(&*clock, interrupted, &*waiting).await {
                return Ok(answer);
            }
            if let Some(gw) = gw.upgrade() {
                self.interrupt_form(&gw, &form).await?;
            } else {
                form.finish(InputReason::Interrupted, Values::default());
            }
            form.answer().ok_or_else(|| {
                ApiError::new(500, "internal-error", "The input View has no result.")
            })
        })
    }

    /// Close the form and tell the clients. The value is false when it was closed.
    pub(super) async fn settle_form(
        &self,
        gw: &Gateway,
        form: &Form,
        reason: InputReason,
        values: Values,
    ) -> Result<bool, ApiError> {
        let is_first = form.finish(reason, values);
        if is_first {
            let now = gw.ports().clock.wall_ms();
            form.publish_closed(&*gw.services().events, reason, now)
                .await?;
        }
        Ok(is_first)
    }

    pub(crate) async fn interrupt_form(&self, gw: &Gateway, form: &Form) -> Result<(), ApiError> {
        let reason = InputReason::Interrupted;
        self.settle_form(gw, form, reason, Values::default())
            .await?;
        Ok(())
    }

    /// The answer of the form, after at most `ms`. The timer of the form ends the request.
    pub(crate) async fn form_answer(
        &self,
        gw: &Gateway,
        form: &Form,
        ms: u64,
    ) -> Option<InputAnswer> {
        let serial = form.signal.serial();
        if ms > 0 && form.is_open() {
            form.signal.wait(serial, &*gw.ports().clock, ms).await;
        }
        form.answer()
    }

    pub(super) fn is_current_form(&self, form: &Form) -> bool {
        let forms = self.forms.lock();
        let live = forms.get(form.id());
        live.is_some_and(|live| std::ptr::eq(live.as_ref(), form))
    }

    /// The form that a person can answer.
    pub(crate) fn open_form_of(&self, sid: &str, id: &str) -> Option<Arc<Form>> {
        let forms = self.forms.lock();
        let form = forms.get(id).filter(|form| form.sid == sid);
        form.filter(|form| form.is_open()).cloned()
    }

    pub(crate) fn owned_form(&self, sid: &str, id: &str, owner: &Owner) -> Option<Arc<Form>> {
        let forms = self.forms.lock();
        let form = forms.get(id).filter(|form| form.sid == sid);
        form.filter(|form| form.owner == *owner).cloned()
    }

    /// The open forms of a session, oldest first.
    pub(crate) fn inputs(&self, sid: &str) -> Vec<InputView> {
        let forms = self.forms.lock();
        let open = forms
            .values()
            .filter(|form| form.sid == sid && form.is_open());
        let mut views: Vec<_> = open.map(|form| form.view.clone()).collect();
        views.sort_by_key(|view| view.created_at);
        views
    }

    /// Close and forget the forms of owners that are gone.
    pub(super) async fn release_forms(&self, gw: &Gateway, is_ended: impl Fn(&Owner) -> bool) {
        let ended: Vec<_> = {
            let mut forms = self.forms.lock();
            let ended = forms.extract_if(.., |_, form| is_ended(&form.owner));
            ended.map(|(_, form)| form).collect()
        };
        for form in ended {
            let _ = self.interrupt_form(gw, &form).await;
        }
    }

    pub(crate) async fn answer_form(
        &self,
        gw: &Gateway,
        form: &Form,
        body: Value,
    ) -> Result<ViewOutcome, ApiError> {
        let action = read_action(form.id(), body)?;
        let asked = Asked::of(&action, form.id());
        let outcome = self.act_on_form(gw, form, action, asked.accepted()).await;
        asked.outcome(outcome)
    }

    async fn act_on_form(
        &self,
        gw: &Gateway,
        form: &Form,
        action: OperatorAction,
        accepted: ViewOutcome,
    ) -> Step<ViewOutcome> {
        if !form.is_open() {
            return Err(ViewRefusal::Closed.into());
        }
        match action {
            OperatorAction::Submit(request) => {
                self.submit_form(gw, form, &request).await?;
            }
            OperatorAction::Cancel => {
                if !form.view.is_cancellable {
                    return Err(ViewRefusal::NotCancellable.into());
                }
                let reason = InputReason::Cancelled;
                if !self
                    .settle_form(gw, form, reason, Values::default())
                    .await?
                {
                    return Err(ViewRefusal::Closed.into());
                }
            }
            OperatorAction::Select { .. }
            | OperatorAction::Interrupt(_)
            | OperatorAction::Activate(_)
            | OperatorAction::Reorder { .. }
            | OperatorAction::Change(_)
            | OperatorAction::Draft(_)
            | OperatorAction::Shortcut { .. }
            | OperatorAction::Connect => return Err(ViewRefusal::Unsupported.into()),
        }
        Ok(accepted)
    }

    async fn submit_form(
        &self,
        gw: &Gateway,
        form: &Form,
        request: &OperatorActionSubmit,
    ) -> Step<()> {
        submit_key(form.id(), request)?;
        let nodes = &form.view.nodes;
        let node = request.node_id.as_deref().and_then(|id| find(nodes, id));
        let button = node.filter(|node| node.is_submit_button());
        if button.is_some_and(Component::is_disabled) {
            return Err(ViewRefusal::Disabled.into());
        }
        if let Some(input) = &form.input {
            return input.submit(gw, self, form, &request.values).await;
        }
        let scope = button.and_then(|button| submit_scope(nodes, button.id()));
        let mut inputs = flatten(scope.unwrap_or(nodes));
        inputs.retain(|node| node.word().is_field());
        let mut values = given_values(&inputs, &request.values);
        if is_missing(&inputs, &values) {
            return Err(ViewRefusal::MissingValues.into());
        }
        // Only the asking caller sees the opaque handles. The close event has no values.
        let mut secrets = Vec::new();
        for node in inputs.iter().filter(|node| node.is_private()) {
            let value = values.get_mut(node.id());
            let Some(given) = value.filter(|value| value.is_some()) else {
                continue;
            };
            let Some(InputValue::Text(plaintext)) = given.take() else {
                return Err(ViewRefusal::InvalidValues.into());
            };
            if !plaintext.trim().is_empty() {
                let handle = secret_handle(gw)?;
                *given = Some(InputValue::Text(handle.clone()));
                secrets.push((handle, plaintext));
            }
        }
        self.stash_secrets(secrets);
        let reason = InputReason::Submitted;
        if self.settle_form(gw, form, reason, values).await? {
            Ok(())
        } else {
            Err(ViewRefusal::Closed.into())
        }
    }
}

/// The name of a secret for its owner. It says nothing about the secret.
pub(super) fn secret_handle(gw: &Gateway) -> Result<String, ApiError> {
    Ok(format!("{}{}", super::SECRET_PREFIX, id(gw)?))
}

/// Close the form at its deadline.
fn end_in_time(gw: &Gateway, form: &Arc<Form>) {
    let target = Arc::downgrade(form);
    let clock = gw.ports().clock.clone();
    let events = Arc::downgrade(&gw.services().events);
    let deadline = clock.monotonic_ms().saturating_add(form.view.timeout_ms);
    gw.ports().spawner.spawn(Box::pin(async move {
        let left = deadline.saturating_sub(clock.monotonic_ms());
        clock.sleep(left).await;
        let reason = InputReason::Timeout;
        if let Some(form) = target.upgrade()
            && form.finish(reason, Values::default())
            && let Some(events) = events.upgrade()
        {
            let now = clock.wall_ms();
            let _ = form.publish_closed(&*events, reason, now).await;
        }
    }));
}
