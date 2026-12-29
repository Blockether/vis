//! One bounded validator mailbox per worker-owned form receipt.

mod coerce;

use super::{
    FormOpening, Owner, ViewRegistry, fields,
    form::{Form, secret_handle},
    id, invalid_patch,
    node::{Node, children_mut, flatten},
    operator::{Step, Stop},
};
use crate::{ApiError, Gateway, ports::Clock};
use coerce::Field;
use serde::Serialize;
use serde_json::Value;
use std::{collections::BTreeMap, sync::Arc};
use vis_codec::lock::Lock;
use vis_contract::{
    open::Object,
    view::{InputAnswer, InputReason, ViewRefusal},
};

const VALIDATE_MS: u64 = 10_000;
const REQUEST_BYTES: usize = 256 * 1024;
const NOT_VALID: &str = "The answer is not valid.";

/// What a worker gets to check one value.
#[derive(Clone, Serialize)]
struct Question {
    id: String,
    field: String,
    index: u8,
    value: Value,
    values: Object,
}

/// What a poll of the worker finds.
#[derive(Serialize)]
#[serde(untagged)]
enum News {
    Answer(InputAnswer),
    Asked { validation: Question },
    Nothing,
}

/// The JSON for the worker. It is `null` when nothing happened.
#[derive(Serialize)]
#[serde(transparent)]
pub struct InputNews(News);

impl InputNews {
    /// The form closed and gives no more news.
    #[must_use]
    pub const fn is_answer(&self) -> bool {
        matches!(self.0, News::Answer(_))
    }
}

impl std::fmt::Debug for InputNews {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("InputNews { .. }")
    }
}

struct Pending {
    question: Question,
    issued: bool,
    verdict: Option<Verdict>,
}

/// The answer of the worker.
enum Verdict {
    Valid,
    Wrong(String),
}

struct Round {
    deadline: u64,
    pending: Option<Pending>,
}

/// The fields of the form and the submission that is checked now.
pub(super) struct Input {
    fields: Vec<Field>,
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
pub struct WorkerReceipt(Arc<Form>);

impl Drop for WorkerReceipt {
    fn drop(&mut self) {
        self.input().handles.take();
    }
}

/// Delivery to that owner only. Do not copy secret values into public events or errors.
pub struct InputDelivery {
    pub news: InputNews,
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
        validators: Option<&Object>,
    ) -> Result<WorkerReceipt, ApiError> {
        if validators.is_some_and(Object::is_empty) {
            return Err(invalid_validators());
        }
        let none = Object::new();
        let opening: FormOpening = fields(body);
        let form = self.open_form(gw, sid, owner, opening, Some(validators.unwrap_or(&none)));
        form.await.map(WorkerReceipt)
    }
}

impl WorkerReceipt {
    pub fn id(&self) -> String {
        self.0.id().to_owned()
    }

    #[expect(
        clippy::expect_used,
        reason = "open_worker_input makes each receipt from a form with worker input"
    )]
    fn input(&self) -> &Input {
        self.0.input.as_ref().expect("worker receipt")
    }

    pub async fn poll(&self, clock: &dyn Clock, wait_ms: u64) -> InputDelivery {
        let form = &self.0;
        let input = self.input();
        let deadline = clock.monotonic_ms().saturating_add(wait_ms.min(60_000));
        loop {
            let serial = form.signal.serial();
            if let Some(answer) = form.answer() {
                // A form that closed under a submission gives no secret away.
                let handles = answer.is_submitted.then(|| input.handles.take());
                return InputDelivery {
                    news: InputNews(News::Answer(answer)),
                    masked: vec![],
                    handles: handles.unwrap_or_default(),
                };
            }
            let now = clock.monotonic_ms();
            if let Some(delivery) = input.next_question(now) {
                return delivery;
            }
            let remaining = deadline.saturating_sub(now);
            if remaining == 0 {
                return InputDelivery {
                    news: InputNews(News::Nothing),
                    masked: vec![],
                    handles: vec![],
                };
            }
            form.signal.wait(serial, clock, remaining).await;
        }
    }

    pub fn validate(&self, clock: &dyn Clock, id: &str, verdict: &Value) -> Result<(), ApiError> {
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
                pending.issued && pending.verdict.is_none() && pending.question.id == id
            })
            .ok_or_else(inactive)?;
        let message = match verdict {
            Value::Null | Value::Bool(true) => Verdict::Valid,
            Value::Bool(false) => Verdict::Wrong(NOT_VALID.to_owned()),
            Value::String(text) if text.chars().count() <= 4096 => {
                let masked = self.input().masked(&pending.question.values);
                let is_shown =
                    !text.trim().is_empty() && !masked.iter().any(|secret| text.contains(secret));
                Verdict::Wrong(if is_shown { text.as_str() } else { NOT_VALID }.to_owned())
            }
            Value::String(_) | Value::Number(_) | Value::Array(_) | Value::Object(_) => {
                return Err(invalid_patch(
                    "An input verdict must be null, true, false, or short text.",
                ));
            }
        };
        pending.verdict = Some(message);
        self.0.signal.notify();
        Ok(())
    }

    pub async fn close(&self, gw: &Gateway, force: bool) -> Result<bool, ApiError> {
        let reason = if force {
            InputReason::Interrupted
        } else if self.0.view.is_cancellable {
            InputReason::Cancelled
        } else {
            return Ok(false);
        };
        let views = gw.views();
        views.settle_form(gw, &self.0, reason, Object::new()).await
    }
}

/// End the round of a submission in each case.
struct Submitting<'a>(&'a Input);

impl Drop for Submitting<'_> {
    fn drop(&mut self) {
        self.0.end();
    }
}

/// One submission of a form while its fields are checked.
struct Submission<'a> {
    gw: &'a Gateway,
    views: &'a ViewRegistry,
    form: &'a Form,
    deadline: u64,
}

impl Submission<'_> {
    fn is_live(&self) -> Step<()> {
        if self.form.is_open() && self.views.is_current_form(self.form) {
            Ok(())
        } else {
            Err(ViewRefusal::Closed.into())
        }
    }
}

fn invalid_validators() -> ApiError {
    invalid_patch("Name 1 to 64 input fields with 1 to 8 validators each.")
}

/// The number of validators of each input that has some.
fn counts(spec: &Object, fields: &[Field]) -> Result<BTreeMap<String, u8>, ApiError> {
    if spec.len() > 64 {
        return Err(invalid_validators());
    }
    let counts = spec.iter().map(|(name, count)| {
        let count = count.as_u64().filter(|count| (1..=8).contains(count));
        let count = count.and_then(|count| u8::try_from(count).ok());
        let is_named = !name.trim().is_empty()
            && name.chars().count() <= 256
            && fields.iter().any(|field| field.id == *name);
        let count = count.filter(|_| is_named).ok_or_else(invalid_validators)?;
        Ok((name.clone(), count))
    });
    counts.collect()
}

/// A client gets no secret and no word about which text is one.
fn mask(nodes: &mut [Value]) {
    for node in nodes {
        let is_secret = Node::new(node).is_secret();
        if let Some(row) = node.as_object_mut() {
            row.shift_remove("is_secret");
            if is_secret {
                row.shift_remove("default");
                row.shift_remove("value");
            }
        }
        if let Some(children) = children_mut(node) {
            mask(children);
        }
    }
}

impl Input {
    pub(super) fn new(spec: &Object, nodes: &mut [Value]) -> Result<Self, ApiError> {
        let fields: Vec<_> = flatten(nodes).into_iter().filter_map(Field::read).collect();
        let counts = counts(spec, &fields)?;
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

    /// The secret texts in `values`.
    fn masked(&self, values: &Object) -> Vec<String> {
        let secrets = self.fields.iter().filter(|field| field.is_secret);
        let texts = secrets.filter_map(|field| values.get(&field.id)?.as_str());
        let texts = texts.filter(|text| !text.is_empty());
        texts.map(str::to_owned).collect()
    }

    /// The open question that the worker did not get yet.
    fn next_question(&self, now: u64) -> Option<InputDelivery> {
        let mut round = self.round.lock();
        let round = round.as_mut().filter(|round| round.deadline > now)?;
        let pending = round.pending.as_mut().filter(|pending| !pending.issued)?;
        pending.issued = true;
        Some(InputDelivery {
            news: InputNews(News::Asked {
                validation: pending.question.clone(),
            }),
            masked: self.masked(&pending.question.values),
            handles: vec![],
        })
    }

    pub(super) async fn submit(
        &self,
        gw: &Gateway,
        views: &ViewRegistry,
        form: &Form,
        sent: &BTreeMap<String, Value>,
    ) -> Step<()> {
        let deadline = gw.ports().clock.monotonic_ms().saturating_add(VALIDATE_MS);
        self.begin(deadline)?;
        let _release = Submitting(self);
        let submission = Submission {
            gw,
            views,
            form,
            deadline,
        };
        let (mut values, mut errors) = self.coerced(sent);
        for field in &self.fields {
            if !errors.contains_key(&field.id)
                && let Some(message) = self.check(&submission, &field.id, &values).await?
            {
                errors.insert(field.id.clone(), message);
            }
        }
        if !errors.is_empty() {
            return Err(Stop::Invalid(errors));
        }
        submission.is_live()?;
        let mut handles = Vec::new();
        for field in self.fields.iter().filter(|field| field.is_secret) {
            if let Some(value) = values.get_mut(&field.id)
                && let Some(text) = value.as_str().map(str::to_owned)
            {
                let handle = secret_handle(gw)?;
                *value = handle.clone().into();
                handles.push((handle, text));
            }
        }
        self.handles.replace(handles);
        let reason = InputReason::Submitted;
        if views.settle_form(gw, form, reason, values).await? {
            Ok(())
        } else {
            Err(ViewRefusal::Closed.into())
        }
    }

    /// Start the only round of the form.
    fn begin(&self, deadline: u64) -> Step<()> {
        let mut round = self.round.lock();
        if round.is_none() {
            let pending = None;
            *round = Some(Round { deadline, pending });
            return Ok(());
        }
        drop(round);
        let mut ids = self.fields.iter().map(|field| &field.id);
        let checked = ids.find(|id| self.counts.contains_key(*id));
        let text = "Another submission is being validated.";
        let errors = checked.map(|id| (id.clone(), text.to_owned()));
        Err(Stop::Invalid(errors.into_iter().collect()))
    }

    /// The values in the type of their field, and what is wrong with the others.
    fn coerced(&self, sent: &BTreeMap<String, Value>) -> (Object, BTreeMap<String, String>) {
        let mut values = Object::new();
        let mut errors = BTreeMap::new();
        for field in &self.fields {
            let raw = sent.get(&field.id).or(field.default.as_ref());
            let raw = raw.unwrap_or(&Value::Null);
            match field.coerce(raw) {
                Ok(value) => {
                    values.insert(field.id.clone(), value);
                }
                Err(message) => {
                    let secret = raw.as_str().filter(|s| field.is_secret && !s.is_empty());
                    let is_shown = secret.is_none_or(|secret| !message.contains(secret));
                    let message = if is_shown { message } else { NOT_VALID.into() };
                    errors.insert(field.id.clone(), message);
                }
            }
        }
        (values, errors)
    }

    /// Run the validators of the field `id`. The value is the first message.
    async fn check(
        &self,
        submission: &Submission<'_>,
        id: &str,
        values: &Object,
    ) -> Step<Option<String>> {
        for index in 0..self.counts.get(id).copied().unwrap_or_default() {
            submission.is_live()?;
            let message = self.run_validator(submission, id, index, values).await?;
            if message.is_some() {
                submission.is_live()?;
                return Ok(message);
            }
        }
        Ok(None)
    }

    async fn run_validator(
        &self,
        submission: &Submission<'_>,
        field: &str,
        index: u8,
        values: &Object,
    ) -> Result<Option<String>, ApiError> {
        let Submission {
            gw, form, deadline, ..
        } = *submission;
        let question = Question {
            id: id(gw)?,
            field: field.to_owned(),
            index,
            value: values.get(field).cloned().unwrap_or_default(),
            values: values.clone(),
        };
        if vis_codec::json::to_vec(&question).map_or(true, |v| v.len() > REQUEST_BYTES) {
            return Ok(Some("The values exceed the validation size limit.".into()));
        }
        {
            let mut state = self.round.lock();
            let Some(round) = state.as_mut() else {
                return Ok(Some("The form is closed.".into()));
            };
            round.pending = Some(Pending {
                question,
                issued: false,
                verdict: None,
            });
        }
        form.signal.notify();
        let clock = &*gw.ports().clock;
        loop {
            let serial = form.signal.serial();
            if !form.is_open() {
                return Ok(Some("The form is closed.".into()));
            }
            if let Some(verdict) = self.verdict() {
                return Ok(match verdict {
                    Verdict::Valid => None,
                    Verdict::Wrong(message) => Some(message),
                });
            }
            let remaining = deadline.saturating_sub(clock.monotonic_ms());
            if remaining == 0 {
                return Ok(Some("The validator did not reply in time.".into()));
            }
            form.signal.wait(serial, clock, remaining).await;
        }
    }

    /// Take the answer to the open question.
    fn verdict(&self) -> Option<Verdict> {
        let mut round = self.round.lock();
        let pending = &mut round.as_mut()?.pending;
        pending
            .take_if(|pending| pending.verdict.is_some())?
            .verdict
    }
}
