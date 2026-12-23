//! Local async driver. The host supplies the provider, tools, clock and stores.

use crate::{
    fold::FoldSnapshot,
    media::Media,
    prompt::mark_cache,
    provider_failure::Failure,
    queue::{Event, Status, Turn},
    reducer::{AnswerGate, Outcome, Reducer, Settled, Streamed, bounded, form_payload},
    step_view::{Change, StepViews, Steps, form_block},
    transcript::{
        Form, Step, ToolResult, Unfinished, answer_text, finish_replay, normalize_calls,
        progress_prose, text_message,
    },
};
use serde_json::{Value, json};
use std::{
    cell::{Cell, RefCell},
    collections::BTreeMap,
    future::{Future, poll_fn},
    pin::{Pin, pin},
    sync::Arc,
    task::{Context, Poll, Waker},
};
use vis_codec::etag::sha256_hex;
use vis_llm_providers::{
    canonical::{
        CacheTtl, CanonicalRequest, Content, FinalResponse, FinishReason, Message, MessageKind,
        Role, Route, StreamEvent, StreamFailure, ToolCall,
    },
    error::Category,
    ports::LocalFuture,
};

pub trait Clock {
    fn wall_ms(&self) -> u64;
}

pub trait Provider {
    /// A dropped request or stream must stop work. Terminate with one Reply or Failure.
    fn request(
        &self,
        request: CallRequest,
    ) -> LocalFuture<'_, Result<Pin<Box<dyn ProviderStream>>, StreamFailure>>;
}

/// Prepared input for a pending fold. May change on rerouting or repair.
pub type InputObserver = std::rc::Rc<dyn Fn(u64) -> LocalFuture<'static, ()>>;

pub trait ProviderStream {
    fn observe_input(self: Pin<&mut Self>, _observer: InputObserver) {}

    fn poll_frame(self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Option<ProviderFrame>>;
}

#[derive(Clone, Debug, PartialEq)]
pub enum ProviderFrame {
    Event(StreamEvent),
    /// The complete, authoritative reply; deltas do not authorize a call.
    Reply(Box<FinalResponse>),
    /// A successful request whose exact provider prefix can be kept for the next turn.
    Cache(Box<crate::cache::Checkpoint>),
    Failure(StreamFailure),
    Classified(Box<Failure>),
    /// The provider drops this attempt, waits and sends the request again in this stream.
    /// The text that the attempt has shown is void.
    Retry(Box<Retry>),
}

#[derive(Clone, Debug, PartialEq)]
pub struct SettledHistory {
    pub estimate: crate::request_health::EstimateSpan,
    pub chat: Option<vis_llm_providers::codec::chat::HistorySpan>,
    pub fingerprints: Option<crate::cache::FingerprintSpan>,
}

#[derive(Clone, Debug, PartialEq)]
pub struct CallRequest {
    pub run: Run,
    pub iteration: u64,
    pub route: Option<Route>,
    pub attempt: usize,
    pub request: Arc<CanonicalRequest>,
    pub reasoning_default: Value,
    pub standing_context: Option<String>,
    pub extra_body: Option<serde_json::Map<String, Value>>,
    pub turn_features: Option<serde_json::Map<String, Value>>,
    pub cache: Option<Box<crate::cache::Pending>>,
    pub history: Option<SettledHistory>,
}

impl CallRequest {
    #[must_use]
    pub fn preserves_thinking(&self) -> bool {
        self.route.as_ref().is_some_and(|route| {
            vis_llm_providers::codec::messages::preserves_thinking(&route.provider, &route.model)
        })
    }

    /// Mask secrets before inspection. Replacing any part invalidates encoded history
    /// and cache fingerprints, even when the original request is shared with a retry.
    pub async fn guard(
        &mut self,
        turns: &dyn vis_gateway_core::turns::Turns,
        sid: &str,
        sampling: bool,
        mask: impl FnOnce(&mut Self),
    ) -> Result<(), StreamFailure> {
        let original = Arc::clone(&self.request);
        mask(self);
        vis_injection_guard::inspect_request(turns, sid, &mut self.request, sampling).await?;
        if !Arc::ptr_eq(&original, &self.request) {
            self.history = None;
            self.cache = None;
        }
        Ok(())
    }

    /// Update an unsent request, keeping any previously sent snapshot intact.
    pub fn request_mut(&mut self) -> &mut CanonicalRequest {
        Arc::make_mut(&mut self.request)
    }
}

pub trait Tools {
    /// Return a preflight error without entering the tool. A missing error allows the call.
    fn preflight(&self, _call: &Invocation) -> Option<String> {
        None
    }
    /// Read and release the final Activity projection after a cancelled form stops.
    fn cancelled_activity(&self, _run: &Run, _iteration: u64, _index: usize) -> Option<Value> {
        None
    }
    /// Format the display copy before the block runs. Do not execute the form.
    fn display_source(&self, _call: &Invocation) -> LocalFuture<'_, Option<String>> {
        Box::pin(async { None })
    }
    /// On drop, stop work and revoke any authority to publish later results.
    fn run(&self, call: Invocation) -> LocalFuture<'_, ToolResult>;

    /// Stop this form before returning `None`. Tools that can unwind in place
    /// may wait for bounded cleanup. Return `Some` if the form had already settled, or
    /// with `unfinished` and the output so far if the stop interrupted it.
    fn run_cancellable<'a>(
        &'a self,
        call: Invocation,
        cancel: &'a Cancel,
    ) -> LocalFuture<'a, Option<ToolResult>> {
        Box::pin(cancel.race(self.run(call)))
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct Invocation {
    pub run: Run,
    pub iteration: u64,
    pub index: usize,
    pub call: ToolCall,
    pub source: String,
    /// The provider that returned this call, or none for a local block.
    pub provider: Option<String>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Run {
    pub session_id: String,
    pub turn_id: String,
    /// Unique execution identity; a parked turn can resume under another identity.
    pub run_id: String,
}

#[derive(Clone, Debug, PartialEq)]
pub enum Record {
    Start(Box<Turn>),
    Step(Box<Step>),
    /// The whole step as clients see it. The host replaces the row at its position.
    View(Box<Value>),
    End {
        outcome: Outcome,
        completed_at: u64,
    },
    Park {
        iterations: u64,
        clean: bool,
    },
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum RunError {
    /// The run was replaced or another terminal path already claimed it.
    StaleRun,
    Store(String),
    Events(String),
}

/// The run journal: each record of a run, in order. The host writes it to its store.
pub trait Journal {
    fn stores_generated_images(&self) -> bool {
        false
    }

    /// A host checks ownership as part of the write. End or Park claims the terminal slot.
    fn write<'a>(&'a self, run: &'a Run, record: Record) -> LocalFuture<'a, Result<(), RunError>>;
}

pub trait Events {
    /// The host adds the session envelope and suppresses writes after run replacement.
    /// Only turn.progress is transient in this slice.
    fn emit<'a>(&'a self, run: &'a Run, event: Event) -> LocalFuture<'a, Result<(), RunError>>;
}

/// Complete tool work only. Older messages lack kinds, so still verify every ID.
/// No other local kind may opt in through its transport role or text.
pub fn settled_pairs(
    messages: &[Message],
) -> impl Iterator<Item = (std::ops::Range<usize>, usize)> {
    messages.windows(2).enumerate().filter_map(|(index, pair)| {
        let [assistant, results] = pair else {
            return None;
        };
        if assistant.role != Role::Assistant
            || results.role != Role::User
            || !matches!(assistant.parts.kind(), None | Some(MessageKind::ToolCall))
            || !matches!(results.parts.kind(), None | Some(MessageKind::ToolResult))
            || results.parts.protected_step()
            || results.parts.is_tool_replay()
            || results.parts.is_empty()
        {
            return None;
        }
        let mut calls = assistant.parts.iter().filter_map(|part| {
            if let Content::ToolCall(call) = &part.content {
                Some(&call.id)
            } else {
                None
            }
        });
        for part in &results.parts {
            let Content::ToolResult { id, .. } = &part.content else {
                return None;
            };
            if calls.next()? != id {
                return None;
            }
        }
        calls
            .next()
            .is_none()
            .then_some((index..index.checked_add(pair.len())?, results.parts.len()))
    })
}

/// The transport retry and the exact settled pairs removed from its source.
#[derive(Debug)]
pub struct Overflow {
    pub messages: Vec<Message>,
    pub removed: Vec<std::ops::Range<usize>>,
    pub limit: u64,
    /// A further overflow may compact again only after a semantic fold was saved.
    pub committed: bool,
}

/// The host refreshes boundaries and supplies requests for the exact provider route.
/// The defaults are for an ordinary interactive model turn without extensions or goals.
#[allow(async_fn_in_trait)]
pub trait Policy {
    /// Run a host-owned command without calling a model. The host saves its audit step.
    async fn local_turn(&self, _run: &Run, _turn: &Turn) -> Result<Option<Outcome>, RunError> {
        Ok(None)
    }
    /// Goal halt wins over clean park and the child claim. User cancellation wins over both.
    async fn goal_halt(&self) -> Option<Halt> {
        None
    }
    fn park_requested(&self) -> bool {
        false
    }
    async fn claim_iteration(&self) -> bool {
        true
    }
    /// Return the current Council stop reason if a child could not claim another iteration.
    fn child_stop_reason(&self) -> Option<String> {
        None
    }
    /// Load images and await recording words through the media host. Store full words with the attachment.
    /// A resume passes the stored descriptors and must reuse available transcription.
    async fn media(&self, _run: &Run, _route: Option<&Route>, _attachments: &[Value]) -> Media {
        Media::default()
    }
    fn active_goal(&self) -> bool {
        false
    }
    /// Hydrate provider-only input after making the checkpoint used for delegation.
    async fn provider_request(&self, request: CallRequest) -> Result<CallRequest, RunError> {
        Ok(request)
    }
    /// Compact once per iteration before the first delegation checkpoint.
    async fn compact_before_send(
        &self,
        _provider: &dyn Provider,
        _request: &mut CallRequest,
    ) -> Result<(), RunError> {
        Ok(())
    }
    /// Save the exact model input for delegation, including a retry projection.
    fn before_send(&self, _request: &CallRequest) {}
    fn input_observer(&self, _run: &Run) -> Option<InputObserver> {
        None
    }
    /// Only a reply confirms the exact prepared attempt, not a dispatch or retry.
    fn confirmed(&self, _iteration: u64, _attempt: usize, _wire: &CanonicalRequest) {}
    /// Refresh facts after every saved step, even when there is no next request.
    async fn iteration_settled(&self, _run: &Run) {}
    /// Update goal accounting and exact utilization after an accepted reply, before tool work.
    /// `request` is the exact prepared request the provider accepted: replay images and
    /// pressure are on it. The logical projection stays in the driver for replay and delegation.
    async fn accepted_reply(&self, _request: &CallRequest, _reply: &FinalResponse) {}
    /// Save a confirmed provider prefix after a completed turn claims its terminal slot.
    async fn finished_cache(&self, _checkpoint: &crate::cache::Checkpoint) {}
    /// Update the goal that owned the run, after the terminal slot is claimed.
    async fn finished_goal(&self, _run: &Run, _status: Status) {}
    /// Atomically take queued/Council input for this request boundary.
    async fn input(&self, _run: &Run, _iteration: u64) -> Vec<Message> {
        Vec::new()
    }
    /// Current step boundaries before projection, including hidden steps.
    fn replay_spans(&self, _request: &CallRequest, _spans: Vec<(u64, std::ops::Range<usize>)>) {}

    /// Refresh route, change the stable prompt, or compact the model projection before send.
    fn project(&self, _request: &mut CallRequest) {}
    /// Committed folds and one flag per gist already anchored in prior history.
    fn folds(&self) -> (FoldSnapshot, Vec<bool>) {
        Default::default()
    }
    /// Mask each secret of `session` in the text a tool produced, as `[secret:NAME]`.
    /// The transcript and the model then see only the marker.
    fn mask<'a>(&'a self, _session: &'a str, text: &'a str) -> LocalFuture<'a, String> {
        Box::pin(std::future::ready(text.to_owned()))
    }
    /// A structural delta joins the result message, keeping the prefix fixed.
    fn result_delta(&self) -> Option<String> {
        None
    }
    /// The operating budget for the exact pending request. It is not a provider limit.
    fn operating_budget(&self, _request: &CallRequest) -> Option<u64> {
        None
    }
    /// A proactive fold can remove settled steps, but not earlier turn boundaries.
    fn budget_size(&self, _request: &CallRequest) -> Option<(u64, usize)> {
        None
    }
    fn budget_projection(
        &self,
        _request: &CallRequest,
        _units: usize,
    ) -> Option<(u64, Vec<Message>)> {
        None
    }
    /// Estimated tokens this host appends to a projection after the logical request.
    /// Preparation adds replay images and pressure, so sizing must count them too, or a retry
    /// refills the space it just freed.
    fn send_extra(&self, _messages: &[Message]) -> u64 {
        0
    }
    /// Size all retry candidates in the same local units, including replay media.
    fn overflow_tokens(&self, request: &CanonicalRequest) -> u64 {
        crate::request_health::estimate_input(request)
            .saturating_add(self.send_extra(&request.messages))
    }
    /// Return the refused size and the number of oldest-first fold units.
    fn overflow_size(&self, request: &CallRequest) -> Option<(u64, usize)> {
        let units = settled_pairs(&request.request.messages).count();
        (units > 0).then(|| (self.overflow_tokens(&request.request), units))
    }
    /// Replace the projection only. Do not write a semantic fold or change canonical history.
    fn overflow_projection(
        &self,
        request: &CallRequest,
        units: usize,
    ) -> Option<(u64, Vec<Message>)> {
        use crate::fold::{TransportReason, transport_gist};
        let messages = &request.request.messages;
        let pairs: Vec<_> = settled_pairs(messages).take(units).collect();
        let first = pairs.first()?.0.start;
        let calls = pairs.iter().map(|(_, calls)| calls).sum();
        let gist = transport_gist(TransportReason::Overflow, 0, pairs.len(), calls);
        let mut projected = request.request.as_ref().clone();
        for (span, _) in pairs.into_iter().rev() {
            projected.messages.drain(span);
        }
        projected.messages.insert(
            first,
            text_message(Role::User, gist).with_kind(MessageKind::EmergencyExcerpt),
        );
        let tokens = self.overflow_tokens(&projected);
        Some((tokens, projected.messages))
    }
    /// Enrich only the chosen projection, never the sizing probes.
    async fn compact_overflow(
        &self,
        _provider: &dyn Provider,
        _request: &CallRequest,
        _retry: &mut Overflow,
    ) -> Result<(), RunError> {
        Ok(())
    }
    /// Typed presentations must not publish the provider text as prose.
    fn expose_reply_prose(&self) -> bool {
        true
    }
    /// Typed final answer selection and presentation repair have no normal iteration charge.
    async fn presentation(&self, _reply: &FinalResponse) -> Option<Vec<Value>> {
        None
    }
    /// Validate the candidate or convert it to progress; this is not a tool invocation.
    async fn answer_gate(&self, _candidate: &[Value]) -> AnswerGate {
        AnswerGate::Accept
    }
    /// Tell the host that the start event was published and the run claim checked.
    fn started(&self) {}
    /// The builder of the run's steps. A host keeps it for Activity that arrives while a
    /// tool runs.
    fn steps(&self, _steps: Steps) {}
    /// The queued input that `input` delivered to this iteration, for its step.
    fn delivered_input(&self, _run: &Run, _iteration: u64) -> Vec<Value> {
        Vec::new()
    }
    /// Native hosts supply a unique stable ID for the saved answer block.
    fn answer_block_id(&self) -> Option<String> {
        None
    }
    /// The live session snapshot, published after terminal and before queue drain.
    fn utilization(&self) -> Option<Value> {
        None
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct Halt {
    pub status: Status,
    pub content: Vec<Value>,
    pub error: Option<String>,
}

/// Why and when the provider layer sends a request again.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Retry {
    pub reason: String,
    /// The error of the dropped attempt.
    pub message: String,
    pub model: String,
    /// Counts from 1.
    pub attempt: usize,
    pub max_retries: usize,
    pub delay_ms: u64,
}

#[derive(Clone, Copy, Debug, Default)]
pub struct Ordinary;
impl Policy for Ordinary {}

#[derive(Clone, Debug, PartialEq)]
pub struct TurnPlan {
    pub turn: Turn,
    pub run_id: String,
    /// The ordered base includes stable prompt, settled prior turns, and the current user input.
    pub base: Arc<CanonicalRequest>,
    pub selected_route: Option<Route>,
    pub source_key: String,
    pub cache_ttl: Option<CacheTtl>,
    pub standing_context: Option<String>,
    pub root: Option<String>,
    pub leader_id: Option<String>,
    pub no_output_text: Option<String>,
    pub display_language: Option<String>,
    pub attachment_descriptors: Vec<Value>,
    /// Limits of model calls, tokens and repeated failing tool calls.
    pub limits: crate::limits::TurnLimits,
    /// Set on restart even when there are no settled steps.
    pub resumed: bool,
    pub was_queued: bool,
    pub steps: Vec<Step>,
    /// The stored step views of this turn from earlier runs, by position.
    pub prior_steps: Vec<Value>,
}

#[derive(Clone, Debug, PartialEq)]
pub enum RunResult {
    Terminal(Outcome),
    Parked { iterations: u64, clean: bool },
}

/// A one-run local stop token. Do not reuse it for another execution.
#[derive(Debug, Default)]
pub struct Cancel {
    stopped: Cell<bool>,
    draining: Cell<bool>,
    waiter: RefCell<Option<Waker>>,
}

impl Cancel {
    pub fn stop(&self) {
        self.draining.set(false);
        self.interrupt();
    }

    fn interrupt(&self) {
        self.stopped.set(true);
        let wake = self.waiter.borrow_mut().take();
        if let Some(wake) = wake {
            wake.wake();
        }
    }

    /// Interrupt a wait to park at the last durable step, not to end the turn.
    pub fn force_park(&self) {
        if !self.stopped() {
            self.draining.set(true);
            self.interrupt();
        }
    }

    pub fn stopped(&self) -> bool {
        self.stopped.get()
    }

    /// Forced parking returns to the last durable step, not live partial state.
    pub fn parking(&self) -> bool {
        self.draining.get()
    }

    /// Wait for one operation until this run stops. A run has only one active wait.
    pub async fn race<T>(&self, future: impl Future<Output = T>) -> Option<T> {
        let mut future = pin!(future);
        let result = poll_fn(|cx| {
            if self.stopped() {
                return Poll::Ready(None);
            }
            self.waiter.replace(Some(cx.waker().clone()));
            match future.as_mut().poll(cx) {
                _ if self.stopped() => Poll::Ready(None),
                poll => poll.map(Some),
            }
        })
        .await;
        self.waiter.replace(None);
        result
    }
}

pub struct Ports<'a, P> {
    pub provider: &'a dyn Provider,
    pub tools: &'a dyn Tools,
    pub journal: &'a dyn Journal,
    pub events: &'a dyn Events,
    pub clock: &'a dyn Clock,
    pub policy: &'a P,
}

impl<P> std::fmt::Debug for Ports<'_, P> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Ports").finish_non_exhaustive()
    }
}

/// A handler starts this future after reserving the session slot. Its caller owns queue drain.
pub async fn run_turn<P: Policy>(
    ports: Ports<'_, P>,
    plan: TurnPlan,
    cancel: &Cancel,
) -> Result<RunResult, RunError> {
    let run = Run {
        session_id: plan.turn.session_id.clone(),
        turn_id: plan.turn.turn_id.clone(),
        run_id: plan.run_id.clone(),
    };
    let saved_steps = plan.steps.len() as u64;
    let repeat = crate::limits::RepeatGuard::new(plan.limits.repeated_failures, &plan.steps);
    let prior = plan
        .prior_steps
        .last()
        .and_then(|step| step["position"].as_u64());
    let steps: Steps = std::rc::Rc::new(std::cell::RefCell::new(StepViews::new(
        plan.turn.turn_id.clone(),
        &plan.prior_steps,
    )));
    ports.policy.steps(steps.clone());
    let mut driver = Driver {
        run,
        steps,
        ports,
        cancel,
        state: Reducer::new(
            plan.turn.turn_id.clone(),
            plan.steps
                .last()
                .map_or(0, |step| step.position)
                .max(prior.unwrap_or(0)),
        ),
        plan,
        repeat,
        repeat_stop: None,
        last_tool_request: None,
        prepared_cache: None,
        cut_replies: 0,
        broken_calls: BTreeMap::new(),
        saved_steps,
    };
    driver.start().await?;
    driver.ports.policy.started();
    let mut result = if !cancel.stopped()
        && let Some(local) = driver
            .ports
            .policy
            .local_turn(&driver.run, &driver.plan.turn)
            .await?
    {
        driver.saved_steps = local.iteration_count;
        RunResult::Terminal(local)
    } else {
        driver.prepare_media().await;
        driver.drive().await?
    };
    if let RunResult::Terminal(outcome) = &mut result {
        if cancel.draining.get() && outcome.status == Status::Cancelled {
            return driver.park(false).await;
        }
        driver.finish(outcome).await?;
    }
    Ok(result)
}

const CUT_CALL: &str = "This call was not run: the reply hit the output token limit, so its arguments can be cut. Send the call again in full. Split long code into smaller calls.";
const CUT_ANSWER: &str = "Your last reply hit the output token limit and was cut. The user did not get it as an answer. Send the whole answer again, shorter. If work remains, continue it in small steps.";

struct Driver<'a, P> {
    ports: Ports<'a, P>,
    run: Run,
    plan: TurnPlan,
    cancel: &'a Cancel,
    state: Reducer,
    steps: Steps,
    last_tool_request: Option<CallRequest>,
    prepared_cache: Option<Box<crate::cache::Checkpoint>>,
    /// Replies in a row that the output limit cut.
    cut_replies: u8,
    /// Calls of the reply whose arguments are not JSON, with the result for the model.
    broken_calls: BTreeMap<String, String>,
    saved_steps: u64,
    repeat: crate::limits::RepeatGuard,
    /// Set when a tool call failed too often with the same error.
    repeat_stop: Option<String>,
}

impl<P: Policy> Driver<'_, P> {
    async fn emit(&self, mut event: Event) -> Result<(), RunError> {
        if matches!(event.kind, "turn.progress" | "chunk.response-parse") {
            event.payload["created_at"] = json!(self.plan.turn.created_at);
            if let Some(position) = self.plan.turn.position {
                event.payload["position"] = json!(position);
            }
        }
        self.ports.events.emit(&self.run, event).await
    }
    /// Keep the step, then send its change.
    async fn step(&self, change: Option<Change>) -> Result<(), RunError> {
        let Some(change) = change else {
            return Ok(());
        };
        self.store_view(change.store).await?;
        self.ports.events.emit(&self.run, change.event).await
    }
    async fn store_view(&self, view: Option<Value>) -> Result<(), RunError> {
        match view {
            Some(view) => {
                self.ports
                    .journal
                    .write(&self.run, Record::View(Box::new(view)))
                    .await
            }
            None => Ok(()),
        }
    }
    /// Drop the partial reply of the open step before the request goes out again.
    async fn clear_step(&self) -> Result<(), RunError> {
        let change = self.steps.borrow_mut().clear();
        self.step(change).await
    }
    /// Drop the partial reply, then say that the provider layer asks again.
    async fn provider_retry(&mut self, retry: Retry) -> Result<(), RunError> {
        self.state.clear_partial();
        self.clear_step().await?;
        self.state_event(
            "turn.progress",
            json!({"progress":"provider-retry","reason":retry.reason,"model":retry.model,
                "attempt":retry.attempt,"max_retries":retry.max_retries,
                "delay_ms":retry.delay_ms,"error":{"type":"llm.routing/provider-retry",
                "message":bounded(&retry.message)}}),
        )
        .await
    }
    /// Close the open step as done, or as failed when it has an error.
    async fn close_step(&self, status: &str) -> Result<(), RunError> {
        let status = if status == "done" && self.has_step_error() {
            "failed"
        } else {
            status
        };
        let change = self
            .steps
            .borrow_mut()
            .close(status, self.ports.clock.wall_ms());
        self.step(change).await
    }
    fn has_step_error(&self) -> bool {
        self.steps
            .borrow()
            .current()
            .is_some_and(|step| step.get("error").is_some())
    }
    /// Give the open step the facts of the settled reply.
    fn describe(&self, step: &Step) {
        let mut steps = self.steps.borrow_mut();
        steps.set("thinking", step.thinking().map(Value::String));
        steps.set(
            "assistant_prose",
            step.assistant_prose.clone().map(Value::String),
        );
        steps.set(
            "presentation_content",
            step.presentation.clone().map(Value::Array),
        );
        let attachments: Vec<_> = step
            .forms
            .iter()
            .flat_map(|form| form.result.attachments.iter())
            .collect();
        steps.set(
            "attachments",
            (!attachments.is_empty()).then(|| json!(attachments)),
        );
        steps.set(
            "llm_model",
            step.assistant
                .origin
                .as_ref()
                .map(|route| json!(route.model)),
        );
    }
    async fn state_event(&self, kind: &'static str, payload: Value) -> Result<(), RunError> {
        self.emit(self.state.event(kind, payload)).await
    }
    /// The text of a tool result as the transcript and the model see it.
    async fn masked(&self, session: &str, text: Option<String>) -> Option<String> {
        match text {
            Some(text) if !text.is_empty() => Some(self.ports.policy.mask(session, &text).await),
            other => other,
        }
    }

    async fn start(&self) -> Result<(), RunError> {
        let turn = &self.plan.turn;
        // Clients paint `request`: the authored text, with each paste still folded.
        let shown = turn
            .presentation
            .display_request
            .as_ref()
            .unwrap_or(&turn.presentation.request);
        let mut payload = json!({"turn_id":turn.turn_id, "request":shown,
            "request_kind":turn.request_kind, "council":null, "display_request":turn.presentation.display_request,
            "started_at":turn.started_at.unwrap_or_else(||self.ports.clock.wall_ms())});
        if let Some(key) = &turn.presentation.idempotency_key {
            payload["idempotency_key"] = json!(key);
        }
        if self.plan.resumed {
            payload["resumed"] = json!(true);
        }
        if self.plan.was_queued {
            payload["is_queued"] = json!(true);
        }
        if !self.plan.attachment_descriptors.is_empty() {
            payload["attachments"] = json!(self.plan.attachment_descriptors);
        }
        self.emit(Event::new("turn.started", payload)).await?;
        self.ports
            .journal
            .write(&self.run, Record::Start(Box::new(turn.clone())))
            .await
    }

    async fn prepare_media(&mut self) {
        if self.plan.attachment_descriptors.is_empty() {
            return;
        }
        let media = self
            .cancel
            .race(self.ports.policy.media(
                &self.run,
                self.plan.selected_route.as_ref(),
                &self.plan.attachment_descriptors,
            ))
            .await;
        if let Some(media) = media
            && let Some(user) = Arc::make_mut(&mut self.plan.base)
                .messages
                .iter_mut()
                .rfind(|m| m.role == Role::User)
        {
            media.attach(user);
        }
    }

    async fn drive(&mut self) -> Result<RunResult, RunError> {
        loop {
            if self.cancel.stopped() {
                return Ok(RunResult::Terminal(self.state.cancel()));
            }
            let Some(halt) = self.cancel.race(self.ports.policy.goal_halt()).await else {
                return Ok(RunResult::Terminal(self.state.cancel()));
            };
            if let Some(halt) = halt {
                return Ok(RunResult::Terminal(self.state.stop(
                    halt.status,
                    halt.content,
                    halt.error,
                )));
            }
            if self.ports.policy.park_requested() {
                return self.park(true).await;
            }
            let claim = self.cancel.race(self.ports.policy.claim_iteration()).await;
            if claim.is_none() {
                return Ok(RunResult::Terminal(self.state.cancel()));
            }
            if claim == Some(false) {
                if let Some(reason) = self.ports.policy.child_stop_reason() {
                    return Ok(RunResult::Terminal(
                        self.state.child_stop(&reason, &self.run.session_id),
                    ));
                }
                return Ok(RunResult::Terminal(self.state.stop_with_latest(
                    Status::Failed,
                    "The turn reached its iteration limit.".into(),
                )));
            }
            let iteration = self.state.iteration() + 1;
            let Some(input) = self
                .cancel
                .race(self.ports.policy.input(&self.run, iteration))
                .await
            else {
                return Ok(RunResult::Terminal(self.state.cancel()));
            };
            let mut request = self.request(iteration, &input);
            let repeated = self
                .last_tool_request
                .take()
                .is_some_and(|prior| same_request(&prior, &request));
            let model = request
                .route
                .as_ref()
                .map_or(request.request.model.as_str(), |route| route.model.as_str());
            let event = match self.state.begin(repeated, model) {
                Ok(event) => event,
                Err(outcome) => return Ok(RunResult::Terminal(outcome)),
            };
            self.state
                .set_answer_id(self.ports.policy.answer_block_id());
            self.emit(event).await?;
            let user_input = self
                .ports
                .policy
                .delivered_input(&self.run, self.state.iteration());
            let change = self.steps.borrow_mut().open(
                self.state.iteration(),
                self.ports.clock.wall_ms(),
                user_input,
            );
            self.step(Some(change)).await?;
            let mut initial = None;
            let result = self.ask(&mut request, &mut initial).await?;
            let (reply, elapsed_ms, sent) = match result {
                Asked::Cancelled => return Ok(RunResult::Terminal(self.state.cancel())),
                Asked::Failed(failure) => {
                    return self
                        .provider_failure(request, input, *failure)
                        .await
                        .map(RunResult::Terminal);
                }
                Asked::Reply(reply, elapsed_ms, sent) => (reply, elapsed_ms, sent),
            };
            let event = self.state.received();
            self.emit(event).await?;
            self.wait_calls(&reply);
            // After a stop, `apply` still keeps the reply, its calls and its usage.
            let _: Option<()> = self
                .cancel
                .race(self.ports.policy.accepted_reply(&sent, &reply))
                .await;
            // Signed blocks bind the exact prefix, including a pressure reminder.
            let mut input = input;
            if reply
                .route
                .as_ref()
                .or(request.route.as_ref())
                .is_some_and(|route| {
                    vis_llm_providers::codec::messages::preserves_thinking(
                        &route.provider,
                        &route.model,
                    )
                })
            {
                let messages = &sent.request.messages;
                let start = messages
                    .iter()
                    .rposition(|message| message.role != Role::User)
                    .map_or(0, |i| i + 1);
                input.extend(
                    messages[start..]
                        .iter()
                        .filter(|message| message.parts.kind() == Some(MessageKind::PressureHint))
                        .cloned(),
                );
            }
            match self.apply(&request, input, *reply, elapsed_ms).await? {
                Settled::Continue => {
                    if self
                        .plan
                        .steps
                        .last()
                        .is_some_and(|step| !step.forms.is_empty())
                    {
                        self.last_tool_request = Some(initial.unwrap_or(request));
                    }
                }
                Settled::Stop(outcome) => return Ok(RunResult::Terminal(outcome)),
            }
        }
    }

    async fn parse_observation(&self, calls: &[Invocation], start: u64) -> Result<(), RunError> {
        let count = calls.len();
        let size: usize = calls
            .iter()
            .map(|call| call.source.encode_utf16().count())
            .sum();
        let iteration = self.state.iteration();
        let duration = self.ports.clock.wall_ms().saturating_sub(start);
        let detail = format!(
            r#"{{"status":"done","iteration":{iteration},"duration_ms":{duration},"code_length":{size},"forms":{count},"code_observation":{{"form_count":0}}}}"#
        );
        self.state_event("chunk.response-parse", json!({"detail":detail}))
            .await
    }

    fn request(&self, iteration: u64, input: &[Message]) -> CallRequest {
        let mut request = self.plan.base.as_ref().clone();
        request.stream = true;
        if request.cache_key.is_none() {
            request.cache_key =
                crate::cache::root_key(self.plan.root.as_deref(), self.plan.leader_id.as_deref());
        }
        let (ledger, mut shown) = self.ports.policy.folds();
        let current = request.messages.len();
        let spans = finish_replay(
            &mut request.messages,
            &mut shown,
            &self.plan.steps,
            self.plan.turn.position.unwrap_or(1),
            self.plan.selected_route.as_ref(),
            &ledger.visibility(),
        );
        request.messages.extend_from_slice(input);
        let mut call = CallRequest {
            run: self.run.clone(),
            iteration,
            route: self.plan.selected_route.clone(),
            attempt: 0,
            request: request.into(),
            reasoning_default: self.plan.turn.input.reasoning_default.clone(),
            standing_context: self.plan.standing_context.clone(),
            extra_body: self.plan.turn.input.extra_body.clone(),
            turn_features: self.plan.turn.input.turn_features.clone(),
            cache: None,
            history: None,
        };
        self.ports.policy.replay_spans(&call, spans);
        // The fold estimate needs original literals when a later gist replaces an earlier one.
        if !ledger.is_empty() {
            crate::transcript::project_mixed_folds(
                &mut call.request_mut().messages[current..],
                &ledger.visibility(),
                &shown,
            );
        }
        self.ports.policy.project(&mut call);
        if !self.plan.attachment_descriptors.is_empty() {
            call.history = None;
        }
        if let Some((cap, (size, units))) = self
            .ports
            .policy
            .operating_budget(&call)
            .zip(self.ports.policy.budget_size(&call))
            && cap > 0
            && size >= cap
            && let Some(messages) = crate::context::smallest_projection(units, cap, size, |n| {
                self.ports
                    .policy
                    .budget_projection(&call, n)
                    .filter(|(count, _)| *count <= cap)
                    .map_or((u64::MAX, None), |(tokens, messages)| {
                        (tokens, Some(messages))
                    })
            })
            .flatten()
        {
            call.request_mut().messages = messages;
            call.cache = None;
            call.history = None;
        }
        if let Some(ttl) = self.plan.cache_ttl {
            mark_cache(
                &mut call.request_mut().messages,
                ttl,
                self.plan.standing_context.as_deref(),
            );
        }
        call
    }

    fn overflow(
        &self,
        request: &CallRequest,
        failure: &Failure,
        attempt: usize,
    ) -> Option<Overflow> {
        let (size, units) = self.ports.policy.overflow_size(request)?;
        let measured = failure
            .recovery
            .reported_input
            .zip(failure.recovery.reported_limit);
        let target = crate::context::rescue_target(attempt, size, measured)?;
        let (n, messages) = crate::context::smallest_projection(units, target, size, |n| {
            self.ports
                .policy
                .overflow_projection(request, n)
                // Without a measured limit the target is only a guess.
                .filter(|(count, _)| measured.is_none() || *count <= target)
                .map_or((u64::MAX, None), |(tokens, messages)| {
                    (tokens, Some((n, messages)))
                })
        })??;
        Some(Overflow {
            messages,
            removed: settled_pairs(&request.request.messages)
                .take(n)
                .map(|(span, _)| span)
                .collect(),
            limit: if measured.is_some() {
                target
            } else {
                size.saturating_sub(1)
            },
            committed: false,
        })
    }

    async fn ask(
        &mut self,
        request: &mut CallRequest,
        initial: &mut Option<CallRequest>,
    ) -> Result<Asked, RunError> {
        let started_at = self.ports.clock.wall_ms();
        let Some(compacted) = self
            .cancel
            .race(
                self.ports
                    .policy
                    .compact_before_send(self.ports.provider, request),
            )
            .await
        else {
            return Ok(Asked::Cancelled);
        };
        compacted?;
        let mut overflow_attempt = 0;
        let mut transient_overflow = false;
        loop {
            self.prepared_cache = None;
            self.ports.policy.before_send(request);
            let Some(attempt) = self
                .cancel
                .race(async {
                    let wire = self.ports.policy.provider_request(request.clone()).await?;
                    // Keep the exact prepared request for the receipt and the accepted reply.
                    let sent = wire.clone();
                    Ok((sent, self.ports.provider.request(wire).await))
                })
                .await
            else {
                return Ok(Asked::Cancelled);
            };
            let (sent, mut response) = attempt?;
            if let Ok(stream) = &mut response
                && let Some(observer) = self.ports.policy.input_observer(&sent.run)
            {
                stream.as_mut().observe_input(observer);
            }
            let failure =
                match response {
                    Err(error) => Failure::from_stream(error, self.ports.clock.wall_ms()),
                    Ok(mut stream) => loop {
                        let Some(frame) = self
                            .cancel
                            .race(poll_fn(|cx| stream.as_mut().poll_frame(cx)))
                            .await
                        else {
                            return Ok(Asked::Cancelled);
                        };
                        match frame {
                            Some(ProviderFrame::Cache(checkpoint)) => {
                                self.prepared_cache = Some(checkpoint);
                            }
                            Some(ProviderFrame::Reply(reply)) => {
                                self.ports.policy.confirmed(
                                    sent.iteration,
                                    sent.attempt,
                                    &sent.request,
                                );
                                let elapsed = self.ports.clock.wall_ms().saturating_sub(started_at);
                                return Ok(Asked::Reply(reply, elapsed, Box::new(sent)));
                            }
                            Some(
                                ProviderFrame::Failure(error)
                                | ProviderFrame::Event(StreamEvent::Error { failure: error }),
                            ) => break Failure::from_stream(error, self.ports.clock.wall_ms()),
                            Some(ProviderFrame::Classified(error)) => break *error,
                            Some(ProviderFrame::Retry(retry)) => {
                                self.provider_retry(*retry).await?;
                            }
                            Some(ProviderFrame::Event(event)) => {
                                let streamed = self
                                    .state
                                    .stream(event, self.ports.policy.expose_reply_prose());
                                let change = match streamed {
                                    Some(Streamed::Text(field, text)) => {
                                        self.steps.borrow_mut().append(field, &text)
                                    }
                                    Some(Streamed::Preview) => {
                                        self.steps.borrow_mut().block(0, json!({}), false)
                                    }
                                    None => None,
                                };
                                self.step(change).await?;
                            }
                            None => {
                                break Failure::from_stream(StreamFailure {
                                code: Some("stream_truncated".into()),
                                message: "The provider stream ended before the reply was complete."
                                    .into(),
                                status: None,
                                reached_output: false,
                            }, self.ports.clock.wall_ms());
                            }
                        }
                    },
                };
            if transient_overflow
                || failure.classification.category != Category::ContextLengthExceeded
            {
                return Ok(Asked::Failed(Box::new(failure)));
            }
            let repaired = self.overflow(request, &failure, overflow_attempt);
            let Some(mut retry) = repaired else {
                return Ok(Asked::Failed(Box::new(failure)));
            };
            let Some(compacted) = self
                .cancel
                .race(
                    self.ports
                        .policy
                        .compact_overflow(self.ports.provider, request, &mut retry),
                )
                .await
            else {
                return Ok(Asked::Cancelled);
            };
            compacted?;
            transient_overflow = !retry.committed;
            initial.get_or_insert_with(|| request.clone());
            request.request_mut().messages = retry.messages;
            request.cache = None;
            request.history = None;
            if let Some(ttl) = self.plan.cache_ttl {
                mark_cache(
                    &mut request.request_mut().messages,
                    ttl,
                    self.plan.standing_context.as_deref(),
                );
            }
            overflow_attempt += 1;
            request.attempt += 1;
            self.state.clear_partial();
            self.clear_step().await?;
        }
    }

    async fn provider_failure(
        &mut self,
        request: CallRequest,
        input: Vec<Message>,
        failure: Failure,
    ) -> Result<Outcome, RunError> {
        let error = failure.stream.message.clone();
        let mut step = Step {
            position: request.iteration,
            turn_position: self.plan.turn.position,
            result_delta: None,
            duration_ms: None,
            model_duration_ms: None,
            no_output_text: self.plan.no_output_text.clone(),
            assistant: Message::new(Role::Assistant, Vec::new()),
            generated_images: Vec::new(),
            assistant_prose: None,
            forms: Vec::new(),
            usage: failure.recovery.usage.clone(),
            selected_route: failure.recovery.served.clone().or(request.route),
            model_fallback: failure.recovery.fallback.clone(),
            routing_trace: Vec::new(),
            account: None,
            input,
            follow_up: Vec::new(),
            answer: None,
            presentation: None,
            error: Some(error.clone()),
        };
        // Failed input is not a receipt. Rebuild the boundary on the next attempt.
        step.clear_context_input();
        let kind = if failure.stream.code.as_deref() == Some("reauthentication_required") {
            "provider/reauthentication-required"
        } else {
            "provider/failure"
        };
        self.steps.borrow_mut().set(
            "error",
            Some(json!({"type":kind,"message":bounded(&error),
                "data":failure.details()})),
        );
        self.persist_step(&step).await?;
        let id = format!("{}:error", self.run.turn_id);
        let block = failure.card(&id, step.selected_route.as_ref(), &error);
        Ok(self.state.stop(Status::Failed, vec![block], Some(error)))
    }

    async fn apply(
        &mut self,
        request: &CallRequest,
        input: Vec<Message>,
        mut reply: FinalResponse,
        elapsed_ms: u64,
    ) -> Result<Settled, RunError> {
        let parse_start = self.ports.clock.wall_ms();
        normalize_calls(&mut reply.parts);
        let mut assistant = Message {
            role: Role::Assistant,
            parts: reply.parts.clone().into(),
            origin: reply.route.clone().or_else(|| request.route.clone()),
            finish: reply.finish.clone(),
        };
        let calls = self.invocations(&assistant);
        assistant.parts.mark_kind(if calls.is_empty() {
            MessageKind::AssistantResponse
        } else {
            MessageKind::ToolCall
        });
        self.parse_observation(&calls, parse_start).await?;
        let mut step = Step {
            position: request.iteration,
            turn_position: self.plan.turn.position,
            result_delta: None,
            duration_ms: None,
            model_duration_ms: Some(elapsed_ms),
            no_output_text: self.plan.no_output_text.clone(),
            assistant,
            generated_images: if self.ports.journal.stores_generated_images() {
                core::mem::take(&mut reply.generated_images)
            } else {
                Vec::new()
            },
            assistant_prose: None,
            forms: Vec::new(),
            usage: reply.usage.clone(),
            selected_route: reply
                .continuation
                .routing_trace
                .first()
                .and_then(|event| {
                    Some(Route {
                        provider: event["from-provider"].as_str()?.into(),
                        model: event["from-model"].as_str()?.into(),
                    })
                })
                .or_else(|| request.route.clone())
                .or_else(|| {
                    Some(Route {
                        provider: reply.route.as_ref()?.provider.clone(),
                        model: reply.continuation.model_fallback.as_ref()?.from.clone(),
                    })
                }),
            model_fallback: reply.continuation.model_fallback.take(),
            routing_trace: core::mem::take(&mut reply.continuation.routing_trace),
            account: reply.continuation.account.take(),
            input,
            follow_up: Vec::new(),
            answer: None,
            presentation: None,
            error: None,
        };
        if reply.finish == Some(FinishReason::MaxTokens) {
            return self.cut_reply(step, calls).await;
        }
        self.cut_replies = 0;
        self.broken_calls = core::mem::take(&mut reply.continuation.broken_calls);
        let presentation = if calls.is_empty() && reply.finish == Some(FinishReason::Stop) {
            let Some(content) = self
                .cancel
                .race(self.ports.policy.presentation(&reply))
                .await
            else {
                return self.stopped_step(step).await;
            };
            content.or_else(|| {
                (!step.generated_images.is_empty() && answer_text(&step.assistant).is_none())
                    .then(|| self.state.prose_content("Image attached.".into()))
            })
        } else {
            None
        };
        step.presentation.clone_from(&presentation);
        let candidate = self
            .state
            .plan_answer(&step.assistant, presentation.clone());
        let gate = if let Some(answer) = &candidate {
            let Some(gate) = self
                .cancel
                .race(self.ports.policy.answer_gate(answer))
                .await
            else {
                return self.stopped_step(step).await;
            };
            gate
        } else {
            AnswerGate::Accept
        };
        let gate =
            if gate == AnswerGate::Accept && candidate.is_some() && self.ports.policy.active_goal()
            {
                AnswerGate::Continue {
                    input: vec![
                        text_message(Role::User, crate::prompt_text::goal_continuation())
                            .with_kind(MessageKind::RuntimeNotice),
                    ],
                    is_progress: true,
                }
            } else {
                gate
            };
        let show_prose = !calls.is_empty()
            || matches!(
                gate,
                AnswerGate::Continue {
                    is_progress: true,
                    ..
                }
            );
        if show_prose && self.ports.policy.expose_reply_prose() {
            step.assistant_prose = progress_prose(
                &step.assistant,
                calls.iter().map(|call| call.source.clone()),
            );
        }
        if let Some(text) = &step.assistant_prose {
            let change = self.steps.borrow_mut().replace("assistant_prose", text);
            self.step(change).await?;
        }
        let start = self.ports.clock.wall_ms();
        let executed = self
            .execute(calls, &request.request.tools, &mut step)
            .await?;
        step.duration_ms = Some(self.ports.clock.wall_ms().saturating_sub(start));
        if !executed {
            return self.stopped_step(step).await;
        }
        let result = if let Some(reason) = self.repeat_stop.take() {
            Settled::Stop(self.state.fail(reason))
        } else if candidate.is_none() && step.forms.is_empty() && self.state.empty_limit_next() {
            match self.cancel.race(self.ports.policy.goal_halt()).await {
                None => Settled::Stop(self.state.cancel()),
                Some(Some(halt)) => {
                    step.answer = Some(halt.content.clone());
                    Settled::Stop(self.state.stop(halt.status, halt.content, halt.error))
                }
                Some(None) => {
                    self.state
                        .settle(&mut step, candidate, gate, self.ports.policy.active_goal())
                }
            }
        } else {
            self.state
                .settle(&mut step, candidate, gate, self.ports.policy.active_goal())
        };
        self.describe(&step);
        self.persist_step(&step).await?;
        // A step that ends the turn stays open: `finish` closes it with the outcome.
        if matches!(result, Settled::Continue) {
            self.close_step("done").await?;
        }
        step.generated_images.clear();
        self.plan.steps.push(step);
        Ok(result)
    }

    /// The output limit cut this reply. Its calls can have cut arguments, so none of them runs,
    /// and its text is not an answer. The model gets the reason and the turn goes on. It ends
    /// when the model cannot get out of the limit: a second cut answer or a third cut reply in
    /// a row.
    async fn cut_reply(
        &mut self,
        mut step: Step,
        calls: Vec<Invocation>,
    ) -> Result<Settled, RunError> {
        self.cut_replies += 1;
        let is_last = self.cut_replies >= if calls.is_empty() { 2 } else { 3 };
        let error = "The reply hit the output token limit and was cut.";
        if self.ports.policy.expose_reply_prose() {
            step.assistant_prose = progress_prose(
                &step.assistant,
                calls.iter().map(|call| call.source.clone()),
            );
        }
        step.error = Some(error.into());
        self.describe(&step);
        self.steps.borrow_mut().set(
            "error",
            Some(json!({"type":"provider/failure","message":error})),
        );
        if calls.is_empty() {
            // Cut thinking has no signature: a replay would send all of it as text.
            step.assistant
                .parts
                .retain(|part| !matches!(part.content, Content::Thinking { .. }));
            step.follow_up
                .push(text_message(Role::User, CUT_ANSWER).with_kind(MessageKind::RuntimeNotice));
        }
        let finished_at = self.ports.clock.wall_ms();
        step.forms.extend(calls.into_iter().map(|call| Form {
            call: call.call,
            code: call.source,
            display_language: self.plan.display_language.clone(),
            started_at: None,
            finished_at,
            result: ToolResult {
                error: Some(CUT_CALL.into()),
                ..ToolResult::default()
            },
        }));
        self.persist_step(&step).await?;
        step.generated_images.clear();
        self.plan.steps.push(step);
        if is_last {
            let message = format!(
                "{error} It happened {} times in a row, so the turn stopped. No cut tool call ran. \
                 Ask for a smaller task, or use a model with a larger output limit.",
                self.cut_replies
            );
            let block = json!({"id":format!("{}:error", self.run.turn_id),"type":"error",
                "code":"output_budget_exhausted","retryable":false,"message":message});
            return Ok(Settled::Stop(self.state.stop(
                Status::Failed,
                vec![block],
                Some(message),
            )));
        }
        self.state.recover_iteration();
        self.close_step("failed").await?;
        Ok(Settled::Continue)
    }

    /// Show every call of a complete reply when the step closes, also one that never ran.
    fn wait_calls(&self, reply: &FinalResponse) {
        let calls = reply.parts.iter().filter_map(|part| match &part.content {
            Content::ToolCall(call) => Some(call),
            _ => None,
        });
        let language = self.plan.display_language.as_deref();
        self.steps
            .borrow_mut()
            .wait(calls.enumerate().map(|(index, call)| {
                let mut input = call.input.clone();
                if input.is_object() {
                    crate::transcript::normalize_value(&mut input);
                }
                let source = input.get(&self.plan.source_key).and_then(Value::as_str);
                (
                    index,
                    form_payload(&call.id, source.unwrap_or_default(), language),
                )
            }));
    }

    fn invocations(&self, assistant: &Message) -> Vec<Invocation> {
        assistant
            .parts
            .iter()
            .filter_map(|part| match &part.content {
                Content::ToolCall(call) => Some(call),
                _ => None,
            })
            .enumerate()
            .map(|(index, call)| Invocation {
                run: self.run.clone(),
                iteration: self.state.iteration(),
                index,
                call: call.clone(),
                provider: assistant
                    .origin
                    .as_ref()
                    .map(|route| route.provider.clone()),
                source: call
                    .input
                    .get(&self.plan.source_key)
                    .and_then(Value::as_str)
                    .unwrap_or_default()
                    .into(),
            })
            .collect()
    }

    /// Keep a complete reply that a stop cut, with its usage.
    async fn stopped_step(&mut self, mut step: Step) -> Result<Settled, RunError> {
        if step.forms.is_empty() {
            step.presentation = None;
            if self.cancel.parking() {
                // The resumed turn asks for this answer again.
                step.assistant.parts.clear();
            } else if self.ports.policy.expose_reply_prose() {
                step.assistant_prose = progress_prose(&step.assistant, std::iter::empty());
            }
        }
        self.describe(&step);
        self.persist_step(&step).await?;
        step.generated_images.clear();
        self.plan.steps.push(step);
        Ok(Settled::Stop(self.state.cancel()))
    }

    /// Run the calls. Each call gets a form: the model must know which call the stop cut
    /// and which calls never started. Return false when the user or the host stopped the turn.
    async fn execute(
        &mut self,
        calls: Vec<Invocation>,
        tools: &[vis_llm_providers::canonical::ToolDefinition],
        step: &mut Step,
    ) -> Result<bool, RunError> {
        let all: Vec<_> = calls
            .iter()
            .map(|call| (call.call.clone(), call.source.clone()))
            .collect();
        let mut cut = None;
        let executed = self.run_calls(calls, tools, step, &mut cut).await?;
        let finished_at = self.ports.clock.wall_ms();
        for (call, code) in all.into_iter().skip(step.forms.len()) {
            let (started_at, stdout, unfinished) = match cut.take() {
                Some((at, stdout)) => (Some(at), stdout, Unfinished::Interrupted),
                None => (None, None, Unfinished::NotRun),
            };
            let mut result = ToolResult {
                stdout,
                unfinished: Some(unfinished),
                ..ToolResult::default()
            };
            self.settle_text(&mut result).await;
            step.forms.push(Form {
                call,
                code,
                display_language: self.plan.display_language.clone(),
                started_at,
                finished_at,
                result,
            });
        }
        Ok(executed)
    }

    /// Mask the texts of a result and keep the excerpt of a long output.
    async fn settle_text(&self, result: &mut ToolResult) {
        // A value the tool printed reaches neither the transcript nor the model.
        let session = &self.run.session_id;
        result.stdout = self.masked(session, result.stdout.take()).await;
        result.error = self.masked(session, result.error.take()).await;
        result.model_text = self.masked(session, result.model_text.take()).await;
        if result.model_text.is_none()
            && result
                .stdout
                .as_ref()
                .is_some_and(|raw| raw.len() > crate::stdout::TOKENS)
        {
            // Keep the token-priced excerpt; plain replay prices stdout in bytes.
            let text =
                result.replay_stdout(|text| Some(crate::request_health::estimate_text(text)));
            if text != result.replay_text() {
                result.model_text = Some(text);
            }
        }
    }

    /// `cut` gets the start and the output so far of the call that a stop interrupted.
    async fn run_calls(
        &mut self,
        calls: Vec<Invocation>,
        tools: &[vis_llm_providers::canonical::ToolDefinition],
        step: &mut Step,
        cut: &mut Option<(u64, Option<String>)>,
    ) -> Result<bool, RunError> {
        let admitted = |call: &Invocation| {
            if let Some(error) = self.broken_calls.get(&call.call.id) {
                return Some(error.clone());
            }
            if tools.iter().any(|d| d.name == call.call.name) {
                return if crate::queue::blank(&call.source) {
                    Some(format!("{} requires non-blank code.", call.call.name))
                } else {
                    self.ports.tools.preflight(call)
                };
            }
            Some(tools.first().map_or_else(
                || "No tools are enabled for this request.".into(),
                |d| format!("Use the session tool {}.", d.name),
            ))
        };
        let calls: Vec<_> = calls
            .into_iter()
            .map(|call| {
                let err = admitted(&call);
                (call, err)
            })
            .collect();
        let failed_preflight = calls.iter().any(|(_, err)| err.is_some());
        for (call, error) in calls {
            if self.cancel.stopped() {
                return Ok(false);
            }
            let language = self.plan.display_language.as_deref();
            let index = call.index;
            let source = call.source.clone();
            let identity = call.call.clone();
            let mut started_at = None;
            let mut result = if let Some(error) = error {
                ToolResult {
                    error: Some(error),
                    ..ToolResult::default()
                }
            } else {
                let formatted = if failed_preflight {
                    None
                } else {
                    let Some(display) = self
                        .cancel
                        .race(self.ports.tools.display_source(&call))
                        .await
                    else {
                        return Ok(false);
                    };
                    display.filter(|code| !crate::queue::blank(code) && *code != source)
                };
                let started = self.ports.clock.wall_ms();
                started_at = Some(started);
                // After a gateway crash only this block tells that the call ran.
                let mut block = form_payload(&identity.id, &source, language);
                block["started_at"] = json!(started_at);
                if let Some(code) = &formatted {
                    block["display_code"] = json!(code);
                }
                block["scope"] = json!(self.scope(index));
                if let Some(route) = &step.assistant.origin {
                    block["llm_model"] = json!(route.model);
                }
                let change = self.steps.borrow_mut().block(index, block, true);
                self.step(change).await?;
                let mut progress = json!({"progress":"running-block"});
                if let Some(language) = language.filter(|value| !crate::queue::blank(value)) {
                    progress["display_language"] = json!(language);
                }
                self.state_event("turn.progress", progress).await?;
                let iteration = call.iteration;
                let result = self.ports.tools.run_cancellable(call, self.cancel).await;
                let Some(result) = result.filter(|result| {
                    let is_cut = result.unfinished.is_some();
                    if is_cut {
                        *cut = Some((started, result.stdout.clone()));
                    }
                    !is_cut
                }) else {
                    cut.get_or_insert((started, None));
                    if !self.cancel.draining.get()
                        && let Some(activity) = self
                            .ports
                            .tools
                            .cancelled_activity(&self.run, iteration, index)
                    {
                        let change = self.steps.borrow_mut().activity(iteration, index, activity);
                        self.step(change).await?;
                    }
                    return Ok(false);
                };
                let mut result = result;
                if !result.fatal && result.display_code.is_none() {
                    result.display_code = formatted;
                }
                result
            };
            self.settle_text(&mut result).await;
            let fatal = result.fatal;
            let mut form = Form {
                call: identity,
                code: source,
                display_language: language.map(str::to_owned),
                started_at,
                finished_at: self.ports.clock.wall_ms(),
                result,
            };
            let stop = match self.repeat.observe(&form) {
                crate::limits::Verdict::Keep => false,
                crate::limits::Verdict::Repeat(text) => {
                    form.result.model_text = Some(text);
                    false
                }
                crate::limits::Verdict::Stop { result, reason } => {
                    form.result.model_text = Some(result);
                    self.repeat_stop = Some(reason);
                    true
                }
            };
            let block = form_block(
                &form,
                Some(self.scope(index)),
                step.assistant
                    .origin
                    .as_ref()
                    .map(|route| route.model.as_str()),
            );
            let change = self.steps.borrow_mut().block(index, block, true);
            self.step(change).await?;
            step.forms.push(form);
            if fatal || stop {
                break;
            }
        }
        // A tool can return a settled result while honouring a late cancel.
        Ok(!self.cancel.stopped())
    }

    fn scope(&self, index: usize) -> String {
        let turn = self.plan.turn.position.unwrap_or(1);
        format!("t{turn}/i{}/f{}", self.state.iteration(), index + 1)
    }

    async fn park(&self, clean: bool) -> Result<RunResult, RunError> {
        let iterations = self.plan.steps.last().map_or(0, |step| step.position);
        self.close_step("interrupted").await?;
        self.ports
            .journal
            .write(&self.run, Record::Park { iterations, clean })
            .await?;
        Ok(RunResult::Parked { iterations, clean })
    }

    async fn persist_step(&mut self, step: &Step) -> Result<(), RunError> {
        self.ports
            .journal
            .write(&self.run, Record::Step(Box::new(step.clone())))
            .await?;
        self.saved_steps += 1;
        self.ports.policy.iteration_settled(&self.run).await;
        Ok(())
    }

    async fn finish(&mut self, outcome: &mut Outcome) -> Result<(), RunError> {
        outcome.iteration_count = self.saved_steps;
        // The closed step is stored before the end of the turn, and sent after it.
        let status = match outcome.status {
            Status::Cancelled => "cancelled",
            Status::Interrupted => "interrupted",
            _ if self.has_step_error() => "failed",
            _ => "done",
        };
        let change = self
            .steps
            .borrow_mut()
            .close(status, self.ports.clock.wall_ms());
        self.store_view(change.as_ref().and_then(|change| change.store.clone()))
            .await?;
        self.ports
            .journal
            .write(
                &self.run,
                Record::End {
                    outcome: outcome.clone(),
                    completed_at: self.ports.clock.wall_ms(),
                },
            )
            .await?;
        if outcome.status == Status::Completed
            && let Some(cache) = &self.prepared_cache
        {
            self.ports.policy.finished_cache(cache).await;
        }
        // The live answer and the saved transcript render plain Markdown independently.
        if self.state.is_generated_prose(&outcome.content)
            && let Some(id) = self.ports.policy.answer_block_id()
            && let Some(block) = outcome.content.first_mut().and_then(Value::as_object_mut)
        {
            block.insert("id".into(), json!(id));
        }
        self.ports
            .policy
            .finished_goal(&self.run, outcome.status)
            .await;
        if let Some(change) = change {
            self.ports.events.emit(&self.run, change.event).await?;
        }
        let kind = match outcome.status {
            Status::Failed => "turn.failed",
            Status::Cancelled => "turn.cancelled",
            Status::Interrupted => "turn.interrupted",
            _ => "turn.completed",
        };
        let turn = &self.plan.turn;
        let mut payload = json!({"turn_id":self.run.turn_id,"status":outcome.status,"request_kind":turn.request_kind,"created_at":turn.created_at,"subagent":false});
        if outcome.status != Status::Cancelled || !outcome.content.is_empty() {
            payload["content"] = json!(outcome.content);
        }
        if let Some(position) = turn.position {
            payload["position"] = json!(position);
        }
        payload["steps"] = json!(self.steps.borrow().revisions());
        if let Some(key) = &turn.presentation.idempotency_key {
            payload["idempotency_key"] = json!(key);
        }
        if let Some(error) = &outcome.error {
            payload["error"] = json!(bounded(error));
        }
        self.emit(Event::new(kind, payload)).await?;
        if let Some(utilization) = self.ports.policy.utilization() {
            self.emit(Event::new(
                "context.updated",
                json!({"utilization":utilization}),
            ))
            .await?;
        }
        Ok(())
    }
}

#[derive(Debug)]
enum Asked {
    /// The reply and the exact prepared request that produced it.
    Reply(Box<FinalResponse>, u64, Box<CallRequest>),
    Failed(Box<Failure>),
    Cancelled,
}

fn same_request(prior: &CallRequest, current: &CallRequest) -> bool {
    // Tool results normally add messages. Compare the full keys only if they cannot prove progress.
    prior.request.messages.len() == current.request.messages.len()
        && request_key(prior) == request_key(current)
}

fn request_key(call: &CallRequest) -> String {
    let mut request = call.request.as_ref().clone();
    for part in request.messages.iter_mut().flat_map(|m| &mut m.parts) {
        part.cache = None;
    }
    #[expect(
        clippy::expect_used,
        reason = "the request has only string map keys, so it always serializes"
    )]
    let bytes = serde_json::to_vec(&json!([
        request,
        call.route,
        call.extra_body,
        call.turn_features
    ]))
    .expect("canonical request is JSON");
    sha256_hex(&bytes)
}
