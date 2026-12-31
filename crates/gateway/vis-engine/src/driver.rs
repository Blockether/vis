//! Local async driver. The host supplies the provider, tools, clock and stores.

use crate::{
    cache::fingerprint,
    fold::FoldSnapshot,
    media::Media,
    prompt::mark_cache,
    provider_failure::Failure,
    queue::Turn,
    reducer::{AnswerGate, Outcome, Reducer, Settled, Streamed, bounded, error_block},
    step_view::{Change, StepViews, Steps, form_block},
    transcript::{
        Form, Step, ToolResult, answer_text, call_input, finish_replay, normalize_calls,
        progress_prose, replay_current, text_message,
    },
};
use serde_json::Value;
use std::{
    collections::BTreeMap,
    future::{Future, poll_fn},
    pin::{Pin, pin},
    sync::{
        Arc, LazyLock,
        atomic::{AtomicBool, Ordering},
    },
    task::{Context, Poll, Waker},
};
use vis_codec::lock::Lock;
use vis_contract::{
    activity::Projection,
    calls::Unfinished,
    content::Block,
    event::{
        Payload, StepTextField, TurnEnded, TurnFile, TurnProgress, TurnProgressError, TurnStarted,
    },
    failure::Category,
    ids::{BlockId, StepId},
    nullable::Nullable,
    steps::{
        FaultDetail, IterationAttachment, StepBlock, StepError, StepRecord, StepStatus,
        StepUserInput,
    },
    turns::{TurnFeatures, TurnSettledStatus as Status},
};
use vis_llm_providers::{
    canonical::{
        CacheTtl, CanonicalRequest, Content, FailureCode, FinalResponse, FinishReason, Message,
        MessageKind, Role, Route, StreamEvent, StreamFailure, ToolCall,
    },
    ports::BoxFuture,
};

pub trait Clock: Send + Sync {
    fn wall_ms(&self) -> u64;
}

pub trait Provider: Send + Sync {
    /// A dropped request or stream must stop work. Terminate with one Reply or Failure.
    fn request(
        &self,
        request: CallRequest,
    ) -> BoxFuture<'_, Result<Pin<Box<dyn ProviderStream>>, StreamFailure>>;
}

/// One decoder per provider attempt.
pub type SpeechStream = Box<dyn FnMut(&str) -> Vec<vis_contract::event::SpeechCommitted> + Send>;

/// Prepared input for a pending fold. May change on rerouting or repair.
pub type InputObserver = Arc<dyn Fn(u64) -> BoxFuture<'static, ()> + Send + Sync>;

pub trait ProviderStream: Send {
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
    pub reasoning_default: Option<String>,
    pub standing_context: Option<String>,
    pub extra_body: Option<serde_json::Map<String, Value>>,
    pub turn_features: Option<TurnFeatures>,
    /// `None` for a call that no later request continues.
    pub cache: Option<crate::cache::Prefix>,
    pub history: Option<SettledHistory>,
}

impl CallRequest {
    /// What the turn asks of its calls.
    pub fn features(&self) -> &TurnFeatures {
        static NONE: LazyLock<TurnFeatures> = LazyLock::new(TurnFeatures::default);
        self.turn_features.as_ref().unwrap_or(&NONE)
    }

    /// Withhold unsafe tool output. Mask secrets before this.
    pub async fn inspect(
        &mut self,
        turns: &dyn vis_gateway_core::turns::Turns,
        sid: &str,
        sampling: bool,
    ) -> Result<(), StreamFailure> {
        let mut request = Arc::clone(&self.request);
        vis_injection_guard::inspect_request(turns, sid, &mut request, sampling).await?;
        if !Arc::ptr_eq(&request, &self.request) {
            self.replace_request(request);
        }
        Ok(())
    }

    /// Send another request. The encoded history of the old one does not fit it, even when
    /// a retry shares the old request.
    pub fn replace_request(&mut self, request: Arc<CanonicalRequest>) {
        self.request = request;
        self.history = None;
    }

    /// Update an unsent request, keeping any previously sent snapshot intact.
    pub fn request_mut(&mut self) -> &mut CanonicalRequest {
        Arc::make_mut(&mut self.request)
    }
}

pub trait Tools: Send + Sync {
    /// Return a preflight error without entering the tool. A missing error allows the call.
    fn preflight(&self, _call: &Invocation) -> Option<String> {
        None
    }
    /// Read and release the final Activity projection after a cancelled form stops.
    fn cancelled_activity(&self, _run: &Run, _iteration: u64, _index: u64) -> Option<Projection> {
        None
    }
    /// Format the display copy before the block runs. Do not execute the form.
    fn display_source(&self, _call: &Invocation) -> BoxFuture<'_, Option<String>> {
        Box::pin(async { None })
    }
    /// On drop, stop work and revoke any authority to publish later results.
    fn run(&self, call: Invocation) -> BoxFuture<'_, ToolResult>;

    /// Stop this form before returning `None`. Tools that can unwind in place
    /// may wait for bounded cleanup. Return `Some` if the form had already settled, or
    /// with `unfinished` and the output so far if the stop interrupted it.
    fn run_cancellable<'a>(
        &'a self,
        call: Invocation,
        cancel: &'a Cancel,
    ) -> BoxFuture<'a, Option<ToolResult>> {
        Box::pin(cancel.race(self.run(call)))
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct Invocation {
    pub run: Arc<Run>,
    pub iteration: u64,
    pub index: u64,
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
    View(Box<StepRecord>),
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

/// The answer of the host before each step.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Claim {
    Granted,
    Refused(ClaimRefusal),
}

/// Why a child may not take another step.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ClaimRefusal {
    /// The leader cancelled the child.
    Cancelled,
    /// The store has no such child.
    Missing,
}

/// The run journal: each record of a run, in order. The host writes it to its store.
pub trait Journal: Send + Sync {
    fn stores_generated_images(&self) -> bool {
        false
    }

    /// A host checks ownership as part of the write. End or Park claims the terminal slot.
    fn write<'a>(
        &'a self,
        run: &'a Arc<Run>,
        record: Record,
    ) -> BoxFuture<'a, Result<(), RunError>>;
}

pub trait Events: Send + Sync {
    /// The host adds the session envelope and suppresses writes after run replacement.
    /// Only turn.progress is transient in this slice.
    fn emit<'a>(&'a self, run: &'a Run, event: Payload) -> BoxFuture<'a, Result<(), RunError>>;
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
    /// Ask to start the next step. A refusal ends the turn.
    async fn claim_iteration(&self) -> Result<Claim, RunError> {
        Ok(Claim::Granted)
    }
    /// Load images and await recording words through the media host. Store full words with the attachment.
    /// A resume passes the stored descriptors and must reuse available transcription.
    async fn media(&self, _run: &Run, _route: Option<&Route>, _attachments: &[TurnFile]) -> Media {
        Media::default()
    }
    fn active_goal(&self) -> bool {
        false
    }
    /// Hydrate provider-only input after making the checkpoint used for delegation.
    async fn provider_request(&self, request: CallRequest) -> Result<CallRequest, RunError> {
        Ok(request)
    }
    /// Compact once per iteration before the first delegation checkpoint. The answer is true
    /// after a fold was saved. The driver then builds the request again from the new folds.
    async fn compact_before_send(
        &self,
        _provider: &dyn Provider,
        _request: &CallRequest,
    ) -> Result<bool, RunError> {
        Ok(false)
    }
    /// The same after the provider refused the request as too long. `limit` is the input
    /// limit that the provider named.
    async fn compact_overflow(
        &self,
        _provider: &dyn Provider,
        _request: &CallRequest,
        _limit: Option<u64>,
    ) -> Result<bool, RunError> {
        Ok(false)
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
    /// Close the shared interrupt window before the final cancellation check.
    async fn begin_settlement(&self, _run: &Run) {}
    /// Update goal accounting and exact utilization after an accepted reply, before tool work.
    /// `request` is the exact prepared request the provider accepted: replay images and
    /// pressure are on it. The logical projection stays in the driver for replay and delegation.
    async fn accepted_reply(&self, _request: &CallRequest, _reply: &FinalResponse) {}
    /// Save the last accepted request of the turn, after the turn ended or parked.
    async fn save_sent(&self, _sent: &crate::cache::Checkpoint) {}
    /// Update the goal that owned the run, after the terminal slot is claimed.
    async fn finished_goal(&self, _run: &Run, _status: Status) {}
    /// The facts that the visible history does not show the model yet. The driver asks again
    /// after a fold, which can hide the message that had them.
    async fn live_context(&self, _run: &Run, _iteration: u64) -> Result<Option<Message>, RunError> {
        Ok(None)
    }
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
    fn mask<'a>(&'a self, _session: &'a str, text: &'a str) -> BoxFuture<'a, String> {
        Box::pin(std::future::ready(text.to_owned()))
    }
    /// A structural delta joins the result message, keeping the prefix fixed.
    fn result_delta(&self) -> Option<String> {
        None
    }
    /// Typed presentations must not publish the provider text as prose.
    fn expose_reply_prose(&self) -> bool {
        true
    }
    /// Decode speakable text from one provider attempt.
    async fn speech_stream(&self, _call: &CallRequest) -> Option<SpeechStream> {
        None
    }
    /// A typed progress message beside tool calls, before execution starts.
    async fn progress_presentation(&self, _text: &str, _history: &[Message]) -> Option<Vec<Block>> {
        None
    }
    /// Typed final answer selection and presentation repair have no normal iteration charge.
    async fn presentation(&self, _reply: &FinalResponse) -> Option<Vec<Block>> {
        None
    }
    /// Validate the candidate or convert it to progress; this is not a tool invocation.
    async fn answer_gate(&self, _candidate: &[Block]) -> AnswerGate {
        AnswerGate::Accept
    }
    /// Tell the host that the start event was published and the run claim checked.
    fn started(&self) {}
    /// The builder of the run's steps. A host keeps it for Activity that arrives while a
    /// tool runs.
    fn steps(&self, _steps: Steps) {}
    /// The queued input that `input` delivered to this iteration, for its step.
    fn delivered_input(&self, _run: &Run, _iteration: u64) -> Vec<StepUserInput> {
        Vec::new()
    }
    /// The files that the calls of the saved step at `position` left in the store.
    async fn saved_files(&self, _run: &Run, _position: u64) -> Vec<IterationAttachment> {
        Vec::new()
    }
    /// Native hosts supply a unique stable ID for the saved answer block.
    fn answer_block_id(&self) -> Option<String> {
        None
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct Halt {
    pub status: Status,
    pub content: Vec<Block>,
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
    pub attachment_descriptors: Vec<TurnFile>,
    /// Set on restart even when there are no settled steps.
    pub resumed: bool,
    pub was_queued: bool,
    pub steps: Vec<Step>,
    /// The stored step views of this turn from earlier runs, by position.
    pub prior_steps: Vec<vis_contract::steps::Step>,
}

#[derive(Clone, Debug, PartialEq)]
pub enum RunResult {
    Terminal(Outcome),
    Parked { iterations: u64, clean: bool },
}

/// A one-run local stop token. Do not reuse it for another execution.
#[derive(Debug, Default)]
pub struct Cancel {
    stopped: AtomicBool,
    draining: AtomicBool,
    waiter: Lock<Option<Waker>>,
}

impl Cancel {
    pub fn stop(&self) {
        self.draining.store(false, Ordering::SeqCst);
        self.interrupt();
    }

    fn interrupt(&self) {
        self.stopped.store(true, Ordering::SeqCst);
        let wake = self.waiter.lock().take();
        if let Some(wake) = wake {
            wake.wake();
        }
    }

    /// Interrupt a wait to park at the last durable step, not to end the turn.
    pub fn force_park(&self) {
        if !self.stopped() {
            self.draining.store(true, Ordering::SeqCst);
            self.interrupt();
        }
    }

    pub fn stopped(&self) -> bool {
        self.stopped.load(Ordering::SeqCst)
    }

    /// Forced parking returns to the last durable step, not live partial state.
    pub fn parking(&self) -> bool {
        self.draining.load(Ordering::SeqCst)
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
    let run = Arc::new(Run {
        session_id: plan.turn.session_id.clone(),
        turn_id: plan.turn.turn_id.clone(),
        run_id: plan.run_id.clone(),
    });
    let saved_steps = plan.steps.len() as u64;
    let prior = plan.prior_steps.last().map_or(0, |step| step.position);
    let steps: Steps = Arc::new(Lock::new(StepViews::new(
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
            plan.steps.last().map_or(0, |step| step.position).max(prior),
        ),
        plan,
        last_tool_request: None,
        sent: None,
        cut_replies: 0,
        broken_calls: BTreeMap::new(),
        saved_steps,
        replays: Vec::new(),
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
        if driver.plan.turn.input.sharing.is_some() {
            driver.ports.policy.begin_settlement(&driver.run).await;
            if cancel.stopped() {
                *outcome = driver.state.cancel();
            }
        } else if cancel.draining.load(Ordering::SeqCst) && outcome.status == Status::Cancelled {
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
    run: Arc<Run>,
    plan: TurnPlan,
    cancel: &'a Cancel,
    state: Reducer,
    steps: Steps,
    last_tool_request: Option<CallRequest>,
    /// The last request of the turn that the provider accepted.
    sent: Option<Arc<crate::cache::Checkpoint>>,
    /// Replies in a row that the output limit cut.
    cut_replies: u8,
    /// Calls of the reply whose arguments are not JSON, with the result for the model.
    broken_calls: BTreeMap<String, String>,
    saved_steps: u64,
    /// The messages of each step in `plan.steps`. A settled step does not change, so each
    /// request shares them, with what was measured on them.
    replays: Vec<Vec<Message>>,
}

async fn store_view(
    journal: &dyn Journal,
    run: &Arc<Run>,
    view: Option<StepRecord>,
) -> Result<(), RunError> {
    match view {
        Some(view) => journal.write(run, Record::View(Box::new(view))).await,
        None => Ok(()),
    }
}

impl<P: Policy> Driver<'_, P> {
    // An event is large. In a box it does not make the future of the whole turn larger.
    fn emit(&self, event: Payload) -> BoxFuture<'_, Result<(), RunError>> {
        self.ports.events.emit(&self.run, event)
    }
    /// Say what the turn does now.
    fn progress(&self, mut progress: TurnProgress) -> BoxFuture<'_, Result<(), RunError>> {
        progress.created_at = Some(self.plan.turn.created_at);
        progress.position = self.plan.turn.position;
        self.emit(Payload::TurnProgress(progress.into()))
    }
    /// Keep the step, then send its change.
    fn step(&self, change: Option<Change>) -> BoxFuture<'_, Result<(), RunError>> {
        let Some(change) = change else {
            return Box::pin(std::future::ready(Ok(())));
        };
        let (journal, events) = (self.ports.journal, self.ports.events);
        let run = &self.run;
        Box::pin(async move {
            store_view(journal, run, change.store).await?;
            events.emit(run, change.event).await
        })
    }
    /// Drop the partial reply of the open step before the request goes out again.
    async fn clear_step(&self) -> Result<(), RunError> {
        let change = self.steps.lock().clear();
        self.step(change).await
    }
    /// Drop the partial reply, then say that the provider layer asks again.
    async fn provider_retry(&mut self, retry: Retry) -> Result<(), RunError> {
        self.state.clear_partial();
        self.clear_step().await?;
        let mut error = TurnProgressError::new(bounded(&retry.message));
        error.r#type = Some("llm.routing/provider-retry".to_owned());
        let progress = TurnProgress {
            reason: Some(retry.reason),
            model: Some(retry.model),
            attempt: u64::try_from(retry.attempt).ok(),
            max_retries: u64::try_from(retry.max_retries).ok(),
            delay_ms: Some(retry.delay_ms),
            error: Some(error),
            ..self.state.progress("provider-retry")
        };
        self.progress(progress).await
    }
    async fn close_step(&self, status: StepStatus) -> Result<(), RunError> {
        let change = self.steps.lock().close(status, self.ports.clock.wall_ms());
        self.step(change).await
    }
    /// The state of the open step after its calls: failed when it has an error.
    fn settled_status(&self) -> StepStatus {
        let steps = self.steps.lock();
        let has_error = steps.current().is_some_and(|step| step.error.is_some());
        if has_error {
            StepStatus::Failed
        } else {
            StepStatus::Done
        }
    }
    /// Give the open step the facts of the settled reply.
    fn describe(&self, step: &Step) {
        self.steps.lock().edit(|open| {
            open.thinking = step.thinking();
            open.assistant_prose.clone_from(&step.assistant_prose);
            open.presentation_content.clone_from(&step.presentation);
            let origin = step.assistant.origin.as_ref();
            open.llm_model = origin.map(|route| route.model.clone());
        });
    }
    /// The text of a tool result as the transcript and the model see it.
    async fn masked(&self, session: &str, text: Option<String>) -> Option<String> {
        match text {
            Some(text) if !text.is_empty() => Some(self.ports.policy.mask(session, &text).await),
            other => other,
        }
    }

    async fn masked_place(&self, detail: Option<FaultDetail>) -> Option<FaultDetail> {
        let mut detail = detail?;
        if let Some(code) = &mut detail.outside {
            let session = &self.run.session_id;
            code.text = self.ports.policy.mask(session, &code.text).await;
            code.path = self.masked(session, code.path.take()).await;
        }
        Some(detail)
    }

    async fn start(&self) -> Result<(), RunError> {
        let turn = &self.plan.turn;
        // Clients paint `request`: the authored text, with each paste still folded.
        let shown = turn
            .presentation
            .display_request
            .as_ref()
            .unwrap_or(&turn.presentation.request);
        let display = turn.presentation.display_request.clone();
        let now = || self.ports.clock.wall_ms();
        let files = &self.plan.attachment_descriptors;
        let start = TurnStarted {
            request: Nullable::Value(shown.clone()),
            display_request: display.map_or(Nullable::Null, Nullable::Value),
            request_kind: Some(turn.request_kind),
            council: Nullable::Null,
            started_at: Some(turn.started_at.unwrap_or_else(now)),
            idempotency_key: turn.presentation.idempotency_key.clone(),
            resumed: self.plan.resumed.then_some(true),
            is_queued: self.plan.was_queued.then_some(true),
            attachments: (!files.is_empty()).then(|| files.clone()),
            ..TurnStarted::new(turn.turn_id.as_str().into())
        };
        self.emit(Payload::TurnStarted(start.into())).await?;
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
            let park = self.ports.policy.park_requested();
            // A shared grant cannot survive a restart. Honor the interrupt instead.
            if park && self.plan.turn.input.sharing.is_some() {
                return Ok(RunResult::Terminal(self.state.cancel()));
            }
            if park {
                return self.park(true).await;
            }
            let Some(claim) = self.cancel.race(self.ports.policy.claim_iteration()).await else {
                return Ok(RunResult::Terminal(self.state.cancel()));
            };
            if let Claim::Refused(refusal) = claim? {
                return Ok(RunResult::Terminal(
                    self.state.child_stop(refusal, &self.run.session_id),
                ));
            }
            let iteration = self.state.iteration() + 1;
            let Some(mut input) = self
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
            let progress = match self.state.begin(repeated, model) {
                Ok(progress) => progress,
                Err(outcome) => return Ok(RunResult::Terminal(outcome)),
            };
            self.state
                .set_answer_id(self.ports.policy.answer_block_id());
            self.progress(progress).await?;
            let user_input = self
                .ports
                .policy
                .delivered_input(&self.run, self.state.iteration());
            let change = self.steps.lock().open(
                self.state.iteration(),
                self.ports.clock.wall_ms(),
                user_input,
            );
            self.step(Some(change)).await?;
            let result = self.ask(&mut request, &mut input).await?;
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
            let progress = self.state.received();
            self.progress(progress).await?;
            self.wait_calls(&reply);
            // After a stop, `apply` still keeps the reply, its calls and its usage.
            let _: Option<()> = self
                .cancel
                .race(self.ports.policy.accepted_reply(&sent, &reply))
                .await;
            // Signed blocks bind the exact prefix, including a pressure reminder.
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
                    messages
                        .iter()
                        .skip(start)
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
                        self.last_tool_request = Some(request);
                    }
                }
                Settled::Stop(outcome) => return Ok(RunResult::Terminal(outcome)),
            }
        }
    }

    /// The request up to the steps of this turn, with room for them and for `input` messages.
    fn before_steps(&self, input: usize) -> CanonicalRequest {
        let base = &self.plan.base;
        let replayed: usize = self.replays.iter().map(Vec::len).sum();
        let size = [base.messages.len(), replayed, input];
        let mut messages = Vec::with_capacity(size.into_iter().sum());
        messages.extend_from_slice(&base.messages);
        base.with_messages(messages)
    }

    fn request(&mut self, iteration: u64, input: &[Message]) -> CallRequest {
        let added = self
            .plan
            .steps
            .get(self.replays.len()..)
            .unwrap_or_default();
        self.replays
            .extend(replay_current(added, self.plan.selected_route.as_ref()));
        let mut request = self.before_steps(input.len());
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
            self.plan.steps.iter().zip(&self.replays),
            self.plan.turn.position.unwrap_or(1),
            &ledger.visibility(),
        );
        request.messages.extend_from_slice(input);
        let mut call = CallRequest {
            run: Run::clone(&self.run),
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
        if !ledger.is_empty()
            && let Some(messages) = call.request_mut().messages.get_mut(current..)
        {
            crate::transcript::project_mixed_folds(messages, &ledger.visibility(), &shown);
        }
        self.ports.policy.project(&mut call);
        if let Some(prefix) = &mut call.cache {
            prefix.last.clone_from(&self.sent);
        }
        if !self.plan.attachment_descriptors.is_empty() {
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

    /// Build the request again after a saved fold, with the live context that the fold hid.
    /// The attempt stays.
    async fn rebuild(
        &mut self,
        request: &mut CallRequest,
        input: &mut Vec<Message>,
    ) -> Result<(), RunError> {
        let policy = self.ports.policy;
        let context = policy.live_context(&self.run, request.iteration).await?;
        input.retain(|message| message.parts.context_iteration().is_none());
        input.splice(..0, context);
        let attempt = request.attempt;
        *request = self.request(request.iteration, input);
        request.attempt = attempt;
        Ok(())
    }

    async fn stream_speech(
        &self,
        event: &StreamEvent,
        speech: &mut Option<SpeechStream>,
    ) -> Result<(), RunError> {
        if matches!(event, StreamEvent::ToolCallStart { .. }) {
            *speech = None;
        }
        let (Some(decode), StreamEvent::TextDelta { text, .. }) = (speech.as_mut(), event) else {
            return Ok(());
        };
        for part in decode(text) {
            if self
                .ports
                .policy
                .mask(&self.run.session_id, &part.text)
                .await
                != part.text
            {
                *speech = None;
                break;
            }
            self.emit(Payload::SpeechCommitted(part)).await?;
        }
        Ok(())
    }

    async fn ask(
        &mut self,
        request: &mut CallRequest,
        input: &mut Vec<Message>,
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
        if compacted? {
            self.rebuild(request, input).await?;
        }
        let mut compacted_overflow = false;
        loop {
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
            let mut speech = self.ports.policy.speech_stream(&sent).await;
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
                                self.sent = Some(checkpoint.into());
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
                                speech = None;
                                self.provider_retry(*retry).await?;
                            }
                            Some(ProviderFrame::Event(event)) => {
                                self.stream_speech(&event, &mut speech).await?;
                                let streamed = self
                                    .state
                                    .stream(event, self.ports.policy.expose_reply_prose());
                                let change = match streamed {
                                    Some(Streamed::Text(field, text)) => {
                                        self.steps.lock().append(field, &text)
                                    }
                                    Some(Streamed::Preview) => {
                                        let block = self.block(0);
                                        self.steps.lock().block(block, false)
                                    }
                                    None => None,
                                };
                                self.step(change).await?;
                            }
                            None => {
                                break Failure::from_stream(StreamFailure {
                                code: Some(FailureCode::StreamTruncated.into()),
                                message: "The provider stream ended before the reply was complete."
                                    .into(),
                                status: None,
                                reached_output: false,
                            }, self.ports.clock.wall_ms());
                            }
                        }
                    },
                };
            // One summary per request. A second refusal would only remove recent work.
            if compacted_overflow
                || failure.classification.category != Category::ContextLengthExceeded
            {
                return Ok(Asked::Failed(Box::new(failure)));
            }
            let Some(compacted) = self
                .cancel
                .race(self.ports.policy.compact_overflow(
                    self.ports.provider,
                    request,
                    failure.recovery.reported_limit,
                ))
                .await
            else {
                return Ok(Asked::Cancelled);
            };
            if !compacted? {
                return Ok(Asked::Failed(Box::new(failure)));
            }
            compacted_overflow = true;
            self.rebuild(request, input).await?;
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
        let kind = if failure.stream.known() == Some(FailureCode::ReauthenticationRequired) {
            "provider/reauthentication-required"
        } else {
            "provider/failure"
        };
        let shown = StepError {
            r#type: Some(kind.into()),
            data: Some(failure.details()),
            ..StepError::new(bounded(&error))
        };
        self.steps.lock().edit(|open| open.error = Some(shown));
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
        normalize_calls(&mut reply.parts);
        let route = reply.route.as_ref().or(request.route.as_ref());
        let mut assistant = Message {
            role: Role::Assistant,
            parts: reply.parts.clone(),
            origin: route.cloned().map(Arc::new),
            finish: reply.finish.clone(),
        };
        let calls = self.invocations(&assistant);
        assistant.parts.mark_kind(if calls.is_empty() {
            MessageKind::AssistantResponse
        } else {
            MessageKind::ToolCall
        });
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
                        provider: event.from_provider.clone()?,
                        model: event.from_model.clone(),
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
        if show_prose {
            let prose = progress_prose(
                &step.assistant,
                calls.iter().map(|call| call.source.clone()),
            );
            if self.ports.policy.expose_reply_prose() {
                step.assistant_prose = prose;
            } else if !calls.is_empty()
                && let Some(text) = prose
                && let Some(content) = self
                    .ports
                    .policy
                    .progress_presentation(&text, &request.request.messages)
                    .await
            {
                step.presentation = Some(content);
                self.describe(&step);
                let change = self.steps.lock().send();
                self.step(change).await?;
            }
        }
        if let Some(text) = &step.assistant_prose {
            let field = StepTextField::AssistantProse;
            let change = self.steps.lock().replace(field, text);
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
        let result = if candidate.is_none()
            && step.forms.is_empty()
            && self.state.empty_limit_next()
        {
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
            self.close_step(self.settled_status()).await?;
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
        let shown = StepError {
            r#type: Some("provider/failure".into()),
            ..StepError::new(error)
        };
        self.steps.lock().edit(|open| open.error = Some(shown));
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
            let block = error_block(
                &self.run.turn_id,
                "output_budget_exhausted",
                message.clone(),
            );
            return Ok(Settled::Stop(self.state.stop(
                Status::Failed,
                vec![block],
                Some(message),
            )));
        }
        self.state.recover_iteration();
        self.close_step(self.settled_status()).await?;
        Ok(Settled::Continue)
    }

    /// Show every call of a complete reply when the step closes, also one that never ran.
    fn wait_calls(&self, reply: &FinalResponse) {
        let calls = reply.parts.iter().filter_map(|part| part.content.call());
        let waiting = (0..).zip(calls).map(|(index, call)| {
            let input = call_input(&call.input);
            let source = input.get(&self.plan.source_key).and_then(Value::as_str);
            let mut block = self.block(index);
            block.status = StepStatus::Cancelled;
            self.show_call(&mut block, &call.id, source.unwrap_or_default());
            block
        });
        self.steps.lock().wait(waiting.collect());
    }

    /// The block of the call at `index` of the open step.
    fn block(&self, index: u64) -> StepBlock {
        let step = StepId::at(&self.run.turn_id, self.state.iteration());
        StepBlock::new(BlockId::at(&step, index), index, StepStatus::Running)
    }

    fn show_call(&self, block: &mut StepBlock, id: &str, source: &str) {
        let language = self.plan.display_language.as_deref();
        crate::transcript::call_block(block, id, source, language);
    }

    fn invocations(&self, assistant: &Message) -> Vec<Invocation> {
        assistant
            .parts
            .iter()
            .filter_map(|part| match &part.content {
                Content::ToolCall(call) => Some(call),
                _ => None,
            })
            .zip(0..)
            .map(|(call, index)| Invocation {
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
        result.result_detail = self.masked_place(result.result_detail.take()).await;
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

    /// Why a call cannot run, if it cannot.
    fn refusal(
        &self,
        call: &Invocation,
        tools: &[vis_llm_providers::canonical::ToolDefinition],
    ) -> Option<String> {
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
    }

    /// Name the scope of a call and the model that made it.
    fn place_block(&self, block: &mut StepBlock, step: &Step) {
        let origin = step.assistant.origin.as_ref();
        block.scope = Some(self.scope(block.index));
        block.llm_model = origin.map(|route| route.model.clone());
    }

    /// Show the block of a call before the call runs.
    async fn announce(
        &mut self,
        call: &Invocation,
        started: u64,
        formatted: Option<&str>,
        step: &Step,
    ) -> Result<(), RunError> {
        // After a gateway crash only this block tells that the call ran.
        let mut block = self.block(call.index);
        self.show_call(&mut block, &call.call.id, &call.source);
        block.started_at = Some(started);
        block.display_code = formatted.map(str::to_owned);
        self.place_block(&mut block, step);
        let change = self.steps.lock().block(block, true);
        self.step(change).await?;
        let language = self.plan.display_language.clone();
        let progress = TurnProgress {
            display_language: language.filter(|value| !crate::queue::blank(value)),
            ..self.state.progress("running-block")
        };
        self.progress(progress).await
    }

    /// The result of a call, or nothing when a stop interrupted it. Then `cut` has its start
    /// and the output so far.
    async fn run_call(
        &mut self,
        call: Invocation,
        started: u64,
        cut: &mut Option<(u64, Option<String>)>,
    ) -> Result<Option<ToolResult>, RunError> {
        let (iteration, index) = (call.iteration, call.index);
        let result = self.ports.tools.run_cancellable(call, self.cancel).await;
        if let Some(result) = &result
            && result.unfinished.is_some()
        {
            *cut = Some((started, result.stdout.clone()));
        }
        let result = result.filter(|result| result.unfinished.is_none());
        if result.is_some() {
            return Ok(result);
        }
        cut.get_or_insert((started, None));
        let is_draining = self.cancel.draining.load(Ordering::SeqCst);
        let tools = &self.ports.tools;
        if !is_draining
            && let Some(activity) = tools.cancelled_activity(&self.run, iteration, index)
        {
            let change = self.steps.lock().activity(iteration, index, activity);
            self.step(change).await?;
        }
        Ok(None)
    }

    /// Show and keep a finished call. True when the calls after it must not run.
    async fn settle_call(
        &mut self,
        index: u64,
        form: Form,
        step: &mut Step,
    ) -> Result<bool, RunError> {
        let is_fatal = form.result.fatal;
        let mut block = form_block(self.block(index).id, index, &form);
        self.place_block(&mut block, step);
        let change = self.steps.lock().block(block, true);
        self.step(change).await?;
        step.forms.push(form);
        Ok(is_fatal)
    }

    /// `cut` gets the start and the output so far of the call that a stop interrupted.
    async fn run_calls(
        &mut self,
        calls: Vec<Invocation>,
        tools: &[vis_llm_providers::canonical::ToolDefinition],
        step: &mut Step,
        cut: &mut Option<(u64, Option<String>)>,
    ) -> Result<bool, RunError> {
        let calls: Vec<_> = calls
            .into_iter()
            .map(|call| {
                let err = self.refusal(&call, tools);
                (call, err)
            })
            .collect();
        let failed_preflight = calls.iter().any(|(_, err)| err.is_some());
        for (call, error) in calls {
            if self.cancel.stopped() {
                return Ok(false);
            }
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
                self.announce(&call, started, formatted.as_deref(), step)
                    .await?;
                let Some(mut result) = self.run_call(call, started, cut).await? else {
                    return Ok(false);
                };
                if !result.fatal && result.display_code.is_none() {
                    result.display_code = formatted;
                }
                result
            };
            self.settle_text(&mut result).await;
            let form = Form {
                call: identity,
                code: source,
                display_language: self.plan.display_language.clone(),
                started_at,
                finished_at: self.ports.clock.wall_ms(),
                result,
            };
            if self.settle_call(index, form, step).await? {
                break;
            }
        }
        // A tool can return a settled result while honouring a late cancel.
        Ok(!self.cancel.stopped())
    }

    fn scope(&self, index: u64) -> String {
        let turn = self.plan.turn.position.unwrap_or(1);
        format!("t{turn}/i{}/f{}", self.state.iteration(), index + 1)
    }

    async fn park(&self, clean: bool) -> Result<RunResult, RunError> {
        let iterations = self.plan.steps.last().map_or(0, |step| step.position);
        self.close_step(StepStatus::Interrupted).await?;
        self.ports
            .journal
            .write(&self.run, Record::Park { iterations, clean })
            .await?;
        self.save_sent().await;
        Ok(RunResult::Parked { iterations, clean })
    }

    /// The next turn continues the last request, however this turn ended.
    async fn save_sent(&self) {
        if let Some(sent) = &self.sent {
            self.ports.policy.save_sent(sent).await;
        }
    }

    async fn persist_step(&mut self, step: &Step) -> Result<(), RunError> {
        self.ports
            .journal
            .write(&self.run, Record::Step(Box::new(step.clone())))
            .await?;
        self.saved_steps += 1;
        let files = self.ports.policy.saved_files(&self.run, step.position);
        let files = Some(files.await).filter(|files| !files.is_empty());
        self.steps.lock().edit(|open| open.attachments = files);
        self.ports.policy.iteration_settled(&self.run).await;
        Ok(())
    }

    async fn finish(&mut self, outcome: &mut Outcome) -> Result<(), RunError> {
        outcome.iteration_count = self.saved_steps;
        // The closed step is stored before the end of the turn, and sent after it.
        let status = match outcome.status {
            Status::Cancelled => StepStatus::Cancelled,
            Status::Interrupted => StepStatus::Interrupted,
            Status::Completed | Status::Failed | Status::Suspended | Status::Sent => {
                self.settled_status()
            }
        };
        let change = self.steps.lock().close(status, self.ports.clock.wall_ms());
        store_view(
            self.ports.journal,
            &self.run,
            change.as_ref().and_then(|change| change.store.clone()),
        )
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
        self.save_sent().await;
        // The live answer and the saved transcript render plain Markdown independently.
        if self.state.is_generated_prose(&outcome.content)
            && let Some(id) = self.ports.policy.answer_block_id()
            && let Some(Block::Prose { id: held, .. }) = outcome.content.first_mut()
        {
            *held = id;
        }
        self.ports
            .policy
            .finished_goal(&self.run, outcome.status)
            .await;
        if let Some(change) = change {
            self.ports.events.emit(&self.run, change.event).await?;
        }
        let turn = &self.plan.turn;
        let has_content = outcome.status != Status::Cancelled || !outcome.content.is_empty();
        let end = TurnEnded {
            request_kind: Some(turn.request_kind),
            created_at: Some(turn.created_at),
            position: turn.position,
            subagent: Some(false),
            content: has_content.then(|| outcome.content.clone()),
            steps: Some(self.steps.lock().revisions()),
            idempotency_key: turn.presentation.idempotency_key.clone(),
            error: outcome.error.as_deref().map(bounded),
            ..TurnEnded::new(self.run.turn_id.as_str().into(), outcome.status)
        };
        self.emit(end.into()).await?;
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

/// Whether the request asks the same again. The cache marks do not count.
fn same_request(prior: &CallRequest, current: &CallRequest) -> bool {
    let (old, new) = (&prior.request.messages, &current.request.messages);
    // Tool results normally add messages. Compare the rest only if they cannot prove progress.
    old.len() == new.len()
        && settings(prior) == settings(current)
        && old
            .iter()
            .zip(new)
            .all(|(a, b)| fingerprint(a) == fingerprint(b))
}

/// All that a request says beside its messages.
fn settings(call: &CallRequest) -> impl PartialEq {
    let request = &*call.request;
    (
        (&request.model, &request.tools, &request.tool_choice),
        (&request.reasoning_effort, request.max_tokens),
        (&request.cache_account, &request.cache_key),
        (request.stream, request.background),
        (&call.route, &call.extra_body, &call.turn_features),
    )
}
