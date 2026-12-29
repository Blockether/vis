//! One native turn with private ports. No host runtime, event bus or session
//! transcript. Never pass a reconstructed engine history to the provider.
use super::{Invalid, Model};
use std::{
    pin::Pin,
    sync::Arc,
    task::{Context, Poll},
};
use vis_codec::lock::Lock;
use vis_contract::{event::Payload, turns::TurnSettledStatus};
use vis_engine::{
    driver::{
        self, CallRequest, Cancel, Events, Invocation, Journal, Policy, Ports, Provider,
        ProviderFrame, ProviderStream, Record, Run, RunError, RunResult, Tools, TurnPlan,
    },
    queue::{Admission, SessionQueue},
    transcript::ToolResult,
};
use vis_gateway_core::turns::{Previews, Submission};
use vis_llm_providers::{
    canonical::{Content, FinalResponse, FinishReason, StreamFailure, ToolChoice, ToolDefinition},
    ports::BoxFuture,
};
use vis_store_sqlite::spaces::chat::File;
const WRITE: &str = "create_note";
#[derive(serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct Note {
    text: String,
}
// Exactly one port crossing per authorized engine poll. A ready future may
// otherwise advance straight through a stream and tool on the same stack.
#[derive(Default)]
pub(super) struct Boundary(std::sync::atomic::AtomicBool);
impl Boundary {
    pub(super) fn poll<T>(&self, work: impl FnOnce() -> Poll<T>) -> Poll<T> {
        self.0.store(true, std::sync::atomic::Ordering::Release);
        let result = work();
        self.0.store(false, std::sync::atomic::Ordering::Release);
        result
    }
    fn enter(&self, cx: &Context<'_>) -> Poll<()> {
        if self.0.swap(false, std::sync::atomic::Ordering::AcqRel) {
            Poll::Ready(())
        } else {
            cx.waker().wake_by_ref();
            Poll::Pending
        }
    }
    async fn wait(&self) {
        std::future::poll_fn(|cx| self.enter(cx)).await
    }
}
struct Task<'a> {
    boundary: Arc<Boundary>,
    provider: &'a dyn Provider,
    initial: CallRequest,
    allow: bool,
    note: Lock<Option<File>>,
    sent: Lock<usize>,
    terminal: Lock<Option<FinalResponse>>,
}
impl driver::Clock for Task<'_> {
    fn wall_ms(&self) -> u64 {
        crate::server::wall_ms()
    }
}
impl Journal for Task<'_> {
    fn write<'a>(&'a self, _: &'a Arc<Run>, _: Record) -> BoxFuture<'a, Result<(), RunError>> {
        Box::pin(async { Ok(()) })
    }
}
impl Events for Task<'_> {
    fn emit<'a>(&'a self, _: &'a Run, _: Payload) -> BoxFuture<'a, Result<(), RunError>> {
        Box::pin(async { Ok(()) })
    }
}
impl Tools for Task<'_> {
    fn run(&self, call: Invocation) -> BoxFuture<'_, ToolResult> {
        Box::pin(async move {
            self.boundary.wait().await;
            let failure = || ToolResult {
                fatal: true,
                error: Some("Unavailable tool".into()),
                ..Default::default()
            };
            if !self.allow
                || call.call.name != WRITE
                || call.index != 0
                || *self.sent.lock() != 1
                || call.run.as_ref() != &self.initial.run
            {
                return failure();
            }
            let Ok(note) = serde_json::from_value::<Note>(call.call.input) else {
                return failure();
            };
            let mut slot = self.note.lock();
            if slot.is_some()
                || note.text.trim().is_empty()
                || note.text.len() > 65536
                || note.text.contains('\0')
            {
                return failure();
            }
            *slot = Some(File {
                name: "note.txt".into(),
                media_type: "text/plain".into(),
                bytes: note.text.into_bytes(),
            });
            ToolResult {
                stdout: Some("Note created".into()),
                ..Default::default()
            }
        })
    }
}
impl Policy for Task<'_> {
    async fn provider_request(&self, request: CallRequest) -> Result<CallRequest, RunError> {
        if request.run != self.initial.run {
            return Err(RunError::StaleRun);
        }
        // Yield at each continuation so the next dispatch gets a new handoff.
        if *self.sent.lock() != 0 {
            tokio::task::yield_now().await;
        }
        let mut wire = self.initial.clone();
        let mut sent = self.sent.lock();
        match *sent {
            0 => {}
            1 if self.allow && self.note.lock().is_some() => {
                let request = Arc::make_mut(&mut wire.request);
                request.tools = Default::default();
                request.tool_choice = ToolChoice::None;
                request.messages.insert(
                    0,
                    vis_engine::transcript::text_message(
                        vis_llm_providers::canonical::Role::System,
                        "The note was created. To publish it include index 0 in generated. \
                     No other generated files allowed. Return the final decision now.",
                    ),
                );
            }
            _ => return Err(RunError::StaleRun),
        }
        wire.iteration = request.iteration;
        *sent += 1;
        Ok(wire)
    }
    async fn accepted_reply(&self, _: &CallRequest, reply: &FinalResponse) {
        if reply.finish == Some(FinishReason::Stop) {
            *self.terminal.lock() = Some(reply.clone())
        }
    }
}
struct Stream {
    boundary: Arc<Boundary>,
    inner: Pin<Box<dyn ProviderStream>>,
    remaining: usize,
    allow: bool,
}
impl ProviderStream for Stream {
    fn poll_frame(mut self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Option<ProviderFrame>> {
        if self.remaining == 0 {
            return Poll::Ready(None);
        }
        std::task::ready!(self.boundary.enter(cx));
        let frame = std::task::ready!(self.inner.as_mut().poll_frame(cx));
        self.remaining -= 1;
        match &frame {
            Some(ProviderFrame::Reply(reply)) => {
                let call = reply
                    .parts
                    .iter()
                    .any(|part| matches!(part.content, Content::ToolCall(_)));
                if call || reply.finish == Some(FinishReason::ToolCalls) {
                    let valid = reply.parts.iter().all(|part| {
                        matches!(&part.content, Content::ToolCall(c) if c.name == WRITE && c.input.is_object())
                    });
                    if !self.allow
                        || reply.finish != Some(FinishReason::ToolCalls)
                        || reply.parts.len() != 1
                        || !reply.generated_images.is_empty()
                        || !valid
                    {
                        return Poll::Ready(None);
                    }
                } else if reply.finish != Some(FinishReason::Stop) {
                    return Poll::Ready(None);
                }
            }
            Some(ProviderFrame::Event(_) | ProviderFrame::Cache(_)) => {
                cx.waker().wake_by_ref();
                return Poll::Pending;
            }
            _ => return Poll::Ready(None),
        }
        Poll::Ready(frame)
    }
}
impl Provider for Task<'_> {
    fn request(
        &self,
        request: CallRequest,
    ) -> BoxFuture<'_, Result<Pin<Box<dyn ProviderStream>>, StreamFailure>> {
        let allow = self.allow && *self.sent.lock() == 1;
        Box::pin(async move {
            self.boundary.wait().await;
            let mut pending = self.provider.request(request);
            let inner = std::future::poll_fn(|cx| {
                std::task::ready!(self.boundary.enter(cx));
                pending.as_mut().poll(cx)
            })
            .await?;
            Ok(Box::pin(Stream {
                boundary: self.boundary.clone(),
                inner,
                remaining: 4096,
                allow,
            }) as Pin<Box<dyn ProviderStream>>)
        })
    }
}
pub(super) async fn execute(
    model: &Model<'_>,
    boundary: Arc<Boundary>,
    mut initial: CallRequest,
    space: bool,
) -> Result<(FinalResponse, Option<File>), Invalid> {
    let allow = space && model.create_note;
    if allow {
        let base = Arc::make_mut(&mut initial.request);
        base.tools = vec![ToolDefinition {
            name: WRITE.into(),
            description: Some(
                "Create one private text file. Publication is a separate agent decision.".into(),
            ),
            schema: serde_json::json!({
                "type":"object", "properties":{"text":{"type":"string"}},
                "required":["text"], "additionalProperties":false
            }),
        }]
        .into();
        base.tool_choice = ToolChoice::Auto;
    }
    let mut queue = SessionQueue::new(initial.run.session_id.clone());
    let mut turn = queue
        .submit(Admission {
            turn_id: initial.run.turn_id.clone(),
            now: crate::server::wall_ms(),
            input: Submission {
                request: "Isolated task".into(),
                ..Default::default()
            },
            previews: Previews::default(),
        })
        .map_err(|_| Invalid)?
        .turn;
    turn.position = Some(1);
    let plan = TurnPlan {
        turn,
        run_id: initial.run.run_id.clone(),
        base: initial.request.clone(),
        selected_route: None,
        source_key: "text".into(),
        display_language: None,
        attachment_descriptors: Vec::new(),
        resumed: false,
        was_queued: false,
        steps: Vec::new(),
        prior_steps: Vec::new(),
        cache_ttl: None,
        standing_context: None,
        root: None,
        leader_id: None,
        no_output_text: None,
    };
    let task = Task {
        boundary,
        provider: model.provider,
        initial,
        allow,
        note: Lock::new(None),
        sent: Lock::new(0),
        terminal: Lock::new(None),
    };
    let ports = Ports {
        provider: &task,
        tools: &task,
        journal: &task,
        events: &task,
        clock: &task,
        policy: &task,
    };
    let result = driver::run_turn(ports, plan, &Cancel::default())
        .await
        .map_err(|_| Invalid)?;
    if !matches!(result,RunResult::Terminal(ref end) if end.status==TurnSettledStatus::Completed) {
        return Err(Invalid);
    }
    let reply = task.terminal.lock().take().ok_or(Invalid)?;
    let note = task.note.lock().take();
    Ok((reply, note))
}
