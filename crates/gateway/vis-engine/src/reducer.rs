//! Pure decisions for an active turn. No provider, guest or store calls.

use crate::{
    queue::{Event, Status, blank},
    transcript::{Form, Step, answer_text, trim_nonblank},
};
use serde_json::{Value, json};
use vis_llm_providers::{
    canonical::{FinishReason, Message, StreamEvent, StreamFailure},
    error::Category,
};

pub const EMPTY_LIMIT: u8 = 3;
pub const REPLAY_DELAYS: [u64; 3] = [2000, 4000, 8000];
const EMPTY_ANSWER: &str = "The model returned empty replies repeatedly, so the turn was stopped.";
const REPEAT_ANSWER: &str = "The turn stopped: the model got the same request 3 times after steps that ran tools, so it could not see their results. The steps ran; the conversation view is not correct. Start a new turn.";

#[derive(Clone, Debug, PartialEq)]
pub struct Outcome {
    pub status: Status,
    pub content: Vec<Value>,
    pub error: Option<String>,
    pub iteration_count: u64,
}

#[derive(Clone, Debug, Default, PartialEq)]
pub enum AnswerGate {
    #[default]
    Accept,
    /// A rejected answer, an active goal, or due Council replies supply corrective input.
    Continue {
        input: Vec<Message>,
        is_progress: bool,
    },
    Suspend,
}

#[derive(Clone, Debug, PartialEq)]
pub enum Settled {
    Continue,
    Stop(Outcome),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Phase {
    Boundary,
    Provider,
    Tools,
    Terminal,
}

#[derive(Clone, Debug)]
pub struct Reducer {
    turn_id: String,
    iteration: u64,
    phase: Phase,
    empty: u8,
    repeat: u8,
    retries: usize,
    replay_evidence: bool,
    preview_sent: bool,
    sticky: Vec<Value>,
    answer_id: Option<String>,
    streams: [TextStream; 3],
}

#[derive(Clone, Debug, Default)]
struct TextStream {
    text: String,
    // Reset retains the started state: the retry event tells the client to clear it.
    started: bool,
}

impl Reducer {
    pub fn new(turn_id: String, settled_iterations: u64) -> Self {
        Self {
            turn_id,
            iteration: settled_iterations,
            phase: Phase::Boundary,
            empty: 0,
            repeat: 0,
            retries: 0,
            replay_evidence: false,
            preview_sent: false,
            sticky: Vec::new(),
            answer_id: None,
            streams: Default::default(),
        }
    }

    pub fn phase(&self) -> Phase {
        self.phase
    }
    pub fn iteration(&self) -> u64 {
        self.iteration
    }

    /// Check a cache-neutral request key before opening a provider attempt.
    pub fn begin(&mut self, repeated_after_tools: bool, model: &str) -> Result<Event, Outcome> {
        debug_assert_eq!(self.phase, Phase::Boundary);
        if repeated_after_tools {
            self.repeat += 1;
        } else {
            self.repeat = 1;
        }
        if self.repeat >= 3 {
            return Err(self.fail(REPEAT_ANSWER.into()));
        }
        self.phase = Phase::Provider;
        self.iteration += 1;
        self.retries = 0;
        self.replay_evidence = false;
        self.preview_sent = false;
        self.streams = Default::default();
        let reason = if self.iteration == 1 {
            "user-submit"
        } else {
            "tool-result"
        };
        let mut event = self.event(
            "turn.progress",
            json!({"progress":"provider-call","reason":reason}),
        );
        if !blank(model) {
            event.payload["model"] = json!(model);
        }
        Ok(event)
    }

    pub fn stream(&mut self, event: StreamEvent, expose_reply_prose: bool) -> Vec<Event> {
        if self.phase != Phase::Provider {
            return Vec::new();
        }
        match event {
            StreamEvent::TextDelta { text, .. } => {
                self.replay_evidence |= !text.is_empty();
                if expose_reply_prose {
                    self.add_text(0, text)
                } else {
                    Vec::new()
                }
            }
            // Titles replace the initial wait only. A later call must not displace Vis progress.
            StreamEvent::ThinkingTitle { text }
                if self.iteration == 1
                    && !self.replay_evidence
                    && !self.streams[2].started
                    && !blank(&text) =>
            {
                vec![self.event(
                    "turn.progress",
                    json!({"progress":"provider-call","phrase":text}),
                )]
            }
            StreamEvent::ThinkingDelta { text, .. } => self.add_text(1, text),
            // Provider indices include prose and thinking. Preview only the first
            // form, without exposing partial arguments or claiming execution.
            StreamEvent::ToolCallStart { .. } if !self.preview_sent && expose_reply_prose => {
                self.replay_evidence = true;
                self.preview_sent = true;
                vec![self.event("block.preview", json!({"form_index": 0}))]
            }
            StreamEvent::ToolCallStart { .. } | StreamEvent::ToolCallEnd { .. } => {
                self.replay_evidence = true;
                Vec::new()
            }
            StreamEvent::ToolCallDelta { arguments, .. } => {
                self.replay_evidence |= !arguments.is_empty();
                Vec::new()
            }
            _ => Vec::new(),
        }
    }

    fn add_text(&mut self, index: usize, delta: String) -> Vec<Event> {
        const NAMES: [&str; 3] = ["content", "reasoning", "assistant-prose"];
        if delta.is_empty() {
            return Vec::new();
        }
        let (Some(stream), Some(name)) = (self.streams.get_mut(index), NAMES.get(index)) else {
            return Vec::new();
        };
        let was_started = stream.started;
        let offset = if was_started {
            stream.text.encode_utf16().count()
        } else {
            0
        };
        stream.text.push_str(&delta);
        if !was_started && blank(&stream.text) {
            return Vec::new();
        }
        stream.started = true;
        let text = if was_started {
            delta
        } else {
            stream.text.clone()
        };
        let id = format!("{}:{}:{}", self.turn_id, name, self.iteration);
        let mut events = Vec::new();
        if !was_started {
            let block = if index == 1 {
                json!({"type":"reasoning","id":id,"text":"","visibility":"private"})
            } else {
                json!({"type":"prose","id":id,"markdown":""})
            };
            events.push(self.event("content.block.started", json!({"block":block})));
        }
        events.push(self.event("content.block.delta", json!({"block_id":id,"text":text,"offset":offset,"field":if index == 1 { "text" } else { "markdown" }})));
        events
    }

    pub fn progress_prose(&mut self, prose: &str) -> Vec<Event> {
        self.add_text(2, prose.into())
    }

    pub fn retry(&mut self, failure: &StreamFailure, category: Category) -> Option<(u64, Event)> {
        if self.phase != Phase::Provider || !(self.replay_evidence || failure.reached_output) {
            return None;
        }
        let reason = match category {
            Category::StreamInterrupted => {
                vis_llm_providers::error::watchdog_reason(failure.code.as_deref())
                    .unwrap_or("stream-truncated")
            }
            Category::TransportDrop => "stream-dropped",
            // The wall-clock limit cut a reply that was still streaming.
            Category::UpstreamTimeout => "request-timeout",
            _ => return None,
        };
        let delay = *REPLAY_DELAYS.get(self.retries)?;
        self.retries += 1;
        self.clear_partial();
        let payload = json!({"attempt":self.retries,"max_retries":REPLAY_DELAYS.len(),"delay_ms":delay,
            "error":{"type":"llm.routing/provider-retry","message":bounded(&failure.message)},
            "event":{"type":"llm.routing/provider-retry","reason":reason,"attempt":self.retries,
                "delay_ms":delay,"error":bounded(&failure.message)}});
        Some((delay, self.event("provider.retry", payload)))
    }

    pub fn has_partial(&self) -> bool {
        self.replay_evidence
    }

    pub fn has_provider_output(&self) -> bool {
        self.has_partial() || !self.streams[1].text.is_empty()
    }

    pub fn recover_iteration(&mut self) {
        self.clear_partial();
        self.empty = 0;
        self.phase = Phase::Boundary;
    }

    pub fn retry_count(&self) -> usize {
        self.retries
    }

    pub fn clear_partial(&mut self) {
        self.replay_evidence = false;
        self.preview_sent = false;
        for stream in &mut self.streams {
            stream.text.clear();
        }
    }

    pub(crate) fn set_answer_id(&mut self, id: Option<String>) {
        self.answer_id = id;
    }

    pub(crate) fn flush_text(&self) -> Option<Event> {
        let stream = &self.streams[0];
        stream.started.then(|| {
            self.event(
                "content.block.delta",
                json!({
                    "block_id":format!("{}:content:{}",self.turn_id,self.iteration),
                    "offset":stream.text.encode_utf16().count(),"text":"","field":"markdown"
                }),
            )
        })
    }

    pub fn received(&mut self) -> Event {
        debug_assert_eq!(self.phase, Phase::Provider);
        self.phase = Phase::Tools;
        self.event("turn.progress", json!({"progress":"response-parse"}))
    }

    pub fn plan_answer(
        &mut self,
        reply: &Message,
        presentation: Option<Vec<Value>>,
    ) -> Option<Vec<Value>> {
        let candidate = if let Some(content) = presentation.filter(|c| !c.is_empty()) {
            if reply.finish != Some(FinishReason::Stop)
                || reply.parts.iter().any(|p| {
                    matches!(
                        p.content,
                        vis_llm_providers::canonical::Content::ToolCall(_)
                    )
                })
            {
                return None;
            }
            content
        } else {
            self.prose_content(answer_text(reply)?)
        };
        self.sticky = candidate.clone();
        Some(candidate)
    }

    pub fn empty_limit_next(&self) -> bool {
        self.empty + 1 >= EMPTY_LIMIT
    }

    pub fn settle(
        &mut self,
        step: &mut Step,
        answer: Option<Vec<Value>>,
        gate: AnswerGate,
        active_goal: bool,
    ) -> Settled {
        debug_assert_eq!(self.phase, Phase::Tools);
        let has_answer = answer.is_some();
        if let Some(content) = answer {
            match gate {
                AnswerGate::Accept | AnswerGate::Suspend => {
                    let status = if gate == AnswerGate::Suspend {
                        Status::Suspended
                    } else {
                        Status::Completed
                    };
                    step.answer = Some(content.clone());
                    return Settled::Stop(self.stop(status, content, None));
                }
                AnswerGate::Continue { input, .. } => step.follow_up.extend(input),
            }
        }
        if let Some(fatal) = step.forms.iter().find(|f| f.result.fatal) {
            let error = fatal
                .result
                .error
                .clone()
                .unwrap_or_else(|| "Tool execution failed".into());
            return Settled::Stop(self.fail(error));
        }
        if !step.forms.is_empty() || has_answer {
            self.empty = 0;
        } else {
            self.empty += 1;
        }
        if self.empty >= EMPTY_LIMIT {
            if active_goal {
                let content = self.prose_content(EMPTY_ANSWER.into());
                step.answer = Some(content.clone());
                return Settled::Stop(self.stop(
                    Status::Failed,
                    content,
                    Some(EMPTY_ANSWER.into()),
                ));
            }
            let content = if self.sticky.is_empty() {
                self.prose_content(EMPTY_ANSWER.into())
            } else {
                self.sticky.clone()
            };
            step.answer = Some(content.clone());
            return Settled::Stop(self.stop(Status::Completed, content, None));
        }
        self.phase = Phase::Boundary;
        Settled::Continue
    }

    pub fn fail(&mut self, message: String) -> Outcome {
        let content = vec![
            json!({"id":format!("{}:error",self.turn_id),"type":"error","code":"turn_failed",
            "message":if blank(&message) { "Turn failed".into() } else { bounded(&message) },"retryable":false}),
        ];
        self.stop(Status::Failed, content, Some(message))
    }

    pub fn child_stop(&mut self, reason: &str, session: &str) -> Outcome {
        let report = self
            .sticky
            .iter()
            .filter_map(|block| {
                if block["type"] == "prose" {
                    block["markdown"].as_str()
                } else {
                    None
                }
            })
            .collect::<Vec<_>>()
            .join("\n\n");
        let tail = if blank(&report) {
            format!("The subagent gave no report. Read its work with read_session({session:?}).")
        } else {
            format!("Last report:\n{report}")
        };
        let content = self.prose_content(format!("{reason}\n\n{tail}"));
        self.stop(Status::Failed, content, Some(reason.into()))
    }

    pub fn stop_with_latest(&mut self, status: Status, message: String) -> Outcome {
        let content = if self.sticky.is_empty() {
            self.prose_content(message.clone())
        } else {
            self.sticky.clone()
        };
        self.stop(status, content, Some(message))
    }

    pub fn cancel(&mut self) -> Outcome {
        let content = if self.phase == Phase::Provider {
            trim_nonblank(&self.streams[0].text)
                .map(|s| self.prose_content(s.into()))
                .unwrap_or_else(|| self.sticky.clone())
        } else {
            self.sticky.clone()
        };
        self.stop(Status::Cancelled, content, None)
    }

    pub fn stop(&mut self, status: Status, content: Vec<Value>, error: Option<String>) -> Outcome {
        self.phase = Phase::Terminal;
        Outcome {
            status,
            content,
            error,
            iteration_count: self.iteration,
        }
    }

    pub(crate) fn is_generated_prose(&self, blocks: &[Value]) -> bool {
        matches!(blocks, [block] if block["type"] == "prose" && self.answer_id.as_deref().is_some_and(|id| block["id"] == id))
    }

    pub fn prose_content(&self, markdown: String) -> Vec<Value> {
        let id = self
            .answer_id
            .clone()
            .unwrap_or_else(|| format!("{}:content:{}", self.turn_id, self.iteration));
        vec![json!({"id":id,"type":"prose","markdown":markdown})]
    }

    pub fn event(&self, kind: &'static str, mut payload: Value) -> Event {
        payload["turn_id"] = json!(self.turn_id);
        payload["iteration"] = json!(self.iteration);
        Event::new(kind, payload)
    }

    pub fn close_blocks(&mut self) -> Vec<Event> {
        let mut closed = Vec::new();
        for (stream, phase) in
            self.streams
                .iter_mut()
                .zip(["content", "reasoning", "assistant-prose"])
        {
            if std::mem::take(&mut stream.started) {
                let block_id = format!("{}:{phase}:{}", self.turn_id, self.iteration);
                closed.push(Event::new(
                    "content.block.completed",
                    json!({"turn_id":self.turn_id,"block_id":block_id,"iteration":self.iteration}),
                ));
            }
        }
        closed
    }

    pub fn block_output(&self, index: usize, form: &Form, language: Option<&str>) -> Event {
        let mut payload = form_payload(index, &form.call.id, &form.code, language);
        crate::transcript::add_step_metadata(&mut payload, &form.call);
        form.result.display_fields(&mut payload);
        let stdout = form.result.display_stdout();
        payload["silent"] = json!(stdout.is_none());
        if let Some(stdout) = stdout {
            payload["stdout"] = json!(stdout);
        }
        if let Some(error) = &form.result.error {
            payload["error"] = json!(bounded(error));
        }
        if let Some(started) = form.started_at {
            payload["duration_ms"] = json!(form.finished_at.saturating_sub(started));
        }
        self.event("block.output", payload)
    }
}

pub(crate) fn form_payload(index: usize, id: &str, source: &str, language: Option<&str>) -> Value {
    let mut payload = json!({"form_index":index,"code":source});
    if !id.is_empty() {
        payload["tool_call_id"] = json!(id);
    }
    crate::transcript::block_display(&mut payload, source, language);
    payload
}

pub(crate) fn bounded(s: &str) -> String {
    s.chars().take(2000).collect()
}

#[cfg(test)]
mod title_tests {
    use super::*;

    #[test]
    fn preview_the_first_tool_before_its_arguments() {
        let mut state = Reducer::new("turn".into(), 0);
        state.begin(false, "model").unwrap();
        let start = |index| StreamEvent::ToolCallStart {
            index,
            id: format!("call-{index}"),
            name: "py3".into(),
        };
        let events = state.stream(start(3), true);
        assert_eq!(events.len(), 1);
        assert_eq!(events[0].kind, "block.preview");
        assert_eq!(
            events[0].payload,
            json!({"turn_id":"turn","iteration":1,"form_index":0})
        );
        assert!(state.stream(start(4), true).is_empty());
        state.clear_partial();
        assert_eq!(state.stream(start(3), true).len(), 1);
    }

    #[test]
    fn native_titles_only_replace_the_initial_wait() {
        let title = || StreamEvent::ThinkingTitle {
            text: "Checking orders".into(),
        };
        let mut state = Reducer::new("turn".into(), 0);
        state.begin(false, "claude-sonnet-5-6").unwrap();
        let events = state.stream(title(), true);
        assert_eq!(events.len(), 1);
        assert_eq!(events[0].kind, "turn.progress");
        assert_eq!(events[0].payload["phrase"], "Checking orders");
        state.progress_prose("One duplicate.");
        assert!(state.stream(title(), true).is_empty());
        let mut resumed = Reducer::new("turn".into(), 1);
        resumed.begin(false, "claude-opus-5-6").unwrap();
        assert!(resumed.stream(title(), true).is_empty());
    }
}
