//! Pure decisions for an active turn. No provider, guest or store calls.

use crate::{
    driver::ClaimRefusal,
    queue::{Event, Status, blank},
    transcript::{Step, answer_text, trim_nonblank},
};
use serde_json::{Value, json};
use vis_llm_providers::canonical::{FinishReason, Message, StreamEvent};

pub const EMPTY_LIMIT: u8 = 3;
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
    preview_sent: bool,
    sticky: Vec<Value>,
    answer_id: Option<String>,
    /// Answer text of the running request: a cancel keeps it.
    answer: String,
}

/// What one provider event adds to the open step.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Streamed {
    /// Text of `thinking` or `assistant_prose`.
    Text(&'static str, String),
    /// The model started to write its first tool call.
    Preview,
}

impl Reducer {
    pub fn new(turn_id: String, settled_iterations: u64) -> Self {
        Self {
            turn_id,
            iteration: settled_iterations,
            phase: Phase::Boundary,
            empty: 0,
            repeat: 0,
            preview_sent: false,
            sticky: Vec::new(),
            answer_id: None,
            answer: String::new(),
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
        self.preview_sent = false;
        self.answer.clear();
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

    /// Give the step the new text of a provider event.
    pub fn stream(&mut self, event: StreamEvent, expose_reply_prose: bool) -> Option<Streamed> {
        if self.phase != Phase::Provider {
            return None;
        }
        match event {
            StreamEvent::TextDelta { text, .. } => expose_reply_prose.then(|| {
                self.answer.push_str(&text);
                Streamed::Text("assistant_prose", text)
            }),
            StreamEvent::ThinkingDelta { text, .. } => Some(Streamed::Text("thinking", text)),
            // Provider indices include prose and thinking. Preview only the first
            // form, without exposing partial arguments or claiming execution.
            StreamEvent::ToolCallStart { .. } if !self.preview_sent && expose_reply_prose => {
                self.preview_sent = true;
                Some(Streamed::Preview)
            }
            _ => None,
        }
    }

    pub fn recover_iteration(&mut self) {
        self.clear_partial();
        self.empty = 0;
        self.phase = Phase::Boundary;
    }

    pub fn clear_partial(&mut self) {
        self.preview_sent = false;
        self.answer.clear();
    }

    pub(crate) fn set_answer_id(&mut self, id: Option<String>) {
        self.answer_id = id;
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
            let content = if active_goal || self.sticky.is_empty() {
                self.prose_content(EMPTY_ANSWER.into())
            } else {
                self.sticky.clone()
            };
            step.answer = Some(content.clone());
            return Settled::Stop(self.stop(Status::Failed, content, Some(EMPTY_ANSWER.into())));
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

    pub fn child_stop(&mut self, refusal: ClaimRefusal, session: &str) -> Outcome {
        let (status, reason) = match refusal {
            ClaimRefusal::Cancelled => (
                Status::Cancelled,
                "The leader cancelled this subagent. It can continue it with a ping.",
            ),
            ClaimRefusal::Missing => (Status::Failed, "This subagent no longer exists."),
        };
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
        let error = (status == Status::Failed).then(|| reason.into());
        self.stop(status, content, error)
    }

    pub fn cancel(&mut self) -> Outcome {
        let content = if self.phase == Phase::Provider {
            trim_nonblank(&self.answer)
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
}

pub(crate) fn form_payload(id: &str, source: &str, language: Option<&str>) -> Value {
    let mut payload = json!({"code":source});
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
mod preview_tests {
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
        assert_eq!(state.stream(start(3), true), Some(Streamed::Preview));
        assert_eq!(state.stream(start(4), true), None);
        state.clear_partial();
        assert_eq!(state.stream(start(3), true), Some(Streamed::Preview));
    }
}
