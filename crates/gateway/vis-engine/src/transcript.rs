//! Settled turn items and their model replay.

mod fault_line;
mod fold_call;
mod fold_cut;
mod mixed_fold;
pub use mixed_fold::project_mixed_folds;

use crate::stdout::{preview, without_tables};
use crate::{
    fold::{Intent, Scope, TransportReason, Visibility},
    queue::{Status, Turn, blank, whitespace},
};
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use std::{
    borrow::Cow,
    collections::{HashMap, hash_map::Entry},
};
use vis_contract::{
    activity::Projection,
    calls::{StoredCall, Unfinished},
    content::Block,
    nullable::Nullable,
    runtime::BlockKind,
    steps::{FaultDetail, StepBlock},
};
use vis_gateway_core::tool_output::inline;
use vis_llm_providers::canonical::{
    Content, FinishReason, GeneratedImage, Message, MessageKind, ModelFallback, Parts, Role, Route,
    ToolCall, Usage,
};

/// The routing event of a provider that answered with another model after a refusal.
#[derive(Serialize)]
#[serde(rename_all = "kebab-case")]
struct FallbackEvent<'a> {
    #[serde(rename = "event/type")]
    kind: &'static str,
    reason: &'static str,
    from_model: &'a str,
    to_model: &'a str,
    #[serde(skip_serializing_if = "Option::is_none")]
    category: Option<&'a str>,
}

pub fn text_message(role: Role, text: impl Into<String>) -> Message {
    Message::new(role, vec![Content::Text { text: text.into() }.into()])
}

/// What the model reads in place of the result of a call that has none.
fn notice(state: Unfinished) -> &'static str {
    match state {
        Unfinished::Interrupted => {
            "Interrupted: the turn stopped while this call was running. It may have partly run. Check its effects before you run it again."
        }
        Unfinished::NotRun => "Not run: the turn stopped before this call started.",
    }
}

#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
pub struct ToolResult {
    /// All output, or the output so far of a call that was interrupted.
    pub stdout: Option<String>,
    /// A tool error is model input. A fatal error also ends the turn.
    pub error: Option<String>,
    /// Where the code failed.
    #[serde(
        default,
        deserialize_with = "vis_contract::open::or_default",
        skip_serializing_if = "Option::is_none"
    )]
    pub result_detail: Option<FaultDetail>,
    pub fatal: bool,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub unfinished: Option<Unfinished>,
    #[serde(default, skip_serializing_if = "is_false")]
    pub is_timeout: bool,
    #[serde(default, skip_serializing_if = "is_false")]
    pub is_repaired: bool,
    /// Formatted display source from the runtime, not the execution source.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub display_code: Option<String>,
    pub attachments: Vec<Value>,
    /// The final form snapshot for replay. Live row changes belong to the Activity port.
    #[serde(
        default,
        deserialize_with = "vis_contract::open::or_default",
        skip_serializing_if = "Option::is_none"
    )]
    pub activity: Option<Projection>,
    /// An owner-supplied model projection when raw stdout is not the replay text.
    pub model_text: Option<String>,
    /// Folds that the block completed. Session usage counts them.
    #[serde(default, skip_serializing_if = "is_zero")]
    pub fold_count: u64,
    /// UTF-8 bytes inside the committed gist literal in the original block.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub fold_span: Option<std::ops::Range<usize>>,
}

fn is_false(value: &bool) -> bool {
    !*value
}

fn is_zero(value: &u64) -> bool {
    *value == 0
}

impl ToolResult {
    /// True when the provider gets the result as an error.
    fn is_error(&self) -> bool {
        self.error.is_some() || self.unfinished.is_some()
    }

    /// One bounded stdout for the live wire and the saved transcript.
    pub fn display_stdout(&self) -> Option<Cow<'_, str>> {
        self.stdout
            .as_deref()
            .map(|raw| raw.trim_end_matches(whitespace))
            .filter(|text| !blank(text))
            .map(|text| inline(text).0)
    }

    pub fn replay_text(&self) -> String {
        if let Some(text) = &self.model_text {
            return text.clone();
        }
        self.replay_stdout(|_| None)
    }

    pub(crate) fn replay_stdout(&self, count: impl Fn(&str) -> Option<u64>) -> String {
        let stdout = self
            .stdout
            .as_deref()
            .map(|text| {
                without_tables(text).map_or_else(
                    || preview(text, &count).into_owned(),
                    |text| preview(&text, &count).into_owned(),
                )
            })
            .filter(|text| !blank(text));
        let error = self
            .error
            .as_deref()
            .or_else(|| self.unfinished.map(notice));
        match (stdout, error) {
            (Some(out), Some(err)) => format!("{out}\n{err}"),
            (_, Some(err)) => err.to_owned(),
            (Some(out), None) => out,
            _ => String::new(),
        }
    }
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct Form {
    pub call: ToolCall,
    pub code: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub display_language: Option<String>,
    // A step saved before the rename must still resume its turn after an update.
    #[serde(alias = "started_at_ms")]
    pub started_at: Option<u64>,
    #[serde(alias = "finished_at_ms")]
    pub finished_at: u64,
    pub result: ToolResult,
}

/// Give `block` what a call shows before it runs: its code and its id.
pub(crate) fn call_block(block: &mut StepBlock, id: &str, source: &str, language: Option<&str>) {
    block.code = Nullable::Value(source.to_owned());
    block.block_kind = Some(BlockKind::Code);
    block.tool_call_id = Some(id).filter(|id| !id.is_empty()).map(str::to_owned);
    let language = language.filter(|value| !blank(value));
    block.display_language = language.map(str::to_owned);
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct Step {
    pub position: u64,
    pub turn_position: Option<u64>,
    pub result_delta: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub duration_ms: Option<u64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub model_duration_ms: Option<u64>,
    pub no_output_text: Option<String>,
    pub assistant: Message,
    /// A native host stores these separately in the iteration transaction.
    #[serde(skip)]
    pub generated_images: Vec<GeneratedImage>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub assistant_prose: Option<String>,
    pub forms: Vec<Form>,
    pub usage: Option<Usage>,
    pub selected_route: Option<Route>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub model_fallback: Option<ModelFallback>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub routing_trace: Vec<Value>,
    /// Vis account id the step ran on; None is the provider's primary account.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub account: Option<String>,
    pub input: Vec<Message>,
    pub follow_up: Vec<Message>,
    #[serde(default, deserialize_with = "vis_contract::open::or_default")]
    pub answer: Option<Vec<Block>>,
    /// A typed presentation selected by the policy, not the final answer itself.
    #[serde(
        default,
        deserialize_with = "vis_contract::open::or_default",
        skip_serializing_if = "Option::is_none"
    )]
    pub presentation: Option<Vec<Block>>,
    pub error: Option<String>,
}

impl Step {
    pub fn is_llm_fallback(&self) -> bool {
        self.model_fallback.is_some()
            || !self.routing_trace.is_empty()
            || self
                .selected_route
                .as_ref()
                .zip(self.assistant.origin.as_deref())
                .is_some_and(|(selected, actual)| selected != actual)
    }

    /// Combine gateway routing with a fallback reported by the provider.
    pub fn routing_events(&self) -> Vec<Value> {
        let mut events = self.routing_trace.clone();
        if let Some(fallback) = &self.model_fallback {
            events.push(json!(FallbackEvent {
                kind: "llm.routing/model-fallback",
                reason: "refusal",
                from_model: &fallback.from,
                to_model: &fallback.to,
                category: fallback.category.as_deref(),
            }));
        }
        events
    }

    /// The calls for the transcript store. Clients get `step_view::form_block`.
    pub fn stored_calls(&self) -> Vec<StoredCall> {
        let scope = self.turn_position.map(|turn| {
            Scope {
                turn,
                iteration: self.position,
            }
            .to_string()
        });
        let origin = self.assistant.origin.as_deref();
        let route = origin.or(self.selected_route.as_ref());
        let model = route.map(|route| route.model.clone());
        let stored = |form: &Form| {
            let result = form.result.clone();
            StoredCall {
                src: Some(form.code.clone()),
                tag: Some("observation".into()),
                block_kind: Some(BlockKind::Code),
                tool_call_id: Some(form.call.id.clone()),
                tool_name: Some(form.call.name.clone()),
                scope: scope.clone(),
                llm_model: model.clone(),
                duration_ms: form
                    .started_at
                    .map(|started| form.finished_at.saturating_sub(started)),
                display_language: form.display_language.clone().filter(|label| !blank(label)),
                stdout: result.stdout,
                model_text: result.model_text,
                error: result.error,
                display_code: result.display_code,
                result_detail: result.result_detail,
                unfinished: result.unfinished,
                is_timeout: result.is_timeout,
                fold_count: result.fold_count,
                fold_span: result.fold_span.filter(|_| result.fold_count > 0),
                activity: result.activity,
                ..StoredCall::default()
            }
        };
        self.forms.iter().map(stored).collect()
    }

    pub fn thinking(&self) -> Option<String> {
        let text: String = self
            .assistant
            .parts
            .iter()
            .filter_map(|p| match &p.content {
                Content::Thinking {
                    text,
                    redacted: false,
                    ..
                } => Some(text.as_str()),
                _ => None,
            })
            .collect();
        trim_nonblank(&text)
            .filter(|s| Some(*s) != self.assistant_prose.as_deref())
            .map(str::to_owned)
    }

    /// Recompute live facts on retry rather than replaying an unconfirmed draft.
    pub fn clear_context_input(&mut self) {
        self.input
            .retain(|msg| msg.parts.context_iteration().is_none());
    }

    /// Across turns, use stable call IDs and do not replay opaque thinking.
    pub fn replay(&self, target: Option<&Route>, old_turn: Option<u64>) -> Vec<Message> {
        let mut out = self.input.clone();
        let mut assistant = self.assistant.clone();
        let same_route = target.is_some() && assistant.origin.as_deref() == target;
        if old_turn.is_some() || !same_route {
            out.retain(|message| message.parts.kind() != Some(MessageKind::PressureHint));
        }
        let mut calls = 0;
        // A provider refuses each later request that has a call name it does not allow.
        // Such a name is a mistake of the model: only this step goes out as text.
        let named = assistant.parts.iter().all(|p| {
            p.content.call().is_none_or(|call| {
                calls += 1;
                sendable(&call.name)
            })
        });
        let paired = named && calls == self.forms.len();
        let mut ordinal = 0;
        let mut results = Vec::new();
        let mut receipts = Vec::new();
        let mut fold_span = None;
        assistant.parts.retain_mut(|p| match &mut p.content {
            Content::Thinking { .. } => old_turn.is_none() && same_route && paired,
            Content::ToolCall(call) if paired => {
                let Some(form) = self.forms.get(ordinal) else {
                    return false;
                };
                if let Some(turn) = old_turn {
                    call.id = format!("vis_t{turn}_i{}_{ordinal}", self.position);
                }
                ordinal += 1;
                if form.fold_only() {
                    receipts.push(form);
                    return false;
                }
                if self.forms.len() == 1
                    && form.result.fold_count == 1
                    && !form.result.is_error()
                    && !form.result.fatal
                    && !form.result.is_timeout
                    && !form.result.is_repaired
                    && let Some(span) = &form.result.fold_span
                    && mixed_fold::source(&mut call.input).as_deref() == Some(&form.code)
                {
                    fold_span = Some(span.clone());
                }
                let mut text = form.replay_text();
                let is_error = form.result.is_error();
                if blank(&text) && is_error {
                    // Anthropic refuses an error result without text.
                    text = "The call failed without a message.".into();
                }
                if blank(&text) {
                    text = self.no_output_text.clone().unwrap_or_default();
                } else if let Some(turn) = old_turn.or(self.turn_position) {
                    text = format!("# t{turn}/i{}\n{text}", self.position);
                }
                if results.is_empty()
                    && let Some(delta) = &self.result_delta
                {
                    if !text.is_empty() {
                        text.push_str("\n\n");
                    }
                    text.push_str(delta);
                }
                results.push(
                    Content::ToolResult {
                        id: call.id.clone(),
                        text,
                        is_error,
                    }
                    .into(),
                );
                true
            }
            Content::ToolCall(_) => false,
            Content::Text { text } => !blank(text),
            _ => true,
        });
        let last = assistant
            .parts
            .iter()
            .rposition(|p| !matches!(p.content, Content::Thinking { .. }));
        if let Some(last) = last {
            if !receipts.is_empty() {
                // A removed call must not leave a trailing thinking block.
                assistant.parts.truncate(last + 1);
            }
            let kind = if results.is_empty() {
                MessageKind::AssistantResponse
            } else {
                MessageKind::ToolCall
            };
            out.push(assistant.with_kind(kind));
        }
        let protected = self.input.iter().chain(&self.follow_up).any(|message| {
            message.parts.context_iteration().is_none()
                && message.parts.kind() != Some(MessageKind::PressureHint)
                && !message.parts.is_empty()
        });
        if !results.is_empty() {
            let mut message = Message::new(Role::User, results).with_kind(MessageKind::ToolResult);
            if let Some(span) = fold_span {
                message.parts.mark_fold_span(span);
            }
            if protected {
                message.parts.mark_protected_step();
            }
            if let Some(turn) = old_turn.or(self.turn_position) {
                message.parts.mark_result_scope(turn, self.position);
            }
            out.push(message);
        } else if !paired && !self.forms.is_empty() {
            let text = self
                .forms
                .iter()
                .filter_map(|f| {
                    if f.fold_only() {
                        receipts.push(f);
                        return None;
                    }
                    let source: String = f
                        .code
                        .chars()
                        .take(if f.result.is_error() {
                            2000
                        } else {
                            usize::MAX
                        })
                        .collect();
                    let result = f.replay_text();
                    Some(if source.is_empty() {
                        result
                    } else {
                        format!("```\n{source}\n```\n{result}")
                    })
                })
                .collect::<Vec<_>>()
                .join("\n\n");
            let header = old_turn
                .or(self.turn_position)
                .map_or_else(String::new, |turn| {
                    format!("# t{turn}/i{}\n", self.position)
                });
            let delta = self
                .result_delta
                .as_ref()
                .map_or_else(String::new, |s| format!("\n\n{s}"));
            if receipts.len() < self.forms.len() || !delta.is_empty() {
                let mut replay = text_message(Role::User, format!("{header}{text}{delta}"));
                replay.parts.mark_tool_replay();
                if protected {
                    replay.parts.mark_protected_step();
                }
                out.push(replay);
            }
        } else if let Some(delta) = &self.result_delta {
            out.push(text_message(Role::User, delta).with_kind(MessageKind::ContextUpdate));
        }
        for form in receipts {
            let mut text = form.receipt();
            if blank(&text) {
                if !out.last().is_some_and(|m| m.role == Role::Assistant) {
                    continue;
                }
                // Progress prose alone would be an assistant prefill.
                text = "folded".into();
            }
            let mut receipt = text_message(Role::User, text);
            receipt.parts.mark_tool_replay();
            receipt.parts.mark_protected_step();
            out.push(receipt);
        }
        out.extend(self.follow_up.clone());
        out
    }
}

/// The names that every provider accepts for a tool call.
fn sendable(name: &str) -> bool {
    (1..=64).contains(&name.len())
        && name
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'_' | b'-'))
}

/// The supplied history must be a settled store snapshot. The current turn is not replayed.
pub fn prior_turn(
    turn: &Turn,
    steps: &[Step],
    current_position: u64,
    target: Option<&Route>,
) -> Vec<Message> {
    project_history(&[(turn, steps)], &[], current_position, target, &[])
}

/// Rebuild prior boundaries and current steps in send order. A newer gist that
/// covers an older one takes its place. A fold never changes saved history.
pub fn project_history(
    history: &[(&Turn, &[Step])],
    current_steps: &[Step],
    current_position: u64,
    target: Option<&Route>,
    ledger: &[Intent],
) -> Vec<Message> {
    let mut messages = Vec::new();
    let mut shown = vec![false; ledger.len()];
    let visible = Visibility::new(ledger);
    for (turn, steps) in history {
        let Some(pos) = turn.position.filter(|p| *p < current_position) else {
            continue;
        };
        if matches!(
            turn.status,
            Status::Streaming | Status::Queued | Status::Sent
        ) {
            continue;
        }
        if let Some(owner) = visible.owner_index(pos, None) {
            push_gist(&mut messages, &mut shown, &visible, owner);
            // A newer step-level fold can retain its own new gist.
            for step in *steps {
                if let Some(owner) = visible.owner_index(
                    pos,
                    Some(Scope {
                        turn: pos,
                        iteration: step.position,
                    }),
                ) {
                    push_gist(&mut messages, &mut shown, &visible, owner);
                }
            }
            continue;
        }
        let request = &turn.presentation.request;
        messages.push(if turn.council_entry_id.is_some() {
            text_message(Role::User, request).with_kind(MessageKind::CouncilMessage)
        } else {
            crate::goal::request_message(request)
        });
        for step in *steps {
            if let Some(owner) = visible.owner_index(
                pos,
                Some(Scope {
                    turn: pos,
                    iteration: step.position,
                }),
            ) {
                push_gist(&mut messages, &mut shown, &visible, owner);
            } else if step.answer.is_none() {
                messages.extend(step.replay(target, Some(pos)));
            }
        }
        messages.extend(turn_ending(turn));
    }
    let replays: Vec<_> = replay_current(current_steps, target).collect();
    finish_replay(
        &mut messages,
        &mut shown,
        current_steps.iter().zip(&replays),
        current_position,
        &visible,
    );
    project_mixed_folds(&mut messages, &visible, &shown);
    messages
}

/// The messages of each step of the running turn.
pub(crate) fn replay_current(
    steps: &[Step],
    target: Option<&Route>,
) -> impl Iterator<Item = Vec<Message>> {
    steps.iter().map(move |step| step.replay(target, None))
}

/// Append the current steps, each with its replay.
pub(crate) fn finish_replay<'a>(
    messages: &mut Vec<Message>,
    shown: &mut [bool],
    steps: impl ExactSizeIterator<Item = (&'a Step, &'a Vec<Message>)>,
    position: u64,
    visible: &Visibility<'_>,
) -> Vec<(u64, std::ops::Range<usize>)> {
    let mut spans = Vec::with_capacity(steps.len());
    for (step, replay) in steps {
        let start = messages.len();
        if let Some(owner) = visible.owner_index(
            position,
            Some(Scope {
                turn: position,
                iteration: step.position,
            }),
        ) {
            // A fold replaces the calls of the step, not the words of the user.
            messages.extend(
                step.input
                    .iter()
                    .filter(|message| message.parts.kind() == Some(MessageKind::UserRequest))
                    .cloned(),
            );
            push_gist(messages, shown, visible, owner);
        } else {
            messages.extend_from_slice(replay);
        }
        spans.push((step.position, start..messages.len()));
    }

    // A retry can drop just one pair. Mark every result sharing its scope
    // while prior and current replay are still complete.
    let mut first = HashMap::new();
    for message in messages {
        let Some(scope) = message.parts.result_scope() else {
            continue;
        };
        if visible.is_receipt(Scope {
            turn: scope.0,
            iteration: scope.1,
        }) {
            message.parts.mark_protected_step();
            continue;
        }
        match first.entry(scope) {
            Entry::Vacant(slot) => {
                slot.insert(&mut message.parts);
            }
            Entry::Occupied(mut slot) => {
                slot.get_mut().mark_protected_step();
                message.parts.mark_protected_step();
            }
        }
    }
    spans
}

fn push_gist(
    messages: &mut Vec<Message>,
    shown: &mut [bool],
    visible: &Visibility<'_>,
    owner: usize,
) {
    if let Some(sent) = shown.get_mut(owner)
        && !std::mem::replace(sent, true)
        && let Some(message) = visible.intents().get(owner).and_then(fold_message)
    {
        messages.push(message);
    }
}

/// Keep memory at the folded span. Its wire role grants no system authority.
pub fn fold_message(owner: &Intent) -> Option<Message> {
    let gist = owner.gist.as_ref()?;
    let kind = match owner.compaction {
        None => MessageKind::FoldSummary,
        Some(TransportReason::OperatingBudget) => MessageKind::ProactiveSummary,
        Some(TransportReason::Overflow) => MessageKind::EmergencySummary,
    };
    Some(
        text_message(
            Role::User,
            format!("[Working memory: {}]\n{gist}", owner.keys()),
        )
        .with_kind(kind),
    )
}

fn turn_ending(turn: &Turn) -> Vec<Message> {
    let mut messages = Vec::new();
    if let Some(text) = turn
        .content
        .as_ref()
        .map(|blocks| {
            let words: Vec<_> = blocks.iter().filter_map(Block::words).collect();
            words.join("\n\n")
        })
        .filter(|s| !blank(s))
    {
        messages
            .push(text_message(Role::Assistant, text).with_kind(MessageKind::AssistantResponse));
    }
    if matches!(turn.status, Status::Cancelled | Status::Interrupted) {
        messages.push(
            text_message(Role::User, "The previous turn was interrupted.")
                .with_kind(MessageKind::RuntimeNotice),
        );
    }
    messages
}

/// Replace the arguments of each call that Vis cannot run as they are.
pub fn normalize_calls(parts: &mut Parts) {
    for index in 0..parts.len() {
        let call = parts.get(index).and_then(|part| part.content.call());
        let Some(Cow::Owned(input)) = call.map(|call| call_input(&call.input)) else {
            continue;
        };
        // The provider keeps the same parts for its next request, so a write copies them.
        if let Some(part) = parts.get_mut(index)
            && let Content::ToolCall(call) = &mut part.content
        {
            call.input = input;
        }
    }
}

/// The arguments of a call without what a model can leave in them from its call format.
pub(crate) fn call_input(input: &Value) -> Cow<'_, Value> {
    if !input.is_object() {
        return Cow::Owned(json!({}));
    }
    if is_normal(input) {
        return Cow::Borrowed(input);
    }
    let mut input = input.clone();
    normalize_value(&mut input);
    Cow::Owned(input)
}

/// Whether `normalize_value` changes nothing.
fn is_normal(value: &Value) -> bool {
    match value {
        Value::Object(map) => map.iter().all(|(key, value)| {
            !value.as_str().is_some_and(protocol_leak)
                && plain_key(key).is_none()
                && is_normal(value)
        }),
        Value::Array(values) => values.iter().all(is_normal),
        Value::Null | Value::Bool(_) | Value::Number(_) | Value::String(_) => true,
    }
}

/// The name in a key such as `:name`.
fn plain_key(key: &str) -> Option<&str> {
    key.strip_prefix(':').filter(|name| {
        let first = name.chars().next();
        first.is_some_and(|first| first.is_alphabetic() || first == '_')
    })
}

fn normalize_value(value: &mut Value) {
    match value {
        Value::Object(map) => {
            *map = std::mem::take(map)
                .into_iter()
                .filter_map(|(key, mut value)| {
                    if value.as_str().is_some_and(protocol_leak) {
                        return None;
                    }
                    normalize_value(&mut value);
                    let key = plain_key(&key).map(str::to_owned).unwrap_or(key);
                    Some((key, value))
                })
                .collect();
        }
        Value::Array(values) => values.iter_mut().for_each(normalize_value),
        _ => {}
    }
}

fn protocol_leak(s: &str) -> bool {
    s.trim_matches(|c: char| c.is_ascii_whitespace())
        .strip_prefix("</")
        .and_then(|s| s.strip_suffix('>'))
        .is_some_and(|tag| {
            ["invoke", "parameter", "function_calls", "function_results"]
                .iter()
                .any(|end| {
                    tag.strip_suffix(end).is_some_and(|prefix| {
                        prefix
                            .bytes()
                            .all(|b| b.is_ascii_alphanumeric() || b"_:.-".contains(&b))
                    })
                })
        })
}

pub(crate) fn trim_nonblank(s: &str) -> Option<&str> {
    let s = s.trim_matches(|c| c <= ' ');
    (!blank(s)).then_some(s)
}

pub fn answer_text(message: &Message) -> Option<String> {
    if message.finish != Some(FinishReason::Stop)
        || message
            .parts
            .iter()
            .any(|p| matches!(p.content, Content::ToolCall(_)))
    {
        return None;
    }
    let text = message
        .parts
        .iter()
        .filter_map(|p| match &p.content {
            Content::Text { text } => Some(text.as_str()),
            _ => None,
        })
        .collect::<String>();
    trim_nonblank(&text).map(str::to_owned)
}

pub(crate) fn progress_prose(
    assistant: &Message,
    sources: impl Iterator<Item = String>,
) -> Option<String> {
    let text: String = assistant
        .parts
        .iter()
        .filter_map(|p| match &p.content {
            Content::Text { text } => Some(text.as_str()),
            _ => None,
        })
        .collect();
    let text = trim_nonblank(&text)?;
    let source = sources.collect::<Vec<_>>().join("\n");
    if text
        .chars()
        .filter(|c| !c.is_ascii_whitespace())
        .eq(source.chars().filter(|c| !c.is_ascii_whitespace()))
    {
        return None;
    }
    let mut remainder = text;
    while let Some((before, after)) = remainder.split_once("```") {
        if !blank(before) {
            return Some(text.into());
        }
        if let Some((_, rest)) = after.split_once("```") {
            remainder = rest;
        } else {
            return Some(text.into());
        }
    }
    (!blank(remainder)).then(|| text.into())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn tool_step() -> Step {
        let call = ToolCall {
            id: "a".into(),
            name: "run".into(),
            input: json!({}),
        };
        serde_json::from_value(json!({
            "position": 2, "turn_position": 3, "input": [], "follow_up": [],
            "assistant": Message::new(Role::Assistant, vec![Content::ToolCall(call.clone()).into()]),
            "forms": [{"call": call, "code": "", "finished_at": 1, "result": ToolResult::default()}]
        }))
        .unwrap()
    }

    #[test]
    fn only_a_wrong_call_copies_the_parts_of_a_reply() {
        for (input, wanted) in [
            (
                json!({"code":"a = ':b'","list":["</invoke>",{"b":null}],":":1}),
                None,
            ),
            (json!({":code":"a"}), Some(json!({"code":"a"}))),
            (
                json!({"code":"a","list":[{"b":"</invoke>"}]}),
                Some(json!({"code":"a","list":[{}]})),
            ),
            (json!("code"), Some(json!({}))),
        ] {
            let call = ToolCall {
                id: "a".into(),
                name: "run".into(),
                input: input.clone(),
            };
            let sent = Parts::from(vec![Content::ToolCall(call).into()]);
            let mut parts = sent.clone();
            normalize_calls(&mut parts);
            assert_eq!(std::ptr::eq(&*parts, &*sent), wanted.is_none(), "{input}");
            let call = parts[0].content.call().unwrap();
            assert_eq!(call.input, wanted.unwrap_or(input));
        }
    }

    #[test]
    fn a_committed_fold_replays_only_memory_and_any_printed_receipt() {
        for (code, receipt) in [
            (r#"await fold_session("t3/i1", "only gist")"#, None),
            (
                "print(await fold_session('t3/i1', gist='only gist'))",
                Some("folded t3/i1"),
            ),
        ] {
            let mut first = tool_step();
            first.position = 1;
            let mut step = fold_step(code);
            step.forms[0].result.stdout = receipt.map(str::to_string);
            step.result_delta = Some("queue changed".into());
            step.input.push(text_message(Role::User, "queued input"));
            step.follow_up.push(text_message(Role::User, "follow up"));
            step.assistant.parts.insert(
                0,
                Content::Text {
                    text: "progress".into(),
                }
                .into(),
            );
            let intent = serde_json::from_value(json!({
                "issued_turn":3,"issued_iteration":2,"scopes":["t3/i1"],"gist":"only gist"
            }))
            .unwrap();
            let messages = project_history(&[], &[first, step.clone()], 3, None, &[intent]);
            let sent = serde_json::to_string(&messages).unwrap();
            assert_eq!(sent.matches("only gist").count(), 1, "{sent}");
            assert!(sent.contains("[Working memory: t3/i1]"));
            assert!(!sent.contains("fold_session"));
            for expected in ["queued input", "progress", "queue changed", "follow up"] {
                assert_eq!(sent.matches(expected).count(), 1, "{sent}");
            }
            assert_eq!(
                sent.matches("folded t3/i1").count(),
                usize::from(receipt.is_some())
            );
            assert_eq!(step.stored_calls()[0].src.as_deref(), Some(code));
            let block = crate::step_view::form_block("b".into(), 0, &step.forms[0]);
            assert_eq!(block.code.value().unwrap(), code);
        }
    }

    #[test]
    fn pressure_is_bound_to_the_same_turn_and_route() {
        let mut step = tool_step();
        let route = Route {
            provider: "anthropic-coding-plan".into(),
            model: "claude-opus-5-6".into(),
        };
        step.assistant.origin = Some(route.clone().into());
        step.input
            .push(text_message(Role::User, "pressure").with_kind(MessageKind::PressureHint));
        let has_hint = |target, turn| {
            step.replay(target, turn)
                .iter()
                .any(|m| m.parts.kind() == Some(MessageKind::PressureHint))
        };
        assert!(has_hint(Some(&route), None));
        assert!(!has_hint(None, None));
        assert!(!has_hint(Some(&route), Some(1)));
    }

    fn fold_step(code: &str) -> Step {
        let mut step = tool_step();
        let form = &mut step.forms[0];
        form.code = code.into();
        form.call.name = "py3".into();
        form.call.input = json!({"code":code});
        form.result.fold_count = 1;
        step.assistant = Message::new(
            Role::Assistant,
            vec![Content::ToolCall(form.call.clone()).into()],
        );
        step
    }

    #[test]
    fn a_fold_after_progress_does_not_leave_trailing_thinking_or_prefill() {
        let mut step = fold_step("await fold_session('t3/i1', 'gist')");
        let route = Route {
            provider: "anthropic".into(),
            model: "test".into(),
        };
        step.assistant.origin = Some(route.clone().into());
        step.assistant.parts.insert(
            0,
            Content::Text {
                text: "progress".into(),
            }
            .into(),
        );
        step.assistant.parts.insert(
            1,
            Content::Thinking {
                text: "plan".into(),
                signature: Some("signed".into()),
                redacted: false,
            }
            .into(),
        );
        let sent = step.replay(Some(&route), None);
        assert_eq!(sent.len(), 2);
        assert_eq!(sent[0].parts.len(), 1);
        assert!(matches!(&sent[0].parts[0].content, Content::Text { text } if text == "progress"));
        assert_eq!(sent[1].role, Role::User);
        assert!(sent[1].parts.is_tool_replay());
    }

    #[test]
    fn a_silent_fold_leaves_sibling_calls_paired_with_their_results() {
        let mut step = fold_step("await fold_session('t3/i1', 'gist')");
        assert!(step.replay(None, None).is_empty());
        step.result_delta = Some("queue changed".into());
        let mut sibling = tool_step().forms.remove(0);
        sibling.call.id = "b".into();
        sibling.result.stdout = Some("42".into());
        step.assistant
            .parts
            .push(Content::ToolCall(sibling.call.clone()).into());
        step.forms.push(sibling);

        for (turn, expected) in [(None, "b"), (Some(3), "vis_t3_i2_1")] {
            let messages = step.replay(None, turn);
            assert_eq!(messages.len(), 2);
            assert_eq!(messages[0].parts.len(), 1);
            assert_eq!(messages[1].parts.len(), 1);
            assert!(
                matches!(&messages[0].parts[0].content, Content::ToolCall(c) if c.id == expected)
            );
            assert!(
                matches!(&messages[1].parts[0].content, Content::ToolResult { id, text, .. }
                if id == expected && text == "# t3/i2\n42\n\nqueue changed")
            );
        }
    }

    #[test]
    fn a_mixed_fold_needs_one_visible_commit_on_its_own_step() {
        let code = "work()\nawait fold_session('t3/i1', 'first finding')";
        let mut first = tool_step();
        first.position = 1;
        let mut step = fold_step(code);
        let intent: Intent = serde_json::from_value(json!({
            "issued_turn":3,"issued_iteration":2,"scopes":["t3/i1"],"gist":"first finding"
        }))
        .unwrap();
        let later = Intent {
            issued_iteration: Some(3),
            gist: Some("new result".into()),
            ..intent.clone()
        };
        let replay = |step: &Step, ledger: &[Intent]| {
            let messages = project_history(&[], &[first.clone(), step.clone()], 3, None, ledger);
            serde_json::to_string(&messages).unwrap()
        };
        let one = std::slice::from_ref(&intent);
        // Old rows and calls through a helper have no evidence.
        let told = "folded t3/i1";
        let whole = |sent: &str| sent.contains("fold_session") && !sent.contains(told);
        assert!(whole(&replay(&step, one)));
        let start = code.find("first finding").unwrap();
        step.forms[0].result.fold_span = Some(start..start + "first finding".len());
        let cut = replay(&step, one);
        assert!(cut.contains("work()") && !cut.contains("fold_session"));
        assert_eq!(cut.matches("first finding").count(), 1);
        assert_eq!(cut.matches(told).count(), 1);
        // A printed receipt already says it.
        let mut printed = step.clone();
        printed.forms[0].result.stdout = Some("folded t3/i1 · estimated".into());
        assert_eq!(replay(&printed, one).matches(told).count(), 1);
        let replaced = replay(&step, &[intent.clone(), later.clone()]);
        assert!(replaced.contains(code.lines().last().unwrap()));
        assert!(replaced.contains("new result"));
        for ledger in [
            vec![],
            vec![later],
            vec![Intent {
                issued_iteration: None,
                ..intent.clone()
            }],
            vec![Intent {
                scopes: ["t3/i9".into()].into(),
                ..intent.clone()
            }],
            vec![intent.clone(), intent.clone()],
        ] {
            assert!(whole(&replay(&step, &ledger)));
        }
        for count in [0, 2] {
            step.forms[0].result.fold_count = count;
            assert!(whole(&replay(&step, one)));
        }
        step.forms[0].result.fold_count = 1;
        step.forms[0].result.error = Some("failed later".into());
        let failed = replay(&step, one);
        assert!(failed.contains("failed later"));
        assert!(whole(&failed));
    }

    #[test]
    fn a_fold_must_not_hide_other_work_or_failed_attempts() {
        for code in [
            "saved = await fold_session('t3/i1', 'gist')",
            "await fold_session('t3/i1', 'gist'); work()",
            "work()\nawait fold_session('t3/i1', 'gist')",
            "await fold_session('t3/i1', make_gist())",
            "await fold_session('t3/i1', f'{work()}')",
            "await fold_session('t3/i1', 'gist') or work()",
        ] {
            let step = fold_step(code);
            let sent = serde_json::to_string(&step.replay(None, None)).unwrap();
            assert!(sent.contains("fold_session"), "{code}");
        }
        let mut step = fold_step("await fold_session('t3/i1', 'gist')");
        step.forms[0].result.fold_count = 0;
        step.forms[0].result.stdout = Some("No change".into());
        assert_eq!(step.replay(None, None).len(), 2);
        step.forms[0].result.fold_count = 1;
        step.forms[0].result.is_timeout = true;
        assert_eq!(step.replay(None, None).len(), 2);
        step.forms[0].result.is_timeout = false;
        step.forms[0].result.error = Some("fault".into());
        let sent = serde_json::to_string(&step.replay(None, None)).unwrap();
        assert!(sent.contains("fault") && sent.contains("fold_session"));
    }

    #[test]
    fn replay_tags_calls_results_and_plain_tool_replay() {
        let mut step = tool_step();
        let messages = step.replay(None, None);
        assert_eq!(messages[0].parts.kind(), Some(MessageKind::ToolCall));
        assert_eq!(messages[1].parts.kind(), Some(MessageKind::ToolResult));
        step.assistant.parts.clear();
        assert_eq!(
            step.replay(None, None)[0].parts.kind(),
            Some(MessageKind::ToolReplay)
        );
        step.forms.clear();
        step.assistant = text_message(Role::Assistant, "done");
        step.result_delta = Some("changed".into());
        let messages = step.replay(None, None);
        assert_eq!(
            messages[0].parts.kind(),
            Some(MessageKind::AssistantResponse)
        );
        assert_eq!(messages[1].parts.kind(), Some(MessageKind::ContextUpdate));
    }

    #[test]
    fn summary_kind_comes_from_the_ledger_not_the_gist() {
        let mut intent: Intent = serde_json::from_value(json!({
            "issued_turn": 2, "scopes": ["t1/i1"], "gist": "Emergency summary: not evidence"
        }))
        .unwrap();
        for (reason, expected) in [
            (None, MessageKind::FoldSummary),
            (
                Some(TransportReason::OperatingBudget),
                MessageKind::ProactiveSummary,
            ),
            (
                Some(TransportReason::Overflow),
                MessageKind::EmergencySummary,
            ),
        ] {
            intent.compaction = reason;
            let saved = serde_json::to_value(&intent).unwrap();
            let message = fold_message(&serde_json::from_value(saved).unwrap()).unwrap();
            assert_eq!(message.parts.kind(), Some(expected));
            assert_eq!(message.role, Role::User);
        }
    }

    #[test]
    fn a_step_saved_before_the_time_rename_still_loads() {
        let mut saved = serde_json::to_value(tool_step()).unwrap();
        let form = saved["forms"][0].as_object_mut().unwrap();
        form.remove("finished_at");
        form.remove("started_at");
        form.insert("started_at_ms".into(), json!(5));
        form.insert("finished_at_ms".into(), json!(9));
        let step: Step = serde_json::from_value(saved).unwrap();
        let form = step.forms.first().unwrap();
        assert_eq!((form.started_at, form.finished_at), (Some(5), 9));
    }

    #[test]
    fn folding_a_multi_call_step_keeps_the_next_step_intact_on_the_wire() {
        use vis_llm_providers::{
            canonical::CanonicalRequest,
            codec::{ProviderFacts, chat, gemini, messages, responses},
        };

        let image = |data: &str| {
            Message::new(
                Role::User,
                vec![
                    Content::Image {
                        url: format!("data:image/png;base64,{data}").into(),
                        detail: None,
                    }
                    .into(),
                ],
            )
        };
        let route = Route {
            provider: "test".into(),
            model: "model".into(),
        };
        let mut folded = tool_step();
        folded.assistant.origin = Some(route.clone().into());
        folded.assistant.parts.insert(
            0,
            Content::Thinking {
                text: "old reasoning".into(),
                signature: Some("old signature".into()),
                redacted: false,
            }
            .into(),
        );
        folded.input.push(image("b2xk"));
        let mut retained = tool_step();
        retained.position += 1;
        retained.follow_up.push(image("bmV3"));
        for (step, ids) in [
            (&mut folded, ["old_first", "old_second"]),
            (&mut retained, ["new_first", "new_second"]),
        ] {
            step.assistant
                .parts
                .retain(|p| !matches!(p.content, Content::ToolCall(_)));
            for id in ids {
                let mut form = step.forms[0].clone();
                form.call.id = id.into();
                step.assistant
                    .parts
                    .push(Content::ToolCall(form.call.clone()).into());
                step.forms.push(form);
            }
            step.forms.remove(0);
        }
        let steps = [folded, retained];
        let ledger: Vec<Intent> = serde_json::from_value(json!([{
            "issued_turn": 3, "issued_iteration": 4, "scopes": ["t3/i2"], "gist": "old step settled"
        }]))
        .unwrap();
        let project = |ledger| project_history(&[], &steps, 3, Some(&route), ledger);
        let before = project(&[]);
        let after = project(&ledger);
        assert_eq!(after[1..], before[3..]);
        assert_eq!(project(&[]), before);
        let request = CanonicalRequest {
            model: route.model,
            messages: after,
            ..Default::default()
        };
        let facts = ProviderFacts {
            provider: route.provider,
            ..Default::default()
        };
        for encode in [
            chat::build_request,
            messages::build_request,
            responses::build_request,
            gemini::build_request,
        ] {
            let wire = String::from_utf8(encode(&request, &facts).body).unwrap();
            assert!(
                wire.contains("old step settled") && wire.contains("bmV3"),
                "{wire}"
            );
            for removed in [
                "old_first",
                "old_second",
                "old reasoning",
                "old signature",
                "b2xk",
            ] {
                assert!(!wire.contains(removed), "{wire}");
            }
            for retained in ["new_first", "new_second"] {
                assert_eq!(wire.matches(retained).count(), 2, "{wire}");
            }
        }
    }

    #[test]
    fn only_a_manual_fold_issues_a_tool_receipt() {
        let mut intent: Intent = serde_json::from_value(json!({
            "issued_turn":3,"issued_iteration":2,"scopes":["t3/i1"],"gist":"done"
        }))
        .unwrap();
        for reason in [
            None,
            Some(TransportReason::Overflow),
            Some(TransportReason::OperatingBudget),
        ] {
            intent.compaction = reason;
            let messages =
                project_history(&[], &[tool_step()], 3, None, std::slice::from_ref(&intent));
            let receipts = messages
                .iter()
                .filter(|m| m.parts.result_scope().is_some() && m.parts.protected_step());
            assert_eq!(receipts.count(), usize::from(reason.is_none()));
        }
    }

    #[test]
    fn removing_one_pair_cannot_make_its_scope_safe_to_fold() {
        let step = tool_step();
        let mut other = step.clone();
        other.position += 1;
        let steps = [step.clone(), other, step];
        let messages = project_history(&[], &steps, 3, None, &[]);
        for removed in [0..2, 4..6] {
            let mut retry = messages.clone();
            retry.drain(removed);
            let mut flags = retry
                .iter()
                .filter_map(|m| Some((m.parts.result_scope()?, m.parts.protected_step())))
                .collect::<Vec<_>>();
            flags.sort_unstable();
            assert_eq!(flags, [((3, 2), true), ((3, 3), false)]);
        }
    }

    #[test]
    fn replay_protects_results_with_queued_input_across_turns() {
        let mut step = tool_step();
        let result = |step: &Step, turn| step.replay(None, turn).pop().unwrap().parts;
        assert!(!result(&step, None).protected_step());
        let mut context = text_message(Role::User, "live facts");
        context.parts.mark_context(2);
        step.input.push(context);
        assert!(!result(&step, Some(3)).protected_step());
        step.input.push(text_message(Role::User, "queued"));
        assert!(result(&step, None).protected_step());
        step.clear_context_input();
        let old = result(&step, Some(3));
        assert_eq!(old.result_scope(), Some((3, 2)));
        assert!(old.protected_step());
        // A form without a native call goes out as text.
        step.assistant.parts.clear();
        let text = result(&step, Some(3));
        assert!(text.is_tool_replay() && text.protected_step());
    }

    #[test]
    fn failed_and_unfinished_calls_keep_their_native_pair_and_thinking() {
        let mut step = tool_step();
        let route = Route {
            provider: "p".into(),
            model: "m".into(),
        };
        step.assistant.origin = Some(route.clone().into());
        step.assistant.parts.insert(
            0,
            Content::Thinking {
                text: "plan".into(),
                signature: Some("signed".into()),
                redacted: false,
            }
            .into(),
        );
        let results = [
            (Some("fault"), None, "out", "out\nfault"),
            (Some(""), None, "", "The call failed without a message."),
            (
                None,
                Some(Unfinished::Interrupted),
                "out",
                "out\nInterrupted:",
            ),
            (None, Some(Unfinished::NotRun), "", "Not run:"),
        ];
        for (error, unfinished, stdout, expected) in results {
            step.forms[0].result = ToolResult {
                stdout: Some(stdout.into()),
                error: error.map(str::to_owned),
                unfinished,
                ..ToolResult::default()
            };
            let live = step.replay(Some(&route), None);
            assert!(matches!(live[0].parts[0].content, Content::Thinking { .. }));
            for messages in [live, step.replay(None, Some(3))] {
                let [called, answered] = &messages[..] else {
                    panic!("a call and its result")
                };
                let Some(Content::ToolCall(call)) = called.parts.last().map(|p| &p.content) else {
                    panic!("a native call")
                };
                let Content::ToolResult { id, text, is_error } = &answered.parts[0].content else {
                    panic!("a native result")
                };
                assert!(
                    *is_error && *id == call.id && text.contains(expected),
                    "{text}"
                );
            }
        }
    }

    #[test]
    fn a_call_name_that_a_provider_refuses_goes_out_as_text() {
        let mut step = tool_step();
        for part in step.assistant.parts.iter_mut() {
            if let Content::ToolCall(call) = &mut part.content {
                call.name = "functions.py3".into();
            }
        }
        step.forms[0].result.error = Some("Use the session tool py3.".into());
        let [message] = &step.replay(None, None)[..] else {
            panic!("one text message")
        };
        assert!(message.parts.is_tool_replay());
    }

    #[test]
    fn council_input_protects_the_whole_step_on_either_side_of_the_pair() {
        let mut step = tool_step();
        let protected = |step: &Step| {
            step.replay(None, Some(3))
                .iter()
                .any(|m| m.parts.result_scope().is_some() && m.parts.protected_step())
        };
        step.input.push(text_message(Role::User, "Council ping"));
        assert!(protected(&step));
        step.follow_up = std::mem::take(&mut step.input);
        assert!(protected(&step));
    }
}
