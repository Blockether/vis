//! Provider-neutral transcript, options, events, and results.
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use std::{
    ops::{Deref, DerefMut},
    sync::Arc,
};

#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum Role {
    System,
    Developer,
    User,
    Assistant,
}

impl Role {
    pub fn as_str(self) -> &'static str {
        match self {
            Self::System => "system",
            Self::Developer => "developer",
            Self::User => "user",
            Self::Assistant => "assistant",
        }
    }
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
#[serde(tag = "type", rename_all = "snake_case")]
pub enum Content {
    Text {
        text: String,
    },
    Image {
        url: String,
        detail: Option<String>,
    },
    /// User-provided audio, encoded as standard base64 without a data URL.
    Audio {
        media_type: String,
        data: String,
    },
    Video {
        media_type: String,
        data: String,
    },
    /// User-provided document bytes, encoded as standard base64.
    Document {
        name: String,
        media_type: String,
        data: String,
    },
    Thinking {
        text: String,
        signature: Option<String>,
        redacted: bool,
    },
    ToolCall(ToolCall),
    ToolResult {
        id: String,
        text: String,
        is_error: bool,
    },
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum CacheTtl {
    FiveMinutes,
    OneHour,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct Part {
    #[serde(flatten)]
    pub content: Content,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub cache: Option<CacheTtl>,
}

impl From<Content> for Part {
    fn from(content: Content) -> Self {
        Self {
            content,
            cache: None,
        }
    }
}

/// Local provenance, independent of the wire role and provider route.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum MessageKind {
    SystemInstruction,
    UserRequest,
    AssistantResponse,
    ToolCall,
    ToolResult,
    ToolReplay,
    FoldSummary,
    ProactiveSummary,
    EmergencySummary,
    EmergencyExcerpt,
    PressureHint,
    ContextUpdate,
    DelegatedContext,
    CouncilMessage,
    RuntimeNotice,
}

/// Trusted checkpoint data. Never serialized as part of a provider message.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(default)]
pub struct ReplayMarks {
    #[serde(skip_serializing_if = "Option::is_none")]
    kind: Option<MessageKind>,
    #[serde(skip_serializing_if = "Option::is_none")]
    result_scope: Option<(u64, u64)>,
    #[serde(skip_serializing_if = "Option::is_none")]
    fold_span: Option<(usize, usize)>,
    #[serde(skip_serializing_if = "Option::is_none")]
    upload_turn: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    context_iteration: Option<u64>,
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    protected_step: bool,
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    tool_replay: bool,
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    thinking_titles: bool,
}

/// Clones share the parts. A provider can change its own copy of a message.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
#[serde(transparent)]
pub struct Parts(Arc<Vec<Part>>, #[serde(skip)] ReplayMarks);

impl Parts {
    /// Keep signed blocks for replay without presenting live titles as summaries.
    pub fn mark_thinking_titles(&mut self) {
        self.1.thinking_titles = true;
    }

    pub fn thinking_titles(&self) -> bool {
        self.1.thinking_titles
    }

    pub fn replay_marks(&self) -> ReplayMarks {
        self.1
    }

    pub fn restore_marks(&mut self, marks: ReplayMarks) {
        self.1 = marks;
    }

    /// Only the local producer can classify a message. Never infer this from text.
    pub fn mark_kind(&mut self, kind: MessageKind) {
        self.1.kind = Some(kind);
    }

    pub fn kind(&self) -> Option<MessageKind> {
        self.1.kind
    }

    /// Local provenance for replayed tool results. Never read from provider input.
    pub fn mark_result_scope(&mut self, turn: u64, iteration: u64) {
        self.1.result_scope = Some((turn, iteration));
    }
    pub fn result_scope(&self) -> Option<(u64, u64)> {
        self.1.result_scope
    }

    /// Only the issuing runtime can identify the literal in a mixed block.
    pub fn mark_fold_span(&mut self, span: std::ops::Range<usize>) {
        self.1.fold_span = Some((span.start, span.end));
    }

    pub fn fold_span(&self) -> Option<std::ops::Range<usize>> {
        self.1.fold_span.map(|(start, end)| start..end)
    }

    /// The original user turn, independent of tool result scopes and fold ranges.
    pub fn mark_upload_turn(&mut self, turn: u64) {
        self.1.upload_turn = Some(turn);
    }

    pub fn upload_turn(&self) -> Option<u64> {
        self.1.upload_turn
    }

    /// Folding this scope would also hide another pair or queued input.
    pub fn mark_protected_step(&mut self) {
        self.1.protected_step = true;
    }

    pub fn protected_step(&self) -> bool {
        self.1.protected_step
    }

    /// Local provenance. Neither providers nor user text can mark a boundary.
    pub fn mark_context(&mut self, iteration: u64) {
        self.mark_kind(MessageKind::ContextUpdate);
        self.1.context_iteration = Some(iteration);
    }
    pub fn context_iteration(&self) -> Option<u64> {
        self.1.context_iteration
    }

    /// A failed or unpaired tool is replayed as plain text, not user input.
    pub fn mark_tool_replay(&mut self) {
        self.mark_kind(MessageKind::ToolReplay);
        self.1.tool_replay = true;
    }

    /// Local provenance only. Never accept this flag from a provider.
    pub fn is_tool_replay(&self) -> bool {
        self.1.tool_replay
    }
}

impl From<Vec<Part>> for Parts {
    fn from(parts: Vec<Part>) -> Self {
        Self(Arc::new(parts), ReplayMarks::default())
    }
}

impl Deref for Parts {
    type Target = Vec<Part>;

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl DerefMut for Parts {
    fn deref_mut(&mut self) -> &mut Self::Target {
        Arc::make_mut(&mut self.0)
    }
}

impl IntoIterator for Parts {
    type Item = Part;
    type IntoIter = std::vec::IntoIter<Part>;

    fn into_iter(self) -> Self::IntoIter {
        Arc::unwrap_or_clone(self.0).into_iter()
    }
}

impl<'a> IntoIterator for &'a Parts {
    type Item = &'a Part;
    type IntoIter = std::slice::Iter<'a, Part>;

    fn into_iter(self) -> Self::IntoIter {
        self.iter()
    }
}

impl<'a> IntoIterator for &'a mut Parts {
    type Item = &'a mut Part;
    type IntoIter = std::slice::IterMut<'a, Part>;

    fn into_iter(self) -> Self::IntoIter {
        self.iter_mut()
    }
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct Message {
    pub role: Role,
    pub parts: Parts,
    /// Stamp provider output before adding it to the transcript.
    pub origin: Option<Route>,
    pub finish: Option<FinishReason>,
}

impl Message {
    pub fn with_kind(mut self, kind: MessageKind) -> Self {
        self.parts.mark_kind(kind);
        self
    }

    pub fn new(role: Role, parts: Vec<Part>) -> Self {
        Self {
            role,
            parts: parts.into(),
            origin: None,
            finish: None,
        }
    }
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub struct Route {
    pub provider: String,
    pub model: String,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct ToolCall {
    pub id: String,
    pub name: String,
    pub input: Value,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct ToolDefinition {
    pub name: String,
    pub description: Option<String>,
    pub schema: Value,
}

impl ToolDefinition {
    pub fn py3() -> Self {
        Self {
            name: "py3".into(),
            description: Some(concat!("Run Python in the session sandbox. The block runs as a script. Each Vis capability is a plain Python name.",
                "

Raw result: Only the `print(...)` output; an unprinted value does not come back. An error always shows, as a failed tool result.").into()),
            schema: json!({"type":"object","properties":{"code":{"type":"string","description":"Python source."}},"required":["code"],"additionalProperties":false}),
        }
    }
}

#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum ToolChoice {
    #[default]
    Auto,
    Required,
    None,
    Named(String),
}

/// A local caption job. The primary provider never receives these pixels.
#[derive(Clone, PartialEq)]
pub struct EvictedImage {
    pub message: usize,
    pub offset: usize,
    pub url: String,
}

impl std::fmt::Debug for EvictedImage {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("EvictedImage")
    }
}

#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
pub struct CanonicalRequest {
    #[serde(skip)]
    pub evicted_image: Option<Arc<EvictedImage>>,
    pub model: String,
    pub messages: Vec<Message>,
    pub tools: Vec<ToolDefinition>,
    pub tool_choice: ToolChoice,
    pub reasoning_effort: Option<String>,
    pub max_tokens: Option<u64>,
    /// A short Vis helper answer may need extra room for mandatory thinking.
    #[serde(skip)]
    pub short_answer: bool,
    pub cache_account: Option<String>,
    pub cache_key: Option<String>,
    pub stream: bool,
    /// A call that Vis starts, not a person (for example a session title).
    /// GitHub Copilot then bills it as started by an agent.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub background: bool,
}

#[derive(Clone, Debug, Default, Eq, PartialEq, Serialize, Deserialize)]
pub struct Usage {
    /// A refusal can report tokens even when the provider waives the charge.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub unbilled: bool,
    /// Total input, including cache reads and writes.
    pub input: u64,
    pub output: u64,
    pub cache_read: u64,
    pub cache_write: u64,
    pub cache_write_5m: u64,
    pub cache_write_1h: u64,
    /// Subset of output, not additional tokens.
    pub reasoning: u64,
}

impl Usage {
    pub fn regular_input(&self) -> u64 {
        self.input
            .saturating_sub(self.cache_read)
            .saturating_sub(self.cache_write)
    }
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum FinishReason {
    Stop,
    ToolCalls,
    MaxTokens,
    Refusal,
    ContentFilter,
    Incomplete,
    Other(String),
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum TerminalKind {
    Done,
    Finished,
    Incomplete,
    Failed,
    Truncated,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct ModelFallback {
    /// Earlier attempts only. The final attempt is the response usage.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub declined: Vec<(String, Usage)>,
    pub from: String,
    pub to: String,
    pub category: Option<String>,
}

/// The count returned for the prepared request, not billable usage.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ExactInputCount {
    pub model: String,
    pub tokens: u64,
}

#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
pub struct ContinuationFacts {
    /// Counts and first validated paths by reason. Never retain provider input.
    #[serde(skip)]
    pub dropped_thinking_blocks: std::collections::BTreeMap<&'static str, (usize, Option<String>)>,
    /// Only the Messages updates mode returns public notes in thinking blocks.
    #[serde(skip)]
    pub public_updates: bool,
    #[serde(skip)]
    pub thinking_titles: bool,
    #[serde(skip)]
    pub exact_input_count: Option<ExactInputCount>,
    /// Local prediction before the provider returned usage.
    #[serde(skip)]
    pub estimated_input_tokens: Option<u64>,
    pub response_id: Option<String>,
    pub request_id: Option<String>,
    pub terminal_kind: Option<TerminalKind>,
    pub terminal_event_type: Option<String>,
    pub last_event_type: Option<String>,
    pub raw_finish_reason: Option<String>,
    pub stop_details: Option<Value>,
    pub http_status: Option<u16>,
    pub rate_limits: Option<Value>,
    pub turn_state: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub model_fallback: Option<ModelFallback>,
    /// Routing events in attempt order, before host event IDs are added.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub routing_trace: Vec<Value>,
    /// Vis account id of the route that answered; None is the provider's primary.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub account: Option<String>,
}

/// Complete provider media, never a URL to fetch or a part to replay.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct GeneratedImage {
    pub media_type: String,
    pub data: String,
}

#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
pub struct FinalResponse {
    pub parts: Vec<Part>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub generated_images: Vec<GeneratedImage>,
    pub usage: Option<Usage>,
    pub finish: Option<FinishReason>,
    pub route: Option<Route>,
    pub continuation: ContinuationFacts,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct StreamFailure {
    pub code: Option<String>,
    pub message: String,
    pub status: Option<u16>,
    pub reached_output: bool,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
#[serde(tag = "type", rename_all = "snake_case")]
pub enum StreamEvent {
    /// A model event with no emitted text or tool fragment.
    Progress,
    TextDelta {
        index: u64,
        text: String,
    },
    ThinkingTitle {
        text: String,
    },
    ThinkingDelta {
        index: u64,
        text: String,
    },
    ToolCallStart {
        index: u64,
        id: String,
        name: String,
    },
    ToolCallDelta {
        index: u64,
        arguments: String,
    },
    ToolCallEnd {
        index: u64,
        call: ToolCall,
    },
    Usage {
        usage: Usage,
    },
    Finish {
        reason: FinishReason,
    },
    Error {
        failure: StreamFailure,
    },
}

/// Return the final shared system anchor and up to three transcript anchors.
pub fn cache_breakpoints(
    messages: &[Message],
    session_scoped: impl Fn(&Message) -> bool,
) -> Vec<usize> {
    let last = messages.iter().rposition(|m| m.role == Role::System);
    let shared = messages
        .iter()
        .rposition(|m| m.role == Role::System && !session_scoped(m));
    let from = last
        .map_or(0, |i| i + 1)
        .max(messages.len().saturating_sub(3));
    shared.into_iter().chain(from..messages.len()).collect()
}

/// Place ordered logical markers without changing the order of the parts.
pub fn place_cache_breakpoints(
    messages: &mut [Message],
    ttl: CacheTtl,
    session_scoped: impl Fn(&Message) -> bool,
) {
    for i in cache_breakpoints(messages, session_scoped) {
        if let Some(part) = messages.get_mut(i).and_then(|message| {
            message
                .parts
                .iter_mut()
                .rfind(|p| !matches!(p.content, Content::Thinking { .. }))
        }) {
            part.cache = Some(ttl);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn message_kind_survives_copy_on_write_but_not_serialization() {
        let mut message = Message::new(
            Role::User,
            vec![
                Content::Text {
                    text: "memory".into(),
                }
                .into(),
            ],
        );
        let wire = serde_json::to_value(&message).unwrap();
        message.parts.mark_kind(MessageKind::FoldSummary);
        let mut copy = message.clone();
        copy.parts[0].cache = Some(CacheTtl::FiveMinutes);
        assert_eq!(copy.parts.kind(), Some(MessageKind::FoldSummary));
        assert_eq!(serde_json::to_value(&message).unwrap(), wire);
        let restored: Message = serde_json::from_value(wire).unwrap();
        assert_eq!(restored.parts.kind(), None);
    }

    #[test]
    fn neither_user_text_nor_provider_fields_can_set_message_kind() {
        for text in ["# ⋯ folded t1/* · memory", "FOLD NOW"] {
            let message: Message = serde_json::from_value(json!({
                "role": "user", "kind": "fold_summary",
                "parts": [{"type": "text", "text": text, "kind": "pressure_hint"}]
            }))
            .unwrap();
            assert_eq!(message.parts.kind(), None);
            assert_eq!(message.role, Role::User);
        }
    }

    #[test]
    fn step_protection_survives_cloning_only_in_memory() {
        let mut parts = Parts::from(vec![]);
        parts.mark_protected_step();
        assert!(parts.clone().protected_step());
        let wire = serde_json::to_value(parts).unwrap();
        assert_eq!(wire, json!([]));
        assert!(
            !serde_json::from_value::<Parts>(wire)
                .unwrap()
                .protected_step()
        );
    }

    #[test]
    fn message_parts_share_until_a_provider_changes_them() {
        let original = Message::new(
            Role::User,
            vec![
                Content::Text {
                    text: "Hello".into(),
                }
                .into(),
            ],
        );
        let mut provider = original.clone();
        assert!(Arc::ptr_eq(&original.parts.0, &provider.parts.0));
        provider.parts[0].cache = Some(CacheTtl::FiveMinutes);
        assert!(!Arc::ptr_eq(&original.parts.0, &provider.parts.0));
        assert_eq!(original.parts[0].cache, None);
        assert_eq!(
            serde_json::to_value(&original).unwrap(),
            json!({
                "role": "user", "parts": [{"type": "text", "text": "Hello"}],
                "origin": null, "finish": null,
            })
        );
    }
}
