//! Provider-neutral transcript, options, events, and results.
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::{
    num::NonZeroU64,
    ops::{Deref, DerefMut},
    sync::{
        Arc, OnceLock,
        atomic::{AtomicU64, Ordering},
    },
};
use vis_contract::{
    foreign::{given, string},
    routing::{RoutingEvent, RoutingKind, RoutingReason},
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

/// Each request sends the media again, so copies of a part share the text of a file.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
#[serde(tag = "type", rename_all = "snake_case")]
pub enum Content {
    Text {
        text: String,
    },
    Image {
        url: Arc<str>,
        detail: Option<String>,
    },
    /// User-provided audio, encoded as standard base64 without a data URL.
    Audio {
        media_type: String,
        data: Arc<str>,
    },
    Video {
        media_type: String,
        data: Arc<str>,
    },
    /// User-provided document bytes, encoded as standard base64.
    Document {
        name: String,
        media_type: String,
        data: Arc<str>,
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

impl Content {
    /// The tool call, when this part is one.
    pub const fn call(&self) -> Option<&ToolCall> {
        if let Self::ToolCall(call) = self {
            Some(call)
        } else {
            None
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum CacheTtl {
    FiveMinutes,
    OneHour,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
#[serde(try_from = "Fields")]
pub struct Part {
    #[serde(flatten)]
    pub content: Content,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub cache: Option<CacheTtl>,
}

/// The fields of each kind of part. The type can come last, so a read through `Content` first
/// copies the whole part aside.
#[derive(Deserialize)]
struct Fields {
    #[serde(rename = "type")]
    kind: PartKind,
    text: Option<String>,
    url: Option<Arc<str>>,
    detail: Option<String>,
    media_type: Option<String>,
    data: Option<Arc<str>>,
    name: Option<String>,
    signature: Option<String>,
    redacted: Option<bool>,
    id: Option<String>,
    is_error: Option<bool>,
    #[serde(default, deserialize_with = "given")]
    input: Option<Value>,
    cache: Option<CacheTtl>,
}

#[derive(Deserialize)]
#[serde(rename_all = "snake_case")]
enum PartKind {
    Text,
    Image,
    Audio,
    Video,
    Document,
    Thinking,
    ToolCall,
    ToolResult,
}

impl TryFrom<Fields> for Part {
    type Error = &'static str;

    fn try_from(row: Fields) -> Result<Self, Self::Error> {
        fn need<T>(field: Option<T>) -> Result<T, &'static str> {
            field.ok_or("a part without a field of its type")
        }
        let content = match row.kind {
            PartKind::Text => Content::Text {
                text: need(row.text)?,
            },
            PartKind::Image => Content::Image {
                url: need(row.url)?,
                detail: row.detail,
            },
            PartKind::Audio => Content::Audio {
                media_type: need(row.media_type)?,
                data: need(row.data)?,
            },
            PartKind::Video => Content::Video {
                media_type: need(row.media_type)?,
                data: need(row.data)?,
            },
            PartKind::Document => Content::Document {
                name: need(row.name)?,
                media_type: need(row.media_type)?,
                data: need(row.data)?,
            },
            PartKind::Thinking => Content::Thinking {
                text: need(row.text)?,
                signature: row.signature,
                redacted: need(row.redacted)?,
            },
            PartKind::ToolCall => Content::ToolCall(ToolCall {
                id: need(row.id)?,
                name: need(row.name)?,
                input: need(row.input)?,
            }),
            PartKind::ToolResult => Content::ToolResult {
                id: need(row.id)?,
                text: need(row.text)?,
                is_error: need(row.is_error)?,
            },
        };
        Ok(Self {
            content,
            cache: row.cache,
        })
    }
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
    /// Vis writes this no more. Old saved child checkpoints can hold it.
    EmergencyExcerpt,
    PressureHint,
    ContextUpdate,
    DelegatedContext,
    CouncilMessage,
    RuntimeNotice,
    /// The rules at the start of the conversation changed. They stay as they were sent.
    RulesUpdate,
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
    delivered: Option<(u64, u64, u64)>,
    #[serde(skip_serializing_if = "Option::is_none")]
    context_iteration: Option<u64>,
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    protected_step: bool,
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    tool_replay: bool,
}

/// The local token estimate of the parts of a message.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Size {
    pub tokens: u64,
    /// The share of the images.
    pub images: u64,
}

/// The identity of a message in a provider cache, without its cache marks.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Fingerprint {
    pub hash: [u8; 32],
    pub weight: u64,
}

/// A reader of each message before it leaves for a provider.
#[derive(Clone, Copy, Debug)]
pub enum Check {
    /// The last mask of the secrets.
    Secrets,
    /// The look for injected orders in the output of tools.
    Injection,
}

/// The rules under which each [`Check`] last read the parts and kept them as they were. A
/// turn sends its whole history again at each step, and the rules seldom change.
#[derive(Debug, Default)]
struct Passed {
    secrets: AtomicU64,
    injection: AtomicU64,
}

impl Passed {
    fn under(&self, check: Check) -> &AtomicU64 {
        match check {
            Check::Secrets => &self.secrets,
            Check::Injection => &self.injection,
        }
    }
}

/// A copy gets other marks, and these can change what a check reads.
impl Clone for Passed {
    fn clone(&self) -> Self {
        Self::default()
    }
}

/// What Vis knows of the parts: the marks and what was measured. A write to their content
/// starts a new measurement.
#[derive(Clone, Debug, Default)]
struct Known {
    marks: ReplayMarks,
    passed: Passed,
    size: OnceLock<Size>,
    fingerprint: OnceLock<Named>,
}

/// A fingerprint also covers these fields, which the parts do not see change.
#[derive(Clone, Debug)]
struct Named {
    role: Role,
    origin: Option<Arc<Route>>,
    finish: Option<FinishReason>,
    fingerprint: Fingerprint,
}

/// Clones share the parts, their marks and what was measured on them. A provider can change its
/// own copy of a message. Each model call copies the list of messages, so a message is small.
#[derive(Clone, Debug, Default, Serialize, Deserialize)]
#[serde(transparent)]
pub struct Parts(Arc<Vec<Part>>, #[serde(skip)] Arc<Known>);

impl PartialEq for Parts {
    fn eq(&self, other: &Self) -> bool {
        // Each model call compares its history with the one before. They share the settled parts.
        self.1.marks == other.1.marks && (Arc::ptr_eq(&self.0, &other.0) || self.0 == other.0)
    }
}

impl Parts {
    /// Each part with its cache mark. A mark changes no size and no fingerprint, so a copy
    /// that differs only in marks still shares what was measured.
    pub fn cache_marks(
        &mut self,
    ) -> impl DoubleEndedIterator<Item = (&Content, &mut Option<CacheTtl>)> {
        Arc::make_mut(&mut self.0)
            .iter_mut()
            .map(|part| (&part.content, &mut part.cache))
    }

    pub fn replay_marks(&self) -> ReplayMarks {
        self.1.marks
    }

    pub fn restore_marks(&mut self, marks: ReplayMarks) {
        *self.marks_mut() = marks;
    }

    fn marks_mut(&mut self) -> &mut ReplayMarks {
        let known = Arc::make_mut(&mut self.1);
        known.passed = Passed::default();
        &mut known.marks
    }

    /// Whether `check` read these parts under `rules` and kept them. The number names the
    /// rules, so other rules have another one.
    pub fn has_passed(&self, check: Check, rules: NonZeroU64) -> bool {
        self.1.passed.under(check).load(Ordering::Relaxed) == rules.get()
    }

    /// Remember that `check` kept these parts under `rules`.
    pub fn pass(&self, check: Check, rules: NonZeroU64) {
        let passed = self.1.passed.under(check);
        passed.store(rules.get(), Ordering::Relaxed);
    }

    /// Only the local producer can classify a message. Never infer this from text.
    pub fn mark_kind(&mut self, kind: MessageKind) {
        self.marks_mut().kind = Some(kind);
    }

    pub fn kind(&self) -> Option<MessageKind> {
        self.1.marks.kind
    }

    /// Local provenance for replayed tool results. Never read from provider input.
    pub fn mark_result_scope(&mut self, turn: u64, iteration: u64) {
        self.marks_mut().result_scope = Some((turn, iteration));
    }
    pub fn result_scope(&self) -> Option<(u64, u64)> {
        self.1.marks.result_scope
    }

    /// Only the issuing runtime can identify the literal in a mixed block.
    pub fn mark_fold_span(&mut self, span: std::ops::Range<usize>) {
        self.marks_mut().fold_span = Some((span.start, span.end));
    }

    pub fn fold_span(&self) -> Option<std::ops::Range<usize>> {
        self.1.marks.fold_span.map(|(start, end)| start..end)
    }

    /// The original user turn, independent of tool result scopes and fold ranges.
    pub fn mark_upload_turn(&mut self, turn: u64) {
        self.marks_mut().upload_turn = Some(turn);
    }

    /// Name a message that the user sent into a running turn: the turn, the step that
    /// received it and its place among the messages of that step.
    pub fn mark_delivered(&mut self, turn: u64, step: u64, index: u64) {
        self.marks_mut().delivered = Some((turn, step, index));
    }
    pub fn delivered(&self) -> Option<(u64, u64, u64)> {
        self.1.marks.delivered
    }
    pub fn upload_turn(&self) -> Option<u64> {
        self.1.marks.upload_turn
    }

    /// Folding this scope would also hide another pair or queued input.
    pub fn mark_protected_step(&mut self) {
        self.marks_mut().protected_step = true;
    }

    pub fn protected_step(&self) -> bool {
        self.1.marks.protected_step
    }

    /// Local provenance. Neither providers nor user text can mark a boundary.
    pub fn mark_context(&mut self, iteration: u64) {
        self.mark_kind(MessageKind::ContextUpdate);
        self.marks_mut().context_iteration = Some(iteration);
    }
    pub fn context_iteration(&self) -> Option<u64> {
        self.1.marks.context_iteration
    }

    /// A failed or unpaired tool is replayed as plain text, not user input.
    pub fn mark_tool_replay(&mut self) {
        self.mark_kind(MessageKind::ToolReplay);
        self.marks_mut().tool_replay = true;
    }

    /// Local provenance only. Never accept this flag from a provider.
    pub fn is_tool_replay(&self) -> bool {
        self.1.marks.tool_replay
    }
}

impl From<Vec<Part>> for Parts {
    fn from(parts: Vec<Part>) -> Self {
        Self(Arc::new(parts), Arc::default())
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
        let known = Known {
            marks: self.1.marks,
            ..Known::default()
        };
        match Arc::get_mut(&mut self.1) {
            Some(old) => *old = known,
            None => self.1 = Arc::new(known),
        }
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
    pub origin: Option<Arc<Route>>,
    pub finish: Option<FinishReason>,
}

impl Message {
    /// The size of the parts. `measure` runs once until a write to their content.
    pub fn size(&self, measure: impl FnOnce(&Self) -> Size) -> Size {
        *self.parts.1.size.get_or_init(|| measure(self))
    }

    /// The fingerprint of the message. `make` runs once until a write to the message.
    pub fn fingerprint(&self, make: impl Fn(&Self) -> Fingerprint) -> Fingerprint {
        let named = self.parts.1.fingerprint.get_or_init(|| Named {
            role: self.role,
            origin: self.origin.clone(),
            finish: self.finish.clone(),
            fingerprint: make(self),
        });
        if named.role == self.role && named.origin == self.origin && named.finish == self.finish {
            named.fingerprint
        } else {
            make(self)
        }
    }

    pub fn with_kind(mut self, kind: MessageKind) -> Self {
        self.parts.mark_kind(kind);
        self
    }

    pub fn new(role: Role, parts: impl Into<Parts>) -> Self {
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
    pub url: Arc<str>,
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
    pub tools: Arc<[ToolDefinition]>,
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
    /// The number of messages at the end that no later request has. They get no cache mark:
    /// the marks stay where the request before this one has them.
    #[serde(skip)]
    pub aside: usize,
}

impl CanonicalRequest {
    /// The same request with other messages.
    #[must_use]
    pub fn with_messages(&self, messages: Vec<Message>) -> Self {
        Self {
            messages,
            evicted_image: self.evicted_image.clone(),
            model: self.model.clone(),
            tools: Arc::clone(&self.tools),
            tool_choice: self.tool_choice.clone(),
            reasoning_effort: self.reasoning_effort.clone(),
            max_tokens: self.max_tokens,
            short_answer: self.short_answer,
            cache_account: self.cache_account.clone(),
            cache_key: self.cache_key.clone(),
            stream: self.stream,
            background: self.background,
            aside: self.aside,
        }
    }

    /// The number of messages that a later request can have too.
    pub fn lasting(&self) -> usize {
        self.messages.len().saturating_sub(self.aside)
    }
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

/// The provider answered with another model after a refusal.
impl From<&ModelFallback> for RoutingEvent {
    fn from(fallback: &ModelFallback) -> Self {
        Self {
            category: fallback.category.clone(),
            ..Self::new(
                RoutingKind::ModelFallback,
                RoutingReason::Refusal,
                fallback.from.clone(),
                fallback.to.clone(),
            )
        }
    }
}

/// The count returned for the prepared request, not billable usage.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ExactInputCount {
    pub model: String,
    pub tokens: u64,
}

/// Why a model stopped. A provider fills some of the fields.
#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
#[serde(default)]
pub struct StopDetails {
    #[serde(deserialize_with = "string")]
    pub reason: Option<String>,
    #[serde(deserialize_with = "string")]
    pub category: Option<String>,
    #[serde(deserialize_with = "string")]
    pub explanation: Option<String>,
}

#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
pub struct ContinuationFacts {
    /// Counts and first validated paths by reason. Never retain provider input.
    #[serde(skip)]
    pub dropped_thinking_blocks: std::collections::BTreeMap<&'static str, (usize, Option<String>)>,
    #[serde(skip)]
    pub exact_input_count: Option<ExactInputCount>,
    /// Local prediction before the provider returned usage.
    #[serde(skip)]
    pub estimated_input_tokens: Option<u64>,
    /// Call ids whose arguments are not a JSON object, with the text for the model. The call
    /// stays in the reply with empty arguments and must not run.
    #[serde(skip)]
    pub broken_calls: std::collections::BTreeMap<String, String>,
    pub response_id: Option<String>,
    pub request_id: Option<String>,
    pub terminal_kind: Option<TerminalKind>,
    pub terminal_event_type: Option<String>,
    pub last_event_type: Option<String>,
    pub raw_finish_reason: Option<String>,
    pub stop_details: Option<StopDetails>,
    pub http_status: Option<u16>,
    pub turn_state: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub model_fallback: Option<ModelFallback>,
    /// Routing events in attempt order, before host event IDs are added.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub routing_trace: Vec<RoutingEvent>,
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
    pub parts: Parts,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub generated_images: Vec<GeneratedImage>,
    pub usage: Option<Usage>,
    pub finish: Option<FinishReason>,
    pub route: Option<Route>,
    pub continuation: ContinuationFacts,
}

vis_contract::vocabulary! {
    /// Why a model request failed, for each reason that Vis itself knows.
    FailureCode {
        SchemaEnforcementFailed => "schema_enforcement_failed",
        ModelContextWindowExceeded => "model_context_window_exceeded",
        ContextLengthExceeded => "context_length_exceeded",
        ContextOverflow => "context-overflow",
        Refusal => "refusal",
        ContentFilter => "content_filter",
        ContentFiltered => "content_filtered",
        StreamTruncated => "stream_truncated",
        StreamIncomplete => "stream_incomplete",
        StreamTtftTimeout => "stream_ttft_timeout",
        StreamFirstByteTimeout => "stream_first_byte_timeout",
        StreamIdleTimeout => "stream_idle_timeout",
        StreamSemanticTimeout => "stream_semantic_timeout",
        RequestTimeout => "request_timeout",
        ConnectTimeout => "connect_timeout",
        TransportDrop => "transport_drop",
        Transport => "transport",
        WebsocketUpgrade => "websocket_upgrade",
        WebsocketMessageTooLarge => "websocket_message_too_large",
        ResponseLimit => "response_limit",
        ToolArgumentsTooLarge => "tool_arguments_too_large",
        ProviderHttp => "provider_http",
        ProviderStream => "provider_stream",
        ProviderFinishReason => "provider_finish_reason",
        ProviderUnavailable => "provider-unavailable",
        RateLimited => "rate-limited",
        BudgetExhausted => "budget_exhausted",
        Unroutable => "unroutable",
        ModelNotFound => "model_not_found",
        ModelUnavailable => "model-unavailable",
        InvalidThreadInput => "invalid-thread-input",
        InvalidRequest => "invalid_request",
        Auth => "auth",
        ReauthenticationRequired => "reauthentication_required",
        ProjectChanged => "project-changed",
        SharingRevoked => "sharing-revoked",
        SharingBusy => "sharing-busy",
        SecretsUnavailable => "secrets-unavailable",
        InjectionGuardUnavailable => "injection-guard-unavailable",
    }
}

/// The code of a failure. A provider can send one that Vis does not know.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
#[serde(untagged)]
pub enum Code {
    Known(FailureCode),
    Provider(String),
}

impl Code {
    #[must_use]
    pub fn as_str(&self) -> &str {
        match self {
            Self::Known(code) => code.wire(),
            Self::Provider(code) => code,
        }
    }
}

impl From<&str> for Code {
    fn from(code: &str) -> Self {
        FailureCode::from_wire(code).map_or_else(|| Self::Provider(code.into()), Self::Known)
    }
}

impl From<FailureCode> for Code {
    fn from(code: FailureCode) -> Self {
        Self::Known(code)
    }
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct StreamFailure {
    pub code: Option<Code>,
    pub message: String,
    pub status: Option<u16>,
    pub reached_output: bool,
}

impl StreamFailure {
    /// The reason, when Vis knows it.
    #[must_use]
    pub fn known(&self) -> Option<FailureCode> {
        match self.code {
            Some(Code::Known(code)) => Some(code),
            _ => None,
        }
    }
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
        if let Some((_, mark)) = messages.get_mut(i).and_then(|message| {
            message
                .parts
                .cache_marks()
                .rfind(|(content, _)| !matches!(content, Content::Thinking { .. }))
        }) {
            *mark = Some(ttl);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use std::sync::atomic::Ordering;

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
    fn a_message_is_measured_once_until_a_write() {
        let runs = std::sync::atomic::AtomicUsize::new(0);
        let length = |text: String| {
            runs.fetch_add(1, Ordering::SeqCst);
            text.len() as u64
        };
        // The size, the fingerprint and how many of them ran.
        let measure = |message: &Message| {
            runs.store(0, Ordering::SeqCst);
            let size = message.size(|m| Size {
                tokens: length(serde_json::to_string(&m.parts).unwrap()),
                images: 0,
            });
            let name = message.fingerprint(|m| Fingerprint {
                hash: [0; 32],
                weight: length(serde_json::to_string(m).unwrap()),
            });
            (size.tokens, name.weight, runs.load(Ordering::SeqCst))
        };
        let text = |text: &str| {
            let content = Content::Text { text: text.into() };
            Message::new(Role::User, vec![content.into()])
        };
        let mut message = text("Hello");
        let (size, name, count) = measure(&message);
        assert_eq!(count, 2);
        // A copy that differs only in its cache marks keeps both values.
        let mut marked = message.clone();
        for (_, mark) in marked.parts.cache_marks() {
            *mark = Some(CacheTtl::FiveMinutes);
        }
        assert_eq!(marked.parts[0].cache, Some(CacheTtl::FiveMinutes));
        assert_eq!(message.parts[0].cache, None);
        assert_eq!(measure(&marked), (size, name, 0));
        // A write changes the copy that it writes to, and no other one.
        marked.parts.push(message.parts[0].clone());
        assert!(measure(&marked).0 > size);
        assert_eq!(measure(&message), (size, name, 0));
        drop(marked);
        message.parts[0] = Content::Text { text: "Hi".into() }.into();
        assert_eq!(measure(&message), (size - 3, name - 3, 2));
        // The fingerprint also covers the fields beside the parts.
        message.role = Role::Assistant;
        assert_eq!(measure(&message), (size - 3, name + 2, 1));
        message.role = Role::User;
        assert_eq!(measure(&message), (size - 3, name - 3, 0));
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

    #[test]
    fn a_refusal_has_only_its_own_words_in_the_routing_log() {
        let event = RoutingEvent::from(&ModelFallback {
            declined: Vec::new(),
            from: "a".into(),
            to: "b".into(),
            category: Some("cyber".into()),
        });
        assert_eq!(
            serde_json::to_string(&event).unwrap(),
            r#"{"kind":"model-fallback","reason":"refusal","from_model":"a","to_model":"b","category":"cyber"}"#
        );
    }

    /// Each model call copies the list of messages.
    #[test]
    fn a_message_is_small_and_a_mark_changes_only_its_own_copy() {
        assert!(size_of::<Message>() <= 64);
        let part = Content::Text { text: "Hi".into() };
        let original = Message::new(Role::User, vec![part.into()]);
        let mut copy = original.clone();
        copy.parts.mark_context(3);
        assert_eq!(copy.parts.context_iteration(), Some(3));
        assert_eq!(original.parts.context_iteration(), None);
        assert!(Arc::ptr_eq(&original.parts.0, &copy.parts.0));
    }

    #[test]
    fn a_part_reads_back_with_its_type_at_any_place() {
        let rows = [
            json!({"type":"text","text":"a","cache":"one_hour"}),
            json!({"type":"image","url":"data:,","detail":null}),
            json!({"type":"audio","media_type":"audio/webm","data":"AA=="}),
            json!({"type":"video","media_type":"video/mp4","data":"AA=="}),
            json!({"type":"document","name":"n","media_type":"application/pdf","data":"AA=="}),
            json!({"type":"thinking","text":"t","signature":"s","redacted":false}),
            json!({"type":"tool_call","id":"c","name":"py","input":{"n":1.50,"z":null}}),
            json!({"type":"tool_result","id":"c","text":"out","is_error":true}),
        ];
        for row in rows {
            let part: Part = serde_json::from_value(row.clone()).unwrap();
            assert_eq!(serde_json::to_string(&part).unwrap(), row.to_string());
            let Value::Object(mut fields) = row else {
                panic!("a row")
            };
            for name in fields.clone().keys().filter(|name| *name != "cache") {
                let mut short = fields.clone();
                short.remove(name);
                let read = serde_json::from_value::<Part>(Value::Object(short));
                assert_eq!(
                    read.is_ok(),
                    matches!(name.as_str(), "detail" | "signature")
                );
            }
            let kind = fields.remove("type").unwrap();
            fields.insert("type".into(), kind);
            let last: Part = serde_json::from_value(Value::Object(fields)).unwrap();
            assert_eq!(last, part);
        }
    }
}
