//! Anthropic Messages and the exact input count request.
use super::{replay::Thought, *};
use crate::reasoning::{BlockBinding, Thinking};

mod thread;
pub use thread::{Change, Link, Past, bypasses_threads};

pub const COUNT_TIMEOUT_MS: u64 = 10_000;
/// Messages requires `max_tokens`. This is what a model with an unknown maximum gets.
pub const DEFAULT_MAX_TOKENS: u64 = 32_000;
const TTL_BETA: &str = "extended-cache-ttl-2025-04-11";
const FALLBACK_BETA: &str = "server-side-fallback-2026-07-01";

/// Ask Anthropic for its own fallback after a refusal, unless the options name one already.
pub fn offer_server_fallback(provider: &str, model: &str, options: &mut Map<String, Value>) {
    if supports_server_fallback(provider, model) {
        let fallbacks = options.entry(Key::Fallbacks.wire());
        fallbacks.or_insert_with(|| "default".into());
    }
}

/// Only these Anthropic models accept the server-side fallback option.
pub fn supports_server_fallback(provider: &str, model: &str) -> bool {
    matches!(provider, "anthropic" | "anthropic-coding-plan")
        && [
            "claude-fable-5",
            "claude-mythos-5",
            "claude-opus-5",
            "claude-sonnet-5-5",
            "claude-sonnet-5-6",
        ]
        .iter()
        .any(|prefix| {
            model
                .get(..prefix.len())
                .is_some_and(|s| s.eq_ignore_ascii_case(prefix))
        })
}

/// One content block of a request. The field order is the order on the wire.
#[derive(Serialize)]
#[serde(tag = "type", rename_all = "snake_case")]
enum WireBlock<'a> {
    Text {
        text: &'a str,
    },
    ToolUse {
        id: &'a str,
        name: &'a str,
        input: &'a Value,
    },
    ToolResult {
        tool_use_id: &'a str,
        content: &'a str,
        #[serde(skip_serializing_if = "std::ops::Not::not")]
        is_error: bool,
    },
    Thinking {
        thinking: &'a str,
        signature: &'a str,
    },
    RedactedThinking {
        data: &'a str,
    },
    Image {
        source: Source<'a>,
    },
    Document {
        title: &'a str,
        source: Source<'a>,
    },
}

#[derive(Serialize)]
#[serde(tag = "type", rename_all = "snake_case")]
enum Source<'a> {
    Base64 { media_type: &'a str, data: &'a str },
    Url { url: &'a str },
}

#[derive(Serialize)]
struct MarkedBlock<'a> {
    #[serde(flatten)]
    block: WireBlock<'a>,
    #[serde(skip_serializing_if = "Option::is_none")]
    cache_control: Option<CacheControl>,
}

#[derive(Serialize)]
#[serde(tag = "type", rename_all = "snake_case")]
enum CacheControl {
    Ephemeral {
        #[serde(skip_serializing_if = "Option::is_none")]
        ttl: Option<&'static str>,
    },
}

impl From<CacheTtl> for CacheControl {
    fn from(ttl: CacheTtl) -> Self {
        Self::Ephemeral {
            ttl: (ttl == CacheTtl::OneHour).then_some("1h"),
        }
    }
}

/// The messages of a request. The rules go into `system`.
pub(super) struct Conversation<'a> {
    replay: Replay<'a>,
    /// This model takes back each signed thinking block in its place.
    preserve: bool,
}

/// One message on the wire.
#[derive(Clone, Copy)]
struct WireMessage<'r, 'a> {
    role: Role,
    blocks: Blocks<'r, 'a>,
    /// All that the message has. It then goes out without a list.
    text: Option<&'r str>,
}

/// The parts of one message. The blocks are made only while they are written.
#[derive(Clone, Copy)]
struct Blocks<'r, 'a> {
    parts: &'r [Shown<'a>],
    preserve: bool,
    without: Without,
}

/// What a request in a thread leaves out of a message.
#[derive(Clone, Copy, Default)]
struct Without {
    marks: bool,
    thinking: bool,
}

#[derive(Serialize)]
struct Written<'r, 'a> {
    role: Role,
    content: WireContent<'r, 'a>,
}

#[derive(Serialize)]
#[serde(untagged)]
enum WireContent<'r, 'a> {
    Text(&'r str),
    Blocks(Blocks<'r, 'a>),
}

fn image_source(url: &str) -> Source<'_> {
    match url
        .strip_prefix("data:")
        .and_then(|s| s.split_once(";base64,"))
    {
        Some((media_type, data)) => Source::Base64 { media_type, data },
        None => Source::Url { url },
    }
}

fn thinking_block<'a>(thought: &Thought<'a>, is_kept: bool) -> WireBlock<'a> {
    let sign = thought.signature.filter(|s| !s.trim().is_empty());
    match (is_kept, thought.redacted, sign) {
        (true, true, Some(data)) => WireBlock::RedactedThinking { data },
        (true, false, Some(signature)) => WireBlock::Thinking {
            thinking: thought.text,
            signature,
        },
        _ => WireBlock::Text { text: thought.text },
    }
}

/// `None` when the host does not take this kind of media.
fn media_block(media: &Content) -> Option<WireBlock<'_>> {
    if let Content::Document {
        name,
        media_type,
        data,
    } = media
    {
        return Some(WireBlock::Document {
            title: name,
            source: Source::Base64 { media_type, data },
        });
    }
    let Content::Image { url, .. } = media else {
        return None;
    };
    Some(WireBlock::Image {
        source: image_source(url),
    })
}

impl<'r, 'a> Blocks<'r, 'a> {
    fn iter(self) -> impl Iterator<Item = MarkedBlock<'r>> {
        let mut leading = true;
        self.parts.iter().filter_map(move |part| {
            let is_thinking = matches!(part.piece, Piece::Thinking(_));
            let block = match &part.piece {
                Piece::Thinking(thought) => thinking_block(thought, leading || self.preserve),
                Piece::Media(media) => media_block(media)?,
                Piece::Refused => return None,
                Piece::Text(text) => WireBlock::Text { text },
                Piece::Call(call) => WireBlock::ToolUse {
                    id: &call.id,
                    name: call.name,
                    input: call.input,
                },
                Piece::Result(result) => WireBlock::ToolResult {
                    tool_use_id: &result.id,
                    content: result.text,
                    is_error: result.is_error,
                },
            };
            leading &= is_thinking;
            let is_unwanted = match block {
                WireBlock::Text { text } => text.trim().is_empty(),
                WireBlock::Thinking { .. } | WireBlock::RedactedThinking { .. } => {
                    self.without.thinking
                }
                WireBlock::ToolUse { .. }
                | WireBlock::ToolResult { .. }
                | WireBlock::Image { .. }
                | WireBlock::Document { .. } => false,
            };
            if is_unwanted {
                return None;
            }
            let mark = part.cache.filter(|_| !self.without.marks && !is_thinking);
            Some(MarkedBlock {
                block,
                cache_control: mark.map(CacheControl::from),
            })
        })
    }

    /// The shortest lifetime of the marks.
    fn ttl(self) -> Option<CacheTtl> {
        shortest(self.iter().filter_map(|block| match block.cache_control? {
            CacheControl::Ephemeral { ttl: Some(_) } => Some(CacheTtl::OneHour),
            CacheControl::Ephemeral { ttl: None } => Some(CacheTtl::FiveMinutes),
        }))
    }

    /// The text, when it is all that the message has.
    fn lone_text(self) -> Option<&'r str> {
        let mut blocks = self.iter();
        match (blocks.next()?, blocks.next()) {
            (
                MarkedBlock {
                    block: WireBlock::Text { text },
                    cache_control: None,
                },
                None,
            ) => Some(text),
            _ => None,
        }
    }
}

impl Serialize for Blocks<'_, '_> {
    fn serialize<S: serde::Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        out.collect_seq(self.iter())
    }
}

impl<'r, 'a> WireMessage<'r, 'a> {
    /// `None` when nothing of the message goes out.
    fn of(turn: Turn<'r, 'a>, preserve: bool) -> Option<Self> {
        let blocks = Blocks {
            parts: turn.parts,
            preserve,
            without: Without::default(),
        };
        blocks.iter().next()?;
        let mut parts = turn.parts.iter();
        let thinks = parts.any(|part| matches!(part.piece, Piece::Thinking(_)));
        let text = blocks.lone_text().filter(|_| !thinks);
        Some(Self {
            role: turn.role,
            blocks,
            text,
        })
    }
}

impl Serialize for WireMessage<'_, '_> {
    fn serialize<S: serde::Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        let blocks = WireContent::Blocks(self.blocks);
        Written {
            role: self.role,
            content: self.text.map_or(blocks, WireContent::Text),
        }
        .serialize(out)
    }
}

impl<'a> Conversation<'a> {
    fn iter(&self) -> impl Iterator<Item = WireMessage<'_, 'a>> {
        let turns = self.replay.turns().filter(|turn| !is_rule(turn.role));
        turns.filter_map(|turn| {
            let preserve = self.preserve && turn.role == Role::Assistant;
            WireMessage::of(turn, preserve)
        })
    }
}

impl Conversation<'_> {
    pub(super) fn ttl(&self) -> Option<CacheTtl> {
        shortest(self.iter().filter_map(|message| message.blocks.ttl()))
    }
}

impl Serialize for Conversation<'_> {
    fn serialize<S: serde::Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        out.collect_seq(self.iter())
    }
}

fn is_rule(role: Role) -> bool {
    matches!(role, Role::System | Role::Developer)
}

/// The rules with a cache mark. Without a mark they go out as one text.
pub(super) struct System<'a>(Vec<Shown<'a>>);

impl System<'_> {
    pub(super) fn ttl(&self) -> Option<CacheTtl> {
        self.blocks().ttl()
    }

    fn blocks(&self) -> Blocks<'_, '_> {
        Blocks {
            parts: &self.0,
            preserve: false,
            without: Without::default(),
        }
    }
}

impl Serialize for System<'_> {
    fn serialize<S: serde::Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        self.blocks().serialize(out)
    }
}

/// Routes that bind signed blocks to the preceding conversation.
#[must_use]
pub fn preserves_thinking(provider: &str, model: &str) -> bool {
    matches!(provider, "anthropic" | "anthropic-coding-plan")
        && matches!(model, "claude-opus-5-6" | "claude-sonnet-5-6")
}

/// What Vis reads of the `thinking` that the user set.
#[derive(Default, Deserialize)]
#[serde(default)]
struct ThinkingOption<'a> {
    #[serde(rename = "type", borrow, deserialize_with = "text")]
    kind: Cow<'a, str>,
    #[serde(deserialize_with = "count")]
    budget_tokens: Option<u64>,
}

/// Vis can fold earlier tool results. Keep matching signatures across folds.
/// Keep the thread identity stable from the first adaptive request.
fn bind_thinking(body: &mut Fields<'_>, signed_history: bool) {
    let is_unset = matches!(
        body.get(Key::Thinking),
        None | Some(Field::Given(Value::Null))
    );
    if signed_history && is_unset {
        body.set(Key::Thinking, adaptive(None));
    }
    match body.get(Key::Thinking) {
        Some(Field::Thinking(Thinking::Adaptive { .. })) => {
            body.set(Key::Thinking, adaptive(Some(BlockBinding::DropBlock)));
        }
        Some(Field::Given(Value::Object(given)))
            if !Key::BlockBinding.is_in(given)
                && view::<ThinkingOption<'_>>(given).kind == "adaptive" =>
        {
            let binding = Field::Binding(BlockBinding::DropBlock);
            body.set_in(Key::Thinking, Key::BlockBinding, binding);
        }
        _ => {}
    }
}

fn adaptive(block_binding: Option<BlockBinding>) -> Thinking {
    Thinking::Adaptive {
        display: None,
        block_binding,
    }
}

/// A thinking budget needs more room than itself. An effort goes with adaptive thinking only.
fn fit_thinking<'a>(body: &mut Fields<'a>, given: Option<&Value>, effort: Option<&'a str>) {
    let (is_adaptive, budget) = match body.get(Key::Thinking) {
        Some(Field::Thinking(Thinking::Adaptive { .. })) => (true, None),
        Some(Field::Thinking(Thinking::Enabled { budget_tokens, .. })) => (false, *budget_tokens),
        Some(Field::Given(_) | Field::Fields(_)) => {
            let given: ThinkingOption<'_> = given.map(view).unwrap_or_default();
            let budget = given.budget_tokens.filter(|_| given.kind == "enabled");
            (given.kind == "adaptive", budget)
        }
        _ => (false, None),
    };
    if let Some(budget) = budget.filter(|budget| *budget > 0) {
        let max = match body.get(Key::MaxTokens) {
            Some(Field::Number(max)) => Some(*max),
            Some(Field::Given(max)) => max.as_u64(),
            _ => None,
        };
        let room = max.unwrap_or(DEFAULT_MAX_TOKENS);
        body.set(Key::MaxTokens, room.max(budget.saturating_add(1024)));
    }
    if is_adaptive && let Some(effort) = effort {
        body.set_in(Key::OutputConfig, Key::Effort, effort);
    }
}

fn thinking_field(thinking: &AnthropicThinking) -> Thinking {
    match thinking {
        AnthropicThinking::Adaptive => adaptive(None),
        AnthropicThinking::Budget(budget) => Thinking::Enabled {
            budget_tokens: Some(*budget),
            clear_thinking: None,
        },
        AnthropicThinking::Disabled => Thinking::Disabled,
    }
}

fn is_signed(part: &Shown<'_>) -> bool {
    matches!(part.piece, Piece::Thinking(Thought { signature: Some(sign), .. }) if !sign.trim().is_empty())
}

/// The rules of the request, after the identity of Claude Code.
fn system<'a>(facts: &'a ProviderFacts, replay: &Replay<'a>) -> Option<Field<'a>> {
    let mut parts = Vec::new();
    if let Some(identity) = &facts.anthropic_identity {
        let is_marked = replay.parts().iter().any(|part| part.cache.is_some());
        parts.push(Shown {
            piece: Piece::Text(identity),
            cache: (!is_marked).then_some(CacheTtl::FiveMinutes),
        });
    }
    for turn in replay.turns().filter(|turn| is_rule(turn.role)) {
        parts.extend_from_slice(turn.parts);
    }
    if parts.is_empty() {
        return None;
    }
    if parts.iter().any(|part| part.cache.is_some()) {
        return Some(Field::Blocks(System(parts)));
    }
    Some(Field::Text(lines(texts_of(&parts), "\n")))
}

fn shape<'a>(request: &'a CanonicalRequest, facts: &'a ProviderFacts) -> Fields<'a> {
    let preserve = preserves_thinking(&facts.provider, &request.model);
    let mut replay = Replay::of(&request.messages, &request.model, facts, ApiStyle::Messages);
    let is_signed_reply =
        |turn: Turn<'_, '_>| turn.role == Role::Assistant && turn.parts.iter().any(is_signed);
    let signed_history = preserve && replay.turns().any(is_signed_reply);
    // A session owns its rolling markers. Direct calls mark the last system block by default.
    if (facts.anthropic_auto_cache || request.cache_key.is_none())
        && !replay.parts().iter().any(|part| part.cache.is_some())
        && let Some(last) = replay
            .last_mut(0, |turn| turn.role == Role::System)
            .and_then(<[_]>::last_mut)
    {
        last.cache = Some(CacheTtl::FiveMinutes);
    }
    let system = system(facts, &replay);
    let mut body = Fields::default();
    body.set(Key::Model, request.model.as_str());
    let messages = Conversation { replay, preserve };
    body.set(Key::Messages, Field::Messages(messages));
    let limit = request.max_tokens.unwrap_or(DEFAULT_MAX_TOKENS);
    body.set(Key::MaxTokens, limit);
    let is_stream = stream_requested(request, facts);
    body.set_some(Key::Stream, is_stream.then_some(true));
    let thinking = facts.anthropic_thinking.as_ref().map(thinking_field);
    body.set_some(Key::Thinking, thinking);
    body.merge(
        &facts.extra_body,
        &[
            Key::System,
            Key::Tools,
            Key::ToolChoice,
            Key::StreamOptions,
            Key::PromptCacheKey,
            Key::Text,
            Key::ReasoningEffort,
        ],
    );
    if matches!(
        facts.provider.as_str(),
        "zai" | "zai-coding-plan" | "zai-coding"
    ) {
        let effort = Key::ReasoningEffort.of(&facts.extra_body);
        body.set_some(Key::ReasoningEffort, effort);
    }
    let tier = body.given(Key::ServiceTier).and_then(Value::as_str);
    if matches!(tier, Some("priority" | "ultrafast")) {
        body.remove(Key::ServiceTier);
    }
    if preserve {
        bind_thinking(&mut body, signed_history);
    }
    let given = Key::Thinking.of(&facts.extra_body);
    fit_thinking(&mut body, given, request.reasoning_effort.as_deref());
    tools(
        request,
        &mut body,
        ApiStyle::Messages,
        facts.strip_additional_properties,
    );
    body.set_some(Key::System, system);
    body
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct CacheMark<'a> {
    #[serde(borrow, deserialize_with = "text")]
    ttl: Cow<'a, str>,
}

/// Whether some JSON of the caller has a mark of an hour.
fn holds_long_cache(value: &Value) -> bool {
    match value {
        Value::Array(rows) => rows.iter().any(holds_long_cache),
        Value::Object(fields) => {
            let mark = Key::CacheControl.of(fields);
            mark.is_some_and(|mark| view::<CacheMark<'_>>(mark).ttl == "1h")
                || fields.values().any(holds_long_cache)
        }
        Value::Null | Value::Bool(_) | Value::Number(_) | Value::String(_) => false,
    }
}

fn is_long(block: &MarkedBlock<'_>) -> bool {
    matches!(
        block.cache_control,
        Some(CacheControl::Ephemeral { ttl: Some(_) })
    ) || matches!(block.block, WireBlock::ToolUse { input, .. } if holds_long_cache(input))
}

fn has_long_cache(body: &Fields<'_>, request: &CanonicalRequest) -> bool {
    body.iter().any(|(name, field)| match field {
        Field::Given(mark) if name.is(Key::CacheControl) => {
            view::<CacheMark<'_>>(*mark).ttl == "1h" || holds_long_cache(mark)
        }
        Field::Given(value) => holds_long_cache(value),
        Field::Messages(messages) => messages
            .iter()
            .any(|message| message.blocks.iter().any(|block| is_long(&block))),
        Field::Blocks(system) => system.blocks().iter().any(|block| is_long(&block)),
        Field::Tools(_) => request
            .tools
            .iter()
            .any(|tool| holds_long_cache(&tool.schema)),
        Field::Fields(fields) => has_long_cache(fields, request),
        _ => false,
    })
}

/// The body of a request before its bytes. The choice of a thread comes first, so that a
/// short continuation never encodes the history.
pub struct Body<'a>(Fields<'a>);

impl core::fmt::Debug for Body<'_> {
    fn fmt(&self, out: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        out.debug_struct("Body").finish_non_exhaustive()
    }
}

impl Body<'_> {
    pub fn encode(&self) -> Vec<u8> {
        json_bytes(&self.0)
    }

    fn has_binding(&self) -> bool {
        let Some(thinking) = self.0.get(Key::Thinking) else {
            return false;
        };
        if let Field::Thinking(thinking) = thinking {
            return matches!(
                thinking,
                Thinking::Adaptive {
                    block_binding: Some(_),
                    ..
                }
            );
        }
        if let Field::Fields(thinking) = thinking {
            return thinking.has(Key::BlockBinding);
        }
        self.0
            .given(Key::Thinking)
            .and_then(Value::as_object)
            .is_some_and(|thinking| Key::BlockBinding.is_in(thinking))
    }
}

fn build<'a>(
    request: &'a CanonicalRequest,
    facts: &'a ProviderFacts,
    is_count: bool,
) -> (HttpRequest, Body<'a>) {
    let mut body = Body(shape(request, facts));
    let mut headers = Headers::from([(Header::AnthropicVersion, "2023-06-01".into())]);
    let mut beta = String::new();
    for (enabled, value) in [
        (
            facts.anthropic_identity.is_some(),
            "claude-code-20250219,oauth-2025-04-20",
        ),
        (body.has_binding(), "thinking-binding-controls-2026-08-01"),
        (body.0.has(Key::Fallbacks), FALLBACK_BETA),
        (has_long_cache(&body.0, request), TTL_BETA),
    ] {
        if enabled {
            if !beta.is_empty() {
                beta.push(',');
            }
            beta.push_str(value);
        }
    }
    if !beta.is_empty() {
        headers.insert(Header::AnthropicBeta, beta);
    }
    if is_count {
        // Keep the prepared input. The count endpoint does not take generation options.
        body.0.keep(&[
            Key::Model,
            Key::Messages,
            Key::System,
            Key::Tools,
            Key::ToolChoice,
            Key::Thinking,
            Key::OutputConfig,
            Key::ContextManagement,
        ]);
    }
    let wire = inference_post_bytes(
        request,
        facts,
        if is_count {
            "/messages/count_tokens"
        } else {
            "/messages"
        },
        Vec::new(),
        !is_count && stream_requested(request, facts),
        headers,
    );
    (wire, body)
}

pub(super) fn request_parts<'a>(
    request: &'a CanonicalRequest,
    facts: &'a ProviderFacts,
) -> (HttpRequest, Fields<'a>) {
    let (wire, Body(fields)) = build(request, facts, false);
    (wire, fields)
}

/// The request without its bytes, and the body that makes them.
pub fn prepare_request<'a>(
    request: &'a CanonicalRequest,
    facts: &'a ProviderFacts,
) -> (HttpRequest, Body<'a>) {
    build(request, facts, false)
}

pub fn build_request(request: &CanonicalRequest, facts: &ProviderFacts) -> HttpRequest {
    let (mut wire, body) = build(request, facts, false);
    wire.body = body.encode();
    wire
}
pub fn build_count_request(request: &CanonicalRequest, facts: &ProviderFacts) -> HttpRequest {
    let (mut wire, body) = build(request, facts, true);
    wire.body = body.encode();
    wire
}
pub fn parse_count_response(status: u16, body: &[u8]) -> Option<u64> {
    if status != 200 {
        return None;
    }
    let body = core::str::from_utf8(body).ok()?;
    read::<Counts<'_>>(body).ok()?.input_tokens
}

/// The usage of a message, or one of its iterations. Stream deltas carry cumulative counters
/// but may omit unchanged input fields.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Counts<'a> {
    #[serde(rename = "type", borrow, deserialize_with = "text")]
    kind: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "word")]
    model: Option<Cow<'a, str>>,
    #[serde(deserialize_with = "count")]
    input_tokens: Option<u64>,
    #[serde(deserialize_with = "count")]
    output_tokens: Option<u64>,
    #[serde(deserialize_with = "count")]
    cache_read_input_tokens: Option<u64>,
    #[serde(deserialize_with = "count")]
    cache_creation_input_tokens: Option<u64>,
    #[serde(deserialize_with = "object")]
    cache_creation: CacheCreation,
    #[serde(deserialize_with = "object")]
    output_tokens_details: OutputCounts,
    #[serde(borrow, deserialize_with = "rows")]
    iterations: Vec<Counts<'a>>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct CacheCreation {
    #[serde(deserialize_with = "count")]
    ephemeral_5m_input_tokens: Option<u64>,
    #[serde(deserialize_with = "count")]
    ephemeral_1h_input_tokens: Option<u64>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct OutputCounts {
    #[serde(deserialize_with = "count")]
    thinking_tokens: Option<u64>,
}

impl Counts<'_> {
    fn usage(&self, previous: Option<&Usage>) -> Usage {
        let empty = Usage::default();
        let old = previous.unwrap_or(&empty);
        let read = self.cache_read_input_tokens.unwrap_or(old.cache_read);
        let write = self.cache_creation_input_tokens.unwrap_or(old.cache_write);
        let created = &self.cache_creation;
        Usage {
            input: self
                .input_tokens
                .unwrap_or_else(|| old.regular_input())
                .saturating_add(read)
                .saturating_add(write),
            output: self.output_tokens.unwrap_or(old.output),
            cache_read: read,
            cache_write: write,
            cache_write_5m: created
                .ephemeral_5m_input_tokens
                .unwrap_or(old.cache_write_5m),
            cache_write_1h: created
                .ephemeral_1h_input_tokens
                .unwrap_or(old.cache_write_1h),
            reasoning: self
                .output_tokens_details
                .thinking_tokens
                .unwrap_or(old.reasoning),
            ..Usage::default()
        }
    }
}

/// One stream event. `kind` says which of the other keys it has.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Frame<'a> {
    #[serde(rename = "type", borrow, deserialize_with = "kind")]
    kind: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "word")]
    request_id: Option<Cow<'a, str>>,
    #[serde(deserialize_with = "count")]
    index: Option<u64>,
    #[serde(borrow, deserialize_with = "object")]
    delta: Delta<'a>,
    #[serde(borrow, deserialize_with = "object")]
    content_block: Block<'a>,
    #[serde(borrow, deserialize_with = "object")]
    message: Reply<'a>,
    #[serde(borrow, deserialize_with = "maybe")]
    usage: Option<Counts<'a>>,
    #[serde(borrow, deserialize_with = "list")]
    input_transformations: Option<Vec<Transformation<'a>>>,
    #[serde(borrow, deserialize_with = "object")]
    error: Fault<'a>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Delta<'a> {
    #[serde(rename = "type", borrow, deserialize_with = "text")]
    kind: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "text")]
    text: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "text")]
    thinking: Cow<'a, str>,
    #[serde(deserialize_with = "count")]
    estimated_tokens: Option<u64>,
    #[serde(borrow, deserialize_with = "text")]
    signature: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "text")]
    partial_json: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "word")]
    stop_reason: Option<Cow<'a, str>>,
    #[serde(deserialize_with = "maybe")]
    stop_details: Option<StopDetails>,
    #[serde(borrow, deserialize_with = "list")]
    input_transformations: Option<Vec<Transformation<'a>>>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Block<'a> {
    #[serde(rename = "type", borrow, deserialize_with = "text")]
    kind: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "text")]
    text: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "text")]
    thinking: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "text")]
    signature: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "text")]
    data: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "text")]
    id: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "text")]
    name: Cow<'a, str>,
    input: Value,
    #[serde(borrow, deserialize_with = "object")]
    from: Served<'a>,
    #[serde(borrow, deserialize_with = "object")]
    to: Served<'a>,
    #[serde(borrow, deserialize_with = "object")]
    trigger: Refusal<'a>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Served<'a> {
    #[serde(borrow, deserialize_with = "word")]
    model: Option<Cow<'a, str>>,
}

/// Why a model refused: the trigger of a fallback.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Refusal<'a> {
    #[serde(borrow, deserialize_with = "word")]
    category: Option<Cow<'a, str>>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Transformation<'a> {
    #[serde(rename = "type", borrow, deserialize_with = "text")]
    kind: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "text")]
    reason: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "text")]
    path: Cow<'a, str>,
}

impl Transformation<'_> {
    /// The place of the block, when the path names one.
    fn place(&self) -> Option<String> {
        let (message, part) = self
            .path
            .strip_prefix("messages.")?
            .split_once(".content.")?;
        let (message, part): (usize, usize) = (message.parse().ok()?, part.parse().ok()?);
        Some(format!("messages.{message}.content.{part}"))
    }
}

/// A message: the start of a stream, or a whole reply without a stream.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Reply<'a> {
    #[serde(borrow, deserialize_with = "word")]
    id: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "word")]
    model: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "maybe")]
    usage: Option<Counts<'a>>,
    #[serde(borrow, deserialize_with = "list")]
    input_transformations: Option<Vec<Transformation<'a>>>,
    #[serde(borrow, deserialize_with = "rows")]
    content: Vec<Block<'a>>,
    #[serde(borrow, deserialize_with = "word")]
    stop_reason: Option<Cow<'a, str>>,
    #[serde(deserialize_with = "maybe")]
    stop_details: Option<StopDetails>,
}

fn free_refusal(usage: &Usage, category: Option<&str>) -> bool {
    usage.output == 0
        && !matches!(
            category,
            Some("bio" | "frontier_llm" | "reasoning_extraction")
        )
}

/// Who answers on the Messages API. The usage and refusal rules of Anthropic do not hold
/// for a compatible host.
#[derive(Debug, Default, Eq, PartialEq)]
enum Vendor {
    Anthropic,
    #[default]
    Compatible,
}

#[derive(Debug, Default)]
pub struct Stream {
    declined: Vec<(String, Usage)>,
    triggers: Vec<Option<String>>,
    vendor: Vendor,
    output: Output,
    reported_reasoning: bool,
    empty_tool_input: BTreeMap<u64, String>,
    stopped: HashSet<u64>,
    fallback_index: Option<u64>,
    requested: String,
    stop_reason: Option<String>,
    thinking_open: bool,
}

impl Stream {
    pub fn new(request: &CanonicalRequest, facts: &ProviderFacts) -> Self {
        let output = Output::new(&request.model, facts);
        Self {
            output,
            vendor: match facts.provider.as_str() {
                "anthropic" | "anthropic-coding-plan" => Vendor::Anthropic,
                _ => Vendor::Compatible,
            },
            requested: request.model.clone(),
            ..Self::default()
        }
    }

    fn usage(&mut self, counts: &Counts<'_>, events: &mut Vec<StreamEvent>) {
        let mut iterations = counts.iterations.iter();
        if self.fallback_index.is_none()
            && let Some(iteration) = iterations.rfind(|row| row.kind == "fallback_message")
        {
            self.fallback("", iteration.model.as_deref(), None);
        }
        let iterations = counts
            .iterations
            .iter()
            .filter(|row| matches!(row.kind.as_ref(), "message" | "fallback_message"))
            .map(|row| {
                let model = row.model.as_deref().unwrap_or_default();
                (model.to_owned(), row.usage(None))
            })
            .collect::<Vec<_>>();
        let fell_back = self.output.data.continuation.model_fallback.is_some();
        let current = match iterations.split_last() {
            Some((last, prior)) if fell_back => {
                self.declined = prior.to_vec();
                Some(&last.1)
            }
            _ => self
                .output
                .data
                .usage
                .as_ref()
                .filter(|_| self.vendor == Vendor::Anthropic),
        };
        let usage = counts.usage(current);
        self.reported_reasoning |= counts.output_tokens_details.thinking_tokens.is_some();
        self.output.usage(usage, events);
    }

    fn fallback(&mut self, from: &str, served: Option<&str>, category: Option<&str>) {
        self.output.served_model(served);
        let Some(route) = &self.output.data.route else {
            return;
        };
        let from = if from.is_empty() {
            &self.requested
        } else {
            from
        };
        self.output.data.continuation.model_fallback = Some(ModelFallback {
            declined: Vec::new(),
            from: from.into(),
            to: route.model.clone(),
            category: category.map(str::to_owned),
        });
    }

    fn start(&mut self, n: u64, block: &Block<'_>, events: &mut Vec<StreamEvent>) {
        match block.kind.as_ref() {
            "text" => self.output.text(n, &block.text, false, events),
            "thinking" => {
                self.output.text(n, &block.thinking, true, events);
                self.output.signature(n, &block.signature, false, false);
            }
            "redacted_thinking" => self.output.signature(n, &block.data, true, false),
            "fallback" => {
                let earlier = self
                    .fallback_index
                    .and(self.output.data.continuation.model_fallback.as_ref());
                let from = earlier.map_or_else(
                    || block.from.model.as_deref().unwrap_or_default().into(),
                    |f| f.from.clone(),
                );
                let category = block.trigger.category.as_deref();
                self.fallback(&from, block.to.model.as_deref(), category);
                self.triggers.push(category.map(str::to_owned));
                self.fallback_index = Some(n);
                // The first model's text survives. Its thinking and tool calls do not.
                self.output.slots.retain(|index, slot| {
                    *index > n
                        || slot
                            .part
                            .as_ref()
                            .is_some_and(|part| matches!(part.content, Content::Text { .. }))
                });
                self.empty_tool_input.retain(|index, _| *index > n);
            }
            "tool_use" => {
                self.output.tool(n, &block.id, &block.name, "", events);
                if block.input.is_object() {
                    self.empty_tool_input.insert(n, block.input.to_string());
                }
            }
            _ => {}
        }
    }

    fn delta(&mut self, n: u64, delta: &Delta<'_>, events: &mut Vec<StreamEvent>) {
        match delta.kind.as_ref() {
            "text_delta" => self.output.text(n, &delta.text, false, events),
            "thinking_delta"
                if self.thinking_open
                    && delta.thinking.is_empty()
                    && delta.estimated_tokens.is_some_and(|n| n > 0) =>
            {
                events.push(StreamEvent::Progress);
            }
            "thinking_delta" => self.output.text(n, &delta.thinking, true, events),
            "signature_delta" => self.output.signature(n, &delta.signature, false, true),
            "input_json_delta" => {
                self.empty_tool_input.remove(&n);
                self.output.tool(n, "", "", &delta.partial_json, events);
            }
            _ => {}
        }
    }

    fn whole(&mut self, reply: Reply<'_>, events: &mut Vec<StreamEvent>) {
        self.message(&reply, events);
        for (i, block) in (0_u64..).zip(&reply.content) {
            self.start(i, block, events);
            self.stop_block(i, events);
        }
        self.stop_reason = reply.stop_reason.map(Cow::into_owned);
        self.output.data.continuation.stop_details = reply.stop_details;
        self.stop_message(events);
    }

    fn error(&mut self, fault: &Fault<'_>, events: &mut Vec<StreamEvent>) {
        self.output.failure(fault, "error", events);
        if let Some(
            code @ ("thread_not_found"
            | "thread_already_continued"
            | "thread_continue_in_flight"
            | "thread_unsupported_request"),
        ) = fault.details.error_code.as_deref()
            && let Some(StreamEvent::Error { failure }) = events.last_mut()
        {
            failure.code = Some(code.into());
        }
    }

    fn stop_block(&mut self, n: u64, events: &mut Vec<StreamEvent>) {
        self.stopped.insert(n);
        let args = self.empty_tool_input.remove(&n);
        self.output.complete_tool(n, args.as_deref(), events);
    }

    fn message(&mut self, reply: &Reply<'_>, events: &mut Vec<StreamEvent>) {
        self.output.data.continuation.response_id = reply.id.as_deref().map(str::to_owned);
        self.transformations(reply.input_transformations.as_deref());
        self.output.served_model(reply.model.as_deref());
        if let Some(counts) = &reply.usage {
            self.usage(counts, events);
        }
    }

    fn transformations(&mut self, changes: Option<&[Transformation<'_>]>) {
        let Some(changes) = changes else {
            return;
        };
        let counts = &mut self.output.data.continuation.dropped_thinking_blocks;
        counts.clear();
        for change in changes.iter().filter(|row| row.kind == "thinking_dropped") {
            let reason = match change.reason.as_ref() {
                "prefix_binding_mismatch" => "prefix",
                "model_binding_mismatch" => "model",
                "organization_binding_mismatch" => "organization",
                _ => "other",
            };
            let (count, first) = counts.entry(reason).or_default();
            *count = count.saturating_add(1);
            if first.is_none() {
                *first = change.place();
            }
        }
    }

    fn stop_message(&mut self, events: &mut Vec<StreamEvent>) {
        let facts = &mut self.output.data.continuation;
        if let Some(fallback) = &mut facts.model_fallback {
            for ((_, usage), category) in self.declined.iter_mut().zip(&self.triggers) {
                usage.unbilled = free_refusal(usage, category.as_deref());
            }
            fallback.declined = std::mem::take(&mut self.declined);
        }
        if self.vendor == Vendor::Anthropic
            && self.stop_reason.as_deref() == Some("refusal")
            && let Some(mut usage) = self.output.data.usage.clone()
        {
            let details = facts.stop_details.as_ref();
            let category = details.and_then(|details| details.category.as_deref());
            usage.unbilled = free_refusal(&usage, category);
            self.output.usage(usage, events);
        }
        self.output
            .finish(self.stop_reason.as_deref().unwrap_or("stop"), events);
        self.output.terminal(TerminalKind::Finished, "message_stop");
    }
}

impl StreamCodec for Stream {
    fn feed(&mut self, event: Event<'_>) -> Result<Vec<StreamEvent>, Error> {
        let mut events = Vec::new();
        let Event::Json { name, data } = event else {
            return Ok(events);
        };
        let frame: Frame<'_> = read(data).map_err(|_| Error::InvalidJson)?;
        if self.output.ended() {
            return Ok(events);
        }
        let kind = frame.kind.as_deref().or(name).unwrap_or_default();
        self.output.event(kind, frame.request_id.as_deref());
        let n = frame.index.unwrap_or(0);
        let open = !self.stopped.contains(&n) && self.fallback_index.is_none_or(|i| n >= i);
        match kind {
            "message_start" => {
                self.message(&frame.message, &mut events);
                events.push(StreamEvent::Progress);
            }
            "ping" if self.thinking_open => events.push(StreamEvent::Progress),
            "content_block_start" if open => {
                self.thinking_open = frame.content_block.kind == "thinking";
                self.start(n, &frame.content_block, &mut events);
            }
            "content_block_delta" if open => self.delta(n, &frame.delta, &mut events),
            "content_block_stop" if open => {
                self.thinking_open = false;
                self.stop_block(n, &mut events);
            }
            "message_delta" => {
                self.transformations(frame.input_transformations.as_deref());
                self.transformations(frame.delta.input_transformations.as_deref());
                if let Some(counts) = &frame.usage {
                    self.usage(counts, &mut events);
                }
                if let Some(reason) = frame.delta.stop_reason {
                    self.stop_reason = Some(reason.into_owned());
                }
                self.output.data.continuation.stop_details = frame.delta.stop_details;
            }
            "message_stop" => self.stop_message(&mut events),
            "error" => self.error(&frame.error, &mut events),
            "message" => {
                // A reply without a stream is this one frame.
                let reply: Reply<'_> = read(data).map_err(|_| Error::InvalidJson)?;
                self.whole(reply, &mut events);
            }
            _ => {}
        }
        Ok(events)
    }

    fn set_http_facts(&mut self, status: u16, headers: &Headers) {
        self.output.set_http_facts(status, headers);
    }

    fn eof(&mut self) -> Vec<StreamEvent> {
        self.output.eof()
    }
    fn response(&self) -> FinalResponse {
        self.output.response()
    }
    fn ended(&self) -> bool {
        self.output.ended()
    }

    fn needs_reasoning_estimate(&self, reply: &FinalResponse) -> bool {
        !self.reported_reasoning
            && reply.usage.as_ref().is_some_and(|usage| usage.output > 0)
            && reply
                .parts
                .iter()
                .any(|part| matches!(part.content, Content::Thinking { .. }))
    }
}

/// Count visible output only, in estimated tokens of four bytes. The thinking
/// block can contain a summary or no text.
pub fn estimate_reasoning(reply: &mut FinalResponse) {
    let Some(usage) = &mut reply.usage else {
        return;
    };
    let count = |text: &str| u64::try_from(text.len().div_ceil(4)).unwrap_or(u64::MAX);
    let mut visible = 0u64;
    for part in &reply.parts {
        let tokens = match &part.content {
            Content::Text { text } => count(text),
            Content::ToolCall(call) => {
                let mut text = call.name.clone();
                if let Some(raw) = call.input.as_str() {
                    text.push_str(raw);
                } else {
                    text.push_str(&call.input.to_string());
                }
                count(&text)
            }
            _ => continue,
        };
        visible = visible.saturating_add(tokens);
    }
    usage.reasoning = usage.output.saturating_sub(visible);
}
