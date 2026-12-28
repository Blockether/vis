//! Anthropic Messages and the exact input count request.
use super::*;
use crate::reasoning::Thinking;

pub const COUNT_TIMEOUT_MS: u64 = 10_000;
/// Messages requires `max_tokens`. This is what a model with an unknown maximum gets.
pub const DEFAULT_MAX_TOKENS: u64 = 32_000;
const TTL_BETA: &str = "extended-cache-ttl-2025-04-11";
const FALLBACK_BETA: &str = "server-side-fallback-2026-07-01";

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

#[derive(Serialize)]
struct WireMessage<'a> {
    role: Role,
    content: WireContent<'a>,
}

#[derive(Serialize)]
#[serde(untagged)]
enum WireContent<'a> {
    Text(&'a str),
    Blocks(Vec<MarkedBlock<'a>>),
}

/// The blocks that need no context of their message.
fn plain(content: &Content) -> Option<WireBlock<'_>> {
    Some(match content {
        Content::Text { text } => WireBlock::Text { text },
        Content::ToolCall(call) => WireBlock::ToolUse {
            id: &call.id,
            name: &call.name,
            input: &call.input,
        },
        Content::ToolResult { id, text, is_error } => WireBlock::ToolResult {
            tool_use_id: id,
            content: text,
            is_error: *is_error,
        },
        Content::Image { .. }
        | Content::Audio { .. }
        | Content::Video { .. }
        | Content::Document { .. }
        | Content::Thinking { .. } => return None,
    })
}

/// Encode the blocks with the same fields in Messages requests and stored cache rows.
#[inline(never)]
#[must_use]
pub fn plain_block(content: &Content) -> Option<Value> {
    plain(content).map(|block| json!(block))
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

fn blocks(role: Role, parts: &[Part], preserve: bool) -> Vec<MarkedBlock<'_>> {
    let mut leading = true;
    parts
        .iter()
        .filter_map(|p| {
            let block = match &p.content {
                Content::Thinking {
                    text,
                    signature,
                    redacted,
                } => {
                    let sign = signature.as_deref().filter(|s| !s.trim().is_empty());
                    match (leading || preserve, redacted, sign) {
                        (true, true, Some(data)) => WireBlock::RedactedThinking { data },
                        (true, false, Some(signature)) => WireBlock::Thinking {
                            thinking: text,
                            signature,
                        },
                        _ => WireBlock::Text { text },
                    }
                }
                Content::Image { url, .. } => {
                    leading = false;
                    WireBlock::Image {
                        source: image_source(url),
                    }
                }
                Content::Document {
                    name,
                    media_type,
                    data,
                } if accepts_input(ApiStyle::Messages, role, &p.content) => {
                    leading = false;
                    WireBlock::Document {
                        title: name,
                        source: Source::Base64 { media_type, data },
                    }
                }
                Content::Audio { .. } | Content::Video { .. } | Content::Document { .. } => {
                    return None;
                }
                content @ (Content::Text { .. }
                | Content::ToolCall(..)
                | Content::ToolResult { .. }) => {
                    leading = false;
                    plain(content)?
                }
            };
            if matches!(block, WireBlock::Text { text } if text.trim().is_empty()) {
                return None;
            }
            let mark = p
                .cache
                .filter(|_| !matches!(p.content, Content::Thinking { .. }));
            Some(MarkedBlock {
                block,
                cache_control: mark.map(CacheControl::from),
            })
        })
        .collect()
}

/// Routes that bind signed blocks to the preceding conversation.
#[must_use]
pub fn preserves_thinking(provider: &str, model: &str) -> bool {
    matches!(provider, "anthropic" | "anthropic-coding-plan")
        && matches!(model, "claude-opus-5-6" | "claude-sonnet-5-6")
}

/// Encode accepted assistant parts for the thread history check.
#[must_use]
pub fn assistant_wire(parts: &[Part], model: &str) -> Option<Value> {
    message_wire(
        Role::Assistant,
        parts,
        preserves_thinking("anthropic", model),
    )
}

fn message_wire(role: Role, parts: &[Part], preserve: bool) -> Option<Value> {
    let blocks = blocks(role, parts, preserve);
    let thinks = |p: &Part| matches!(p.content, Content::Thinking { .. });
    let content = match blocks.as_slice() {
        [] => return None,
        [
            MarkedBlock {
                block: WireBlock::Text { text },
                cache_control: None,
            },
        ] if !parts.iter().any(thinks) => WireContent::Text(text),
        _ => WireContent::Blocks(blocks),
    };
    Some(json!(WireMessage { role, content }))
}

/// What Vis reads of a body after the options of the user are in it.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Options<'a> {
    #[serde(borrow, deserialize_with = "text")]
    service_tier: Cow<'a, str>,
    #[serde(deserialize_with = "count")]
    max_tokens: Option<u64>,
    #[serde(borrow, deserialize_with = "object")]
    thinking: ThinkingOption<'a>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct ThinkingOption<'a> {
    #[serde(rename = "type", borrow, deserialize_with = "text")]
    kind: Cow<'a, str>,
    #[serde(deserialize_with = "count")]
    budget_tokens: Option<u64>,
    #[serde(deserialize_with = "given")]
    block_binding: Option<Value>,
}

/// What a provider does with a thinking block when the text before it changed.
#[derive(Serialize)]
#[serde(tag = "prefix_mismatch_behavior", rename_all = "snake_case")]
enum BlockBinding {
    DropBlock,
}

/// Vis can fold earlier tool results. Keep matching signatures across folds.
/// Keep the thread identity stable from the first adaptive request.
fn bind_thinking(body: &mut Object, signed_history: bool) {
    if signed_history && body.get("thinking").is_none_or(Value::is_null) {
        let thinking = Thinking::Adaptive { display: None };
        body.insert("thinking".into(), json!(thinking));
    }
    if let Some(Value::Object(thinking)) = body.get_mut("thinking")
        && view::<ThinkingOption<'_>>(&*thinking).kind == "adaptive"
    {
        thinking
            .entry("block_binding")
            .or_insert_with(|| json!(BlockBinding::DropBlock));
    }
}

/// A thinking budget needs more room than itself. An effort goes with adaptive thinking only.
fn fit_thinking(body: &mut Object, effort: Option<&str>) {
    let options: Options<'_> = view(&*body);
    let budget = options.thinking.budget_tokens.filter(|n| *n > 0);
    match options.thinking.kind.as_ref() {
        "enabled" => {
            let max = options.max_tokens.unwrap_or(DEFAULT_MAX_TOKENS);
            let room = budget.map(|budget| max.max(budget.saturating_add(1024)));
            optional(body, "max_tokens", room);
        }
        "adaptive" => {
            if let Some(effort) = effort {
                section(body, "output_config").insert("effort".into(), effort.into());
            }
        }
        _ => {}
    }
}

/// The fields after the messages. The field order is the order on the wire.
#[derive(Serialize)]
struct Settings {
    max_tokens: u64,
    #[serde(skip_serializing_if = "Option::is_none")]
    stream: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    thinking: Option<Thinking>,
}

fn shape(request: &CanonicalRequest, facts: &ProviderFacts) -> Object {
    let preserve = preserves_thinking(&facts.provider, &request.model);
    let mut messages = replay(request, facts, ApiStyle::Messages);
    let signed_history = preserve && messages.iter().any(|m| m.role == Role::Assistant && m.parts.iter().any(|p| matches!(&p.content, Content::Thinking { signature: Some(s), .. } if !s.trim().is_empty())));
    // A session owns its rolling markers. Direct calls mark the last system block by default.
    if (facts.anthropic_auto_cache || request.cache_key.is_none())
        && !messages
            .iter()
            .flat_map(|m| &m.parts)
            .any(|p| p.cache.is_some())
        && let Some(last) = messages
            .iter_mut()
            .rfind(|m| m.role == Role::System)
            .and_then(|m| m.parts.last_mut())
    {
        last.cache = Some(CacheTtl::FiveMinutes);
    }
    let mut system = Vec::new();
    let mut content = Vec::new();
    if let Some(identity) = &facts.anthropic_identity {
        let mut part = Part::from(Content::Text {
            text: identity.clone(),
        });
        if !messages
            .iter()
            .flat_map(|m| &m.parts)
            .any(|p| p.cache.is_some())
        {
            part.cache = Some(CacheTtl::FiveMinutes);
        }
        system.push(part);
    }
    for message in messages {
        if matches!(message.role, Role::System | Role::Developer) {
            system.extend(message.parts);
            continue;
        }
        if let Some(wire) = message_wire(
            message.role,
            &message.parts,
            preserve && message.role == Role::Assistant,
        ) {
            content.push(wire);
        }
    }
    let mut body = Object::from_iter([
        ("model".to_owned(), json!(request.model)),
        ("messages".to_owned(), Value::Array(content)),
    ]);
    let thinking = facts.anthropic_thinking.as_ref();
    body.extend(fields_of(Settings {
        max_tokens: request.max_tokens.unwrap_or(DEFAULT_MAX_TOKENS),
        stream: stream_requested(request, facts).then_some(true),
        thinking: thinking.map(|thinking| match thinking {
            AnthropicThinking::Adaptive => Thinking::Adaptive { display: None },
            AnthropicThinking::Budget(budget) => Thinking::Enabled {
                budget_tokens: Some(*budget),
                clear_thinking: None,
            },
            AnthropicThinking::Disabled => Thinking::Disabled,
        }),
    }));
    merge_extra(
        &mut body,
        facts,
        &[
            "system",
            "tools",
            "tool_choice",
            "stream_options",
            "prompt_cache_key",
            "text",
            "reasoning_effort",
        ],
    );
    if matches!(
        facts.provider.as_str(),
        "zai" | "zai-coding-plan" | "zai-coding"
    ) {
        optional(
            &mut body,
            "reasoning_effort",
            facts.extra_body.get("reasoning_effort").cloned(),
        );
    }
    let tier = view::<Options<'_>>(&body).service_tier;
    if matches!(tier.as_ref(), "priority" | "ultrafast") {
        body.remove("service_tier");
    }
    if preserve {
        bind_thinking(&mut body, signed_history);
    }
    fit_thinking(&mut body, request.reasoning_effort.as_deref());
    tools(
        request,
        &mut body,
        ApiStyle::Messages,
        facts.strip_additional_properties,
    );
    if !system.is_empty() {
        let system = if system.iter().any(|p| p.cache.is_some()) {
            json!(blocks(Role::System, &system, false))
        } else {
            let texts = system.iter().filter_map(|p| {
                let Content::Text { text } = &p.content else {
                    return None;
                };
                Some(text.as_str())
            });
            json!(texts.collect::<Vec<_>>().join("\n"))
        };
        body.insert("system".into(), system);
    }
    body
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct CacheMark<'a> {
    #[serde(borrow, deserialize_with = "text")]
    ttl: Cow<'a, str>,
}

fn has_long_cache(fields: &Object) -> bool {
    fn within(value: &Value) -> bool {
        let mut rows = value.as_array().into_iter().flatten();
        rows.any(within) || value.as_object().is_some_and(has_long_cache)
    }
    let mark = fields.get("cache_control");
    mark.is_some_and(|mark| view::<CacheMark<'_>>(mark).ttl == "1h") || fields.values().any(within)
}

fn build(
    request: &CanonicalRequest,
    facts: &ProviderFacts,
    is_count: bool,
) -> (HttpRequest, Object) {
    let mut body = shape(request, facts);
    let extended = has_long_cache(&body);
    let fallback = body.contains_key("fallbacks");
    let binding = view::<Options<'_>>(&body).thinking.block_binding;
    let mut headers = Headers::from([("anthropic-version".into(), "2023-06-01".into())]);
    let mut beta = String::new();
    for (enabled, value) in [
        (
            facts.anthropic_identity.is_some(),
            "claude-code-20250219,oauth-2025-04-20",
        ),
        (binding.is_some(), "thinking-binding-controls-2026-08-01"),
        (fallback, FALLBACK_BETA),
        (extended, TTL_BETA),
    ] {
        if enabled {
            if !beta.is_empty() {
                beta.push(',');
            }
            beta.push_str(value);
        }
    }
    if !beta.is_empty() {
        headers.insert("anthropic-beta".into(), beta);
    }
    if is_count {
        // Keep the prepared input. The count endpoint does not take generation options.
        body.retain(|key, _| {
            matches!(
                key.as_str(),
                "model"
                    | "messages"
                    | "system"
                    | "tools"
                    | "tool_choice"
                    | "thinking"
                    | "output_config"
                    | "context_management"
            )
        });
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

/// Thread selection must run before serialization so a delta never encodes the history.
pub fn prepare_request(
    request: &CanonicalRequest,
    facts: &ProviderFacts,
) -> (HttpRequest, Map<String, Value>) {
    build(request, facts, false)
}

#[expect(
    clippy::expect_used,
    reason = "a JSON map with string keys always serializes"
)]
pub fn encode_body(body: &Map<String, Value>, cache: &mut FieldCache) -> Vec<u8> {
    cache.encode(body).expect("JSON Messages body")
}

pub fn build_request(request: &CanonicalRequest, facts: &ProviderFacts) -> HttpRequest {
    let (mut wire, body) = build(request, facts, false);
    wire.body = json_bytes(&body);
    wire
}
pub fn build_count_request(request: &CanonicalRequest, facts: &ProviderFacts) -> HttpRequest {
    let (mut wire, body) = build(request, facts, true);
    wire.body = json_bytes(&body);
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
    #[serde(deserialize_with = "given")]
    stop_details: Option<Value>,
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

/// Why a model refused: the trigger of a fallback or the stop details.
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
    #[serde(deserialize_with = "given")]
    stop_details: Option<Value>,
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
            let refusal: Refusal<'_> = details.map(view).unwrap_or_default();
            usage.unbilled = free_refusal(&usage, refusal.category.as_deref());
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
