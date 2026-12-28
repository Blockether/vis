//! Pure request builders and stream reducers.
mod arguments;
mod cache_key;
mod fields;
pub use fields::FieldCache;
pub mod chat;
pub mod cloud_code;
pub mod gemini;
pub mod messages;
pub mod responses;

use crate::{
    canonical::*,
    ports::{Headers, HttpRequest, Method, header},
    presets::ApiStyle,
    sse::{Error, Event},
};
use serde::{Deserialize, Deserializer, Serialize};
use serde_json::{Map, Value, json};
use std::{
    borrow::Cow,
    collections::{BTreeMap, HashSet},
};
use vis_contract::foreign::{
    count, flag, given, list, maybe, object, present, read, rows, text, values, view, word,
};

type Object = Map<String, Value>;

#[derive(Clone, Default)]
pub struct ProviderFacts {
    pub provider: String,
    pub base_url: String,
    pub headers: Headers,
    pub extra_body: Object,
    pub responses_path: Option<String>,
    pub codex: bool,
    pub stateless_items: bool,
    pub disable_explicit_cache: bool,
    pub disable_reasoning_echo: bool,
    pub disable_stream_usage: bool,
    pub completion_token_limit: bool,
    pub strip_additional_properties: bool,
    pub anthropic_identity: Option<String>,
    pub anthropic_auto_cache: bool,
    pub anthropic_thinking: Option<AnthropicThinking>,
}

impl core::fmt::Debug for ProviderFacts {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        f.debug_struct("ProviderFacts")
            .field("provider", &self.provider)
            .finish_non_exhaustive()
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum AnthropicThinking {
    Adaptive,
    Budget(u64),
    Disabled,
}

pub trait StreamCodec: Send {
    /// Read one frame. `Err` means that its data is not JSON.
    fn feed(&mut self, event: Event<'_>) -> Result<Vec<StreamEvent>, Error>;
    fn set_http_facts(&mut self, status: u16, headers: &Headers);
    fn eof(&mut self) -> Vec<StreamEvent>;
    fn response(&self) -> FinalResponse;
    /// Whether the stream already reached a terminal event. The driver calls
    /// this after every chunk, so it must not build or clone the response.
    fn ended(&self) -> bool;
    fn needs_reasoning_estimate(&self, _reply: &FinalResponse) -> bool {
        false
    }
}

pub(crate) fn post(
    f: &ProviderFacts,
    path: &str,
    body: &impl Serialize,
    stream: bool,
    defaults: Headers,
) -> HttpRequest {
    post_bytes(f, path, json_bytes(body), stream, defaults)
}

fn post_bytes(
    f: &ProviderFacts,
    path: &str,
    body: Vec<u8>,
    stream: bool,
    defaults: Headers,
) -> HttpRequest {
    let mut headers = Headers::from([("content-type".into(), "application/json".into())]);
    if stream {
        headers.insert("accept-encoding".into(), "identity".into());
    }
    headers.extend(defaults);
    headers.extend(
        f.headers
            .iter()
            .map(|(k, v)| (k.to_ascii_lowercase(), v.clone())),
    );
    if stream {
        headers.insert("accept".into(), "text/event-stream".into());
    }
    HttpRequest {
        method: Method::Post,
        url: format!(
            "{}/{}",
            f.base_url.trim_end_matches('/'),
            path.trim_start_matches('/')
        ),
        headers,
        body,
    }
}

fn copilot_base(facts: &ProviderFacts) -> Option<(&str, &str)> {
    if !facts.provider.starts_with("github-copilot") {
        return None;
    }
    let (scheme, rest) = facts.base_url.split_once("://")?;
    if !matches!(scheme, "http" | "https") {
        return None;
    }
    let authority = rest.split(['/', '?', '#']).next()?;
    if authority.is_empty() || authority.contains('@') {
        return None;
    }
    let root = facts.base_url.get(..scheme.len() + 3 + authority.len())?;
    let host = authority.split(':').next()?;
    Some((root, host))
}

fn stream_requested(request: &CanonicalRequest, facts: &ProviderFacts) -> bool {
    request.stream || requires_stream(facts)
}

/// These Copilot endpoints reject non-streaming inference requests.
pub fn requires_stream(facts: &ProviderFacts) -> bool {
    copilot_base(facts).is_some_and(|(_, host)| {
        let host = host.to_ascii_lowercase();
        host.strip_prefix("api.")
            .or_else(|| host.strip_prefix("proxy."))
            .is_some_and(|suffix| {
                matches!(
                    suffix,
                    "individual.githubcopilot.com"
                        | "business.githubcopilot.com"
                        | "enterprise.githubcopilot.com"
                )
            })
    })
}

fn inference_post_bytes(
    request: &CanonicalRequest,
    facts: &ProviderFacts,
    path: &str,
    body: Vec<u8>,
    stream: bool,
    mut defaults: Headers,
) -> HttpRequest {
    let copilot = facts.provider.starts_with("github-copilot");
    if copilot {
        let mut agent = request.background;
        let mut vision = false;
        for message in &request.messages {
            agent |= message.role == Role::Assistant;
            for part in &message.parts {
                agent |= matches!(part.content, Content::ToolResult { .. });
                vision |= matches!(part.content, Content::Image { .. });
            }
        }
        defaults.insert(
            "x-initiator".into(),
            if agent { "agent" } else { "user" }.into(),
        );
        defaults.insert("openai-intent".into(), "conversation-edits".into());
        if vision {
            defaults.insert("copilot-vision-request".into(), "true".into());
        }
    }
    let mut http = post_bytes(facts, path, body, stream, defaults);
    if let Some((root, _)) = copilot_base(facts) {
        let api = if path.starts_with("/messages") {
            "/v1"
        } else {
            ""
        };
        http.url = format!("{root}{api}{path}");
    }
    http
}

fn chat_audio_format(media_type: &str) -> Option<&'static str> {
    match media_type {
        "audio/wav" => Some("wav"),
        "audio/mpeg" | "audio/mp3" => Some("mp3"),
        _ => None,
    }
}

/// Check a typed binary part before selecting a route. Do not fetch a URL or read a file.
#[must_use]
pub fn accepts_input(style: ApiStyle, role: Role, content: &Content) -> bool {
    accepts_provider_input(style, "", role, content)
}

/// The same gate drives the composer, routing and the wire encoder.
pub fn accepts_recording(style: ApiStyle, provider: &str, mime: &str) -> bool {
    use ApiStyle::*;
    match style {
        Chat => {
            chat_audio_format(mime).is_some() || (provider == "openrouter" && mime == "video/mp4")
        }
        Gemini | CloudCode => matches!(
            mime,
            "video/mp4"
                | "video/quicktime"
                | "audio/wav"
                | "audio/mpeg"
                | "audio/mp3"
                | "audio/flac"
                | "audio/aac"
                | "audio/ogg"
                | "audio/aiff"
        ),
        Responses => {
            provider == "openai-codex"
                && matches!(
                    mime,
                    "audio/wav" | "audio/mpeg" | "audio/mp4" | "audio/ogg" | "audio/webm"
                )
        }
        Messages => false,
    }
}

pub fn accepts_provider_input(
    style: ApiStyle,
    provider: &str,
    role: Role,
    content: &Content,
) -> bool {
    let data = match content {
        Content::Audio { media_type, data }
            if role == Role::User
                && media_type.starts_with("audio/")
                && accepts_recording(style, provider, media_type) =>
        {
            data
        }
        Content::Video { media_type, data }
            if role == Role::User
                && media_type.starts_with("video/")
                && accepts_recording(style, provider, media_type) =>
        {
            data
        }
        Content::Document {
            name,
            media_type,
            data,
        } if role == Role::User && !name.trim().is_empty() => {
            if media_type != "application/pdf" {
                return false;
            }
            data
        }
        Content::Video { .. } | Content::Audio { .. } | Content::Document { .. } => return false,
        _ => return true,
    };
    valid_inline(data)
}

fn valid_inline(data: &str) -> bool {
    let payload = data.trim_end_matches('=');
    !payload.is_empty()
        && data.len() <= 8 * 1024 * 1024
        && data.len().is_multiple_of(4)
        && data.len() - payload.len() <= 2
        && payload
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'+' | b'/'))
}

/// The options of the user that a codec gives another name or place.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Extra<'a> {
    #[serde(deserialize_with = "given")]
    max_tokens: Option<Value>,
    #[serde(deserialize_with = "given")]
    max_output_tokens: Option<Value>,
    #[serde(borrow, deserialize_with = "word")]
    reasoning_effort: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "word")]
    verbosity: Option<Cow<'a, str>>,
    #[serde(deserialize_with = "given")]
    response_format: Option<Value>,
    #[serde(rename = "generationConfig", deserialize_with = "given")]
    generation_config: Option<Value>,
    #[serde(deserialize_with = "given")]
    temperature: Option<Value>,
    #[serde(rename = "thinkingConfig", deserialize_with = "given")]
    thinking_config: Option<Value>,
}

impl Extra<'_> {
    fn output_limit(&self) -> Option<u64> {
        let limit = self.max_output_tokens.as_ref();
        limit.or(self.max_tokens.as_ref())?.as_u64()
    }
}

/// The object `key` of a request body. It replaces a value of another type.
#[expect(
    clippy::expect_used,
    reason = "the line before puts an object in the field"
)]
fn section<'a>(body: &'a mut Object, key: &str) -> &'a mut Object {
    let value = body.entry(key).or_insert(Value::Null);
    if !value.is_object() {
        *value = Object::new().into();
    }
    value.as_object_mut().expect("an object")
}

/// The fields of a typed part, for the open map of a request body. The options of the user
/// can replace each of them.
pub(crate) fn open(fields: impl Serialize) -> Object {
    match serde_json::to_value(fields) {
        Ok(Value::Object(fields)) => fields,
        _ => Object::new(),
    }
}

/// Set a field of a request body, when there is a value for it.
fn optional(body: &mut Object, key: &str, value: Option<impl Into<Value>>) {
    if let Some(value) = value {
        body.insert(key.into(), value.into());
    }
}

const SCHEMA_NAME_MAPS: [&str; 6] = [
    "properties",
    "patternproperties",
    "$defs",
    "definitions",
    "dependentschemas",
    "dependencies",
];

fn named_schema_map(key: &str) -> bool {
    SCHEMA_NAME_MAPS
        .iter()
        .any(|name| key.eq_ignore_ascii_case(name))
}

fn tool_field(name: &str, strip_additional: bool) -> bool {
    name.eq_ignore_ascii_case("strict")
        || strip_additional && name.eq_ignore_ascii_case("additionalProperties")
}

/// Remove `strict` and, on request, `additionalProperties` from every schema
/// keyword position. A key under `properties`, `patternProperties`, `$defs`,
/// `definitions`, `dependentSchemas` or draft-07 `dependencies` is a schema
/// NAME the caller chose, so it stays even when it reads like one of those keywords.
fn strip_tool_fields(v: &mut Value, strip_additional: bool) {
    strip_schema(v, strip_additional, false);
}

fn strip_schema(v: &mut Value, strip_additional: bool, names: bool) {
    match v {
        Value::Array(values) => values
            .iter_mut()
            .for_each(|v| strip_schema(v, strip_additional, names)),
        Value::Object(fields) => {
            if names {
                // Each value of a name map is a schema, whatever its name.
                fields
                    .values_mut()
                    .for_each(|v| strip_schema(v, strip_additional, false));
                return;
            }
            fields.retain(|name, _| !tool_field(name, strip_additional));
            fields
                .iter_mut()
                .for_each(|(key, v)| strip_schema(v, strip_additional, named_schema_map(key)));
        }
        _ => {}
    }
}

/// The tools of a request and the choice of a tool. The field order is the order on the wire.
#[derive(Serialize)]
struct ToolFields<'a> {
    tools: Vec<ToolRow<'a>>,
    tool_choice: Choice<'a>,
}

#[derive(Serialize)]
#[serde(untagged)]
enum ToolRow<'a> {
    Plain(Tool<'a>),
    Chat {
        r#type: &'static str,
        function: Tool<'a>,
    },
}

#[derive(Serialize)]
#[serde(untagged)]
enum Choice<'a> {
    Word(ChoiceWord),
    Kind(ChoiceKind<'a>),
}

#[derive(Serialize)]
#[serde(rename_all = "snake_case")]
enum ChoiceWord {
    Auto,
    None,
    Required,
}

#[derive(Serialize)]
#[serde(tag = "type", rename_all = "snake_case")]
enum ChoiceKind<'a> {
    Any,
    Auto,
    Tool { name: &'a str },
    Function(ChosenFunction<'a>),
}

/// Responses has the name beside the type. Chat has it in `function`.
#[derive(Serialize)]
#[serde(rename_all = "snake_case")]
enum ChosenFunction<'a> {
    Name(&'a str),
    Function { name: &'a str },
}

/// The field order is the order on the wire. Chat puts this in `function`.
#[derive(Serialize)]
struct Tool<'a> {
    name: &'a str,
    #[serde(skip_serializing_if = "Option::is_none")]
    description: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    input_schema: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    parameters: Option<Value>,
    #[serde(rename = "type", skip_serializing_if = "Option::is_none")]
    kind: Option<&'static str>,
}

/// The input schema of a tool as the providers take it.
fn tool_schema(tool: &ToolDefinition, strip_additional: bool) -> Value {
    let mut schema = if tool.schema.is_null() {
        json!({"type":"object","properties":{}})
    } else {
        tool.schema.clone()
    };
    strip_tool_fields(&mut schema, strip_additional);
    schema
}

fn tools(request: &CanonicalRequest, body: &mut Object, style: ApiStyle, strip_additional: bool) {
    // Gemini builds its own function declarations.
    if request.tools.is_empty() || style == ApiStyle::Gemini {
        return;
    }
    let tools = request.tools.iter().map(|tool| {
        let schema = tool_schema(tool, strip_additional);
        let (input_schema, parameters) = if style == ApiStyle::Messages {
            (Some(schema), None)
        } else {
            (None, Some(schema))
        };
        let tool = Tool {
            name: &tool.name,
            description: tool.description.as_deref(),
            input_schema,
            parameters,
            kind: (style == ApiStyle::Responses).then_some("function"),
        };
        if style == ApiStyle::Chat {
            ToolRow::Chat {
                r#type: "function",
                function: tool,
            }
        } else {
            ToolRow::Plain(tool)
        }
    });
    body.extend(open(ToolFields {
        tools: tools.collect(),
        tool_choice: Choice::of(&request.tool_choice, style),
    }));
}

impl<'a> Choice<'a> {
    fn of(choice: &'a ToolChoice, style: ApiStyle) -> Self {
        match (choice, style) {
            (ToolChoice::Named(name), ApiStyle::Messages) => Self::Kind(ChoiceKind::Tool { name }),
            (ToolChoice::Named(name), ApiStyle::Responses) => {
                Self::Kind(ChoiceKind::Function(ChosenFunction::Name(name)))
            }
            (ToolChoice::Named(name), ApiStyle::Chat | ApiStyle::Gemini | ApiStyle::CloudCode) => {
                Self::Kind(ChoiceKind::Function(ChosenFunction::Function { name }))
            }
            (ToolChoice::Required, ApiStyle::Messages) => Self::Kind(ChoiceKind::Any),
            (_, ApiStyle::Messages) => Self::Kind(ChoiceKind::Auto),
            (ToolChoice::Required, _) => Self::Word(ChoiceWord::Required),
            (ToolChoice::None, _) => Self::Word(ChoiceWord::None),
            (ToolChoice::Auto, _) => Self::Word(ChoiceWord::Auto),
        }
    }
}

fn merge_extra(body: &mut Object, facts: &ProviderFacts, excluded: &[&str]) {
    body.extend(
        facts
            .extra_body
            .iter()
            .filter(|(k, _)| !excluded.contains(&k.as_str()))
            .map(|(k, v)| (k.clone(), v.clone())),
    );
}

#[expect(
    clippy::expect_used,
    reason = "a body has only text keys and no failing serializer"
)]
pub(crate) fn json_bytes(body: &impl Serialize) -> Vec<u8> {
    serde_json::to_vec(body).expect("a JSON request body")
}

fn normal_id(id: &str) -> String {
    let mut id_clean: String = id
        .chars()
        .map(|c| {
            if c.is_ascii_alphanumeric() || matches!(c, '-' | '_') {
                c
            } else {
                '_'
            }
        })
        .collect();
    if id_clean.len() > 64 {
        // Hash the UTF-16 string with the 31-multiplier string hash, then apply Murmur3.
        let hash = id
            .encode_utf16()
            .fold(0_u32, |h, c| h.wrapping_mul(31).wrapping_add(c.into()));
        let mix = hash
            .wrapping_mul(0xcc9e2d51)
            .rotate_left(15)
            .wrapping_mul(0x1b873593);
        let mut h = (if hash == 0 {
            0
        } else {
            mix.rotate_left(13).wrapping_mul(5).wrapping_add(0xe6546b64)
        }) ^ 4;
        if hash == 0 {
            h = 0;
        }
        h = (h ^ (h >> 16)).wrapping_mul(0x85ebca6b);
        h = (h ^ (h >> 13)).wrapping_mul(0xc2b2ae35);
        h ^= h >> 16;
        let mut digits = Vec::new();
        loop {
            digits.push(char::from_digit(h % 36, 36).unwrap_or('0'));
            h /= 36;
            if h == 0 {
                break;
            }
        }
        id_clean.truncate(53);
        return format!(
            "{}_{}",
            id_clean.trim_end_matches('_'),
            digits
                .into_iter()
                .rev()
                .chain(core::iter::repeat('0'))
                .take(10)
                .collect::<String>()
        );
    }
    let clean = id_clean.trim_end_matches('_');
    if clean.is_empty() {
        id.into()
    } else {
        clean.into()
    }
}

fn wire_id(id: &str, style: ApiStyle) -> String {
    if style == ApiStyle::Responses
        && let Some((call, item)) = id.split_once('|')
    {
        let item = if item.starts_with("fc_") {
            item.into()
        } else {
            format!("fc_{item}")
        };
        return format!("{}|{}", normal_id(call), normal_id(&item));
    }
    normal_id(id)
}

fn replay(request: &CanonicalRequest, facts: &ProviderFacts, style: ApiStyle) -> Vec<Message> {
    replay_slice(&request.messages, &request.model, facts, style)
}

fn replay_slice(
    input: &[Message],
    model: &str,
    facts: &ProviderFacts,
    style: ApiStyle,
) -> Vec<Message> {
    let mut messages: Vec<_> = input
        .iter()
        .filter(|m| {
            m.role != Role::Assistant
                || !matches!(
                    m.finish,
                    Some(
                        FinishReason::Incomplete
                            | FinishReason::Refusal
                            | FinishReason::ContentFilter
                    )
                ) && !matches!(&m.finish, Some(FinishReason::Other(reason)) if matches!(reason.as_str(), "aborted" | "error" | "interrupted"))
        })
        .cloned()
        .collect();
    let mut ids = BTreeMap::new();
    for m in &mut messages {
        let foreign = m
            .origin
            .as_ref()
            .is_some_and(|o| o.provider != facts.provider || o.model != model);
        if m.role == Role::Assistant
            && foreign
            && m.parts
                .iter()
                .any(|p| matches!(p.content, Content::Thinking { .. }))
        {
            m.parts
                .retain(|p| !matches!(p.content, Content::Thinking { .. }));
        }
        if !m
            .parts
            .iter()
            .any(|p| matches!(p.content, Content::ToolCall(_)))
        {
            continue;
        }
        for p in &mut m.parts {
            if let Content::ToolCall(call) = &mut p.content {
                let original = core::mem::take(&mut call.id);
                let target = if foreign && style == ApiStyle::Responses {
                    original
                        .split_once('|')
                        .map_or(original.as_str(), |(call, _)| call)
                } else {
                    &original
                };
                call.id = wire_id(target, style);
                ids.insert(original, call.id.clone());
            }
        }
    }
    let mut results = HashSet::new();
    for m in &mut messages {
        if !m
            .parts
            .iter()
            .any(|p| matches!(p.content, Content::ToolResult { .. }))
        {
            continue;
        }
        m.parts.retain_mut(|p| {
            let Content::ToolResult { id, .. } = &mut p.content else {
                return true;
            };
            // Replay may have dropped the assistant message that owned this result.
            let Some(wire) = ids.get(id) else {
                return false;
            };
            id.clone_from(wire);
            results.insert(id.clone());
            true
        });
    }
    if style == ApiStyle::Gemini {
        return messages;
    }
    let mut out = Vec::new();
    let mut messages = messages.into_iter().peekable();
    while let Some(m) = messages.next() {
        let missing: Vec<_> = m
            .parts
            .iter()
            .filter_map(|p| match &p.content {
                Content::ToolCall(call)
                    if m.role == Role::Assistant && !results.contains(&call.id) =>
                {
                    Some(Part::from(Content::ToolResult {
                        id: call.id.clone(),
                        text: "No result: the tool call did not complete (failed or interrupted)."
                            .into(),
                        is_error: true,
                    }))
                }
                _ => None,
            })
            .collect();
        if !m.parts.is_empty() {
            out.push(m);
        }
        if !missing.is_empty() {
            if let Some(mut m) = messages.next_if(|m| {
                m.role == Role::User
                    && m.parts
                        .iter()
                        .any(|p| matches!(p.content, Content::ToolResult { .. }))
            }) {
                m.parts.extend(missing);
                out.push(m);
            } else {
                out.push(Message::new(Role::User, missing));
            }
        }
    }
    out
}

/// The token counts of both OpenAI APIs and of the hosts that are compatible with one.
#[derive(Default, Deserialize)]
#[serde(default)]
struct OpenAiUsage {
    #[serde(deserialize_with = "count")]
    prompt_tokens: Option<u64>,
    #[serde(deserialize_with = "count")]
    input_tokens: Option<u64>,
    #[serde(deserialize_with = "count")]
    completion_tokens: Option<u64>,
    #[serde(deserialize_with = "count")]
    output_tokens: Option<u64>,
    #[serde(deserialize_with = "count")]
    prompt_cache_hit_tokens: Option<u64>,
    #[serde(deserialize_with = "count")]
    cache_creation_input_tokens: Option<u64>,
    #[serde(deserialize_with = "object")]
    prompt_tokens_details: InputDetails,
    #[serde(deserialize_with = "object")]
    input_tokens_details: InputDetails,
    #[serde(deserialize_with = "object")]
    completion_tokens_details: OutputDetails,
    #[serde(deserialize_with = "object")]
    output_tokens_details: OutputDetails,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct InputDetails {
    #[serde(deserialize_with = "count")]
    cached_tokens: Option<u64>,
    #[serde(deserialize_with = "count")]
    cache_creation_tokens: Option<u64>,
    #[serde(deserialize_with = "count")]
    cache_write_tokens: Option<u64>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct OutputDetails {
    #[serde(deserialize_with = "count")]
    reasoning_tokens: Option<u64>,
}

impl From<OpenAiUsage> for Usage {
    fn from(from: OpenAiUsage) -> Self {
        let (prompt, input) = (from.prompt_tokens_details, from.input_tokens_details);
        Self {
            input: from.prompt_tokens.or(from.input_tokens).unwrap_or_default(),
            output: from
                .completion_tokens
                .or(from.output_tokens)
                .unwrap_or_default(),
            cache_read: prompt
                .cached_tokens
                .or(input.cached_tokens)
                .or(from.prompt_cache_hit_tokens)
                .unwrap_or_default(),
            cache_write: prompt
                .cache_creation_tokens
                .or(input.cache_creation_tokens)
                .or(from.cache_creation_input_tokens)
                .or(prompt.cache_write_tokens)
                .or(input.cache_write_tokens)
                .unwrap_or_default(),
            reasoning: from
                .completion_tokens_details
                .reasoning_tokens
                .or(from.output_tokens_details.reasoning_tokens)
                .unwrap_or_default(),
            ..Self::default()
        }
    }
}

/// The type of an event. The name of the SSE frame counts when the type is absent or null.
fn kind<'de, D: Deserializer<'de>>(from: D) -> Result<Option<Cow<'de, str>>, D::Error> {
    #[derive(Deserialize)]
    struct Kind<'a>(#[serde(borrow, deserialize_with = "text")] Cow<'a, str>);

    Ok(Option::<Kind<'_>>::deserialize(from)?.map(|kind| kind.0))
}

/// Why a model stopped, in `stop_details`.
#[derive(Default, Deserialize, Serialize)]
#[serde(default)]
struct StopDetails<'a> {
    #[serde(borrow, deserialize_with = "word")]
    reason: Option<Cow<'a, str>>,
}

/// What a provider says about a failure.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Fault<'a> {
    #[serde(borrow, deserialize_with = "word")]
    code: Option<Cow<'a, str>>,
    #[serde(rename = "type", borrow, deserialize_with = "word")]
    kind: Option<Cow<'a, str>>,
    #[serde(deserialize_with = "count")]
    status: Option<u64>,
    #[serde(borrow, deserialize_with = "word")]
    message: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "object")]
    details: FaultDetails<'a>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct FaultDetails<'a> {
    #[serde(borrow, deserialize_with = "word")]
    error_code: Option<Cow<'a, str>>,
}

fn reason(s: &str) -> FinishReason {
    match s {
        "stop" | "completed" | "end" | "end_turn" | "stop_sequence" => FinishReason::Stop,
        "tool_calls" | "tool_use" | "function_call" => FinishReason::ToolCalls,
        "max_tokens" | "max_output_tokens" | "length" => FinishReason::MaxTokens,
        "refusal" => FinishReason::Refusal,
        "content_filter" | "content_filtered" => FinishReason::ContentFilter,
        "incomplete" => FinishReason::Incomplete,
        other => FinishReason::Other(other.into()),
    }
}

#[derive(Debug, Default)]
struct Slot {
    part: Option<Part>,
    tool: Option<ToolBuffer>,
}
#[derive(Debug, Default)]
struct ToolBuffer {
    id: String,
    name: String,
    arguments: String,
    started: bool,
    overflow: bool,
    end: ToolEnd,
}

#[derive(Debug, Default, Eq, PartialEq)]
enum ToolEnd {
    /// More arguments can arrive.
    #[default]
    Open,
    Ended,
    /// The arguments ended and are not a JSON object. The finish reason says if the output
    /// limit cut them.
    Broken,
}

#[derive(Debug, Default)]
struct Output {
    data: FinalResponse,
    slots: BTreeMap<u64, Slot>,
    finish_emitted: bool,
    reached_output: bool,
}

impl Output {
    fn new(model: &str, f: &ProviderFacts) -> Self {
        Self {
            data: FinalResponse {
                route: Some(Route {
                    provider: f.provider.clone(),
                    model: model.into(),
                }),
                ..FinalResponse::default()
            },
            ..Self::default()
        }
    }

    fn response(&self) -> FinalResponse {
        let mut data = self.data.clone();
        data.parts = self.slots.values().filter_map(|s| s.part.clone()).collect();
        data
    }

    fn image(&mut self, media: &str, data: &str, events: &mut Vec<StreamEvent>) {
        use base64::{Engine as _, engine::general_purpose::STANDARD};

        let images = &mut self.data.generated_images;
        let pending: usize = images.iter().map(|image| image.data.len()).sum();
        if data.is_empty()
            || images.len() >= 4
            || data.len().saturating_add(pending) > 2 * 1024 * 1024
            || images.iter().any(|image| image.data == data)
        {
            return;
        }
        let Ok(bytes) = STANDARD.decode(data) else {
            return;
        };
        let kind = if bytes.starts_with(b"\x89PNG\r\n\x1a\n") {
            "image/png"
        } else if bytes.starts_with(b"\xff\xd8\xff") {
            "image/jpeg"
        } else if bytes.starts_with(b"RIFF") && bytes.get(8..12) == Some(b"WEBP") {
            "image/webp"
        } else {
            return;
        };
        if !media.is_empty() && media != kind {
            return;
        }
        images.push(GeneratedImage {
            media_type: kind.into(),
            data: data.into(),
        });
        events.push(StreamEvent::Progress);
    }

    fn text(&mut self, index: u64, text: &str, thinking: bool, events: &mut Vec<StreamEvent>) {
        if text.is_empty() {
            return;
        }
        let part = self
            .slots
            .entry(index)
            .or_default()
            .part
            .get_or_insert_with(|| {
                if thinking {
                    Content::Thinking {
                        text: String::new(),
                        signature: None,
                        redacted: false,
                    }
                    .into()
                } else {
                    Content::Text {
                        text: String::new(),
                    }
                    .into()
                }
            });
        match &mut part.content {
            Content::Text { text: data } if !thinking => {
                data.push_str(text);
                self.reached_output = true;
                events.push(StreamEvent::TextDelta {
                    index,
                    text: text.into(),
                });
            }
            Content::Thinking { text: data, .. } if thinking => {
                data.push_str(text);
                events.push(StreamEvent::ThinkingDelta {
                    index,
                    text: text.into(),
                });
            }
            _ => {}
        }
    }

    fn fill_text(&mut self, index: u64, full: &str, thinking: bool, events: &mut Vec<StreamEvent>) {
        let prefix = self
            .slots
            .get(&index)
            .and_then(|s| s.part.as_ref())
            .and_then(|p| match &p.content {
                Content::Text { text } | Content::Thinking { text, .. } => Some(text.as_str()),
                _ => None,
            })
            .unwrap_or_default();
        if let Some(suffix) = full.strip_prefix(prefix) {
            self.text(index, suffix, thinking, events);
        }
    }

    fn signature(&mut self, index: u64, signature: &str, redacted: bool, append: bool) {
        let part = self
            .slots
            .entry(index)
            .or_default()
            .part
            .get_or_insert_with(|| {
                Content::Thinking {
                    text: String::new(),
                    signature: None,
                    redacted,
                }
                .into()
            });
        if let Content::Thinking {
            signature: current, ..
        } = &mut part.content
        {
            if append {
                current.get_or_insert_with(String::new).push_str(signature);
            } else {
                *current = Some(signature.into());
            }
        }
    }

    fn tool(
        &mut self,
        index: u64,
        id: &str,
        name: &str,
        args: &str,
        events: &mut Vec<StreamEvent>,
    ) {
        let reached_output = self.reached_output;
        let b = self
            .slots
            .entry(index)
            .or_default()
            .tool
            .get_or_insert_with(ToolBuffer::default);
        if b.end != ToolEnd::Open {
            return;
        }
        if !id.is_empty() {
            b.id = id.into();
        }
        if !name.is_empty() {
            b.name = name.into();
        }
        if b.overflow {
            return;
        }
        if b.arguments.len().saturating_add(args.len()) > crate::sse::MAX_EVENT_BYTES {
            // The call cannot be rebuilt, so say so: a dropped tool call must
            // not look like a reply without one.
            b.overflow = true;
            events.push(StreamEvent::Error {
                failure: StreamFailure {
                    code: Some("tool_arguments_too_large".into()),
                    message: format!(
                        "Tool arguments are larger than the {} byte stream limit.",
                        crate::sse::MAX_EVENT_BYTES
                    ),
                    status: None,
                    reached_output,
                },
            });
            return;
        }
        b.arguments.push_str(args);
        if !b.started && !b.id.is_empty() && !b.name.is_empty() {
            b.started = true;
            events.push(StreamEvent::ToolCallStart {
                index,
                id: b.id.clone(),
                name: b.name.clone(),
            });
            if !b.arguments.is_empty() {
                events.push(StreamEvent::ToolCallDelta {
                    index,
                    arguments: b.arguments.clone(),
                });
            }
        } else if b.started && !args.is_empty() && !b.overflow {
            events.push(StreamEvent::ToolCallDelta {
                index,
                arguments: args.into(),
            });
        }
    }

    fn complete_tool(
        &mut self,
        index: u64,
        authoritative: Option<&str>,
        events: &mut Vec<StreamEvent>,
    ) {
        let Some(slot) = self.slots.get_mut(&index) else {
            return;
        };
        let Some(b) = slot.tool.as_mut() else { return };
        if b.end != ToolEnd::Open {
            return;
        }
        b.end = ToolEnd::Ended;
        if !b.started || b.overflow {
            return;
        }
        if let Some(args) = authoritative.filter(|text| !text.is_empty()) {
            b.arguments = args.into();
        }
        if let Ok(input @ Value::Object(_)) = serde_json::from_str(&b.arguments) {
            let call = ToolCall {
                id: b.id.clone(),
                name: b.name.clone(),
                input,
            };
            slot.part = Some(Content::ToolCall(call.clone()).into());
            self.reached_output = true;
            events.push(StreamEvent::ToolCallEnd { index, call });
        } else {
            b.end = ToolEnd::Broken;
        }
    }

    /// Settle the calls whose arguments are not a JSON object. A cut call keeps what arrived:
    /// the engine never runs a call of a cut reply. Another one is repaired, or it stays with
    /// an error for the model.
    fn settle_tools(&mut self, is_cut: bool, events: &mut Vec<StreamEvent>) {
        for (index, slot) in &mut self.slots {
            let Some(b) = slot.tool.as_mut() else {
                continue;
            };
            if slot.part.is_some()
                || !b.started
                || b.overflow
                || !(is_cut || b.end == ToolEnd::Broken)
            {
                continue;
            }
            b.end = ToolEnd::Ended;
            let settled = if is_cut {
                Ok(arguments::cut(&b.arguments))
            } else {
                arguments::whole(&b.arguments)
            };
            let input = settled.unwrap_or_else(|error| {
                let broken = &mut self.data.continuation.broken_calls;
                broken.insert(b.id.clone(), error);
                json!({})
            });
            let call = ToolCall {
                id: b.id.clone(),
                name: b.name.clone(),
                input,
            };
            slot.part = Some(Content::ToolCall(call.clone()).into());
            self.reached_output = true;
            events.push(StreamEvent::ToolCallEnd {
                index: *index,
                call,
            });
        }
    }

    fn usage(&mut self, usage: Usage, events: &mut Vec<StreamEvent>) {
        if self.data.usage.as_ref() != Some(&usage) {
            self.data.usage = Some(usage.clone());
            events.push(StreamEvent::Usage { usage });
        }
    }

    fn finish(&mut self, raw: &str, events: &mut Vec<StreamEvent>) {
        if self.finish_emitted {
            return;
        }
        self.finish_emitted = true;
        let reason = reason(raw);
        self.settle_tools(reason == FinishReason::MaxTokens, events);
        self.data.finish = Some(reason.clone());
        self.data.continuation.raw_finish_reason = Some(raw.into());
        events.push(StreamEvent::Finish { reason });
    }

    fn terminal(&mut self, kind: TerminalKind, event: &str) {
        self.data.continuation.terminal_kind = Some(kind);
        self.data.continuation.terminal_event_type = Some(event.into());
    }

    fn failure(&mut self, fault: &Fault<'_>, event: &str, events: &mut Vec<StreamEvent>) {
        self.terminal(TerminalKind::Failed, event);
        let code = fault.code.as_deref().or(fault.kind.as_deref());
        let status = fault
            .status
            .and_then(|n| u16::try_from(n).ok())
            .or(match code {
                Some("overloaded_error" | "server_is_overloaded") => Some(529),
                Some("rate_limit_error" | "rate_limit_exceeded") => Some(429),
                Some("authentication_error" | "invalid_api_key") => Some(401),
                Some("permission_error") => Some(403),
                Some("invalid_request_error") => Some(400),
                Some("api_error" | "server_error") => Some(500),
                _ => None,
            });
        let message = fault.message.as_deref();
        events.push(StreamEvent::Error {
            failure: StreamFailure {
                code: code.map(str::to_owned),
                message: message.unwrap_or("Provider stream failed.").into(),
                status,
                reached_output: self.reached_output,
            },
        });
    }

    fn eof(&mut self) -> Vec<StreamEvent> {
        if self.data.continuation.terminal_kind.is_some() {
            return Vec::new();
        }
        self.data.continuation.terminal_kind = Some(TerminalKind::Truncated);
        vec![StreamEvent::Error {
            failure: StreamFailure {
                code: Some("stream_truncated".into()),
                message: "Provider stream ended without a terminal event.".into(),
                status: None,
                reached_output: self.reached_output,
            },
        }]
    }

    fn set_http_facts(&mut self, status: u16, headers: &Headers) {
        let facts = &mut self.data.continuation;
        let header = |name| header(headers, name).map(str::to_owned);
        facts.http_status = Some(status);
        facts.request_id = header("x-request-id")
            .or_else(|| header("request-id"))
            .or_else(|| header("x-litellm-call-id"));
        facts.turn_state = header("x-codex-turn-state");
    }

    fn served_model(&mut self, model: Option<&str>) {
        if let (Some(model), Some(route)) = (model, &mut self.data.route)
            && route.model != model
        {
            route.model = model.into();
        }
    }

    fn ended(&self) -> bool {
        self.data.continuation.terminal_kind.is_some()
    }

    fn event(&mut self, kind: &str, request_id: Option<&str>) {
        let facts = &mut self.data.continuation;
        if !kind.is_empty() && facts.last_event_type.as_deref() != Some(kind) {
            facts.last_event_type = Some(kind.into());
        }
        if let Some(id) = request_id {
            facts.request_id = Some(id.into());
        }
    }
}
