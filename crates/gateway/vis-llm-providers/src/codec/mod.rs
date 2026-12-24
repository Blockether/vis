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
    sse::Event,
};
use serde_json::{Map, Value, json};
use std::collections::{BTreeMap, HashSet};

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
    fn feed(&mut self, event: Event) -> Vec<StreamEvent>;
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
    body: Value,
    stream: bool,
    defaults: Headers,
) -> HttpRequest {
    post_bytes(f, path, body.to_string().into_bytes(), stream, defaults)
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
pub fn accepts_input(style: crate::presets::ApiStyle, role: Role, content: &Content) -> bool {
    accepts_provider_input(style, "", role, content)
}

/// The same gate drives the composer, routing and the wire encoder.
pub fn accepts_recording(style: crate::presets::ApiStyle, provider: &str, mime: &str) -> bool {
    use crate::presets::ApiStyle::*;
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
    style: crate::presets::ApiStyle,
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

fn str_at<'a>(v: &'a Value, key: &str) -> &'a str {
    v[key].as_str().unwrap_or_default()
}
fn array<'a>(v: &'a Value, key: &str) -> impl Iterator<Item = &'a Value> + Clone {
    v[key].as_array().into_iter().flatten()
}
#[expect(
    clippy::expect_used,
    reason = "each caller passes a JSON object that the codec built"
)]
fn obj(value: &mut Value) -> &mut Object {
    value.as_object_mut().expect("codec builds an object")
}
fn optional(v: &mut Value, k: &str, a: Option<impl Into<Value>>) {
    if let Some(a) = a {
        v[k] = a.into();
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

#[derive(Clone, Copy, PartialEq, Eq)]
enum Style {
    Chat,
    Responses,
    Messages,
    Gemini,
}

fn tools(request: &CanonicalRequest, body: &mut Value, style: Style, strip_additional: bool) {
    // Gemini builds its own function declarations.
    if request.tools.is_empty() || style == Style::Gemini {
        return;
    }
    body["tools"] = Value::Array(
        request
            .tools
            .iter()
            .map(|tool| {
                let mut schema = if tool.schema.is_null() {
                    json!({"type":"object","properties":{}})
                } else {
                    tool.schema.clone()
                };
                strip_tool_fields(&mut schema, strip_additional);
                let mut fields = json!({"name":tool.name});
                optional(&mut fields, "description", tool.description.clone());
                let key = if style == Style::Messages {
                    "input_schema"
                } else {
                    "parameters"
                };
                obj(&mut fields).insert(key.into(), schema);
                match style {
                    Style::Chat => json!({"type":"function","function":fields}),
                    Style::Responses => {
                        fields["type"] = json!("function");
                        fields
                    }
                    Style::Messages | Style::Gemini => fields,
                }
            })
            .collect(),
    );
    body["tool_choice"] = match (&request.tool_choice, style) {
        (ToolChoice::Named(name), Style::Messages) => json!({"type":"tool","name":name}),
        (ToolChoice::Named(name), Style::Responses) => json!({"type":"function","name":name}),
        (ToolChoice::Named(name), Style::Chat | Style::Gemini) => {
            json!({"type":"function","function":{"name":name}})
        }
        (ToolChoice::Required, Style::Messages) => json!({"type":"any"}),
        (_, Style::Messages) => json!({"type":"auto"}),
        (ToolChoice::Required, _) => json!("required"),
        (ToolChoice::None, _) => json!("none"),
        (ToolChoice::Auto, _) => json!("auto"),
    };
}

fn merge_extra(body: &mut Value, facts: &ProviderFacts, excluded: &[&str]) {
    obj(body).extend(
        facts
            .extra_body
            .iter()
            .filter(|(k, _)| !excluded.contains(&k.as_str()))
            .map(|(k, v)| (k.clone(), v.clone())),
    );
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

fn wire_id(id: &str, style: Style) -> String {
    if style == Style::Responses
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

fn replay(request: &CanonicalRequest, facts: &ProviderFacts, style: Style) -> Vec<Message> {
    replay_slice(&request.messages, &request.model, facts, style)
}

fn replay_slice(
    input: &[Message],
    model: &str,
    facts: &ProviderFacts,
    style: Style,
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
                let target = if foreign && style == Style::Responses {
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
    if style == Style::Gemini {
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

fn openai_usage(v: &Value) -> Usage {
    let n = |k: &str| v[k].as_u64();
    let input = n("prompt_tokens")
        .or_else(|| n("input_tokens"))
        .unwrap_or_default();
    let cache_read = v
        .pointer("/prompt_tokens_details/cached_tokens")
        .or_else(|| v.pointer("/input_tokens_details/cached_tokens"))
        .and_then(Value::as_u64)
        .or_else(|| n("prompt_cache_hit_tokens"))
        .unwrap_or_default();
    Usage {
        input,
        output: n("completion_tokens")
            .or_else(|| n("output_tokens"))
            .unwrap_or_default(),
        cache_read,
        cache_write: [
            "/prompt_tokens_details/cache_creation_tokens",
            "/input_tokens_details/cache_creation_tokens",
            "/cache_creation_input_tokens",
            "/prompt_tokens_details/cache_write_tokens",
            "/input_tokens_details/cache_write_tokens",
        ]
        .into_iter()
        .find_map(|path| v.pointer(path).and_then(Value::as_u64))
        .unwrap_or_default(),
        reasoning: v
            .pointer("/completion_tokens_details/reasoning_tokens")
            .or_else(|| v.pointer("/output_tokens_details/reasoning_tokens"))
            .and_then(Value::as_u64)
            .unwrap_or_default(),
        ..Usage::default()
    }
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

    fn failure(&mut self, data: &Value, event: &str, events: &mut Vec<StreamEvent>) {
        self.terminal(TerminalKind::Failed, event);
        let code = data["code"].as_str().or_else(|| data["type"].as_str());
        let status = data["status"]
            .as_u64()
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
        events.push(StreamEvent::Error {
            failure: StreamFailure {
                code: code.map(str::to_owned),
                message: data["message"]
                    .as_str()
                    .unwrap_or("Provider stream failed.")
                    .into(),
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

    fn served_model(&mut self, data: &Value) {
        if let Some(model) = data["model"].as_str()
            && let Some(route) = &mut self.data.route
        {
            route.model = model.into();
        }
    }

    fn ended(&self) -> bool {
        self.data.continuation.terminal_kind.is_some()
    }

    fn event(&mut self, data: &Value) -> String {
        let kind = str_at(data, "type").to_owned();
        if !kind.is_empty() {
            self.data.continuation.last_event_type = Some(kind.clone());
        }
        if let Some(id) = data["request_id"].as_str() {
            self.data.continuation.request_id = Some(id.into());
        }
        kind
    }
}
