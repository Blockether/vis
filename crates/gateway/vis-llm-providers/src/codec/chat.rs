//! OpenAI-compatible Chat Completions.
use super::*;

mod history;

pub use history::{History, HistorySpan};

/// The fields after the messages. The field order is the order on the wire.
#[derive(Serialize)]
struct Settings<'a> {
    #[serde(skip_serializing_if = "Option::is_none")]
    reasoning_effort: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    max_completion_tokens: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    max_tokens: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    prompt_cache_key: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    stream: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    stream_options: Option<StreamOptions>,
}

#[derive(Serialize)]
struct StreamOptions {
    include_usage: bool,
}

/// The field order is the order on the wire.
#[derive(Serialize)]
struct WireMessage<'a> {
    role: Sender,
    #[serde(skip_serializing_if = "Option::is_none")]
    tool_call_id: Option<&'a str>,
    content: WireContent<'a>,
    #[serde(skip_serializing_if = "Option::is_none")]
    reasoning_content: Option<String>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    tool_calls: Vec<WireCall<'a>>,
}

/// A message of the history, or the result of one call.
#[derive(Serialize)]
#[serde(rename_all = "snake_case")]
enum Sender {
    Tool,
    #[serde(untagged)]
    Message(Role),
}

#[derive(Serialize)]
#[serde(untagged)]
enum WireContent<'a> {
    Text(&'a str),
    Parts(Vec<WirePart<'a>>),
}

#[derive(Serialize)]
#[serde(tag = "type", rename_all = "snake_case")]
enum WirePart<'a> {
    Text { text: &'a str },
    ImageUrl { image_url: Link<'a> },
    InputAudio { input_audio: Recording<'a> },
    VideoUrl { video_url: Link<'a> },
    File { file: Attachment<'a> },
}

#[derive(Serialize)]
struct Link<'a> {
    url: Cow<'a, str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    detail: Option<&'a str>,
}

#[derive(Serialize)]
struct Recording<'a> {
    format: Option<&'static str>,
    data: &'a str,
}

#[derive(Serialize)]
struct Attachment<'a> {
    filename: &'a str,
    file_data: String,
}

#[derive(Serialize)]
struct WireCall<'a> {
    id: &'a str,
    #[serde(rename = "type")]
    kind: &'static str,
    function: WireFunction<'a>,
}

/// The arguments are JSON in a string.
#[derive(Serialize)]
struct WireFunction<'a> {
    name: &'a str,
    arguments: String,
}

fn render<'a>(
    messages: &'a [Message],
    disable_reasoning_echo: bool,
    provider: &str,
) -> Vec<WireMessage<'a>> {
    let mut wire = Vec::new();
    for message in messages {
        let mut content = Vec::new();
        let mut thinking = Vec::new();
        let mut tool_calls = Vec::new();
        let mut results = Vec::new();
        for part in &message.parts {
            match &part.content {
                Content::Thinking {
                    text,
                    redacted: false,
                    ..
                } if !disable_reasoning_echo && !text.trim().is_empty() => {
                    thinking.push(text.as_str());
                }
                Content::Thinking { .. } => {}
                Content::ToolCall(call) => tool_calls.push(WireCall {
                    id: &call.id,
                    kind: "function",
                    function: WireFunction {
                        name: &call.name,
                        arguments: call.input.to_string(),
                    },
                }),
                Content::ToolResult { id, text, .. } => results.push(WireMessage {
                    role: Sender::Tool,
                    tool_call_id: Some(id),
                    content: WireContent::Text(text),
                    reasoning_content: None,
                    tool_calls: Vec::new(),
                }),
                shown @ (Content::Text { .. }
                | Content::Image { .. }
                | Content::Audio { .. }
                | Content::Video { .. }
                | Content::Document { .. }) => {
                    content.extend(wire_part(shown, message.role, provider));
                }
            }
        }
        if !content.is_empty() || !thinking.is_empty() || !tool_calls.is_empty() {
            let content = match content.as_slice() {
                [] => WireContent::Text(""),
                [WirePart::Text { text }] => WireContent::Text(text),
                _ => WireContent::Parts(content),
            };
            wire.push(WireMessage {
                role: Sender::Message(message.role),
                tool_call_id: None,
                content,
                reasoning_content: (!thinking.is_empty()).then(|| thinking.join("\n")),
                tool_calls,
            });
        }
        wire.extend(results);
    }
    wire
}

/// `None` when the host does not take this content.
fn wire_part<'a>(content: &'a Content, role: Role, provider: &str) -> Option<WirePart<'a>> {
    let style = ApiStyle::Chat;
    Some(match content {
        Content::Text { text } => WirePart::Text { text },
        Content::Image { url, detail } => WirePart::ImageUrl {
            image_url: Link {
                url: url.into(),
                detail: detail.as_deref(),
            },
        },
        Content::Audio { media_type, data } if accepts_input(style, role, content) => {
            WirePart::InputAudio {
                input_audio: Recording {
                    format: chat_audio_format(media_type),
                    data,
                },
            }
        }
        Content::Video { media_type, data }
            if accepts_provider_input(style, provider, role, content) =>
        {
            WirePart::VideoUrl {
                video_url: Link {
                    url: format!("data:{media_type};base64,{data}").into(),
                    detail: None,
                },
            }
        }
        Content::Document {
            name,
            media_type,
            data,
        } if accepts_input(style, role, content) => WirePart::File {
            file: Attachment {
                filename: name,
                file_data: format!("data:{media_type};base64,{data}"),
            },
        },
        Content::Audio { .. }
        | Content::Video { .. }
        | Content::Document { .. }
        | Content::Thinking { .. }
        | Content::ToolCall(_)
        | Content::ToolResult { .. } => return None,
    })
}

pub fn build_request(request: &CanonicalRequest, facts: &ProviderFacts) -> HttpRequest {
    build_request_with_history(request, facts, None)
}

pub fn build_request_with_history(
    request: &CanonicalRequest,
    facts: &ProviderFacts,
    history: Option<&HistorySpan>,
) -> HttpRequest {
    let history = history.and_then(|history| history.split(request, facts));
    let render_messages = || {
        json!(render(
            &replay(request, facts, ApiStyle::Chat),
            facts.disable_reasoning_echo,
            &facts.provider
        ))
    };
    let messages = history
        .as_ref()
        .map_or_else(render_messages, |_| Value::Null);
    let mut body = Object::from_iter([
        ("model".to_owned(), json!(request.model)),
        ("messages".to_owned(), messages),
    ]);
    let is_stream = stream_requested(request, facts);
    let has_new_limit = facts.completion_token_limit;
    body.extend(fields_of(Settings {
        reasoning_effort: request.reasoning_effort.as_deref(),
        max_completion_tokens: request.max_tokens.filter(|_| has_new_limit),
        max_tokens: request.max_tokens.filter(|_| !has_new_limit),
        prompt_cache_key: cache_key::cache_key(request),
        stream: is_stream.then_some(true),
        stream_options: (is_stream && !facts.disable_stream_usage).then_some(StreamOptions {
            include_usage: true,
        }),
    }));
    merge_extra(&mut body, facts, &["tools", "tool_choice"]);
    if facts.disable_stream_usage {
        body.remove("stream_options");
    }
    tools(
        request,
        &mut body,
        ApiStyle::Chat,
        facts.strip_additional_properties,
    );
    let body = match history.map(|history| history.encode(&body, facts)) {
        Some(Ok(bytes)) => bytes,
        Some(Err(_)) => {
            body.insert("messages".into(), render_messages());
            json_bytes(&body)
        }
        None => json_bytes(&body),
    };
    inference_post_bytes(
        request,
        facts,
        "/chat/completions",
        body,
        is_stream,
        Headers::new(),
    )
}

/// One stream event, or a whole reply without a stream.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Frame<'a> {
    #[serde(rename = "type", borrow, deserialize_with = "kind")]
    kind: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "word")]
    request_id: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "word")]
    id: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "word")]
    model: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "maybe")]
    error: Option<Fault<'a>>,
    #[serde(borrow, deserialize_with = "rows")]
    choices: Vec<Choice<'a>>,
    #[serde(deserialize_with = "maybe")]
    usage: Option<OpenAiUsage>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Choice<'a> {
    #[serde(deserialize_with = "count")]
    index: Option<u64>,
    #[serde(borrow, deserialize_with = "maybe")]
    delta: Option<Delta<'a>>,
    #[serde(borrow, deserialize_with = "maybe")]
    message: Option<Delta<'a>>,
    #[serde(borrow, deserialize_with = "text")]
    finish_reason: Cow<'a, str>,
}

/// The hosts have three names for the reasoning.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Delta<'a> {
    reasoning_content: Value,
    reasoning: Value,
    thinking: Value,
    content: Value,
    #[serde(borrow, deserialize_with = "text")]
    refusal: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "rows")]
    images: Vec<Image<'a>>,
    #[serde(borrow, deserialize_with = "rows")]
    tool_calls: Vec<Call<'a>>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Image<'a> {
    #[serde(borrow, deserialize_with = "object")]
    image_url: ImageUrl<'a>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct ImageUrl<'a> {
    #[serde(borrow, deserialize_with = "text")]
    url: Cow<'a, str>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Call<'a> {
    #[serde(deserialize_with = "count")]
    index: Option<u64>,
    #[serde(borrow, deserialize_with = "text")]
    id: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "object")]
    function: Function<'a>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Function<'a> {
    #[serde(borrow, deserialize_with = "text")]
    name: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "text")]
    arguments: Cow<'a, str>,
}

/// One part of a content that is not a text.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Passage<'a> {
    #[serde(rename = "type", borrow, deserialize_with = "word")]
    kind: Option<Cow<'a, str>>,
    content: Value,
    #[serde(deserialize_with = "given")]
    text: Option<Value>,
    delta: Value,
}

fn content_text(value: &Value, out: &mut String) {
    match value {
        Value::String(s) => out.push_str(s),
        Value::Array(values) => values.iter().for_each(|v| content_text(v, out)),
        Value::Object(fields) => {
            let part: Passage<'_> = view(fields);
            match part.kind.as_deref() {
                Some("message") => content_text(&part.content, out),
                Some("text" | "input_text" | "output_text" | "text_delta") | None => {
                    content_text(&part.text.unwrap_or(part.delta), out);
                }
                Some(_) => {}
            }
        }
        Value::Null | Value::Bool(_) | Value::Number(_) => {}
    }
}

#[derive(Debug, Default)]
pub struct Stream {
    output: Output,
}

impl Stream {
    pub fn new(request: &CanonicalRequest, facts: &ProviderFacts) -> Self {
        Self {
            output: Output::new(&request.model, facts),
        }
    }
}

impl Output {
    fn choice(&mut self, choice: Choice<'_>, events: &mut Vec<StreamEvent>) {
        let delta = choice.delta.or(choice.message).unwrap_or_default();
        for thought in [&delta.reasoning_content, &delta.reasoning, &delta.thinking] {
            let mut reasoning = String::new();
            content_text(thought, &mut reasoning);
            if !reasoning.is_empty() {
                self.text(0, &reasoning, true, events);
                break;
            }
        }
        if !delta.refusal.is_empty() {
            let details = &mut self.data.continuation.stop_details;
            let earlier: StopDetails<'_> = details.as_ref().map(view).unwrap_or_default();
            let reason = Some(earlier.reason.unwrap_or_default() + delta.refusal);
            *details = Some(json!(StopDetails { reason }));
        }
        let mut content = String::new();
        content_text(&delta.content, &mut content);
        self.text(1, &content, false, events);
        for image in &delta.images {
            if let Some((media, data)) = image
                .image_url
                .url
                .strip_prefix("data:")
                .and_then(|url| url.split_once(";base64,"))
                .filter(|(media, _)| media.starts_with("image/"))
            {
                self.image(media, data, events);
            }
        }
        for (n, call) in (0_u64..).zip(&delta.tool_calls) {
            let index = call.index.unwrap_or(n).saturating_add(2);
            let Function { name, arguments } = &call.function;
            self.tool(index, &call.id, name, arguments, events);
        }
        self.finish_choice(&choice.finish_reason, events);
    }

    fn finish_choice(&mut self, raw: &str, events: &mut Vec<StreamEvent>) {
        if raw.is_empty() {
            return;
        }
        if matches!(raw, "tool_calls" | "function_call" | "stop" | "end") {
            let pending: Vec<_> = self.slots.keys().copied().filter(|i| *i >= 2).collect();
            for i in pending {
                self.complete_tool(i, None, events);
            }
        }
        if raw == "stop" && self.data.continuation.stop_details.is_some() {
            self.finish("refusal", events);
            self.data.continuation.raw_finish_reason = Some(raw.into());
        } else {
            self.finish(raw, events);
        }
    }
}

impl StreamCodec for Stream {
    fn feed(&mut self, event: Event<'_>) -> Result<Vec<StreamEvent>, Error> {
        let mut events = Vec::new();
        let out = &mut self.output;
        let Event::Json { name, data } = event else {
            if !out.ended() {
                if !out.finish_emitted {
                    out.finish("stop", &mut events);
                }
                out.terminal(TerminalKind::Done, "[DONE]");
            }
            return Ok(events);
        };
        let frame: Frame<'_> = read(data).map_err(|_| Error::InvalidJson)?;
        if out.ended() {
            return Ok(events);
        }
        let kind = frame.kind.as_deref().or(name).unwrap_or_default();
        out.event(kind, frame.request_id.as_deref());
        out.served_model(frame.model.as_deref());
        if let Some(fault) = &frame.error {
            out.failure(fault, "error", &mut events);
            return Ok(events);
        }
        if let Some(id) = frame.id {
            out.data.continuation.response_id = Some(id.into_owned());
        }
        let mut choices = frame.choices.into_iter();
        if let Some(choice) = choices.find(|choice| choice.index.unwrap_or(0) == 0) {
            out.choice(choice, &mut events);
        }
        if let Some(usage) = frame.usage {
            out.usage(usage.into(), &mut events);
        }
        Ok(events)
    }

    fn set_http_facts(&mut self, status: u16, headers: &Headers) {
        self.output.set_http_facts(status, headers);
    }

    fn eof(&mut self) -> Vec<StreamEvent> {
        let out = &mut self.output;
        if !out.ended() && out.finish_emitted {
            out.terminal(TerminalKind::Finished, "finish_reason");
        }
        out.eof()
    }
    fn response(&self) -> FinalResponse {
        self.output.response()
    }
    fn ended(&self) -> bool {
        self.output.ended()
    }
}

#[cfg(test)]
mod sender_tests {
    use super::{Role, Sender};

    #[test]
    fn the_wire_roles_stay_the_same() {
        let senders = [
            Sender::Tool,
            Sender::Message(Role::System),
            Sender::Message(Role::Developer),
            Sender::Message(Role::User),
            Sender::Message(Role::Assistant),
        ];
        assert_eq!(
            serde_json::json!(senders),
            serde_json::json!(["tool", "system", "developer", "user", "assistant"])
        );
    }
}
