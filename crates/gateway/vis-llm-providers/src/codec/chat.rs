//! OpenAI-compatible Chat Completions.
use super::*;
use serde::de::{MapAccess, SeqAccess, Visitor, value::MapAccessDeserializer};

mod history;

pub use history::{History, HistorySpan};

#[derive(Serialize)]
pub(super) struct StreamOptions {
    include_usage: bool,
}

/// The messages of a request.
#[derive(Default)]
pub(super) struct Conversation<'a> {
    replay: Replay<'a>,
    /// The host takes back the thinking.
    echoes: bool,
}

/// The field order is the order on the wire.
#[derive(Serialize)]
struct WireMessage<'r, 'a> {
    role: Sender,
    #[serde(skip_serializing_if = "Option::is_none")]
    tool_call_id: Option<&'r str>,
    content: WireContent<'r, 'a>,
    #[serde(skip_serializing_if = "Option::is_none")]
    reasoning_content: Option<Reasoning<'r, 'a>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    tool_calls: Option<Calls<'r, 'a>>,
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
enum WireContent<'r, 'a> {
    Text(&'r str),
    Parts(Parts<'r, 'a>),
}

/// The parts of a message that are its content.
struct Parts<'r, 'a>(&'r [Shown<'a>]);

/// The calls of a message.
struct Calls<'r, 'a>(&'r [Shown<'a>]);

/// The thoughts of a message as one text.
struct Reasoning<'r, 'a>(&'r [Shown<'a>]);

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
    url: Address<'a>,
    #[serde(skip_serializing_if = "Option::is_none")]
    detail: Option<&'a str>,
}

#[derive(Serialize)]
#[serde(untagged)]
enum Address<'a> {
    Url(&'a str),
    Data(DataUrl<'a>),
}

#[derive(Serialize)]
struct Recording<'a> {
    format: Option<&'static str>,
    data: &'a str,
}

#[derive(Serialize)]
struct Attachment<'a> {
    filename: &'a str,
    file_data: DataUrl<'a>,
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
    arguments: JsonText<'a>,
}

impl<'a> Parts<'_, 'a> {
    fn iter(&self) -> impl Iterator<Item = WirePart<'a>> {
        self.0.iter().filter_map(|part| match part.piece {
            Piece::Text(text) => Some(WirePart::Text { text }),
            Piece::Media(media) => media_part(media),
            Piece::Call(_) | Piece::Result(_) | Piece::Thinking(_) | Piece::Refused => None,
        })
    }
}

impl Serialize for Parts<'_, '_> {
    fn serialize<S: serde::Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        out.collect_seq(self.iter())
    }
}

impl<'r> Calls<'r, '_> {
    fn iter(&self) -> impl Iterator<Item = WireCall<'r>> {
        let calls = self.0.iter().filter_map(|part| part.piece.call());
        calls.map(|call| WireCall {
            id: &call.id,
            kind: "function",
            function: WireFunction {
                name: call.name,
                arguments: JsonText(call.input),
            },
        })
    }
}

impl Serialize for Calls<'_, '_> {
    fn serialize<S: serde::Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        out.collect_seq(self.iter())
    }
}

impl<'a> Reasoning<'_, 'a> {
    fn iter(&self) -> impl Iterator<Item = &'a str> {
        let thoughts = self.0.iter().filter_map(|part| part.piece.thought());
        let shown = thoughts.filter(|thought| !thought.redacted && !thought.text.trim().is_empty());
        shown.map(|thought| thought.text)
    }
}

impl core::fmt::Display for Reasoning<'_, '_> {
    fn fmt(&self, out: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        for (at, text) in self.iter().enumerate() {
            if at != 0 {
                out.write_str("\n")?;
            }
            out.write_str(text)?;
        }
        Ok(())
    }
}

impl Serialize for Reasoning<'_, '_> {
    fn serialize<S: serde::Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        out.collect_str(self)
    }
}

/// The message itself, then the results of the calls before it.
fn wire_messages<'r, 'a>(
    turn: Turn<'r, 'a>,
    echoes: bool,
) -> impl Iterator<Item = WireMessage<'r, 'a>> + use<'r, 'a> {
    let results = turn.parts.iter().filter_map(|part| part.piece.result());
    let results = results.map(|result| WireMessage {
        role: Sender::Tool,
        tool_call_id: Some(&result.id),
        content: WireContent::Text(result.text),
        reasoning_content: None,
        tool_calls: None,
    });
    own_message(turn, echoes).into_iter().chain(results)
}

/// `None` when the turn has only results.
fn own_message<'r, 'a>(turn: Turn<'r, 'a>, echoes: bool) -> Option<WireMessage<'r, 'a>> {
    let parts = Parts(turn.parts);
    let mut shown = parts.iter();
    let content = match (shown.next(), shown.next()) {
        (None, _) => None,
        (Some(WirePart::Text { text }), None) => Some(WireContent::Text(text)),
        _ => Some(WireContent::Parts(Parts(turn.parts))),
    };
    let reasoning = Reasoning(turn.parts);
    let reasoning = (echoes && reasoning.iter().next().is_some()).then_some(reasoning);
    let has_calls = Calls(turn.parts).iter().next().is_some();
    let calls = has_calls.then_some(Calls(turn.parts));
    if content.is_none() && reasoning.is_none() && calls.is_none() {
        return None;
    }
    Some(WireMessage {
        role: Sender::Message(turn.role),
        tool_call_id: None,
        content: content.unwrap_or(WireContent::Text("")),
        reasoning_content: reasoning,
        tool_calls: calls,
    })
}

impl<'a> Conversation<'a> {
    fn of(messages: &'a [Message], model: &str, facts: &ProviderFacts) -> Self {
        Self {
            replay: Replay::of(messages, model, facts, ApiStyle::Chat),
            echoes: !facts.disable_reasoning_echo,
        }
    }

    fn iter(&self) -> impl Iterator<Item = WireMessage<'_, 'a>> {
        let turns = self.replay.turns();
        turns.flat_map(|turn| wire_messages(turn, self.echoes))
    }
}

impl Serialize for Conversation<'_> {
    fn serialize<S: serde::Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        out.collect_seq(self.iter())
    }
}

/// `None` when the content is no media.
fn media_part(media: &Content) -> Option<WirePart<'_>> {
    Some(match media {
        Content::Image { url, detail } => WirePart::ImageUrl {
            image_url: Link {
                url: Address::Url(url),
                detail: detail.as_deref(),
            },
        },
        Content::Audio { media_type, data } => WirePart::InputAudio {
            input_audio: Recording {
                format: chat_audio_format(media_type),
                data,
            },
        },
        Content::Video { media_type, data } => WirePart::VideoUrl {
            video_url: Link {
                url: Address::Data(DataUrl { media_type, data }),
                detail: None,
            },
        },
        Content::Document {
            name,
            media_type,
            data,
        } => WirePart::File {
            file: Attachment {
                filename: name,
                file_data: DataUrl { media_type, data },
            },
        },
        Content::Text { .. }
        | Content::Thinking { .. }
        | Content::ToolCall(_)
        | Content::ToolResult { .. } => return None,
    })
}

pub fn build_request(request: &CanonicalRequest, facts: &ProviderFacts) -> HttpRequest {
    build_request_with_history(request, facts, None)
}

pub(super) fn request_parts<'a>(
    request: &'a CanonicalRequest,
    facts: &'a ProviderFacts,
) -> (HttpRequest, Fields<'a>) {
    let messages = Conversation::of(&request.messages, &request.model, facts);
    parts_with(messages, request, facts)
}

/// The request without its bytes, and the body with these messages.
fn parts_with<'a>(
    messages: Conversation<'a>,
    request: &'a CanonicalRequest,
    facts: &'a ProviderFacts,
) -> (HttpRequest, Fields<'a>) {
    let mut body = Fields::default();
    body.set(Key::Model, request.model.as_str());
    body.set(Key::Messages, Field::Chat(messages));
    let effort = request.reasoning_effort.as_deref();
    body.set_some(Key::ReasoningEffort, effort);
    let limit = if facts.completion_token_limit {
        Key::MaxCompletionTokens
    } else {
        Key::MaxTokens
    };
    body.set_some(limit, request.max_tokens);
    body.set_some(Key::PromptCache, cache_key::cache_key(request));
    let is_stream = stream_requested(request, facts);
    body.set_some(Key::Stream, is_stream.then_some(true));
    if is_stream && !facts.disable_stream_usage {
        let include_usage = true;
        body.set(
            Key::StreamOptions,
            Field::Usage(StreamOptions { include_usage }),
        );
    }
    body.merge(&facts.extra_body, &[Key::Tools, Key::ToolChoice]);
    if facts.disable_stream_usage {
        body.remove(Key::StreamOptions);
    }
    let strip = facts.strip_additional_properties;
    tools(request, &mut body, ApiStyle::Chat, strip);
    let path = "/chat/completions";
    let headers = Headers::new();
    let wire = inference_post_bytes(request, facts, path, Vec::new(), is_stream, headers);
    (wire, body)
}

pub fn build_request_with_history(
    request: &CanonicalRequest,
    facts: &ProviderFacts,
    history: Option<&HistorySpan>,
) -> HttpRequest {
    if let Some(split) = history.and_then(|history| history.split(request, facts)) {
        let (mut wire, body) = parts_with(Conversation::default(), request, facts);
        wire.body = split.encode(&body, facts);
        return wire;
    }
    let (mut wire, body) = request_parts(request, facts);
    wire.body = json_bytes(&body);
    wire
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
    reasoning_content: Prose,
    reasoning: Prose,
    thinking: Prose,
    content: Prose,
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

/// The text of a content: a text, a part, or a list of them. Another value has no text.
#[derive(Debug, Default)]
pub struct Prose(pub String);

/// One part of a content that is not a text.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Passage<'a> {
    #[serde(rename = "type", borrow, deserialize_with = "word")]
    kind: Option<Cow<'a, str>>,
    content: Prose,
    #[serde(deserialize_with = "given")]
    text: Option<Prose>,
    delta: Prose,
}

impl From<Passage<'_>> for Prose {
    fn from(part: Passage<'_>) -> Self {
        match part.kind.as_deref() {
            Some("message") => part.content,
            Some("text" | "input_text" | "output_text" | "text_delta") | None => {
                part.text.unwrap_or(part.delta)
            }
            Some(_) => Self::default(),
        }
    }
}

impl<'de> Deserialize<'de> for Prose {
    fn deserialize<D: Deserializer<'de>>(from: D) -> Result<Self, D::Error> {
        struct Read;
        impl<'de> Visitor<'de> for Read {
            type Value = Prose;

            fn expecting(&self, out: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
                out.write_str("a text, a part or a list")
            }
            fn visit_str<E>(self, text: &str) -> Result<Prose, E> {
                Ok(Prose(text.to_owned()))
            }
            fn visit_string<E>(self, text: String) -> Result<Prose, E> {
                Ok(Prose(text))
            }
            fn visit_seq<A: SeqAccess<'de>>(self, mut rows: A) -> Result<Prose, A::Error> {
                let mut all = Prose::default();
                while let Some(Prose(text)) = rows.next_element()? {
                    if all.0.is_empty() {
                        all.0 = text;
                    } else {
                        all.0.push_str(&text);
                    }
                }
                Ok(all)
            }
            fn visit_map<A: MapAccess<'de>>(self, fields: A) -> Result<Prose, A::Error> {
                Passage::deserialize(MapAccessDeserializer::new(fields)).map(Prose::from)
            }
            fn visit_unit<E>(self) -> Result<Prose, E> {
                Ok(Prose::default())
            }
            fn visit_bool<E>(self, _: bool) -> Result<Prose, E> {
                Ok(Prose::default())
            }
            fn visit_i64<E>(self, _: i64) -> Result<Prose, E> {
                Ok(Prose::default())
            }
            fn visit_u64<E>(self, _: u64) -> Result<Prose, E> {
                Ok(Prose::default())
            }
            fn visit_f64<E>(self, _: f64) -> Result<Prose, E> {
                Ok(Prose::default())
            }
        }
        from.deserialize_any(Read)
    }
}

#[derive(Debug, Default)]
pub struct Stream {
    output: Output,
}

impl Stream {
    pub fn new(request: &CanonicalRequest, facts: &ProviderFacts) -> Self {
        Self {
            output: Output::new(request, facts),
        }
    }
}

impl Output {
    fn choice(&mut self, choice: Choice<'_>, events: &mut Vec<StreamEvent>) {
        let delta = choice.delta.or(choice.message).unwrap_or_default();
        let thoughts = [&delta.reasoning_content, &delta.reasoning, &delta.thinking];
        if let Some(Prose(thought)) = thoughts.into_iter().find(|Prose(text)| !text.is_empty()) {
            self.text(0, thought, true, events);
        }
        if !delta.refusal.is_empty() {
            let details = &mut self.data.continuation.stop_details;
            let reason = &mut details.get_or_insert_default().reason;
            reason.get_or_insert_default().push_str(&delta.refusal);
        }
        self.text(1, &delta.content.0, false, events);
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
        // Each frame can contribute at most one fragment to a Space reply.
        if self.calls == CallPolicy::SingleReply && delta.tool_calls.len() > 1 {
            self.calls = CallPolicy::Ambiguous;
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
        let frame: Frame<'_> = out.read_frame(data)?;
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
