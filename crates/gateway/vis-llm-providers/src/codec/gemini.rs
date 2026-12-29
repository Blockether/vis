//! Gemini generateContent and its streaming form.
mod inline;
use super::{replay::Thought, *};
pub use inline::inline_response;

/// One part of a request. The field order is the order on the wire.
#[derive(Default, Serialize)]
#[serde(rename_all = "camelCase")]
struct WirePart<'a> {
    #[serde(skip_serializing_if = "Option::is_none")]
    text: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    inline_data: Option<Blob<'a>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    file_data: Option<FileData<'a>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    function_call: Option<WireCall<'a>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    function_response: Option<WireResult<'a>>,
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    thought: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    thought_signature: Option<&'a str>,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Blob<'a> {
    mime_type: &'a str,
    data: &'a str,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct FileData<'a> {
    file_uri: &'a str,
}

#[derive(Serialize)]
struct WireCall<'a> {
    name: &'a str,
    id: &'a str,
    args: &'a Value,
}

#[derive(Serialize)]
struct WireResult<'a> {
    id: &'a str,
    name: &'a str,
    response: Outcome<'a>,
}

#[derive(Serialize)]
#[serde(rename_all = "lowercase")]
enum Outcome<'a> {
    Output(&'a str),
    Error(&'a str),
}

/// The parts of one message on the wire.
#[derive(Clone)]
struct Parts<'r, 'a> {
    role: Role,
    parts: core::slice::Iter<'r, Shown<'a>>,
    contents: &'r Contents<'a>,
    /// A signature without a text belongs to the next part.
    signature: Option<&'a str>,
    /// The first call of a reply always has a signature.
    has_call: bool,
}

impl<'r> Parts<'r, '_> {
    /// `None` when the host does not take this content. Thinking is not a part of its own.
    fn part(&self, piece: &'r Piece<'_>) -> Option<WirePart<'r>> {
        let mut part = WirePart::default();
        match piece {
            Piece::Text(text) if !text.trim().is_empty() => part.text = Some(text),
            Piece::Media(Content::Image { url, .. }) if !self.contents.cloud_code => {
                let inline = url
                    .strip_prefix("data:")
                    .and_then(|u| u.split_once(";base64,"));
                match inline {
                    Some((mime_type, data)) => part.inline_data = Some(Blob { mime_type, data }),
                    None => part.file_data = Some(FileData { file_uri: url }),
                }
            }
            Piece::Media(
                Content::Video { media_type, data }
                | Content::Audio { media_type, data }
                | Content::Document {
                    media_type, data, ..
                },
            ) => {
                part.inline_data = Some(Blob {
                    mime_type: media_type,
                    data,
                });
            }
            Piece::Call(call) => {
                part.function_call = Some(WireCall {
                    name: call.name,
                    id: &call.id,
                    args: call.input,
                });
            }
            Piece::Result(result) => {
                let name = self.contents.names.get(&result.id).copied();
                part.function_response = Some(WireResult {
                    id: &result.id,
                    name: name.unwrap_or(&result.id),
                    response: if result.is_error {
                        Outcome::Error(result.text)
                    } else {
                        Outcome::Output(result.text)
                    },
                });
            }
            Piece::Text(_) | Piece::Media(_) | Piece::Refused | Piece::Thinking(_) => return None,
        }
        Some(part)
    }
}

impl<'r> Iterator for Parts<'r, '_> {
    type Item = WirePart<'r>;

    fn next(&mut self) -> Option<WirePart<'r>> {
        let is_reply = self.role == Role::Assistant;
        while let Some(shown) = self.parts.next() {
            if let Piece::Thinking(Thought {
                text,
                signature: Some(sign),
                redacted: false,
            }) = &shown.piece
                && is_reply
                && !sign.trim().is_empty()
            {
                if text.trim().is_empty() {
                    self.signature = Some(sign);
                    continue;
                }
                return Some(WirePart {
                    text: Some(text),
                    thought: true,
                    thought_signature: Some(sign),
                    ..WirePart::default()
                });
            }
            let Some(mut part) = self.part(&shown.piece) else {
                continue;
            };
            part.thought_signature = self.signature.take();
            if is_reply && part.function_call.is_some() && !self.has_call {
                self.has_call = true;
                part.thought_signature
                    .get_or_insert("skip_thought_signature_validator");
            }
            return Some(part);
        }
        self.signature.take().map(|sign| WirePart {
            text: Some(""),
            thought_signature: Some(sign),
            ..WirePart::default()
        })
    }
}

impl Serialize for Parts<'_, '_> {
    fn serialize<S: serde::Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        out.collect_seq(self.clone())
    }
}

/// The messages of a request. The rules go into `systemInstruction`.
pub(super) struct Contents<'a> {
    replay: Replay<'a>,
    /// The name of the tool of each call.
    names: HashMap<Cow<'a, str>, &'a str>,
    cloud_code: bool,
}

impl<'a> Contents<'a> {
    fn iter(&self) -> impl Iterator<Item = WireContent<'_, 'a>> {
        let turns = self.replay.turns().filter(|turn| turn.role != Role::System);
        turns.filter_map(|turn| {
            let parts = Parts {
                role: turn.role,
                parts: turn.parts.iter(),
                contents: self,
                signature: None,
                has_call: false,
            };
            parts.clone().next()?;
            let role = if turn.role == Role::Assistant {
                Speaker::Model
            } else {
                Speaker::User
            };
            Some(WireContent { role, parts })
        })
    }
}

impl Serialize for Contents<'_> {
    fn serialize<S: serde::Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        out.collect_seq(self.iter())
    }
}

#[derive(Serialize)]
struct WireContent<'r, 'a> {
    role: Speaker,
    parts: Parts<'r, 'a>,
}

#[derive(Serialize)]
#[serde(rename_all = "snake_case")]
enum Speaker {
    Model,
    User,
}

/// Gemini takes all system texts in one part.
#[derive(Serialize)]
pub(super) struct SystemInstruction<'a> {
    parts: [SystemPart<'a>; 1],
}

#[derive(Serialize)]
struct SystemPart<'a> {
    text: Cow<'a, str>,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct Functions<'a> {
    function_declarations: Vec<WireTool<'a>>,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct ToolConfig<'a> {
    function_calling_config: FunctionCalling<'a>,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct FunctionCalling<'a> {
    mode: CallMode,
    #[serde(skip_serializing_if = "Option::is_none")]
    allowed_function_names: Option<[&'a str; 1]>,
}

#[derive(Serialize)]
#[serde(rename_all = "SCREAMING_SNAKE_CASE")]
enum CallMode {
    Any,
    Auto,
    None,
}

#[derive(Serialize)]
struct WireTool<'a> {
    name: &'a str,
    parameters: Schema<'a>,
    #[serde(skip_serializing_if = "Option::is_none")]
    description: Option<&'a str>,
}

/// Gemini has its own form for the tools and for the choice of a tool.
fn function_tools<'a>(request: &'a CanonicalRequest, body: &mut Fields<'a>) {
    if request.tools.is_empty() {
        return;
    }
    let tools = request.tools.iter().map(|tool| WireTool {
        name: &tool.name,
        parameters: Schema::of(tool, false),
        description: tool.description.as_deref(),
    });
    let (mode, only) = match &request.tool_choice {
        ToolChoice::Auto => (CallMode::Auto, None),
        ToolChoice::None => (CallMode::None, None),
        ToolChoice::Required => (CallMode::Any, None),
        ToolChoice::Named(name) => (CallMode::Any, Some([name.as_str()])),
    };
    let function_declarations = tools.collect();
    let functions = Functions {
        function_declarations,
    };
    body.set("tools", Field::Functions([functions]));
    let function_calling_config = FunctionCalling {
        mode,
        allowed_function_names: only,
    };
    let config = ToolConfig {
        function_calling_config,
    };
    body.set("toolConfig", Field::Calling(config));
}

pub(super) fn request_body<'a>(
    request: &'a CanonicalRequest,
    facts: &'a ProviderFacts,
    cloud_code: bool,
) -> Fields<'a> {
    let replay = Replay::of(&request.messages, &request.model, facts, ApiStyle::Gemini);
    let calls = replay.parts().iter().filter_map(|part| part.piece.call());
    let calls = calls.map(|call| (call.id.clone(), call.name));
    let names = calls.collect();
    let rules = replay.turns().filter(|turn| turn.role == Role::System);
    let mut rules = rules
        .flat_map(|turn| texts_of(turn.parts))
        .filter(|text| !text.trim().is_empty())
        .peekable();
    let system = rules.peek().is_some().then(|| lines(rules, "\n\n"));
    let mut body = Fields::default();
    let contents = Contents {
        replay,
        names,
        cloud_code,
    };
    body.set("contents", Field::Contents(contents));
    if let Some(text) = system {
        let parts = [SystemPart { text }];
        let instruction = SystemInstruction { parts };
        body.set("systemInstruction", Field::Instruction(instruction));
    }
    let extra = Extra::from(&facts.extra_body);
    let given = extra.generation_config.and_then(Value::as_object);
    let mut config = given.map(Fields::from).unwrap_or_default();
    let limit = extra.output_limit().or(request.max_tokens);
    config.set_some("maxOutputTokens", limit);
    config.set_some("temperature", extra.temperature);
    config.set_some("thinkingConfig", extra.thinking_config);
    if !config.is_empty() {
        body.set("generationConfig", Field::Fields(config));
    }
    function_tools(request, &mut body);
    body.merge(
        &facts.extra_body,
        &[
            "tools",
            "toolConfig",
            "generationConfig",
            "max_tokens",
            "max_output_tokens",
            "temperature",
            "thinkingConfig",
            "reasoning_effort",
            "reasoning",
            "response_format",
            "stream_options",
            "prompt_cache_key",
        ],
    );
    body
}

pub(crate) fn encode_component(value: &str) -> String {
    use core::fmt::Write;
    let mut out = String::new();
    for b in value.bytes() {
        if b.is_ascii_alphanumeric() || matches!(b, b'-' | b'_' | b'.' | b'~') {
            out.push(char::from(b));
        } else {
            let _ = write!(out, "%{b:02X}");
        }
    }
    out
}

pub(super) fn request_parts<'a>(
    request: &'a CanonicalRequest,
    facts: &'a ProviderFacts,
) -> (HttpRequest, Fields<'a>) {
    let model = request
        .model
        .strip_prefix("models/")
        .unwrap_or(&request.model);
    let suffix = if request.stream {
        "streamGenerateContent?alt=sse"
    } else {
        "generateContent"
    };
    let path = format!("/models/{}:{suffix}", encode_component(model));
    let wire = post_bytes(facts, &path, Vec::new(), request.stream, Headers::new());
    (wire, request_body(request, facts, false))
}

pub fn build_request(request: &CanonicalRequest, facts: &ProviderFacts) -> HttpRequest {
    let (mut wire, body) = request_parts(request, facts);
    wire.body = json_bytes(&body);
    wire
}

/// One stream event, or a whole reply without a stream.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Frame<'a> {
    #[serde(borrow, deserialize_with = "word")]
    response_id: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "word")]
    model_version: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "maybe")]
    error: Option<Fault<'a>>,
    #[serde(borrow, deserialize_with = "rows")]
    candidates: Vec<Candidate<'a>>,
    #[serde(deserialize_with = "given")]
    prompt_feedback: Option<Value>,
    #[serde(deserialize_with = "maybe")]
    usage_metadata: Option<Counts>,
    /// Cloud Code puts the reply in an envelope.
    #[serde(borrow, deserialize_with = "maybe")]
    response: Option<Box<Frame<'a>>>,
}

#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Candidate<'a> {
    #[serde(deserialize_with = "count")]
    index: Option<u64>,
    #[serde(borrow, deserialize_with = "maybe")]
    content: Option<Reply<'a>>,
    #[serde(borrow, deserialize_with = "word")]
    finish_reason: Option<Cow<'a, str>>,
    #[serde(deserialize_with = "given")]
    safety_ratings: Option<Value>,
    #[serde(deserialize_with = "given")]
    finish_message: Option<Value>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Reply<'a> {
    #[serde(borrow, deserialize_with = "rows")]
    parts: Vec<Part<'a>>,
}

/// A key that is there says what the part is, also when its value has another type.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Part<'a> {
    #[serde(borrow, deserialize_with = "text")]
    text: Cow<'a, str>,
    #[serde(deserialize_with = "flag")]
    thought: Option<bool>,
    #[serde(borrow, deserialize_with = "word")]
    thought_signature: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "present")]
    function_call: Option<Call<'a>>,
    #[serde(borrow, deserialize_with = "present")]
    inline_data: Option<Image<'a>>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Call<'a> {
    #[serde(borrow, deserialize_with = "text")]
    name: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "text")]
    id: Cow<'a, str>,
    #[serde(deserialize_with = "given")]
    args: Option<Value>,
}

#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Image<'a> {
    #[serde(borrow, deserialize_with = "text")]
    mime_type: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "text")]
    data: Cow<'a, str>,
}

#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Feedback<'a> {
    #[serde(borrow, deserialize_with = "word")]
    block_reason: Option<Cow<'a, str>>,
}

#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Counts {
    #[serde(deserialize_with = "count")]
    prompt_token_count: Option<u64>,
    #[serde(deserialize_with = "count")]
    cached_content_token_count: Option<u64>,
    #[serde(deserialize_with = "count")]
    candidates_token_count: Option<u64>,
    #[serde(deserialize_with = "count")]
    thoughts_token_count: Option<u64>,
}

impl From<Counts> for Usage {
    fn from(from: Counts) -> Self {
        let reasoning = from.thoughts_token_count.unwrap_or_default();
        let answer = from.candidates_token_count.unwrap_or_default();
        Self {
            input: from.prompt_token_count.unwrap_or_default(),
            cache_read: from.cached_content_token_count.unwrap_or_default(),
            output: answer.saturating_add(reasoning),
            reasoning,
            ..Self::default()
        }
    }
}

#[derive(Debug, Default)]
pub struct Stream {
    output: Output,
    next: u64,
    pending_finish: Option<String>,
    pending_calls: BTreeMap<u64, String>,
    part_index: u64,
    json_response: bool,
}

impl Stream {
    pub fn new(request: &CanonicalRequest, facts: &ProviderFacts) -> Self {
        Self {
            output: Output::new(&request.model, facts),
            json_response: !request.stream || facts.provider == "antigravity",
            ..Self::default()
        }
    }

    fn take_index(&mut self) -> u64 {
        let i = self.next;
        self.next += 1;
        i
    }

    fn candidate(&mut self, candidate: Candidate<'_>, events: &mut Vec<StreamEvent>) {
        let is_whole = self.json_response && candidate.content.is_some();
        for part in candidate.content.unwrap_or_default().parts {
            self.part(part, events);
        }
        let finish = candidate.finish_reason;
        if let Some(finish) = finish.filter(|raw| raw != "FINISH_REASON_UNSPECIFIED") {
            self.pending_finish = Some(finish.into_owned());
            self.output.data.continuation.stop_details =
                candidate.safety_ratings.or(candidate.finish_message);
        } else if is_whole {
            self.pending_finish = Some("STOP".into());
        }
    }

    fn part(&mut self, part: Part<'_>, events: &mut Vec<StreamEvent>) {
        let part_index = self.part_index;
        self.part_index = part_index.saturating_add(1);
        let thought = part.thought == Some(true);
        let sign = part.thought_signature.filter(|s| !s.trim().is_empty());
        if !thought && let Some(sign) = &sign {
            let i = self.take_index();
            self.output.signature(i, sign, false, false);
        }
        let i = self.take_index();
        if thought {
            self.output.text(i, &part.text, true, events);
            if let Some(sign) = &sign {
                self.output.signature(i, sign, false, false);
            }
        } else if let Some(Call { name, id, args }) = part.function_call {
            let id = if id.is_empty() {
                format!("gemini-{name}-{part_index}").into()
            } else {
                id
            };
            let args = match args {
                None => "{}".into(),
                Some(Value::String(args)) => args,
                Some(args) => args.to_string(),
            };
            self.output.tool(i, &id, &name, &args, events);
            self.pending_calls.insert(i, args);
        } else if let Some(image) = part.inline_data {
            if image.mime_type.starts_with("image/") {
                self.output.image(&image.mime_type, &image.data, events);
            }
        } else {
            self.output.text(i, &part.text, false, events);
        }
    }

    fn final_events(&mut self) -> Vec<StreamEvent> {
        let mut events = Vec::new();
        if let Some(raw) = self.pending_finish.take() {
            let finish = match raw.as_str() {
                "STOP" if !self.pending_calls.is_empty() => "tool_calls",
                "STOP" => "stop",
                "MAX_TOKENS" => "max_tokens",
                "SAFETY"
                | "RECITATION"
                | "BLOCKLIST"
                | "PROHIBITED_CONTENT"
                | "SPII"
                | "IMAGE_SAFETY"
                | "IMAGE_PROHIBITED_CONTENT"
                | "IMAGE_RECITATION" => "content_filter",
                _ => &raw,
            };
            if finish == "tool_calls" {
                for (i, args) in core::mem::take(&mut self.pending_calls) {
                    self.output.complete_tool(i, Some(&args), &mut events);
                }
            }
            self.output.finish(finish, &mut events);
            self.output.data.continuation.raw_finish_reason = Some(raw);
            self.output.terminal(TerminalKind::Finished, "finishReason");
        }
        events.extend(self.output.eof());
        events
    }
}

impl StreamCodec for Stream {
    fn set_http_facts(&mut self, status: u16, headers: &Headers) {
        self.output.set_http_facts(status, headers);
    }
    fn response(&self) -> FinalResponse {
        self.output.response()
    }
    fn ended(&self) -> bool {
        self.output.ended()
    }
    fn eof(&mut self) -> Vec<StreamEvent> {
        self.final_events()
    }
    fn feed(&mut self, event: Event<'_>) -> Result<Vec<StreamEvent>, Error> {
        let mut events = Vec::new();
        let Event::Json { data, .. } = event else {
            return Ok(if self.output.ended() {
                events
            } else {
                self.final_events()
            });
        };
        let mut frame: Frame<'_> = read(data).map_err(|_| Error::InvalidJson)?;
        if self.output.ended() {
            return Ok(events);
        }
        if let Some(response) = frame.response {
            frame = *response;
        }
        if let Some(fault) = &frame.error {
            self.output.failure(fault, "error", &mut events);
            return Ok(events);
        }
        if let Some(id) = frame.response_id {
            self.output.data.continuation.response_id = Some(id.into_owned());
        }
        self.output.served_model(frame.model_version.as_deref());
        let mut candidates = frame.candidates.into_iter();
        if let Some(candidate) = candidates.find(|row| row.index.unwrap_or(0) == 0) {
            self.candidate(candidate, &mut events);
        } else if let Some(feedback) = frame.prompt_feedback
            && view::<Feedback<'_>>(&feedback).block_reason.is_some()
        {
            self.pending_finish = Some("SAFETY".into());
            self.output.data.continuation.stop_details = Some(feedback);
        }
        if let Some(counts) = frame.usage_metadata {
            self.output.usage(counts.into(), &mut events);
        }
        Ok(events)
    }
}
