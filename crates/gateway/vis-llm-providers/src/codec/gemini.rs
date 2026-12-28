//! Gemini generateContent and its streaming form.
use super::*;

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

/// `None` when the host does not take this content. Thinking is not a part of its own.
fn wire_part<'a>(
    content: &'a Content,
    role: Role,
    names: &BTreeMap<&str, &'a str>,
    cloud_code: bool,
) -> Option<WirePart<'a>> {
    let mut part = WirePart::default();
    match content {
        Content::Text { text } if !text.trim().is_empty() => part.text = Some(text),
        Content::Image { url, .. } if !cloud_code => {
            let inline = url
                .strip_prefix("data:")
                .and_then(|u| u.split_once(";base64,"));
            match inline {
                Some((mime_type, data)) => part.inline_data = Some(Blob { mime_type, data }),
                None => part.file_data = Some(FileData { file_uri: url }),
            }
        }
        Content::Video { media_type, data }
        | Content::Audio { media_type, data }
        | Content::Document {
            media_type, data, ..
        } if accepts_input(ApiStyle::Gemini, role, content) => {
            part.inline_data = Some(Blob {
                mime_type: media_type,
                data,
            });
        }
        Content::ToolCall(call) => {
            part.function_call = Some(WireCall {
                name: &call.name,
                id: &call.id,
                args: &call.input,
            });
        }
        Content::ToolResult { id, text, is_error } => {
            part.function_response = Some(WireResult {
                id,
                name: names.get(id.as_str()).copied().unwrap_or(id),
                response: if *is_error {
                    Outcome::Error(text)
                } else {
                    Outcome::Output(text)
                },
            });
        }
        Content::Text { .. }
        | Content::Image { .. }
        | Content::Video { .. }
        | Content::Audio { .. }
        | Content::Document { .. }
        | Content::Thinking { .. } => return None,
    }
    Some(part)
}

fn wire_parts<'a>(
    message: &'a Message,
    names: &BTreeMap<&str, &'a str>,
    cloud_code: bool,
) -> Vec<WirePart<'a>> {
    let mut parts = Vec::new();
    // A signature without a text belongs to the next part.
    let mut signature = None;
    let assistant = message.role == Role::Assistant;
    for p in &message.parts {
        if let Content::Thinking {
            text,
            signature: Some(sign),
            redacted: false,
        } = &p.content
            && assistant
            && !sign.trim().is_empty()
        {
            if text.trim().is_empty() {
                signature = Some(sign.as_str());
            } else {
                parts.push(WirePart {
                    text: Some(text),
                    thought: true,
                    thought_signature: Some(sign),
                    ..WirePart::default()
                });
            }
        } else if let Some(part) = wire_part(&p.content, message.role, names, cloud_code) {
            parts.push(WirePart {
                thought_signature: signature.take(),
                ..part
            });
        }
    }
    if signature.is_some() {
        parts.push(WirePart {
            text: Some(""),
            thought_signature: signature,
            ..WirePart::default()
        });
    }
    if assistant && let Some(call) = parts.iter_mut().find(|part| part.function_call.is_some()) {
        call.thought_signature
            .get_or_insert("skip_thought_signature_validator");
    }
    parts
}

#[derive(Serialize)]
struct WireContent<'a> {
    role: Speaker,
    parts: Vec<WirePart<'a>>,
}

#[derive(Serialize)]
#[serde(rename_all = "snake_case")]
enum Speaker {
    Model,
    User,
}

/// Gemini takes all system texts in one part.
#[derive(Serialize)]
struct SystemInstruction {
    parts: [SystemPart; 1],
}

#[derive(Serialize)]
struct SystemPart {
    text: String,
}

/// The tools of a request and the choice of a tool.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct ToolFields<'a> {
    tools: [Functions<'a>; 1],
    tool_config: ToolConfig<'a>,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Functions<'a> {
    function_declarations: Vec<WireTool<'a>>,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct ToolConfig<'a> {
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
    parameters: Value,
    #[serde(skip_serializing_if = "Option::is_none")]
    description: Option<&'a str>,
}

/// Gemini has its own form for the tools and for the choice of a tool.
fn function_tools(request: &CanonicalRequest, body: &mut Object) {
    if request.tools.is_empty() {
        return;
    }
    let tools = request.tools.iter().map(|tool| WireTool {
        name: &tool.name,
        parameters: tool_schema(tool, false),
        description: tool.description.as_deref(),
    });
    let (mode, only) = match &request.tool_choice {
        ToolChoice::Auto => (CallMode::Auto, None),
        ToolChoice::None => (CallMode::None, None),
        ToolChoice::Required => (CallMode::Any, None),
        ToolChoice::Named(name) => (CallMode::Any, Some([name.as_str()])),
    };
    body.extend(fields_of(ToolFields {
        tools: [Functions {
            function_declarations: tools.collect(),
        }],
        tool_config: ToolConfig {
            function_calling_config: FunctionCalling {
                mode,
                allowed_function_names: only,
            },
        },
    }));
}

pub(crate) fn request_body(
    request: &CanonicalRequest,
    facts: &ProviderFacts,
    cloud_code: bool,
) -> Object {
    let messages = replay(request, facts, ApiStyle::Gemini);
    let names: BTreeMap<_, _> = messages
        .iter()
        .flat_map(|m| &m.parts)
        .filter_map(|p| {
            let Content::ToolCall(c) = &p.content else {
                return None;
            };
            Some((c.id.as_str(), c.name.as_str()))
        })
        .collect();
    let mut system = Vec::new();
    let mut contents = Vec::new();
    for message in &messages {
        if message.role == Role::System {
            system.extend(message.parts.iter().filter_map(|p| {
                let Content::Text { text } = &p.content else {
                    return None;
                };
                (!text.trim().is_empty()).then_some(text.as_str())
            }));
            continue;
        }
        let parts = wire_parts(message, &names, cloud_code);
        if !parts.is_empty() {
            let role = if message.role == Role::Assistant {
                Speaker::Model
            } else {
                Speaker::User
            };
            contents.push(WireContent { role, parts });
        }
    }
    let mut body = Object::from_iter([("contents".to_owned(), json!(contents))]);
    if !system.is_empty() {
        let text = system.join("\n\n");
        let parts = [SystemPart { text }];
        body.insert(
            "systemInstruction".into(),
            json!(SystemInstruction { parts }),
        );
    }
    let extra: Extra<'_> = view(&facts.extra_body);
    let limit = extra.output_limit().or(request.max_tokens);
    let mut config = match extra.generation_config {
        Some(Value::Object(config)) => config,
        _ => Object::new(),
    };
    optional(&mut config, "maxOutputTokens", limit);
    optional(&mut config, "temperature", extra.temperature);
    optional(&mut config, "thinkingConfig", extra.thinking_config);
    if !config.is_empty() {
        body.insert("generationConfig".into(), config.into());
    }
    function_tools(request, &mut body);
    merge_extra(
        &mut body,
        facts,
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

pub fn build_request(request: &CanonicalRequest, facts: &ProviderFacts) -> HttpRequest {
    let model = request
        .model
        .strip_prefix("models/")
        .unwrap_or(&request.model);
    let suffix = if request.stream {
        "streamGenerateContent?alt=sse"
    } else {
        "generateContent"
    };
    post(
        facts,
        &format!("/models/{}:{suffix}", encode_component(model)),
        &request_body(request, facts, false),
        request.stream,
        Headers::new(),
    )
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
