//! OpenAI Responses and the Codex HTTP dialect.
use super::*;

fn version(model: &str) -> (u64, u64) {
    let name = model
        .rsplit('/')
        .next()
        .unwrap_or(model)
        .to_ascii_lowercase();
    let Some(rest) = name.strip_prefix("gpt-") else {
        return (0, 0);
    };
    let digits = |s: &str| s.bytes().take_while(u8::is_ascii_digit).count();
    let n = digits(rest);
    let (major, tail) = rest.split_at_checked(n).unwrap_or((rest, ""));
    let major = major.parse().unwrap_or(0);
    if let Some(minor) = tail.strip_prefix('.') {
        let n = digits(minor);
        if matches!(minor.as_bytes().get(n), None | Some(b'-' | b'.')) {
            return (
                major,
                minor.get(..n).unwrap_or_default().parse().unwrap_or(0),
            );
        }
    } else if tail.is_empty() || tail.starts_with('-') {
        return (major, 0);
    }
    (0, 0)
}

fn eligible(p: &Part) -> bool {
    matches!(
        p.content,
        Content::Text { .. } | Content::Image { .. } | Content::ToolResult { .. }
    )
}

/// One item of the input. The field order is the order on the wire.
#[derive(Serialize)]
#[serde(tag = "type", rename_all = "snake_case")]
enum WireItem<'a> {
    Message {
        role: Role,
        content: Vec<WirePart>,
        #[serde(skip_serializing_if = "Option::is_none")]
        phase: Option<Phase>,
    },
    FunctionCall {
        call_id: &'a str,
        name: &'a str,
        arguments: String,
        #[serde(skip_serializing_if = "Option::is_none")]
        id: Option<&'a str>,
    },
    FunctionCallOutput {
        call_id: &'a str,
        output: WireOutput,
    },
}

/// The mark of an assistant message that only comments on its calls.
#[derive(Serialize)]
#[serde(rename_all = "snake_case")]
enum Phase {
    Commentary,
}

/// A reasoning item for a text without a signature.
#[derive(Serialize)]
#[serde(tag = "type", rename = "reasoning")]
struct ReasoningItem<'a> {
    summary: [Summary<'a>; 1],
}

#[derive(Serialize)]
#[serde(tag = "type", rename = "summary_text")]
struct Summary<'a> {
    text: &'a str,
}

/// The fields after the input. The field order is the order on the wire.
#[derive(Serialize)]
struct Settings {
    #[serde(skip_serializing_if = "Option::is_none")]
    instructions: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    stream: Option<bool>,
    #[serde(flatten)]
    codex: Option<CodexDefaults>,
    #[serde(skip_serializing_if = "Option::is_none")]
    prompt_cache_key: Option<String>,
}

/// What Vis asks of Codex. The options of the user can replace each field.
#[derive(Serialize)]
struct CodexDefaults {
    store: bool,
    include: [&'static str; 1],
    reasoning: ReasoningSummary,
    text: Verbosity,
}

#[derive(Serialize)]
struct ReasoningSummary {
    summary: &'static str,
}

#[derive(Serialize)]
struct Verbosity {
    verbosity: &'static str,
}

const CODEX_DEFAULTS: CodexDefaults = CodexDefaults {
    store: false,
    include: ["reasoning.encrypted_content"],
    reasoning: ReasoningSummary { summary: "auto" },
    text: Verbosity { verbosity: "low" },
};

/// The fields that make a request body a frame of the socket.
#[derive(Serialize)]
#[serde(tag = "type", rename = "response.create")]
struct Create<'a> {
    stream: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    previous_response_id: Option<&'a str>,
}

#[derive(Serialize)]
#[serde(untagged)]
enum WireOutput {
    Text(String),
    Parts([WirePart; 1]),
}

#[derive(Serialize)]
#[serde(tag = "type", rename_all = "snake_case")]
enum WirePart {
    OutputText {
        text: String,
    },
    InputText {
        text: String,
        #[serde(skip_serializing_if = "Option::is_none")]
        prompt_cache_breakpoint: Option<Breakpoint>,
    },
    InputImage {
        image_url: String,
        #[serde(skip_serializing_if = "Option::is_none")]
        detail: Option<String>,
        #[serde(skip_serializing_if = "Option::is_none")]
        prompt_cache_breakpoint: Option<Breakpoint>,
    },
    InputAudio {
        audio_url: String,
    },
    InputFile {
        filename: String,
        file_data: String,
    },
}

#[derive(Serialize)]
#[serde(tag = "mode", rename_all = "snake_case")]
enum Breakpoint {
    Explicit,
}

/// One item of the output. The model gets a reasoning item back as it came.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Item<'a> {
    #[serde(rename = "type", borrow, deserialize_with = "text")]
    kind: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "word")]
    id: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "text")]
    phase: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "rows")]
    summary: Vec<Passage<'a>>,
    #[serde(deserialize_with = "values")]
    content: Vec<Value>,
    #[serde(borrow, deserialize_with = "text")]
    result: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "text")]
    call_id: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "text")]
    name: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "text")]
    arguments: Cow<'a, str>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Passage<'a> {
    #[serde(rename = "type", borrow, deserialize_with = "text")]
    kind: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "word")]
    text: Option<Cow<'a, str>>,
}

impl Passage<'_> {
    fn is_refusal(&self) -> bool {
        self.kind == "refusal"
    }

    fn text(&self) -> &str {
        self.text.as_deref().unwrap_or_default()
    }
}

fn reasoning_item(text: &str, signature: Option<String>, stateless: bool) -> Option<Value> {
    let mut item = signature
        .and_then(|s| serde_json::from_str::<Value>(&s).ok())
        .filter(|item| view::<Item<'_>>(item).kind == "reasoning")
        .or_else(|| {
            (!text.trim().is_empty()).then(|| {
                json!(ReasoningItem {
                    summary: [Summary { text }],
                })
            })
        })?;
    let known: Item<'_> = view(&item);
    let is_bare = known.summary.is_empty() && known.content.is_empty();
    let id = known.id.map(Cow::into_owned);
    let fields = item.as_object_mut()?;
    if let Some(id) = id {
        if !id.starts_with("rs_") {
            return None;
        }
        fields.insert("id".into(), normal_id(&id).into());
    }
    if stateless {
        fields.remove("id");
        fields.remove("encrypted_content");
        if is_bare {
            return None;
        }
    }
    Some(item)
}

pub fn build_request(request: &CanonicalRequest, facts: &ProviderFacts) -> HttpRequest {
    let (mut http, body) = request_parts(request, facts, None);
    http.body = json_bytes(&body);
    http
}

fn request_parts(
    request: &CanonicalRequest,
    facts: &ProviderFacts,
    tail: Option<Vec<Message>>,
) -> (HttpRequest, Object) {
    let path = facts.responses_path.as_deref().unwrap_or("/responses");
    let codex = facts.codex
        || facts.provider == "openai-codex"
        || facts.base_url.contains("chatgpt.com/backend-api")
        || path.contains("/codex/responses");
    let model_version = version(&request.model);
    let explicit = !codex && !facts.disable_explicit_cache && model_version >= (5, 6);
    let mut messages = tail.unwrap_or_else(|| replay(request, facts, ApiStyle::Responses));
    if explicit
        && let Some(message) = messages
            .iter_mut()
            .rev()
            .skip(request.aside)
            .filter(|m| m.role != Role::Assistant && m.parts.iter().any(eligible))
            .nth(1)
        && let Some(part) = message.parts.iter_mut().rev().find(|p| eligible(p))
    {
        part.cache = Some(CacheTtl::FiveMinutes);
    }
    let mut input = Vec::new();
    let mut instructions = None;
    for message in messages {
        let mut role = message.role;
        if role == Role::System && model_version < (6, 2) && instructions.is_none() {
            instructions = Some(
                message
                    .parts
                    .iter()
                    .filter_map(|p| match &p.content {
                        Content::Text { text } => Some(text.as_str()),
                        _ => None,
                    })
                    .collect::<Vec<_>>()
                    .join("\n"),
            );
            continue;
        }
        if role == Role::System {
            role = Role::Developer;
        }
        let mut content = Vec::new();
        let mut calls = Vec::new();
        let mut outputs = Vec::new();
        for p in message.parts {
            let marked = explicit && p.cache.is_some() && role != Role::Assistant && eligible(&p);
            let prompt_cache_breakpoint = marked.then_some(Breakpoint::Explicit);
            content.push(match p.content {
                Content::Text { text } if role == Role::Assistant => WirePart::OutputText { text },
                Content::Text { text } => WirePart::InputText {
                    text,
                    prompt_cache_breakpoint,
                },
                Content::Image { url, detail } => WirePart::InputImage {
                    image_url: url,
                    detail,
                    prompt_cache_breakpoint,
                },
                Content::Audio {
                    ref media_type,
                    ref data,
                } if accepts_provider_input(
                    ApiStyle::Responses,
                    if codex { "openai-codex" } else { "" },
                    role,
                    &p.content,
                ) =>
                {
                    WirePart::InputAudio {
                        audio_url: format!("data:{media_type};base64,{data}"),
                    }
                }
                Content::Document {
                    ref name,
                    ref media_type,
                    ref data,
                } if accepts_input(ApiStyle::Responses, role, &p.content) => WirePart::InputFile {
                    filename: name.clone(),
                    file_data: format!("data:{media_type};base64,{data}"),
                },
                Content::Audio { .. } | Content::Video { .. } | Content::Document { .. } => {
                    continue;
                }
                Content::Thinking {
                    text, signature, ..
                } => {
                    if role == Role::Assistant
                        && !facts.disable_reasoning_echo
                        && let Some(item) = reasoning_item(&text, signature, facts.stateless_items)
                    {
                        input.push(item);
                    }
                    continue;
                }
                Content::ToolCall(call) => {
                    let (call_id, id) = call
                        .id
                        .split_once('|')
                        .map_or((call.id.as_str(), None), |(a, b)| (a, Some(b)));
                    calls.push(json!(WireItem::FunctionCall {
                        call_id,
                        name: &call.name,
                        arguments: call.input.to_string(),
                        id: id.filter(|_| !facts.stateless_items),
                    }));
                    continue;
                }
                Content::ToolResult { id, text, .. } => {
                    let output = if marked {
                        WireOutput::Parts([WirePart::InputText {
                            text,
                            prompt_cache_breakpoint,
                        }])
                    } else {
                        WireOutput::Text(text)
                    };
                    outputs.push(json!(WireItem::FunctionCallOutput {
                        call_id: id.split_once('|').map_or(id.as_str(), |(call, _)| call),
                        output,
                    }));
                    continue;
                }
            });
        }
        if !content.is_empty() {
            let is_commentary = role == Role::Assistant
                && !calls.is_empty()
                && (codex || facts.provider == "openai")
                && model_version >= (5, 3);
            input.push(json!(WireItem::Message {
                role,
                content,
                phase: is_commentary.then_some(Phase::Commentary),
            }));
        }
        input.extend(calls);
        input.extend(outputs);
    }
    let mut body = Object::from_iter([
        ("model".to_owned(), json!(request.model)),
        ("input".to_owned(), Value::Array(input)),
    ]);
    let stream = codex || stream_requested(request, facts);
    body.extend(fields_of(Settings {
        instructions: instructions.filter(|s| !s.trim().is_empty()),
        stream: stream.then_some(true),
        codex: codex.then_some(CODEX_DEFAULTS),
        prompt_cache_key: cache_key::cache_key(request),
    }));
    merge_extra(
        &mut body,
        facts,
        &[
            "tools",
            "tool_choice",
            "max_tokens",
            "max_output_tokens",
            "reasoning_effort",
            "verbosity",
            "response_format",
            "provider-state",
            "stream_options",
            "messages",
        ],
    );
    let extra: Extra<'_> = view(&facts.extra_body);
    if !codex {
        let limit = extra.output_limit().or(request.max_tokens);
        optional(&mut body, "max_output_tokens", limit);
    }
    let effort = extra.reasoning_effort.as_deref();
    if let Some(effort) = effort.or(request.reasoning_effort.as_deref()) {
        section(&mut body, "reasoning").insert("effort".into(), effort.into());
    }
    text_options(&mut body, extra.verbosity, extra.response_format);
    if codex {
        body.insert("stream".into(), true.into());
    }
    tools(
        request,
        &mut body,
        ApiStyle::Responses,
        codex || facts.strip_additional_properties,
    );
    // The ChatGPT backend keys cache affinity on `session-id`, not on `prompt_cache_key`.
    let mut defaults = Headers::new();
    if codex && let Some(key) = cache_key::cache_key(request) {
        defaults.insert("session-id".into(), key);
    }
    (
        inference_post_bytes(request, facts, path, Vec::new(), stream, defaults),
        body,
    )
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct TextOptions<'a> {
    #[serde(borrow, deserialize_with = "word")]
    verbosity: Option<Cow<'a, str>>,
    #[serde(deserialize_with = "given")]
    format: Option<Value>,
}

/// The `response_format` of Chat Completions. The Responses API has it in `text.format`.
#[derive(Default, Deserialize)]
#[serde(default)]
struct ChatFormat<'a> {
    #[serde(rename = "type", borrow, deserialize_with = "text")]
    kind: Cow<'a, str>,
    #[serde(deserialize_with = "given")]
    json_schema: Option<Value>,
}

fn text_format(chat: Value) -> Option<Value> {
    let format: ChatFormat<'_> = view(&chat);
    match format.kind.as_ref() {
        "json_schema" => {
            let Some(Value::Object(mut fields)) = format.json_schema else {
                return None;
            };
            fields.insert("type".into(), format.kind.into());
            Some(fields.into())
        }
        "json_object" | "text" => Some(chat),
        _ => None,
    }
}

fn text_options(body: &mut Object, verbosity: Option<Cow<'_, str>>, chat: Option<Value>) {
    let given: TextOptions<'_> = body.get("text").map(view).unwrap_or_default();
    let verbosity = verbosity
        .or(given.verbosity)
        .map(|word| word.to_ascii_lowercase())
        .filter(|word| matches!(word.as_str(), "low" | "medium" | "high"));
    let format = given
        .format
        .filter(Value::is_object)
        .or_else(|| text_format(chat?));
    if verbosity.is_some() || format.is_some() {
        let text = section(body, "text");
        optional(text, "verbosity", verbosity);
        optional(text, "format", format);
    }
}

const TURN_STATE: &str = "x-codex-turn-state";

/// The host gives each physical connection a new, session-local generation.
/// Keep this request and its cursor in memory only.
pub struct CodexSocketRequest {
    headers: Headers,
    input: Vec<Value>,
    stable: Object,
    scope: SocketScope,
}

#[derive(Clone, PartialEq)]
struct SocketScope {
    url: String,
    account: String,
    session: String,
    generation: u64,
    disable_reasoning_echo: bool,
    input_override: bool,
}

pub struct CodexCursor {
    scope: SocketScope,
    stable: Object,
    response_id: String,
}

impl core::fmt::Debug for CodexSocketRequest {
    fn fmt(&self, out: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        out.debug_struct("CodexSocketRequest")
            .finish_non_exhaustive()
    }
}

impl core::fmt::Debug for CodexCursor {
    fn fmt(&self, out: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        out.debug_struct("CodexCursor").finish_non_exhaustive()
    }
}

impl CodexSocketRequest {
    pub fn new(request: &CanonicalRequest, facts: &ProviderFacts, generation: u64) -> Option<Self> {
        if !facts.codex && facts.provider != "openai-codex" {
            return None;
        }
        Self::from_parts(
            request,
            facts,
            generation,
            request_parts(request, facts, None),
        )
    }

    /// The caller has verified the canonical prefix, including the last assistant.
    /// Normalize its calls together with the new results. Encoding the prefix
    /// alone would synthesize errors for every still outstanding call.
    pub fn resume(
        request: &CanonicalRequest,
        facts: &ProviderFacts,
        cursor: &CodexCursor,
        assistant: usize,
    ) -> Option<Self> {
        if facts.stateless_items
            || facts.extra_body.contains_key("input")
            || (!facts.codex && facts.provider != "openai-codex")
        {
            return None;
        }
        let tail = request.messages.get(assistant..)?;
        let (reply, new) = tail.split_first()?;
        if reply.role != Role::Assistant || reply.parts.is_empty() || new.is_empty() {
            return None;
        }
        let mut pending = HashSet::new();
        for part in &reply.parts {
            if let Content::ToolCall(call) = &part.content
                && !pending.insert(call.id.as_str())
            {
                return None;
            }
        }
        if new.iter().any(|message| message.role != Role::User) {
            return None;
        }
        for part in new.iter().flat_map(|message| &message.parts) {
            if let Content::ToolResult { id, .. } = &part.content
                && !pending.remove(id.as_str())
            {
                return None;
            }
            if matches!(part.content, Content::ToolCall(_)) {
                return None;
            }
        }
        if !pending.is_empty() {
            return None;
        }
        let mut messages = replay_slice(tail, &request.model, facts, ApiStyle::Responses);
        if messages.first()?.role != Role::Assistant {
            return None;
        }
        messages.remove(0);
        // Earlier models require the instructions on every request.
        if version(&request.model) < (6, 2)
            && let Some(system) = request
                .messages
                .iter()
                .find(|m| m.role == Role::System && !m.parts.is_empty())
        {
            messages.insert(0, system.clone());
        }
        let form = Self::from_parts(
            request,
            facts,
            cursor.scope.generation,
            request_parts(request, facts, Some(messages)),
        )?;
        (form.scope == cursor.scope && form.stable == cursor.stable && !form.input.is_empty())
            .then_some(form)
    }

    fn from_parts(
        request: &CanonicalRequest,
        facts: &ProviderFacts,
        generation: u64,
        (http, mut stable): (HttpRequest, Object),
    ) -> Option<Self> {
        let url = if let Some(tail) = http.url.strip_prefix("https://") {
            format!("wss://{tail}")
        } else {
            format!("ws://{}", http.url.strip_prefix("http://")?)
        };
        let mut headers: Headers = http
            .headers
            .into_iter()
            .filter(|(k, _)| !matches!(k.as_str(), "content-type" | "accept" | "accept-encoding"))
            .collect();
        headers
            .entry("openai-beta".into())
            .or_insert_with(|| "responses_websockets=2026-02-06".into());
        if let Some(key) = cache_key::cache_key(request) {
            headers.entry("session-id".into()).or_insert(key);
        }
        let scope = SocketScope {
            url,
            account: header(&headers, "chatgpt-account-id")?.to_owned(),
            session: header(&headers, "session-id")?.to_owned(),
            disable_reasoning_echo: facts.disable_reasoning_echo,
            input_override: facts.extra_body.contains_key("input"),
            generation,
        };
        let Value::Array(input) = stable.remove("input")? else {
            return None;
        };
        for key in [
            "previous_response_id",
            "max_tokens",
            "max_output_tokens",
            "stream",
        ] {
            stable.remove(key);
        }
        Some(Self {
            headers,
            input,
            stable,
            scope,
        })
    }

    pub fn url(&self) -> &str {
        &self.scope.url
    }

    pub fn headers(&self) -> &Headers {
        &self.headers
    }

    /// `suffix_start` is the index of the first new item in the encoded input.
    /// The host supplies it only after it has verified the canonical history.
    /// A reset, changed request or new socket sends the full history instead.
    /// The host clears `turn_state` at the start of each human turn.
    pub fn frame(
        &self,
        continuation: Option<(&CodexCursor, usize)>,
        turn_state: Option<&str>,
        warmup: bool,
    ) -> Vec<u8> {
        self.cached_frame(continuation, turn_state, warmup, &mut FieldCache::default())
    }

    pub fn cached_frame(
        &self,
        continuation: Option<(&CodexCursor, usize)>,
        turn_state: Option<&str>,
        warmup: bool,
        cache: &mut FieldCache,
    ) -> Vec<u8> {
        let mut body = self.stable.clone();
        let next = continuation
            .filter(|(cursor, _)| {
                !warmup && cursor.scope == self.scope && cursor.stable == self.stable
            })
            .and_then(|(cursor, start)| Some((cursor, self.input.get(start..)?)));
        let input = next.map_or(self.input.as_slice(), |(_, suffix)| suffix);
        let previous_response_id = next.map(|(cursor, _)| cursor.response_id.as_str());
        body.extend(fields_of(Create {
            stream: true,
            previous_response_id,
        }));
        body.insert("input".into(), input.to_vec().into());
        if let Some(turn_state) = turn_state {
            section(&mut body, "client_metadata").insert(TURN_STATE.into(), turn_state.into());
        }
        if warmup {
            body.insert("generate".into(), false.into());
        }
        #[expect(
            clippy::expect_used,
            reason = "a JSON map with string keys always serializes"
        )]
        cache.encode(&body).expect("JSON response.create frame")
    }

    pub fn cursor(&self, result: &FinalResponse) -> Option<CodexCursor> {
        if result.continuation.terminal_kind != Some(TerminalKind::Finished) {
            return None;
        }
        Some(CodexCursor {
            scope: self.scope.clone(),
            stable: self.stable.clone(),
            response_id: result
                .continuation
                .response_id
                .as_deref()
                .filter(|s| !s.is_empty())?
                .into(),
        })
    }
}

/// Convert one complete WebSocket message into the existing Responses reducer input.
/// The reducer reads the JSON.
pub fn socket_event(frame: &[u8]) -> Result<Event<'_>, crate::ports::PortError> {
    if frame.len() > crate::sse::MAX_EVENT_BYTES {
        return Err(crate::ports::PortError::LimitExceeded);
    }
    let data = core::str::from_utf8(frame).map_err(|_| crate::ports::PortError::Transport)?;
    if !data.trim_start().starts_with('{') {
        return Err(crate::ports::PortError::Transport);
    }
    Ok(Event::Json { name: None, data })
}

pub fn cursor_rejected(failure: &StreamFailure) -> bool {
    let message = failure.message.to_ascii_lowercase();
    failure.code.as_ref().is_some_and(|code| {
        matches!(
            code.to_ascii_lowercase().as_str(),
            "previous_response_not_found" | "previous_response_id_not_found"
        )
    }) || (message.contains("not found")
        && (message.contains("previous_response") || message.contains("previous response")))
}

/// One stream event. `kind` says which of the other keys it has.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Frame<'a> {
    #[serde(rename = "type", borrow, deserialize_with = "kind")]
    kind: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "word")]
    request_id: Option<Cow<'a, str>>,
    #[serde(deserialize_with = "given")]
    headers: Option<Value>,
    #[serde(deserialize_with = "given")]
    turn_state: Option<Value>,
    #[serde(rename = "turn-state", deserialize_with = "given")]
    turn_state_header: Option<Value>,
    #[serde(borrow, deserialize_with = "text")]
    item_id: Cow<'a, str>,
    #[serde(deserialize_with = "count")]
    output_index: Option<u64>,
    #[serde(deserialize_with = "count")]
    content_index: Option<u64>,
    #[serde(deserialize_with = "count")]
    summary_index: Option<u64>,
    #[serde(borrow, deserialize_with = "text")]
    delta: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "text")]
    text: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "object")]
    part: Passage<'a>,
    #[serde(borrow, deserialize_with = "word")]
    arguments: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "word")]
    refusal: Option<Cow<'a, str>>,
    item: Value,
    #[serde(borrow, deserialize_with = "object")]
    response: Reply<'a>,
    #[serde(borrow, deserialize_with = "maybe")]
    error: Option<Fault<'a>>,
}

/// The response in an event, or a whole reply without a stream.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Reply<'a> {
    #[serde(borrow, deserialize_with = "word")]
    id: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "word")]
    model: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "text")]
    status: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "object")]
    error: Fault<'a>,
    #[serde(deserialize_with = "given")]
    output: Option<Value>,
    #[serde(deserialize_with = "maybe")]
    usage: Option<OpenAiUsage>,
    #[serde(deserialize_with = "given")]
    incomplete_details: Option<Value>,
    #[serde(deserialize_with = "given")]
    headers: Option<Value>,
}

impl Frame<'_> {
    /// The routing token of the ChatGPT backend. The host sends it back in the same turn.
    fn turn_state(&self) -> Option<String> {
        [&self.headers, &self.response.headers]
            .into_iter()
            .flatten()
            .flat_map(|headers| headers.as_object().into_iter().flatten())
            .filter(|(key, _)| key.eq_ignore_ascii_case(TURN_STATE))
            .map(|(_, value)| value)
            .chain(&self.turn_state)
            .chain(&self.turn_state_header)
            .find_map(scalar)
    }
}

/// A header value: a text or a number, or the first one of a list.
fn scalar(value: &Value) -> Option<String> {
    let value = value
        .as_array()
        .and_then(|values| values.first())
        .unwrap_or(value);
    match value {
        Value::Null | Value::Array(_) | Value::Object(_) => None,
        Value::String(s) => (!s.is_empty()).then(|| s.clone()),
        Value::Bool(_) | Value::Number(_) => Some(value.to_string()),
    }
}

#[derive(Debug, Default)]
pub struct Stream {
    output: Output,
    // Item index first, then its content index. Reasoning and tool items use content index zero.
    item_ids: BTreeMap<String, u64>,
    inferred: BTreeMap<&'static str, u64>,
    summary: BTreeMap<u64, SummaryPart>,
    commentary: std::collections::BTreeSet<u64>,
}

#[derive(Debug)]
struct SummaryPart {
    number: u64,
    start: usize,
    separate_item: bool,
}

fn index(item: u64, content: u64) -> u64 {
    (item.min(u64::from(u32::MAX)) << 32) | content.min(u64::from(u32::MAX))
}

impl Stream {
    pub fn new(request: &CanonicalRequest, facts: &ProviderFacts) -> Self {
        Self {
            output: Output::new(&request.model, facts),
            ..Self::default()
        }
    }

    fn item_index(&mut self, frame: &Frame<'_>, kind: &str) -> u64 {
        if let Some(n) = frame
            .output_index
            .or_else(|| self.item_ids.get(frame.item_id.as_ref()).copied())
        {
            return n;
        }
        let family = if kind.starts_with("response.reasoning") {
            "reasoning"
        } else if kind.starts_with("response.output_text") {
            "message"
        } else {
            return 0;
        };
        if let Some(n) = self.inferred.get(family) {
            return *n;
        }
        // The map is finite, so the search always finds a free index.
        let n = (0..)
            .find(|n| !self.output.slots.contains_key(&index(*n, 0)))
            .unwrap_or_default();
        self.inferred.insert(family, n);
        n
    }

    fn summary(&mut self, n: u64, frame: &Frame<'_>, kind: &str, events: &mut Vec<StreamEvent>) {
        let i = index(n, 0);
        let added = kind == "response.reasoning_summary_part.added";
        let previous = self.summary.get(&n);
        let number = frame
            .summary_index
            .unwrap_or_else(|| previous.map_or(0, |p| p.number.saturating_add(u64::from(added))));
        if previous.is_some_and(|p| number < p.number) {
            return;
        }
        if previous.is_none_or(|p| number > p.number) {
            let separate_item =
                previous.map_or_else(|| self.has_prior_thinking(i), |p| p.separate_item);
            if previous.is_some() || separate_item {
                self.output.text(i, "\n\n", true, events);
            }
            self.summary.insert(
                n,
                SummaryPart {
                    number,
                    start: self.thinking_text(i).len(),
                    separate_item,
                },
            );
        }
        let suffix = if kind.ends_with(".delta") {
            &frame.delta
        } else {
            let full = frame.part.text.as_ref().unwrap_or(&frame.text);
            // Another item can take the slot after the summary starts. Then the start
            // is past the end of the slot text.
            let Some(current) = self
                .summary
                .get(&n)
                .and_then(|part| self.thinking_text(i).get(part.start..))
            else {
                return;
            };
            full.strip_prefix(current).unwrap_or_default()
        };
        self.output.text(i, suffix, true, events);
    }

    fn has_prior_thinking(&self, index: u64) -> bool {
        self.output.slots.range(..index).any(|(_, slot)| {
            matches!(slot.part.as_ref().map(|p| &p.content), Some(Content::Thinking { text, .. }) if !text.is_empty())
        })
    }

    fn thinking_text(&self, index: u64) -> &str {
        self.output
            .slots
            .get(&index)
            .and_then(|slot| slot.part.as_ref())
            .and_then(|p| match &p.content {
                Content::Thinking { text, .. } => Some(text.as_str()),
                _ => None,
            })
            .unwrap_or_default()
    }

    // A commentary message can arrive as many deltas, a snapshot, or both.
    fn message_text(&mut self, i: u64, text: &str, snapshot: bool, events: &mut Vec<StreamEvent>) {
        if text.is_empty() {
            return;
        }
        let separate = self.commentary.contains(&i)
            && self
                .commentary
                .range(..i)
                .any(|prior| self.output.slots.contains_key(prior));
        if separate && (snapshot || !self.output.slots.contains_key(&i)) {
            self.output
                .fill_text(i, &format!("\n\n{text}"), false, events);
        } else if snapshot {
            self.output.fill_text(i, text, false, events);
        } else {
            self.output.text(i, text, false, events);
        }
    }

    fn item(&mut self, n: u64, raw: &Value, complete: bool, events: &mut Vec<StreamEvent>) {
        let i = index(n, 0);
        let item: Item<'_> = view(raw);
        let id = item.id.unwrap_or_default();
        if !id.is_empty() {
            self.item_ids.insert(id.to_string(), n);
        }
        match item.kind.as_ref() {
            "reasoning" if complete => {
                let text = self.reasoning_text(n, &item.summary, &item.content);
                self.output.fill_text(i, &text, true, events);
                self.output.signature(i, &raw.to_string(), false, false);
            }
            "message" => {
                if item.phase == "commentary" {
                    self.commentary.insert(i);
                }
                let content = item.content.into_iter().filter(|_| complete);
                for (part_index, raw) in (0_u64..).zip(content) {
                    let part: Passage<'_> = view(&raw);
                    if part.is_refusal() {
                        self.output.data.continuation.stop_details = Some(raw);
                    } else {
                        self.message_text(index(n, part_index), part.text(), true, events);
                    }
                }
            }
            "image_generation_call" if complete => self.output.image("", &item.result, events),
            "function_call" => {
                let id = match (item.call_id.as_ref(), id.as_ref()) {
                    (call, "") => call.to_owned(),
                    ("", id) => id.to_owned(),
                    (call, id) => format!("{call}|{id}"),
                };
                let had_tool = self.output.slots.get(&i).is_some_and(|s| s.tool.is_some());
                let args = if had_tool { "" } else { &item.arguments };
                self.output.tool(i, &id, &item.name, args, events);
                if complete {
                    self.output.complete_tool(i, Some(&item.arguments), events);
                }
            }
            _ => {}
        }
    }

    /// The whole text of a reasoning item: its summary, or its content when there is none.
    fn reasoning_text(&self, n: u64, summary: &[Passage<'_>], content: &[Value]) -> String {
        let summary: Vec<_> = summary
            .iter()
            .map(Passage::text)
            .filter(|text| !text.is_empty())
            .collect();
        if summary.is_empty() {
            let parts = content.iter().map(view::<Passage<'_>>);
            let texts: Vec<_> = parts.map(|part| part.text.unwrap_or_default()).collect();
            return texts.join("\n");
        }
        let text = summary.join("\n\n");
        let separate = self.summary.get(&n).map_or_else(
            || self.has_prior_thinking(index(n, 0)),
            |part| part.separate_item,
        );
        if separate {
            format!("\n\n{text}")
        } else {
            text
        }
    }

    fn terminal_response(&mut self, kind: &str, reply: Reply<'_>, events: &mut Vec<StreamEvent>) {
        let facts = &mut self.output.data.continuation;
        if let Some(id) = reply.id {
            facts.response_id = Some(id.into_owned());
        }
        self.output.served_model(reply.model.as_deref());
        if kind == "response.failed" || reply.status == "failed" {
            self.output.failure(&reply.error, kind, events);
            return;
        }
        let incomplete = kind == "response.incomplete" || reply.status == "incomplete";
        let output = match reply.output {
            Some(Value::Array(items)) => items,
            _ => Vec::new(),
        };
        let mut refused = false;
        for (i, raw) in (0_u64..).zip(&output) {
            let item: Item<'_> = view(raw);
            let id = item.id.unwrap_or_default();
            let n = self
                .item_ids
                .get(id.as_ref())
                .copied()
                .or_else(|| self.inferred.remove(item.kind.as_ref()))
                .unwrap_or(i);
            // Calls that did not arrive whole settle with the finish reason.
            let is_whole = !incomplete || item.kind != "function_call";
            self.item(n, raw, is_whole, events);
            let mut parts = item.content.iter().map(view::<Passage<'_>>);
            refused |= parts.any(|part| part.is_refusal());
        }
        if let Some(usage) = reply.usage {
            self.output.usage(usage.into(), events);
        }
        let details = reply.incomplete_details;
        let why: StopDetails<'_> = details.as_ref().map(view).unwrap_or_default();
        let raw = if incomplete {
            why.reason.as_deref().unwrap_or("incomplete")
        } else if refused {
            "refusal"
        } else if self.output.slots.values().any(|slot| {
            matches!(
                slot.part.as_ref().map(|p| &p.content),
                Some(Content::ToolCall(_))
            )
        }) {
            "tool_calls"
        } else {
            "completed"
        };
        self.output.finish(raw, events);
        if incomplete {
            self.output.data.continuation.stop_details = details;
        }
        self.output.terminal(
            if incomplete {
                TerminalKind::Incomplete
            } else {
                TerminalKind::Finished
            },
            kind,
        );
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
        if self.output.data.continuation.turn_state.is_none() {
            self.output.data.continuation.turn_state = frame.turn_state();
        }
        let kind = frame.kind.as_deref().or(name).unwrap_or_default();
        self.output.event(kind, frame.request_id.as_deref());
        let n = self.item_index(&frame, kind);
        let i = index(n, frame.content_index.unwrap_or(0));
        match kind {
            "response.created" | "response.in_progress" => {
                self.output.data.continuation.response_id = frame.response.id.map(Cow::into_owned);
            }
            "response.output_item.added" | "response.output_item.done" => {
                self.item(n, &frame.item, kind.ends_with(".done"), &mut events);
                if kind.ends_with(".added") && events.is_empty() {
                    events.push(StreamEvent::Progress);
                }
            }
            "response.output_text.delta" => {
                self.message_text(i, &frame.delta, false, &mut events);
            }
            "response.output_text.done" => self.message_text(i, &frame.text, true, &mut events),
            "response.reasoning_summary_part.added"
            | "response.reasoning_summary_part.done"
            | "response.reasoning_summary_text.delta"
            | "response.reasoning_summary_text.done"
            | "response.reasoning_summary.delta"
            | "response.reasoning_summary.done" => self.summary(n, &frame, kind, &mut events),
            "response.reasoning_text.delta" | "response.reasoning.delta" => {
                self.output
                    .text(index(n, 0), &frame.delta, true, &mut events);
            }
            "response.reasoning_text.done" | "response.reasoning.done" => {
                self.output
                    .fill_text(index(n, 0), &frame.text, true, &mut events);
            }
            "response.function_call_arguments.delta" => {
                self.output
                    .tool(index(n, 0), "", "", &frame.delta, &mut events);
            }
            "response.function_call_arguments.done" => {
                // The complete item supplies the definitive ID, name and arguments.
                let slot = self.output.slots.get_mut(&index(n, 0));
                if let Some(tool) = slot.and_then(|slot| slot.tool.as_mut())
                    && let Some(args) = frame.arguments
                {
                    tool.arguments = args.into_owned();
                }
            }
            "response.refusal.delta" | "response.refusal.done" => {
                if let Some(text) = frame.refusal {
                    let reason = Some(text);
                    self.output.data.continuation.stop_details =
                        Some(json!(StopDetails { reason }));
                }
            }
            "response.completed" | "response.done" | "response.incomplete" | "response.failed" => {
                self.terminal_response(kind, frame.response, &mut events);
            }
            "codex.rate_limits" => {
                self.output.data.continuation.rate_limits = serde_json::from_str(data).ok();
            }
            "error" => {
                // Some hosts put the fields of the error in the event itself.
                let fault = match frame.error {
                    Some(fault) => fault,
                    None => Fault {
                        kind: Some(kind.into()),
                        ..read(data).map_err(|_| Error::InvalidJson)?
                    },
                };
                self.output.failure(&fault, kind, &mut events);
            }
            "" => {
                // A reply without a stream is this one frame.
                let reply: Reply<'_> = read(data).map_err(|_| Error::InvalidJson)?;
                if reply.output.as_ref().is_some_and(Value::is_array) {
                    self.terminal_response("response.completed", reply, &mut events);
                }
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
}

#[cfg(test)]
mod phase_tests {
    use super::Phase;

    #[test]
    fn the_wire_phase_stays_the_same() {
        assert_eq!(serde_json::json!(Phase::Commentary), "commentary");
    }
}
