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
fn cache(v: &mut Value) {
    v["prompt_cache_breakpoint"] = json!({"mode":"explicit"});
}
fn reasoning_item(text: &str, signature: Option<String>, stateless: bool) -> Option<Value> {
    let mut item = signature
        .and_then(|s| serde_json::from_str::<Value>(&s).ok())
        .filter(|v| v["type"] == "reasoning")
        .or_else(|| {
            (!text.trim().is_empty()).then(
                || json!({"type":"reasoning","summary":[{"type":"summary_text","text":text}]}),
            )
        })?;
    if let Some(id) = item["id"].as_str() {
        if !id.starts_with("rs_") {
            return None;
        }
        item["id"] = json!(normal_id(id));
    }
    if stateless {
        obj(&mut item).remove("id");
        obj(&mut item).remove("encrypted_content");
        if !["summary", "content"].iter().any(|k| {
            item.get(*k)
                .and_then(Value::as_array)
                .is_some_and(|a| !a.is_empty())
        }) {
            return None;
        }
    }
    Some(item)
}

pub fn build_request(request: &CanonicalRequest, facts: &ProviderFacts) -> HttpRequest {
    let (mut http, body) = request_parts(request, facts, None);
    http.body = body.to_string().into_bytes();
    http
}

fn request_parts(
    request: &CanonicalRequest,
    facts: &ProviderFacts,
    tail: Option<Vec<Message>>,
) -> (HttpRequest, Value) {
    let path = facts.responses_path.as_deref().unwrap_or("/responses");
    let codex = facts.codex
        || facts.provider == "openai-codex"
        || facts.base_url.contains("chatgpt.com/backend-api")
        || path.contains("/codex/responses");
    let model_version = version(&request.model);
    let explicit = !codex && !facts.disable_explicit_cache && model_version >= (5, 6);
    let mut messages = tail.unwrap_or_else(|| replay(request, facts, Style::Responses));
    if explicit
        && let Some(message) = messages
            .iter_mut()
            .rev()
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
            let mut part = match p.content {
                Content::Text { text } => {
                    json!({"type":if role == Role::Assistant {"output_text"} else {"input_text"},"text":text})
                }
                Content::Image { url, detail } => {
                    let mut image = json!({"type":"input_image","image_url":url});
                    optional(&mut image, "detail", detail);
                    image
                }
                Content::Audio {
                    ref media_type,
                    ref data,
                } if accepts_provider_input(
                    crate::presets::ApiStyle::Responses,
                    if codex { "openai-codex" } else { "" },
                    role,
                    &p.content,
                ) =>
                {
                    json!({"type":"input_audio","audio_url":format!("data:{media_type};base64,{data}")})
                }
                Content::Document {
                    ref name,
                    ref media_type,
                    ref data,
                } if accepts_input(crate::presets::ApiStyle::Responses, role, &p.content) => {
                    json!({"type":"input_file","filename":name,"file_data":format!("data:{media_type};base64,{data}")})
                }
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
                    let (id, item) = call
                        .id
                        .split_once('|')
                        .map_or((call.id.as_str(), None), |(a, b)| (a, Some(b)));
                    let mut value = json!({"type":"function_call","call_id":id,"name":call.name,"arguments":call.input.to_string()});
                    if !facts.stateless_items {
                        optional(&mut value, "id", item);
                    }
                    calls.push(value);
                    continue;
                }
                Content::ToolResult { id, text, .. } => {
                    let id = id.split_once('|').map_or(id.as_str(), |(a, _)| a);
                    let output = if marked {
                        let mut p = json!({"type":"input_text","text":text});
                        cache(&mut p);
                        json!([p])
                    } else {
                        json!(text)
                    };
                    outputs
                        .push(json!({"type":"function_call_output","call_id":id,"output":output}));
                    continue;
                }
            };
            if marked {
                cache(&mut part);
            }
            content.push(part);
        }
        if !content.is_empty() {
            let mut item = json!({"type":"message","role":role.as_str(),"content":content});
            if role == Role::Assistant
                && !calls.is_empty()
                && (codex || facts.provider == "openai")
                && model_version >= (5, 3)
            {
                item["phase"] = json!("commentary");
            }
            input.push(item);
        }
        input.extend(calls);
        input.extend(outputs);
    }
    let mut body = json!({"model":request.model});
    body["input"] = Value::Array(input);
    optional(
        &mut body,
        "instructions",
        instructions.filter(|s| !s.trim().is_empty()),
    );
    let stream = codex || stream_requested(request, facts);
    if stream {
        body["stream"] = json!(true);
    }
    if codex {
        body["store"] = json!(false);
        body["include"] = json!(["reasoning.encrypted_content"]);
        body["reasoning"] = json!({"summary":"auto"});
        body["text"] = json!({"verbosity":"low"});
    }
    optional(&mut body, "prompt_cache_key", cache_key::cache_key(request));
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
    if !codex {
        optional(
            &mut body,
            "max_output_tokens",
            facts
                .extra_body
                .get("max_output_tokens")
                .or_else(|| facts.extra_body.get("max_tokens"))
                .and_then(Value::as_u64)
                .or(request.max_tokens),
        );
    }
    if let Some(effort) = facts
        .extra_body
        .get("reasoning_effort")
        .and_then(Value::as_str)
        .or(request.reasoning_effort.as_deref())
    {
        if !body["reasoning"].is_object() {
            body["reasoning"] = json!({});
        }
        body["reasoning"]["effort"] = json!(effort);
    }
    let verbosity = facts
        .extra_body
        .get("verbosity")
        .and_then(Value::as_str)
        .or_else(|| body["text"]["verbosity"].as_str())
        .map(str::to_ascii_lowercase)
        .filter(|v| matches!(v.as_str(), "low" | "medium" | "high"));
    let format = body["text"]["format"]
        .as_object()
        .map(|_| body["text"]["format"].clone())
        .or_else(|| {
            let format = facts.extra_body.get("response_format")?;
            match str_at(format, "type") {
                "json_schema" => {
                    let mut value = format["json_schema"].as_object()?.clone();
                    value.insert("type".into(), json!("json_schema"));
                    Some(Value::Object(value))
                }
                "json_object" | "text" => Some(format.clone()),
                _ => None,
            }
        });
    if verbosity.is_some() || format.is_some() {
        if !body["text"].is_object() {
            body["text"] = json!({});
        }
        optional(&mut body["text"], "verbosity", verbosity);
        optional(&mut body["text"], "format", format);
    }
    if codex {
        body["stream"] = json!(true);
    }
    tools(
        request,
        &mut body,
        Style::Responses,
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
        for message in new {
            if message.role != Role::User {
                return None;
            }
            for part in &message.parts {
                if let Content::ToolResult { id, .. } = &part.content
                    && !pending.remove(id.as_str())
                {
                    return None;
                }
                if matches!(part.content, Content::ToolCall(_)) {
                    return None;
                }
            }
        }
        if !pending.is_empty() {
            return None;
        }
        let mut messages = replay_slice(tail, &request.model, facts, Style::Responses);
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
        (http, body): (HttpRequest, Value),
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
        let Value::Object(mut stable) = body else {
            return None;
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
        let mut input = self.input.as_slice();
        body.insert("type".into(), json!("response.create"));
        body.insert("stream".into(), json!(true));
        if let Some((cursor, start)) = continuation
            && !warmup
            && cursor.scope == self.scope
            && cursor.stable == self.stable
            && let Some(suffix) = self.input.get(start..)
        {
            input = suffix;
            body.insert("previous_response_id".into(), json!(cursor.response_id));
        }
        body.insert("input".into(), json!(input));
        if let Some(turn_state) = turn_state {
            let metadata = body.entry("client_metadata").or_insert_with(|| json!({}));
            if !metadata.is_object() {
                *metadata = json!({});
            }
            metadata[TURN_STATE] = json!(turn_state);
        }
        if warmup {
            body.insert("generate".into(), json!(false));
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
pub fn socket_event(frame: &[u8]) -> Result<Event, crate::ports::PortError> {
    if frame.len() > crate::sse::MAX_EVENT_BYTES {
        return Err(crate::ports::PortError::LimitExceeded);
    }
    let data: Value =
        serde_json::from_slice(frame).map_err(|_| crate::ports::PortError::Transport)?;
    if !data.is_object() {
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

fn turn_state(data: &Value) -> Option<String> {
    fn scalar(value: &Value) -> Option<String> {
        let value = value
            .as_array()
            .and_then(|values| values.first())
            .unwrap_or(value);
        match value {
            Value::Null | Value::Array(_) | Value::Object(_) => None,
            Value::String(s) => (!s.is_empty()).then(|| s.clone()),
            other => Some(other.to_string()),
        }
    }
    [&data["headers"], &data["response"]["headers"]]
        .into_iter()
        .flat_map(|headers| headers.as_object().into_iter().flatten())
        .find_map(|(key, value)| {
            key.eq_ignore_ascii_case(TURN_STATE)
                .then(|| scalar(value))
                .flatten()
        })
        .or_else(|| scalar(&data["turn_state"]))
        .or_else(|| scalar(&data["turn-state"]))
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

    fn item_index(&mut self, data: &Value, kind: &str) -> u64 {
        if let Some(n) = data["output_index"]
            .as_u64()
            .or_else(|| self.item_ids.get(str_at(data, "item_id")).copied())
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

    fn summary(&mut self, n: u64, data: &Value, kind: &str, events: &mut Vec<StreamEvent>) {
        let i = index(n, 0);
        let added = kind == "response.reasoning_summary_part.added";
        let previous = self.summary.get(&n);
        let number = data["summary_index"]
            .as_u64()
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
            str_at(data, "delta")
        } else {
            let full = data["part"]["text"]
                .as_str()
                .unwrap_or_else(|| str_at(data, "text"));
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

    fn item(&mut self, n: u64, item: &Value, complete: bool, events: &mut Vec<StreamEvent>) {
        let i = index(n, 0);
        let id = str_at(item, "id");
        if !id.is_empty() {
            self.item_ids.insert(id.into(), n);
        }
        match str_at(item, "type") {
            "reasoning" => {
                if complete {
                    let summary: Vec<_> = array(item, "summary")
                        .map(|v| str_at(v, "text"))
                        .filter(|s| !s.is_empty())
                        .collect();
                    let text = if summary.is_empty() {
                        array(item, "content")
                            .map(|v| str_at(v, "text"))
                            .collect::<Vec<_>>()
                            .join("\n")
                    } else {
                        let separate = self
                            .summary
                            .get(&n)
                            .map_or_else(|| self.has_prior_thinking(i), |part| part.separate_item);
                        let text = summary.join("\n\n");
                        if separate {
                            format!("\n\n{text}")
                        } else {
                            text
                        }
                    };
                    self.output.fill_text(i, &text, true, events);
                    self.output.signature(i, &item.to_string(), false, false);
                }
            }
            "message" => {
                if item["phase"] == "commentary" {
                    self.commentary.insert(i);
                }
                if complete {
                    for (n, part) in array(item, "content").enumerate() {
                        let i = index(i >> 32, n as u64);
                        if part["type"] == "refusal" {
                            self.output.data.continuation.stop_details = Some(part.clone());
                        } else {
                            self.message_text(i, str_at(part, "text"), true, events);
                        }
                    }
                }
            }
            "image_generation_call" if complete => {
                self.output.image("", str_at(item, "result"), events);
            }
            "function_call" => {
                let call = str_at(item, "call_id");
                let id = if id.is_empty() {
                    call.into()
                } else if call.is_empty() {
                    id.into()
                } else {
                    format!("{call}|{id}")
                };
                let args = str_at(item, "arguments");
                let had_tool = self.output.slots.get(&i).is_some_and(|s| s.tool.is_some());
                self.output.tool(
                    i,
                    &id,
                    str_at(item, "name"),
                    if had_tool { "" } else { args },
                    events,
                );
                if complete {
                    self.output.complete_tool(i, Some(args), events);
                }
            }
            _ => {}
        }
    }

    fn terminal_response(&mut self, kind: &str, response: &Value, events: &mut Vec<StreamEvent>) {
        self.output.data.continuation.response_id = response["id"]
            .as_str()
            .map(str::to_owned)
            .or_else(|| self.output.data.continuation.response_id.take());
        self.output.served_model(response);
        if kind == "response.failed" || response["status"] == "failed" {
            self.output.failure(&response["error"], kind, events);
            return;
        }
        for (i, item) in array(response, "output").enumerate() {
            if item["type"] != "function_call"
                || (kind != "response.incomplete" && response["status"] != "incomplete")
            {
                let n = self
                    .item_ids
                    .get(str_at(item, "id"))
                    .copied()
                    .or_else(|| self.inferred.remove(str_at(item, "type")))
                    .unwrap_or(i as u64);
                self.item(n, item, true, events);
            }
        }
        if response["usage"].is_object() {
            self.output.usage(openai_usage(&response["usage"]), events);
        }
        let incomplete = kind == "response.incomplete" || response["status"] == "incomplete";
        if incomplete {
            self.output.data.continuation.stop_details =
                response.get("incomplete_details").cloned();
        }
        let refused = array(response, "output")
            .any(|item| array(item, "content").any(|p| p["type"] == "refusal"));
        let raw = if incomplete {
            response
                .pointer("/incomplete_details/reason")
                .and_then(Value::as_str)
                .unwrap_or("incomplete")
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
    fn feed(&mut self, event: Event) -> Vec<StreamEvent> {
        let mut events = Vec::new();
        if self.output.ended() {
            return events;
        }
        let Event::Json { data, .. } = event else {
            return events;
        };
        if self.output.data.continuation.turn_state.is_none() {
            self.output.data.continuation.turn_state = turn_state(&data);
        }
        let kind = self.output.event(&data);
        let n = self.item_index(&data, &kind);
        let i = index(n, data["content_index"].as_u64().unwrap_or(0));
        match kind.as_str() {
            "response.created" | "response.in_progress" => {
                self.output.data.continuation.response_id =
                    data["response"]["id"].as_str().map(str::to_owned);
            }
            "response.output_item.added" | "response.output_item.done" => {
                self.item(n, &data["item"], kind.ends_with(".done"), &mut events);
                if kind.ends_with(".added") && events.is_empty() {
                    events.push(StreamEvent::Progress);
                }
            }
            "response.output_text.delta" => {
                self.message_text(i, str_at(&data, "delta"), false, &mut events);
            }
            "response.output_text.done" => {
                self.message_text(i, str_at(&data, "text"), true, &mut events);
            }
            "response.reasoning_summary_part.added"
            | "response.reasoning_summary_part.done"
            | "response.reasoning_summary_text.delta"
            | "response.reasoning_summary_text.done"
            | "response.reasoning_summary.delta"
            | "response.reasoning_summary.done" => self.summary(n, &data, &kind, &mut events),
            "response.reasoning_text.delta" | "response.reasoning.delta" => {
                self.output
                    .text(index(n, 0), str_at(&data, "delta"), true, &mut events)
            }
            "response.reasoning_text.done" | "response.reasoning.done" => {
                self.output
                    .fill_text(index(n, 0), str_at(&data, "text"), true, &mut events)
            }
            "response.function_call_arguments.delta" => {
                self.output
                    .tool(index(n, 0), "", "", str_at(&data, "delta"), &mut events)
            }
            "response.function_call_arguments.done" => {
                // The complete item supplies the definitive ID, name and arguments.
                let i = index(n, 0);
                if let Some(tool) = self.output.slots.get_mut(&i).and_then(|s| s.tool.as_mut())
                    && let Some(args) = data["arguments"].as_str()
                {
                    tool.arguments = args.into();
                }
            }
            "response.refusal.delta" | "response.refusal.done" => {
                if let Some(text) = data["refusal"].as_str() {
                    self.output.data.continuation.stop_details = Some(json!({"reason":text}));
                }
            }
            "response.completed" | "response.done" | "response.incomplete" | "response.failed" => {
                self.terminal_response(&kind, &data["response"], &mut events)
            }
            "codex.rate_limits" => {
                self.output.data.continuation.rate_limits = Some(data);
            }
            "error" => self.output.failure(
                if data["error"].is_object() {
                    &data["error"]
                } else {
                    &data
                },
                &kind,
                &mut events,
            ),
            "" if data["output"].is_array() => {
                self.terminal_response("response.completed", &data, &mut events)
            }
            _ => {}
        }
        events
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
