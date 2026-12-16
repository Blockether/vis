//! Gemini generateContent and its streaming form.
use super::*;

pub(crate) fn request_body(
    request: &CanonicalRequest,
    facts: &ProviderFacts,
    cloud_code: bool,
) -> Value {
    let messages = replay(request, facts, Style::Gemini);
    let names: BTreeMap<_, _> = messages
        .iter()
        .flat_map(|m| &m.parts)
        .filter_map(|p| {
            if let Content::ToolCall(c) = &p.content {
                Some((c.id.as_str(), c.name.as_str()))
            } else {
                None
            }
        })
        .collect();
    let mut system = Vec::new();
    let mut contents = Vec::new();
    for message in &messages {
        let mut parts = Vec::new();
        let mut signature = None;
        let assistant = message.role == Role::Assistant;
        for p in &message.parts {
            if message.role == Role::System {
                if let Content::Text { text } = &p.content
                    && !text.trim().is_empty()
                {
                    system.push(text.as_str());
                }
                continue;
            }
            let mut item = match &p.content {
                Content::Text { text } if !text.trim().is_empty() => json!({"text":text}),
                Content::Text { .. } => continue,
                Content::Image { .. } if cloud_code => continue,
                Content::Image { url, .. } => match url
                    .strip_prefix("data:")
                    .and_then(|u| u.split_once(";base64,"))
                {
                    Some((mime, data)) => json!({"inlineData":{"mimeType":mime,"data":data}}),
                    None => json!({"fileData":{"fileUri":url}}),
                },
                Content::Video { media_type, data }
                | Content::Audio { media_type, data }
                | Content::Document {
                    media_type, data, ..
                } if accepts_input(crate::presets::ApiStyle::Gemini, message.role, &p.content) => {
                    json!({"inlineData":{"mimeType":media_type,"data":data}})
                }
                Content::Audio { .. } | Content::Video { .. } | Content::Document { .. } => {
                    continue;
                }
                Content::Thinking {
                    text,
                    signature: Some(sig),
                    redacted: false,
                } if assistant && !sig.trim().is_empty() => {
                    if text.trim().is_empty() {
                        signature = Some(sig.as_str());
                    } else {
                        parts.push(json!({"text":text,"thought":true,"thoughtSignature":sig}));
                    }
                    continue;
                }
                Content::Thinking { .. } => continue,
                Content::ToolCall(c) => {
                    json!({"functionCall":{"name":c.name,"id":c.id,"args":c.input}})
                }
                Content::ToolResult { id, text, is_error } => {
                    let result = if *is_error {
                        json!({"error":text})
                    } else {
                        json!({"output":text})
                    };
                    json!({"functionResponse":{"id":id,"name":names.get(id.as_str()).copied().unwrap_or(id),"response":result}})
                }
            };
            optional(&mut item, "thoughtSignature", signature.take());
            parts.push(item);
        }
        if let Some(sig) = signature {
            parts.push(json!({"text":"","thoughtSignature":sig}));
        }
        if assistant
            && let Some(call) = parts.iter_mut().find(|p| p["functionCall"].is_object())
            && call.get("thoughtSignature").is_none()
        {
            call["thoughtSignature"] = json!("skip_thought_signature_validator");
        }
        if !parts.is_empty() {
            contents.push(json!({"role":if assistant {"model"} else {"user"},"parts":parts}));
        }
    }
    let mut body = json!({"contents":contents});
    if !system.is_empty() {
        body["systemInstruction"] = json!({"parts":[{"text":system.join("\n\n")}]});
    }
    let mut config = facts
        .extra_body
        .get("generationConfig")
        .filter(|v| v.is_object())
        .cloned()
        .unwrap_or_else(|| json!({}));
    optional(
        &mut config,
        "maxOutputTokens",
        facts
            .extra_body
            .get("max_output_tokens")
            .or_else(|| facts.extra_body.get("max_tokens"))
            .and_then(Value::as_u64)
            .or(request.max_tokens),
    );
    for key in ["temperature", "thinkingConfig"] {
        optional(&mut config, key, facts.extra_body.get(key).cloned());
    }
    if !obj(&mut config).is_empty() {
        body["generationConfig"] = config;
    }
    if !request.tools.is_empty() {
        let defs: Vec<_> = request
            .tools
            .iter()
            .map(|tool| {
                let mut schema = if tool.schema.is_null() {
                    json!({"type":"object","properties":{}})
                } else {
                    tool.schema.clone()
                };
                strip_tool_fields(&mut schema, false);
                let mut def = json!({"name":tool.name,"parameters":schema});
                optional(&mut def, "description", tool.description.clone());
                def
            })
            .collect();
        body["tools"] = json!([{"functionDeclarations":defs}]);
        body["toolConfig"] = json!({"functionCallingConfig":match &request.tool_choice {
            ToolChoice::Auto => json!({"mode":"AUTO"}), ToolChoice::None => json!({"mode":"NONE"}),
            ToolChoice::Required => json!({"mode":"ANY"}), ToolChoice::Named(name) => json!({"mode":"ANY","allowedFunctionNames":[name]}),
        }});
    }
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
        request_body(request, facts, false),
        request.stream,
        Headers::new(),
    )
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
    fn feed(&mut self, event: Event) -> Vec<StreamEvent> {
        if self.output.ended() {
            return Vec::new();
        }
        let Event::Json { data, .. } = event else {
            return self.final_events();
        };
        let data = data
            .get("response")
            .filter(|v| v.is_object())
            .unwrap_or(&data);
        let mut events = Vec::new();
        if data["error"].is_object() {
            self.output.failure(&data["error"], "error", &mut events);
            return events;
        }
        if let Some(id) = data["responseId"].as_str() {
            self.output.data.continuation.response_id = Some(id.into());
        }
        if let Some(model) = data["modelVersion"].as_str()
            && let Some(route) = &mut self.output.data.route
        {
            route.model = model.into();
        }
        if let Some(candidate) =
            array(data, "candidates").find(|v| v["index"].as_u64().unwrap_or(0) == 0)
        {
            for part in array(&candidate["content"], "parts") {
                let part_index = self.part_index;
                self.part_index += 1;
                let sign = part["thoughtSignature"]
                    .as_str()
                    .filter(|s| !s.trim().is_empty());
                let thought = part["thought"] == true;
                if !thought && let Some(sig) = sign {
                    let i = self.take_index();
                    self.output.signature(i, sig, false, false);
                }
                let i = self.take_index();
                if thought {
                    self.output.text(i, str_at(part, "text"), true, &mut events);
                    if let Some(sig) = sign {
                        self.output.signature(i, sig, false, false);
                    }
                } else if let Some(call) = part.get("functionCall") {
                    let name = str_at(call, "name");
                    let id = call["id"]
                        .as_str()
                        .filter(|s| !s.is_empty())
                        .map_or_else(|| format!("gemini-{name}-{part_index}"), str::to_owned);
                    let args = call.get("args").map_or_else(
                        || "{}".into(),
                        |v| v.as_str().map_or_else(|| v.to_string(), str::to_owned),
                    );
                    self.output.tool(i, &id, name, &args, &mut events);
                    self.pending_calls.insert(i, args);
                } else if let Some(image) = part.get("inlineData") {
                    let media = str_at(image, "mimeType");
                    if media.starts_with("image/") {
                        self.output.image(media, str_at(image, "data"), &mut events);
                    }
                } else {
                    self.output
                        .text(i, str_at(part, "text"), false, &mut events);
                }
            }
            if let Some(finish) = candidate["finishReason"]
                .as_str()
                .filter(|s| *s != "FINISH_REASON_UNSPECIFIED")
            {
                self.pending_finish = Some(finish.into());
                self.output.data.continuation.stop_details = candidate
                    .get("safetyRatings")
                    .cloned()
                    .or_else(|| candidate.get("finishMessage").cloned());
            } else if self.json_response && candidate["content"].is_object() {
                self.pending_finish = Some("STOP".into());
            }
        } else if data["promptFeedback"]["blockReason"].is_string() {
            self.pending_finish = Some("SAFETY".into());
            self.output.data.continuation.stop_details = Some(data["promptFeedback"].clone());
        }
        let usage = &data["usageMetadata"];
        if usage.is_object() {
            let n = |k| usage[k].as_u64().unwrap_or_default();
            let reasoning = n("thoughtsTokenCount");
            self.output.usage(
                Usage {
                    input: n("promptTokenCount"),
                    cache_read: n("cachedContentTokenCount"),
                    output: n("candidatesTokenCount").saturating_add(reasoning),
                    reasoning,
                    ..Usage::default()
                },
                &mut events,
            );
        }
        events
    }
}
