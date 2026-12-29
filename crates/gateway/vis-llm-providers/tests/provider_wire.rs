use serde_json::Value;
use std::collections::BTreeMap;
use vis_llm_providers::{
    canonical::{CanonicalRequest, Content, FinishReason, Message, Role, StreamEvent},
    codec::{ProviderFacts, StreamCodec, chat, cloud_code, gemini, messages, responses},
    ports::{Header, Method},
    presets::{ApiStyle, preset},
    sse::{Event, Reader},
};

fn feed(codec: &mut impl StreamCodec, data: &Value) {
    let data = &data.to_string();
    codec.feed(Event::Json { name: None, data }).unwrap();
}

/// The numbers follow Pi (`clampMaxTokensToContext`): the maximum of the model, less only when
/// the input leaves less room in the window.
#[test]
fn a_request_asks_for_the_models_whole_output() {
    use vis_llm_providers::catalog::Model;

    let model = |context, output_limit| Model {
        context,
        output_limit,
        ..Model::default()
    };
    let large = model(Some(200_000), Some(64_000));
    for (input, limit) in [
        (10_000, 64_000),
        (110_000, 64_000),
        // 200k - 130k - 15% of the input.
        (130_000, 50_500),
        (150_000, 32_768),
        (180_000, 15_904),
        (199_000, 1),
    ] {
        assert_eq!(large.output_tokens(ApiStyle::Chat, input), Some(limit));
    }
    let local = model(Some(32_768), Some(32_768));
    assert_eq!(local.output_tokens(ApiStyle::Chat, 4_000), Some(24_672));
    // An unknown maximum sends no limit. Messages needs one.
    let unknown = model(Some(32_768), None);
    assert_eq!(unknown.output_tokens(ApiStyle::Chat, 4_000), None);
    assert_eq!(
        unknown.output_tokens(ApiStyle::Messages, 4_000),
        Some(24_672)
    );
    let bare = Model::from_name("unknown");
    assert_eq!(bare.output_tokens(ApiStyle::Responses, 4_000), None);
    assert_eq!(bare.output_tokens(ApiStyle::Messages, 4_000), Some(32_000));
}

#[test]
fn the_compaction_reserve_does_not_grow_with_the_output_limit() {
    use vis_llm_providers::catalog::Model;

    let input = |context, output_limit| {
        let model = Model {
            context,
            output_limit,
            ..Model::default()
        };
        model.input_budget(model.compaction_reserve())
    };
    assert_eq!(input(Some(200_000), Some(64_000)), 183_616);
    assert_eq!(input(Some(200_000), None), 183_616);
    assert_eq!(input(Some(200_000), Some(4_096)), 195_904);
    assert_eq!(input(Some(32_768), Some(32_768)), 24_576);
    assert_eq!(input(None, None), 111_616);

    let mut model = Model {
        context: Some(20_000),
        input_limit: Some(12_000),
        output_limit: Some(2_000),
        ..Model::default()
    };
    assert_eq!(model.input_budget(2_000), 12_000);
    assert_eq!(model.input_budget(10_000), 10_000);
    assert_eq!(model.input_budget(30_000), 0);
    model.context = None;
    assert_eq!(model.input_budget(2_000), 12_000);
}

#[test]
fn messages_direct_call_caches_the_last_system_block() {
    use serde_json::json;

    let mut input = CanonicalRequest {
        messages: vec![
            Message::new(
                Role::System,
                vec![
                    Content::Text {
                        text: "first".into(),
                    }
                    .into(),
                ],
            ),
            Message::new(
                Role::System,
                vec![
                    Content::Text {
                        text: "last".into(),
                    }
                    .into(),
                ],
            ),
            Message::new(Role::User, vec![Content::Text { text: "hi".into() }.into()]),
        ],
        ..Default::default()
    };
    let body = |input: &CanonicalRequest| -> Value {
        serde_json::from_slice(&messages::build_request(input, &ProviderFacts::default()).body)
            .unwrap()
    };
    assert_eq!(
        body(&input)["system"],
        json!([
            {"type":"text","text":"first"},
            {"type":"text","text":"last","cache_control":{"type":"ephemeral"}}
        ])
    );
    input.cache_key = Some("session".into());
    assert_eq!(body(&input)["system"], "first\nlast");
}

fn text(value: &Value) -> &str {
    value.as_str().unwrap()
}

#[test]
fn fleet_requests_match_the_recorded_requests() {
    for row in include_str!("../../../../tests/providers/requests.jsonl").lines() {
        let row: Value = serde_json::from_str(row).unwrap();
        let id = text(&row["provider"]);
        let style = match text(&row["style"]) {
            "chat" => ApiStyle::Chat,
            "messages" => ApiStyle::Messages,
            "responses" => ApiStyle::Responses,
            "cloud" => ApiStyle::CloudCode,
            _ => unreachable!(),
        };
        let key = match id {
            "anthropic-coding-plan" => Some("sk-ant-oat01-test"),
            "ollama" | "lmstudio" => None,
            _ => Some("sk-test"),
        };
        let codex = id == "openai-codex";
        let mut facts = preset(id)
            .unwrap()
            .facts(None, style, key, codex.then_some("acct_123"));
        if codex {
            facts.extra_body.insert("verbosity".into(), "high".into());
        }
        let input = CanonicalRequest {
            model: text(&row["model"]).into(),
            messages: vec![Message::new(
                Role::User,
                vec![Content::Text { text: "hi".into() }.into()],
            )],
            stream: id != "github-copilot",
            reasoning_effort: codex.then(|| "medium".into()),
            ..Default::default()
        };
        let mut http = match style {
            ApiStyle::Chat => chat::build_request(&input, &facts),
            ApiStyle::Messages => messages::build_request(&input, &facts),
            ApiStyle::Responses => responses::build_request(&input, &facts),
            ApiStyle::CloudCode => {
                cloud_code::build_request(&input, &facts, "fixture-project", "test-id")
            }
            ApiStyle::Gemini => unreachable!(),
        };
        let label = format!("{id} {style:?}");
        assert_eq!(http.method, Method::Post, "{label}");
        assert_eq!(http.url, text(&row["url"]), "{label}");
        // The native host requests identity transfer encoding for its SSE reader.
        if let Some(encoding) = http.headers.remove(Header::AcceptEncoding) {
            assert_eq!(encoding, "identity", "{label}");
        }
        assert_eq!(
            serde_json::to_value(http.headers.iter().collect::<BTreeMap<_, _>>()).unwrap(),
            row["headers"],
            "{label}"
        );
        assert_eq!(
            serde_json::from_slice::<Value>(&http.body).unwrap(),
            row["body"],
            "{label}"
        );
    }
}

#[test]
fn responses_progress_is_not_duplicate_output() {
    let input = CanonicalRequest {
        model: "test-model".into(),
        stream: true,
        ..Default::default()
    };
    let wire = include_bytes!("../../../../tests/providers/responses-progress.sse");
    let mut baseline = None;
    for chunk in [1, 13, wire.len()] {
        let mut reader = Reader::default();
        let mut codec = responses::Stream::new(&input, &ProviderFacts::default());
        let mut events = Vec::new();
        for bytes in wire.chunks(chunk) {
            reader
                .feed(bytes, |event| {
                    events.extend(codec.feed(event)?);
                    Ok(())
                })
                .unwrap();
        }
        events.extend(codec.eof());
        let result = codec.response();
        let emitted = events
            .iter()
            .filter_map(|event| match event {
                StreamEvent::TextDelta { text, .. } => Some(text.as_str()),
                _ => None,
            })
            .collect::<String>();
        assert_eq!(emitted, "ok");
        assert!(
            events
                .iter()
                .any(|e| matches!(e, StreamEvent::ThinkingDelta { text, .. } if text == "plan"))
        );
        assert_eq!(result.finish, Some(FinishReason::Stop));
        let usage = result.usage.unwrap();
        assert_eq!((usage.input, usage.output), (10, 2));
        if let Some(first) = &baseline {
            assert_eq!(first, &events);
        } else {
            baseline = Some(events);
        }
    }
}

#[test]
fn anthropic_fallback_keeps_the_text_and_reports_the_serving_model() {
    use serde_json::json;

    let requested = "claude-opus-5-5";
    let served = "claude-sonnet-5-5";
    assert!(messages::supports_server_fallback("anthropic", requested));
    assert!(messages::supports_server_fallback(
        "anthropic-coding-plan",
        "CLAUDE-FABLE-5-2"
    ));
    assert!(!messages::supports_server_fallback(
        "anthropic",
        "claude-haiku-5-5"
    ));
    assert!(!messages::supports_server_fallback("zai", requested));

    let input = CanonicalRequest {
        model: requested.into(),
        ..Default::default()
    };
    let mut facts = preset("anthropic")
        .unwrap()
        .facts(None, ApiStyle::Messages, None, None);
    facts
        .extra_body
        .insert("fallbacks".into(), json!("default"));
    let wire = messages::build_request(&input, &facts);
    assert_eq!(
        wire.headers.get(Header::AnthropicBeta).unwrap(),
        "server-side-fallback-2026-07-01"
    );
    assert_eq!(
        serde_json::from_slice::<Value>(&wire.body).unwrap()["fallbacks"],
        "default"
    );

    for sticky in [false, true] {
        let mut codec = messages::Stream::new(&input, &facts);
        let prose = json!({"type":"text","text":"The completed answer."});
        let message = json!({
            "type":"message", "model":requested, "stop_reason":"end_turn",
            "content":if sticky { vec![prose.clone()] } else {
                vec![prose.clone(), json!({"type":"fallback","from":{"model":requested},"to":{"model":served},"trigger":{"category":"test-policy"}})]
            },
            "usage":if sticky { json!({"iterations":[{"type":"fallback_message","model":served}]}) }
                else { json!({"input_tokens":412, "output_tokens":264,"iterations":[
                    {"type":"message","model":requested,"input_tokens":535,"output_tokens":7},
                    {"type":"fallback_message","model":served,"input_tokens":412,"output_tokens":264}
                ]}) },
        });
        feed(&mut codec, &message);
        let response = codec.response();
        assert_eq!(response.route.unwrap().model, served);
        let fallback = response.continuation.model_fallback.unwrap();
        if sticky {
            assert!(fallback.declined.is_empty());
        } else {
            assert_eq!(fallback.declined.len(), 1);
            let (model, usage) = &fallback.declined[0];
            assert_eq!(model, requested);
            assert_eq!((usage.input, usage.output, usage.unbilled), (535, 7, false));
            assert_eq!(response.usage.unwrap().input, 412);
        }
        assert_eq!(
            (fallback.from.as_str(), fallback.to.as_str()),
            (requested, served)
        );
        assert_eq!(
            fallback.category.as_deref(),
            (!sticky).then_some("test-policy")
        );
        assert_eq!(response.parts.len(), 1);
        assert!(
            matches!(&response.parts[0].content, Content::Text { text } if text == "The completed answer.")
        );
    }
}

#[test]
fn anthropic_fallback_discards_the_first_models_tools_and_thinking() {
    use serde_json::json;

    let mut codec = messages::Stream::new(&CanonicalRequest::default(), &ProviderFacts::default());
    let blocks = [
        json!({"type":"text","text":"Keep this."}),
        json!({"type":"thinking","thinking":"Discard this.","signature":"first-sig"}),
        json!({"type":"tool_use","id":"old","name":"py3","input":{"code":"old"}}),
        json!({"type":"fallback","to":{"model":"claude-sonnet-5-5"}}),
        json!({"type":"tool_use","id":"new","name":"py3","input":{"code":"new"}}),
    ];
    let mut feed = |data| feed(&mut codec, &data);
    feed(json!({"type":"message_start","message":{"model":"claude-opus-5-5"}}));
    for (index, block) in blocks.into_iter().enumerate() {
        feed(json!({"type":"content_block_start","index":index,"content_block":block}));
        feed(json!({"type":"content_block_stop","index":index}));
    }
    feed(json!({"type":"message_delta","delta":{"stop_reason":"tool_use"}}));
    feed(json!({"type":"message_stop"}));

    let answer = codec.response();
    assert_eq!(answer.route.unwrap().model, "claude-sonnet-5-5");
    assert_eq!(answer.parts.len(), 2);
    assert!(matches!(&answer.parts[0].content, Content::Text { text } if text == "Keep this."));
    assert!(matches!(&answer.parts[1].content, Content::ToolCall(call) if call.id == "new"));
}

#[test]
fn messages_keeps_the_hidden_thought_signature() {
    let input = CanonicalRequest {
        model: "claude-test".into(),
        stream: true,
        ..Default::default()
    };
    let facts = ProviderFacts::default();
    let mut codec = messages::Stream::new(&input, &facts);
    let mut reader = Reader::default();
    let wire = include_bytes!("../../../../tests/providers/messages-hidden.sse");
    let mut events = Vec::new();
    for bytes in wire.chunks(7) {
        reader
            .feed(bytes, |event| {
                events.extend(codec.feed(event)?);
                Ok(())
            })
            .unwrap();
    }
    events.extend(codec.eof());
    let answer = codec.response();
    assert_eq!(answer.finish, Some(FinishReason::Stop));
    let usage = answer.usage.unwrap();
    assert_eq!((usage.input, usage.output), (0, 3));
    assert_eq!(answer.parts.len(), 2);
    assert!(
        matches!(&answer.parts[0].content, Content::Thinking { text, signature: Some(sig), .. } if text.is_empty() && sig == "sig")
    );
    assert!(matches!(&answer.parts[1].content, Content::Text { text } if text == "ok"));
    assert!(!events.iter().any(|e| matches!(
        e,
        StreamEvent::ThinkingDelta { .. } | StreamEvent::Error { .. }
    )));
    assert_eq!(
        events
            .iter()
            .filter(|e| **e == StreamEvent::Progress)
            .count(),
        2
    );
}

#[test]
fn gemini_signatures_replay_on_the_originating_parts() {
    let mut input = CanonicalRequest {
        model: "gemini-3-pro".into(),
        messages: vec![Message::new(
            Role::User,
            vec![Content::Text { text: "go".into() }.into()],
        )],
        ..Default::default()
    };
    let facts = ProviderFacts {
        provider: "gemini".into(),
        ..Default::default()
    };
    let mut codec = gemini::Stream::new(&input, &facts);
    let data = serde_json::from_slice(include_bytes!(
        "../../../../tests/providers/gemini-signatures.json"
    ))
    .unwrap();
    feed(&mut codec, &data);
    codec.eof();
    let result = codec.response();
    assert_eq!(result.finish, Some(FinishReason::ToolCalls));
    input.messages.push(Message {
        role: Role::Assistant,
        parts: result.parts,
        origin: result.route.map(Into::into),
        finish: result.finish,
    });
    input.messages.push(Message::new(
        Role::User,
        vec![
            Content::ToolResult {
                id: "gemini-cat-1".into(),
                text: "x".into(),
                is_error: false,
            }
            .into(),
        ],
    ));
    let body: Value = serde_json::from_slice(&gemini::build_request(&input, &facts).body).unwrap();
    assert_eq!(
        body["contents"][1]["parts"],
        serde_json::json!([
            {"text":"plan","thought":true,"thoughtSignature":"sig-thought"},
            {"functionCall":{"name":"cat","args":{"path":"a"},"id":"gemini-cat-1"},"thoughtSignature":"sig-call"},
            {"text":"","thoughtSignature":"sig-end"}
        ])
    );
}

#[test]
fn anthropic_partial_usage_updates_keep_inputs_and_apply_refusal_rules() {
    use serde_json::json;
    let input = CanonicalRequest {
        model: "claude-opus-5-6".into(),
        ..Default::default()
    };
    let facts = preset("anthropic")
        .unwrap()
        .facts(None, ApiStyle::Messages, None, None);
    for category in ["bio", "cyber"] {
        let mut codec = messages::Stream::new(&input, &facts);
        for data in [
            json!({"type":"message_start","message":{"usage":{"input_tokens":412,"cache_read_input_tokens":9}}}),
            json!({"type":"message_delta","delta":{"stop_reason":"refusal","stop_details":{"category":category}},"usage":{"output_tokens":0}}),
            json!({"type":"message_stop"}),
        ] {
            feed(&mut codec, &data);
        }
        let usage = codec.response().usage.unwrap();
        assert_eq!(usage.input, 421);
        assert_eq!(usage.unbilled, category == "cyber");
    }
}
