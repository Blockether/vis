use serde_json::{Value, json};
use vis_llm_providers::{
    canonical::*,
    codec::{ProviderFacts, StreamCodec, chat, gemini, messages, responses},
    ports::{Header, HttpRequest},
    sse::{Event, Reader},
};

fn py3() -> ToolDefinition {
    ToolDefinition {
        name: "py3".into(),
        description: Some("Run code.".into()),
        schema: json!({"type":"object","properties":{"code":{"type":"string"}},"required":["code"]}),
    }
}

fn decode(stream: &mut impl StreamCodec, wire: &[u8], chunk: usize) -> Vec<StreamEvent> {
    let mut reader = Reader::default();
    let mut events = Vec::new();
    for bytes in wire.chunks(chunk) {
        reader
            .feed(bytes, |event| {
                events.extend(stream.feed(event)?);
                Ok(())
            })
            .unwrap();
    }
    events.extend(stream.eof());
    events
}

fn feed(stream: &mut (impl StreamCodec + ?Sized), data: Value) -> Vec<StreamEvent> {
    let data = &data.to_string();
    stream.feed(Event::Json { name: None, data }).unwrap()
}

fn body(request: HttpRequest) -> Value {
    serde_json::from_slice(&request.body).unwrap()
}
fn text(text: &str) -> Part {
    Content::Text { text: text.into() }.into()
}
fn thinking(text: &str, signature: &str) -> Part {
    Content::Thinking {
        text: text.into(),
        signature: Some(signature.into()),
        redacted: false,
    }
    .into()
}

#[test]
fn replay_drops_results_without_a_retained_call_but_keeps_user_content() {
    let mut discarded = Message::new(
        Role::Assistant,
        vec![
            Content::ToolCall(ToolCall {
                id: "discarded".into(),
                name: "read".into(),
                input: json!({}),
            })
            .into(),
        ],
    );
    discarded.finish = Some(FinishReason::Incomplete);
    let request = CanonicalRequest {
        model: "model".into(),
        messages: vec![
            discarded,
            Message::new(
                Role::User,
                vec![
                    Content::ToolResult {
                        id: "discarded".into(),
                        text: "discarded output".into(),
                        is_error: false,
                    }
                    .into(),
                    text("keep this"),
                ],
            ),
        ],
        ..CanonicalRequest::default()
    };
    let facts = ProviderFacts::default();
    let actual = [
        body(chat::build_request(&request, &facts)),
        body(messages::build_request(&request, &facts)),
        body(responses::build_request(&request, &facts)),
        body(gemini::build_request(&request, &facts)),
    ];
    for (wire, (key, expected)) in actual.into_iter().zip([
        ("messages", json!([{"role":"user","content":"keep this"}])),
        ("messages", json!([{"role":"user","content":"keep this"}])),
        ("input", json!([{"type":"message","role":"user","content":[{"type":"input_text","text":"keep this"}]}])),
        ("contents", json!([{"role":"user","parts":[{"text":"keep this"}]}])),
    ]) {
        assert_eq!(wire[key], expected);
    }
}

#[test]
fn chat_preserves_content_and_emits_verbatim_fragments() {
    let request = CanonicalRequest {
        model: "model".into(),
        messages: vec![Message::new(Role::User, vec![text("  code\n\n")])],
        stream: true,
        tools: vec![py3()].into(),
        ..CanonicalRequest::default()
    };
    let facts = ProviderFacts::default();
    let actual = body(chat::build_request(&request, &facts));
    assert_eq!(
        actual,
        json!({"model":"model","messages":[{"role":"user","content":"  code\n\n"}],"stream":true,"stream_options":{"include_usage":true},"tool_choice":"auto","tools":[{"type":"function","function":{"name":"py3","description":request.tools[0].description,"parameters":request.tools[0].schema}}]})
    );
    let mut stream = chat::Stream::new(&request, &facts);
    let events = decode(&mut stream, include_bytes!("fixtures/chat.sse"), 1);
    let call = ToolCall {
        id: "call_1".into(),
        name: "py3".into(),
        input: json!({"code":"print(1)"}),
    };
    let usage = Usage {
        input: 200,
        output: 20,
        cache_read: 120,
        reasoning: 5,
        ..Usage::default()
    };
    assert_eq!(
        events,
        vec![
            StreamEvent::ThinkingDelta {
                index: 0,
                text: "Plan.".into()
            },
            StreamEvent::TextDelta {
                index: 1,
                text: "Use Python.".into()
            },
            StreamEvent::ToolCallStart {
                index: 2,
                id: "call_1".into(),
                name: "py3".into()
            },
            StreamEvent::ToolCallDelta {
                index: 2,
                arguments: "{\"code\":".into()
            },
            StreamEvent::ToolCallDelta {
                index: 2,
                arguments: "\"print(1)\"}".into()
            },
            StreamEvent::ToolCallEnd { index: 2, call },
            StreamEvent::Finish {
                reason: FinishReason::ToolCalls
            },
            StreamEvent::Usage { usage }
        ]
    );
    assert_eq!(
        stream.response().continuation.terminal_kind,
        Some(TerminalKind::Done)
    );
}

#[test]
fn provider_images_accept_only_complete_inline_raster_output() {
    const PNG: &str = "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mP8/x8AAwMCAO+aBr8AAAAASUVORK5CYII=";
    let expected = vec![GeneratedImage {
        media_type: "image/png".into(),
        data: PNG.into(),
    }];
    let item = json!({"type":"image_generation_call","result":PNG});
    let mut responses = responses::Stream::default();
    feed(
        &mut responses,
        json!({"type":"response.image_generation_call.partial_image","partial_image_b64":PNG}),
    );
    assert!(responses.response().generated_images.is_empty());
    feed(
        &mut responses,
        json!({"type":"response.output_item.done","item":item}),
    );
    feed(
        &mut responses,
        json!({"type":"response.completed","response":{"output":[item]}}),
    );
    assert_eq!(responses.response().generated_images, expected);
    assert!(responses.response().parts.is_empty());

    let mut chat = chat::Stream::default();
    feed(
        &mut chat,
        json!({"choices":[{"message":{"images":[
            {"image_url":{"url":"https://invalid.example/image.png"}},
            {"image_url":{"url":"data:image/png;base64,invalid"}},
            {"image_url":{"url":format!("data:image/jpeg;base64,{PNG}")}},
            {"image_url":{"url":format!("data:image/png;base64,{PNG}")}},
        ]}}]}),
    );
    assert_eq!(chat.response().generated_images, expected);

    let mut gemini = gemini::Stream::default();
    feed(
        &mut gemini,
        json!({"candidates":[{"content":{"parts":[
            {"inlineData":{"mimeType":"image/svg+xml","data":PNG}},
            {"inlineData":{"mimeType":"image/png","data":PNG}},
        ]}}]}),
    );
    assert_eq!(gemini.response().generated_images, expected);
}

#[test]
fn responses_final_payload_fills_gaps_without_double_emission() {
    let mut stream = responses::Stream::default();
    let events = decode(&mut stream, include_bytes!("fixtures/responses.sse"), 3);
    let mut one_chunk = responses::Stream::default();
    assert_eq!(
        events,
        decode(
            &mut one_chunk,
            include_bytes!("fixtures/responses.sse"),
            usize::MAX
        )
    );
    let response = stream.response();
    assert_eq!(response.finish, Some(FinishReason::ToolCalls));
    assert_eq!(response.continuation.response_id.as_deref(), Some("resp_1"));
    assert_eq!(response.usage.unwrap().regular_input(), 80);
    assert_eq!(response.parts.len(), 3);
    assert_eq!(response.parts[1], text("π"));
    assert!(
        matches!(&response.parts[0].content, Content::Thinking {signature: Some(signature), ..} if signature.contains("encrypted_content"))
    );
    assert_eq!(
        events
            .iter()
            .filter(|e| matches!(e, StreamEvent::ToolCallEnd { .. }))
            .count(),
        1
    );
    assert_eq!(
        events
            .iter()
            .filter(|e| matches!(e, StreamEvent::TextDelta { .. }))
            .count(),
        1
    );
}

#[test]
fn responses_separate_summary_parts_and_fill_missing_deltas_once() {
    let mut stream = responses::Stream::default();
    let first = json!({"type":"reasoning","id":"rs_one","encrypted_content":"one","summary":[{"text":"**First**"},{"text":"**Second**"}]});
    let second = json!({"type":"reasoning","id":"rs_two","encrypted_content":"two","summary":[{"text":"**Third**"}]});
    let mut emitted = String::new();
    for data in [
        json!({"type":"response.reasoning_summary_part.added","output_index":0,"summary_index":0}),
        json!({"type":"response.reasoning_summary_text.delta","output_index":0,"summary_index":0,"delta":"**First**"}),
        json!({"type":"response.reasoning_summary_text.done","output_index":0,"summary_index":0,"text":"**First**"}),
        json!({"type":"response.reasoning_summary_part.added","output_index":0,"summary_index":1}),
        json!({"type":"response.reasoning_summary_text.delta","output_index":0,"summary_index":1,"delta":"**Sec"}),
        json!({"type":"response.reasoning_summary_part.done","output_index":0,"summary_index":1,"part":{"text":"**Second**"}}),
        json!({"type":"response.output_item.done","output_index":0,"item":first}),
        json!({"type":"response.reasoning_summary_part.added","output_index":1,"summary_index":0}),
        json!({"type":"response.reasoning_summary_text.done","output_index":1,"summary_index":0,"text":"**Third**"}),
        json!({"type":"response.output_item.done","output_index":1,"item":second}),
        json!({"type":"response.completed","response":{"output":[first,second]}}),
    ] {
        for event in feed(&mut stream, data) {
            if let StreamEvent::ThinkingDelta { text, .. } = event {
                emitted.push_str(&text);
            }
        }
    }
    assert_eq!(emitted, "**First**\n\n**Second**\n\n**Third**");
    assert_eq!(
        stream.response().parts,
        vec![
            thinking("**First**\n\n**Second**", &first.to_string()),
            thinking("\n\n**Third**", &second.to_string())
        ]
        .into(),
    );
    let mut snapshot = responses::Stream::default();
    feed(
        &mut snapshot,
        json!({"type":"response.done","response":{"output":[first,second]}}),
    );
    assert_eq!(snapshot.response().parts, stream.response().parts);
}

#[test]
fn responses_summary_after_a_tool_in_the_same_slot_does_not_panic() {
    // A provider or proxy can reuse an output index. The summary start then points
    // past the text of the slot.
    let mut stream = responses::Stream::default();
    for data in [
        json!({"type":"response.reasoning_text.delta","output_index":0,"delta":"abc"}),
        json!({"type":"response.reasoning_summary_part.added","output_index":0}),
        json!({"type":"response.output_item.done","output_index":0,"item":{"type":"function_call","call_id":"c","name":"f","arguments":"{}"}}),
        json!({"type":"response.reasoning_summary_text.done","output_index":0,"text":"x"}),
    ] {
        feed(&mut stream, data);
    }
}

#[test]
fn codex_http_sends_the_cache_key_as_the_session_affinity_header() {
    let request = CanonicalRequest {
        model: "gpt-6.2-sol".into(),
        cache_key: Some("session-key".into()),
        ..CanonicalRequest::default()
    };
    let codex = ProviderFacts {
        provider: "openai-codex".into(),
        ..ProviderFacts::default()
    };
    let wire = responses::build_request(&request, &codex);
    assert_eq!(wire.headers.get(Header::SessionId).unwrap(), "session-key");
    assert_eq!(body(wire)["prompt_cache_key"], "session-key");

    let caller = ProviderFacts {
        headers: [(Header::SessionId, "caller".into())].into(),
        ..codex
    };
    let wire = responses::build_request(&request, &caller);
    assert_eq!(wire.headers.get(Header::SessionId).unwrap(), "caller");

    let openai = ProviderFacts {
        provider: "openai".into(),
        ..ProviderFacts::default()
    };
    let wire = responses::build_request(&request, &openai);
    assert!(!wire.headers.has(Header::SessionId));
}

#[test]
fn the_context_limit_of_a_caller_is_not_for_the_provider() {
    use vis_llm_providers::presets::CodexTier;
    let options = json!({"max_context_tokens":20_000,"top_k":4});
    let mut sent = serde_json::Map::new();
    CodexTier::merge_caller("anthropic", options.as_object(), None, &mut sent);
    assert_eq!(Value::from(sent), json!({"top_k":4}));
}

#[test]
fn codex_speed_changes_wire_and_price_for_only_that_preset() {
    use vis_llm_providers::presets::{CodexTier, PRESETS};

    let legacy = json!({"service_tier":"PRIORITY","temperature":0.6});
    for preset in PRESETS {
        let codex = preset.id == "openai-codex";
        for (feature, expected) in [
            (None, Some(CodexTier::Fast)),
            (Some(json!(true)), Some(CodexTier::Fast)),
            (Some(json!("fast")), Some(CodexTier::Fast)),
            (Some(json!("ultrafast")), Some(CodexTier::UltraFast)),
            (Some(json!("normal")), None),
            (Some(json!(false)), None),
        ] {
            let expected = if codex { expected } else { None };
            let mode = feature.map(|mode| serde_json::from_value(mode).unwrap());
            let mut facts = ProviderFacts {
                provider: preset.id.into(),
                ..ProviderFacts::default()
            };
            CodexTier::merge_caller(
                preset.id,
                legacy.as_object(),
                mode.as_ref(),
                &mut facts.extra_body,
            );
            assert_eq!(facts.extra_body["temperature"], 0.6);
            let request = CanonicalRequest::default();
            let wire = body(responses::build_request(&request, &facts));
            assert_eq!(wire["service_tier"].as_str(), expected.map(CodexTier::wire));
            let tier = CodexTier::requested(preset.id, legacy.as_object(), mode.as_ref());
            assert_eq!(tier, expected);
        }
    }
}

#[test]
fn responses_stateless_replay_keeps_pairing_and_drops_bound_state() {
    let request = CanonicalRequest {
        model: "gpt-5.6".into(),
        messages: vec![
            Message::new(Role::System, vec![text("base")]),
            Message::new(Role::System, vec![text("session")]),
            Message::new(
                Role::Assistant,
                vec![
                    thinking(
                        "plan",
                        r#"{"type":"reasoning","id":"rs_1","summary":[],"encrypted_content":"opaque"}"#,
                    ),
                    Content::ToolCall(ToolCall {
                        id: "call_1|fc_1".into(),
                        name: "py3".into(),
                        input: json!({"code":"x"}),
                    })
                    .into(),
                ],
            ),
        ],
        ..CanonicalRequest::default()
    };
    let actual = body(responses::build_request(
        &request,
        &ProviderFacts {
            stateless_items: true,
            codex: true,
            ..ProviderFacts::default()
        },
    ));
    assert_eq!(
        actual,
        json!({"model":"gpt-5.6","instructions":"base","prompt_cache_key":"svar-auto-f4318c2a317f5194a675bfe48396eb76","stream":true,"store":false,"include":["reasoning.encrypted_content"],"reasoning":{"summary":"auto"},"text":{"verbosity":"low"},"input":[
            {"type":"message","role":"developer","content":[{"type":"input_text","text":"session"}]},
            {"type":"function_call","call_id":"call_1","name":"py3","arguments":"{\"code\":\"x\"}"},
            {"type":"function_call_output","call_id":"call_1","output":"No result: the tool call did not complete (failed or interrupted)."}
        ]})
    );
}

#[test]
fn messages_preserves_leading_signature_but_demotes_interior_thinking() {
    let mut system = text("shared");
    system.cache = Some(CacheTtl::OneHour);
    let request = CanonicalRequest {
        model: "claude-opus-4-8".into(),
        messages: vec![
            Message::new(Role::System, vec![system]),
            Message::new(
                Role::Assistant,
                vec![
                    thinking("lead", "sig-a"),
                    text("visible"),
                    thinking("later", "sig-b"),
                ],
            ),
        ],
        max_tokens: Some(1024),
        stream: true,
        ..CanonicalRequest::default()
    };
    let facts = ProviderFacts {
        base_url: "https://api.anthropic.com/v1/".into(),
        anthropic_thinking: Some(vis_llm_providers::codec::AnthropicThinking::Budget(1024)),
        ..ProviderFacts::default()
    };
    let http = messages::build_request(&request, &facts);
    assert_eq!(
        http.headers.get(Header::AnthropicBeta).unwrap(),
        "extended-cache-ttl-2025-04-11"
    );
    assert_eq!(
        body(http),
        json!({"model":"claude-opus-4-8","max_tokens":2048,"stream":true,"thinking":{"type":"enabled","budget_tokens":1024},
        "system":[{"type":"text","text":"shared","cache_control":{"type":"ephemeral","ttl":"1h"}}],
        "messages":[{"role":"assistant","content":[{"type":"thinking","thinking":"lead","signature":"sig-a"},{"type":"text","text":"visible"},{"type":"text","text":"later"}]}]})
    );
    let count = messages::build_count_request(&request, &facts);
    assert_eq!(
        count.url,
        "https://api.anthropic.com/v1/messages/count_tokens"
    );
    assert_eq!(
        count.headers.get(Header::AnthropicVersion).unwrap(),
        "2023-06-01"
    );
    let count = body(count);
    for key in ["max_tokens", "stream", "stream_options"] {
        assert!(count.get(key).is_none());
    }
    assert_eq!(
        count["thinking"],
        json!({"type":"enabled","budget_tokens":1024})
    );
    assert_eq!(
        messages::parse_count_response(200, br#"{"input_tokens":4242}"#),
        Some(4242)
    );
    assert_eq!(
        messages::parse_count_response(429, br#"{"input_tokens":4242}"#),
        None
    );
    assert_eq!(messages::parse_count_response(200, b"{}"), None);
}

#[test]
fn messages_merges_usage_deltas_and_keeps_signature_and_order() {
    let mut stream = messages::Stream::default();
    let events = decode(&mut stream, include_bytes!("fixtures/messages.sse"), 1);
    let response = stream.response();
    assert_eq!(response.finish, Some(FinishReason::ToolCalls));
    assert_eq!(
        response.usage.unwrap(),
        Usage {
            input: 180,
            output: 20,
            cache_write: 30,
            cache_write_1h: 30,
            cache_read: 100,
            ..Usage::default()
        }
    );
    assert_eq!(response.parts[0], thinking("Plan.", "sig"));
    assert!(
        matches!(&response.parts[1].content,Content::ToolCall(c) if c.input == json!({"code":"print(1)"}))
    );
    assert_eq!(
        events
            .iter()
            .filter(|e| matches!(e, StreamEvent::ToolCallEnd { .. }))
            .count(),
        1
    );
}

#[test]
fn incomplete_is_not_truncated_and_broken_tools_carry_their_error() {
    let mut stream = responses::Stream::default();
    feed(
        &mut stream,
        json!({"type":"response.incomplete","response":{"status":"incomplete","incomplete_details":{"reason":"max_output_tokens"}}}),
    );
    assert!(stream.eof().is_empty());
    assert_eq!(stream.response().finish, Some(FinishReason::MaxTokens));
    assert_eq!(
        stream.response().continuation.terminal_kind,
        Some(TerminalKind::Incomplete)
    );
    let mut stream = chat::Stream::default();
    let events = feed(
        &mut stream,
        json!({"choices":[{"delta":{"tool_calls":[{"id":"bad","function":{"name":"py3","arguments":"{broken"}}]},"finish_reason":"tool_calls"}]}),
    );
    assert!(
        matches!(&events[..], [.., StreamEvent::ToolCallEnd { call, .. }, StreamEvent::Finish { .. }]
            if call.input == json!({}))
    );
    assert!(
        stream
            .response()
            .continuation
            .broken_calls
            .contains_key("bad")
    );
    let mut stream = messages::Stream::default();
    assert!(
        matches!(&stream.eof()[0], StreamEvent::Error {failure} if failure.known()==Some(FailureCode::StreamTruncated))
    );
}

/// Bad JSON in the arguments is repaired when only a string is wrong. Otherwise the reply
/// keeps the call and says what is wrong: it is never a stream error.
#[test]
fn bad_tool_arguments_are_repaired_or_reported_with_the_call() {
    let run = |mut stream: Box<dyn StreamCodec>, frames: Vec<Value>| {
        let mut events = Vec::new();
        for data in frames {
            events.extend(feed(&mut *stream, data));
        }
        assert!(
            !events
                .iter()
                .any(|e| matches!(e, StreamEvent::Error { .. })),
            "{events:?}"
        );
        stream.response()
    };
    for (args, input) in [
        (
            "{\"code\":\"a\nb\tc\u{1}\"}",
            Some(json!({"code":"a\nb\tc\u{1}"})),
        ),
        (
            r#"{"code":"\d+ \u12 \n"}"#,
            Some(json!({"code":"\\d+ \\u12 \n"})),
        ),
        ("", Some(json!({}))),
        ("{\"code\":", None),
        ("[1]", None),
    ] {
        for reply in [
            run(
                Box::<chat::Stream>::default(),
                vec![
                    json!({"choices":[{"delta":{"tool_calls":[{"id":"c","function":{"name":"py3","arguments":args}}]}}]}),
                    json!({"choices":[{"delta":{},"finish_reason":"tool_calls"}]}),
                ],
            ),
            run(
                Box::<messages::Stream>::default(),
                vec![
                    json!({"type":"content_block_start","index":0,"content_block":{"type":"tool_use","id":"c","name":"py3"}}),
                    json!({"type":"content_block_delta","index":0,"delta":{"type":"input_json_delta","partial_json":args}}),
                    json!({"type":"content_block_stop","index":0}),
                    json!({"type":"message_delta","delta":{"stop_reason":"tool_use"}}),
                    json!({"type":"message_stop"}),
                ],
            ),
            run(
                Box::<responses::Stream>::default(),
                vec![
                    json!({"type":"response.completed","response":{"status":"completed","output":[
                        {"type":"function_call","id":"fc_1","call_id":"c","name":"py3","status":"completed","arguments":args}]}}),
                ],
            ),
        ] {
            let [
                Part {
                    content: Content::ToolCall(call),
                    ..
                },
            ] = &reply.parts[..]
            else {
                panic!("one call for {args:?}: {:?}", reply.parts)
            };
            assert_eq!(call.input, input.clone().unwrap_or_else(|| json!({})));
            let error = reply.continuation.broken_calls.get(&call.id);
            assert_eq!(error.is_none(), input.is_some(), "{args:?}: {error:?}");
            if let Some(error) = error {
                assert!(
                    error.contains("JSON object") && error.ends_with(args),
                    "{error}"
                );
            }
        }
    }
}

/// Every protocol keeps the calls of a reply that hit the output limit, and says it was cut.
#[test]
fn a_cut_reply_keeps_its_calls_without_a_stream_error() {
    let run = |mut stream: Box<dyn StreamCodec>, frames: Vec<Value>, code: Option<&str>| {
        let mut events = Vec::new();
        for data in frames {
            events.extend(feed(&mut *stream, data));
        }
        events.extend(stream.eof());
        assert!(
            !events
                .iter()
                .any(|e| matches!(e, StreamEvent::Error { .. })),
            "{events:?}"
        );
        let reply = stream.response();
        assert_eq!(reply.finish, Some(FinishReason::MaxTokens));
        let input = code.map_or_else(|| json!({}), |code| json!({"code":code}));
        assert!(
            matches!(&reply.parts[..], [Part { content: Content::ToolCall(call), .. }]
                if call.name == "py3" && call.input == input),
            "{:?}",
            reply.parts
        );
    };
    for (args, code) in [
        ("{\"code\":\"print(\\\"a", Some("print(\"a")),
        ("{\"code\":\"a\\", Some("a")),
        ("{\"code\":\"a\\u00", Some("a")),
        ("{\"co", None),
        ("", None),
    ] {
        run(
            Box::<chat::Stream>::default(),
            vec![
                json!({"choices":[{"delta":{"tool_calls":[{"id":"c","function":{"name":"py3","arguments":args}}]}}]}),
                json!({"choices":[{"delta":{},"finish_reason":"length"}]}),
            ],
            code,
        );
        run(
            Box::<messages::Stream>::default(),
            vec![
                json!({"type":"content_block_start","index":0,"content_block":{"type":"tool_use","id":"c","name":"py3"}}),
                json!({"type":"content_block_delta","index":0,"delta":{"type":"input_json_delta","partial_json":args}}),
                json!({"type":"content_block_stop","index":0}),
                json!({"type":"message_delta","delta":{"stop_reason":"max_tokens"}}),
                json!({"type":"message_stop"}),
            ],
            code,
        );
        let item = json!({"type":"function_call","id":"fc_1","call_id":"c","name":"py3","status":"incomplete","arguments":args});
        let end = json!({"type":"response.incomplete","response":{"status":"incomplete",
            "incomplete_details":{"reason":"max_output_tokens"},"output":[item]}});
        run(Box::<responses::Stream>::default(), vec![end.clone()], code);
        run(
            Box::<responses::Stream>::default(),
            vec![
                json!({"type":"response.output_item.added","output_index":0,"item":{"type":"function_call","id":"fc_1","call_id":"c","name":"py3","arguments":""}}),
                json!({"type":"response.function_call_arguments.delta","output_index":0,"item_id":"fc_1","delta":args}),
                json!({"type":"response.output_item.done","output_index":0,"item":item}),
                end,
            ],
            code,
        );
    }
    run(
        Box::<gemini::Stream>::default(),
        vec![
            json!({"candidates":[{"content":{"parts":[{"functionCall":{"name":"py3","args":{"code":"a"}}}]},"finishReason":"MAX_TOKENS"}]}),
        ],
        Some("a"),
    );
}

#[test]
fn replay_and_image_wires_use_the_same_canonical_turn() {
    let mut origin = Message::new(
        Role::Assistant,
        vec![
            thinking(
                "plan",
                r#"{"type":"reasoning","id":"rs_1","encrypted_content":"fixture"}"#,
            ),
            Content::ToolCall(ToolCall {
                id: "call_a|fc_a".into(),
                name: "py3".into(),
                input: json!({"code":"x"}),
            })
            .into(),
        ],
    );
    origin.origin = Some(
        Route {
            provider: "source".into(),
            model: "gpt-6.2".into(),
        }
        .into(),
    );
    let picture: Part = Content::Image {
        url: "data:image/png;base64,AAA=".into(),
        detail: None,
    }
    .into();
    let request = CanonicalRequest {
        model: "gpt-6.2".into(),
        messages: vec![
            Message::new(Role::System, vec![text("base")]),
            origin,
            Message::new(
                Role::User,
                vec![
                    Content::ToolResult {
                        id: "call_a|fc_a".into(),
                        text: "ok".into(),
                        is_error: false,
                    }
                    .into(),
                ],
            ),
            Message::new(Role::User, vec![text("look"), picture]),
        ],
        stream: true,
        ..CanonicalRequest::default()
    };
    let target = ProviderFacts {
        provider: "target".into(),
        ..ProviderFacts::default()
    };
    let chat = chat::build_request(&request, &target);
    assert_eq!(
        chat.headers.get(Header::AcceptEncoding).unwrap(),
        "identity"
    );
    let chat = body(chat);
    assert_eq!(chat["messages"][1]["tool_calls"][0]["id"], "call_a_fc_a");
    assert_eq!(chat["messages"][2]["tool_call_id"], "call_a_fc_a");
    assert_eq!(
        chat["messages"][3]["content"][1],
        json!({"type":"image_url","image_url":{"url":"data:image/png;base64,AAA="}})
    );
    let messages = body(messages::build_request(&request, &target));
    assert_eq!(
        messages["messages"][2]["content"][1],
        json!({"type":"image","source":{"type":"base64","media_type":"image/png","data":"AAA="}})
    );
    let responses = body(responses::build_request(&request, &target));
    assert!(responses.get("instructions").is_none());
    assert_eq!(responses["input"][0]["role"], "developer");
    assert_eq!(responses["input"][1]["call_id"], "call_a");
    assert!(responses["input"][1].get("id").is_none());
    assert_eq!(responses["input"][2]["call_id"], "call_a");
    assert_eq!(
        responses["input"][3]["content"][1],
        json!({"type":"input_image","image_url":"data:image/png;base64,AAA="})
    );
}

#[test]
fn cache_marks_the_shared_system_and_three_transcript_tails() {
    let mut messages = vec![
        Message::new(Role::System, vec![text("base")]),
        Message::new(Role::System, vec![text("one session")]),
        Message::new(Role::User, vec![text("old")]),
        Message::new(Role::Assistant, vec![text("a"), thinking("b", "sig")]),
        Message::new(Role::User, vec![text("new")]),
        Message::new(Role::Assistant, vec![thinking("c", "sig")]),
    ];
    let private = |message: &Message| message.parts[0] == text("one session");
    assert_eq!(cache_breakpoints(&messages, private), vec![0, 3, 4, 5]);
    place_cache_breakpoints(&mut messages, CacheTtl::OneHour, private);
    let marked: Vec<_> = messages
        .iter()
        .enumerate()
        .flat_map(|(i, m)| {
            m.parts
                .iter()
                .enumerate()
                .filter_map(move |(j, p)| p.cache.map(|_| (i, j)))
        })
        .collect();
    assert_eq!(marked, vec![(0, 0), (3, 0), (4, 0)]);
}

#[test]
fn overload_after_answer_is_retryable() {
    use vis_contract::failure::Category;
    use vis_llm_providers::error::{Evidence, classify};
    let mut stream = messages::Stream::default();
    feed(
        &mut stream,
        json!({"type":"content_block_delta","index":0,"delta":{"type":"text_delta","text":"partial"}}),
    );
    let error = feed(
        &mut stream,
        json!({"type":"error","error":{"type":"overloaded_error","message":"Overloaded"}}),
    );
    let StreamEvent::Error { failure } = &error[0] else {
        panic!("expected stream error")
    };
    assert_eq!(failure.status, Some(529));
    let classification = classify(&Evidence::from(failure), 0);
    assert_eq!(classification.category, Category::GatewayUnavailable);
    assert!(classification.retryable);
}

#[test]
fn array_chat_delta_keeps_spaces_between_tokens() {
    let mut stream = chat::Stream::default();
    let events = feed(
        &mut stream,
        json!({"choices":[{"delta":{"content":[{"type":"text","text":"foo = "},{"type":"text","text":"bar(baz)"}]}}]}),
    );
    assert_eq!(
        events,
        vec![StreamEvent::TextDelta {
            index: 1,
            text: "foo = bar(baz)".into()
        }]
    );
}

#[test]
fn schema_strip_keeps_property_names_that_read_like_keywords() {
    let schema = json!({
        "type": "object",
        "strict": true,
        "additionalProperties": false,
        "properties": {
            "strict": {"type": "boolean", "strict": false},
            "additionalProperties": {"type": "string", "additionalProperties": false},
            "properties": {"type": "object", "strict": true, "additionalProperties": false},
            "nested": {
                "type": "object",
                "strict": true,
                "properties": {
                    "additionalProperties": {"type": "number"},
                    "strict": {"type": "string", "additionalProperties": false},
                },
            },
        },
        "$defs": {
            "strict": {"type": "object", "additionalProperties": false},
            "plain": {"type": "string", "strict": true},
        },
        "dependencies": {
            "strict": {"type": "object", "strict": true, "additionalProperties": false},
            "plain": ["strict"],
        },
    });
    let request = CanonicalRequest {
        model: "model".into(),
        tools: vec![ToolDefinition {
            name: "gateway".into(),
            description: None,
            schema,
        }]
        .into(),
        ..CanonicalRequest::default()
    };
    let facts = ProviderFacts {
        strip_additional_properties: true,
        ..ProviderFacts::default()
    };
    assert_eq!(
        body(chat::build_request(&request, &facts))["tools"][0]["function"]["parameters"],
        json!({
            "type": "object",
            "properties": {
                // A property NAME stays, its own schema keywords do not.
                "strict": {"type": "boolean"},
                "additionalProperties": {"type": "string"},
                // A property named like a name map is still a schema.
                "properties": {"type": "object"},
                "nested": {
                    "type": "object",
                    "properties": {
                        "additionalProperties": {"type": "number"},
                        "strict": {"type": "string"},
                    },
                },
            },
            "$defs": {
                "strict": {"type": "object"},
                "plain": {"type": "string"},
            },
            // Draft-07 `dependencies` names properties too; an array value stays.
            "dependencies": {
                "strict": {"type": "object"},
                "plain": ["strict"],
            },
        })
    );
}

#[test]
fn oversized_tool_arguments_are_reported_not_dropped() {
    let limit = vis_llm_providers::sse::MAX_EVENT_BYTES;
    let request = CanonicalRequest {
        model: "model".into(),
        tools: vec![py3()].into(),
        ..CanonicalRequest::default()
    };
    let mut stream = chat::Stream::new(&request, &ProviderFacts::default());
    let fragment = "x".repeat(limit / 2 + 1);
    let frame = |arguments: &str| json!({"choices":[{"index":0,"delta":{"tool_calls":[{"index":0,"id":"call_1","function":{"name":"py3","arguments":arguments}}]}}]});
    let started = feed(&mut stream, frame(&fragment));
    assert!(matches!(
        started.as_slice(),
        [
            StreamEvent::ToolCallStart { .. },
            StreamEvent::ToolCallDelta { .. }
        ]
    ));
    assert_eq!(
        feed(&mut stream, frame(&fragment)),
        vec![StreamEvent::Error {
            failure: StreamFailure {
                code: Some(FailureCode::ToolArgumentsTooLarge.into()),
                message: format!("Tool arguments are larger than the {limit} byte stream limit."),
                status: None,
                reached_output: false,
            },
        }]
    );
    assert!(
        stream.response().parts.is_empty(),
        "the truncated call must not reach the reply"
    );
}

// GPT-6.2 and later append top-level `instructions` after the input, where no cached
// prefix reaches them. The system prompt must lead the input as a developer message.
#[test]
fn gpt_6_2_and_later_send_the_system_prompt_as_the_first_developer_input() {
    let codex = ProviderFacts {
        provider: "openai-codex".into(),
        base_url: "https://chatgpt.com/backend-api".into(),
        responses_path: Some("/codex/responses".into()),
        ..ProviderFacts::default()
    };
    let api = ProviderFacts {
        provider: "openai".into(),
        base_url: "https://api.openai.com/v1".into(),
        ..ProviderFacts::default()
    };
    let request = |model: &str| CanonicalRequest {
        model: model.into(),
        messages: vec![
            Message::new(Role::System, vec![text("base")]),
            Message::new(Role::System, vec![text("session")]),
            Message::new(Role::User, vec![text("hi")]),
        ],
        ..CanonicalRequest::default()
    };
    for facts in [&codex, &api] {
        for model in [
            "gpt-6.2-sol",
            "gpt-6.3-astra",
            "openai/gpt-6.3-astra",
            "gpt-7",
        ] {
            let wire = body(responses::build_request(&request(model), facts));
            assert!(
                wire.get("instructions").is_none(),
                "{model} on {}",
                facts.provider
            );
            let roles: Vec<_> = wire["input"]
                .as_array()
                .unwrap()
                .iter()
                .map(|m| m["role"].clone())
                .collect();
            assert_eq!(
                roles,
                [json!("developer"), json!("developer"), json!("user")],
                "{model}"
            );
            assert_eq!(wire["input"][0]["content"][0]["text"], "base", "{model}");
        }
        let old = body(responses::build_request(&request("gpt-6.1-sol"), facts));
        assert_eq!(old["instructions"], "base");
        assert_eq!(old["input"][0]["role"], "developer");
        assert_eq!(old["input"][0]["content"][0]["text"], "session");
    }
}

#[test]
fn thinking_summaries_keep_the_cache_beta() {
    let mut system = text("shared");
    system.cache = Some(CacheTtl::OneHour);
    let request = CanonicalRequest {
        model: "claude-sonnet-5-5".into(),
        messages: vec![Message::new(Role::System, vec![system])],
        ..Default::default()
    };
    let mut facts = ProviderFacts::default();
    facts.extra_body.insert(
        "thinking".into(),
        json!({"type":"adaptive","display":"summarized"}),
    );
    let http = messages::build_request(&request, &facts);
    assert!(
        !http
            .headers
            .get(Header::AnthropicBeta)
            .unwrap()
            .contains("thinking-display")
    );
    assert!(
        http.headers
            .get(Header::AnthropicBeta)
            .unwrap()
            .contains("extended-cache-ttl")
    );
    assert_eq!(body(http)["thinking"]["display"], "summarized");
}

#[test]
fn codex_replays_tool_preambles_as_commentary() {
    let request = CanonicalRequest {
        model: "gpt-6.3-astra".into(),
        messages: vec![Message::new(
            Role::Assistant,
            vec![
                text("Checking logs"),
                Content::ToolCall(ToolCall {
                    id: "call_1".into(),
                    name: "py3".into(),
                    input: json!({"code":"print(1)"}),
                })
                .into(),
            ],
        )],
        ..Default::default()
    };
    let wire = body(responses::build_request(
        &request,
        &ProviderFacts {
            codex: true,
            ..Default::default()
        },
    ));
    assert_eq!(wire["input"][0]["phase"], "commentary");
}

#[test]
fn commentary_messages_are_paragraphs_across_deltas_and_snapshots() {
    let mut stream = responses::Stream::default();
    let mut live = String::new();
    for (n, line) in [(0, "One."), (2, "Two."), (3, "Three.")] {
        let item = json!({"type":"message","phase":"commentary","content":[{"type":"output_text","text":line}]});
        let mut frames =
            vec![json!({"type":"response.output_item.added","output_index":n,"item":item})];
        if n != 3 {
            for delta in [&line[..1], &line[1..]] {
                frames.push(
                    json!({"type":"response.output_text.delta","output_index":n,"delta":delta}),
                );
            }
        }
        frames.push(json!({"type":"response.output_item.done","output_index":n,"item":item}));
        for data in frames {
            for event in feed(&mut stream, data) {
                if let StreamEvent::TextDelta { text, .. } = event {
                    live.push_str(&text);
                }
            }
        }
    }
    assert_eq!(live, "One.\n\nTwo.\n\nThree.");
    assert_eq!(
        stream.response().parts,
        vec![text("One."), text("\n\nTwo."), text("\n\nThree.")].into()
    );
}

#[test]
fn claude_estimated_tokens_keep_a_silent_stream_alive() {
    let mut stream = messages::Stream::new(&CanonicalRequest::default(), &ProviderFacts::default());
    let mut feed = |data| feed(&mut stream, data);
    feed(
        json!({"type":"content_block_start","index":0,"content_block":{"type":"thinking","thinking":""}}),
    );
    let events = feed(
        json!({"type":"content_block_delta","index":0,"delta":{"type":"thinking_delta","thinking":"","estimated_tokens":100}}),
    );
    assert_eq!(events, vec![StreamEvent::Progress]);
    let events = feed(
        json!({"type":"content_block_delta","index":0,"delta":{"type":"thinking_delta","thinking":"Reading the tests.\n"}}),
    );
    assert_eq!(
        events,
        vec![StreamEvent::ThinkingDelta {
            index: 0,
            text: "Reading the tests.\n".into()
        }]
    );
}

#[test]
fn claude_56_replays_signed_blocks_in_place_after_text() {
    let request = CanonicalRequest {
        model: "claude-sonnet-5-6".into(),
        messages: vec![Message::new(
            Role::Assistant,
            vec![text("visible"), thinking("", "sig")],
        )],
        ..Default::default()
    };
    let facts = ProviderFacts {
        provider: "anthropic".into(),
        ..Default::default()
    };
    let http = messages::build_request(&request, &facts);
    let value = body(http);
    assert_eq!(
        value["messages"][0]["content"][1],
        json!({"type":"thinking","signature":"sig","thinking":""})
    );
    assert_eq!(
        value["thinking"]["block_binding"]["prefix_mismatch_behavior"],
        "drop_block"
    );
}

#[test]
fn claude_56_thread_history_matches_signed_replay() {
    let mut request = CanonicalRequest {
        model: "claude-opus-5-6".into(),
        messages: vec![Message::new(Role::User, vec![text("Hello")])],
        ..CanonicalRequest::default()
    };
    let facts = ProviderFacts {
        provider: "anthropic".into(),
        ..ProviderFacts::default()
    };
    let past = |request: &CanonicalRequest| {
        let (_, body) = messages::prepare_request(request, &facts);
        body.past().unwrap()
    };
    let parts = vec![text("visible"), thinking("", "sig")];
    let mut answered = past(&request);
    assert!(answered.push_reply(&parts, &request.model));
    let reply = Message::new(Role::Assistant, parts);
    request.messages.push(reply);
    assert_eq!(past(&request).digest(2), answered.digest(2));
}

#[test]
fn claude_counts_dropped_thinking_only() {
    let mut stream = messages::Stream::new(&CanonicalRequest::default(), &ProviderFacts::default());
    feed(
        &mut stream,
        json!({"type":"message_start","message":{"input_transformations":[{"type":"thinking_dropped"},{"type":"other"}]}}),
    );
    assert_eq!(
        stream.response().continuation.dropped_thinking_blocks["other"].0,
        1
    );
    feed(
        &mut stream,
        json!({"type":"message_delta","input_transformations":[{"type":"thinking_dropped","reason":"prefix_binding_mismatch","path":"messages.3.content.2"},{"type":"thinking_dropped","reason":"prefix_binding_mismatch"}]}),
    );
    assert_eq!(
        stream.response().continuation.dropped_thinking_blocks["prefix"],
        (2, Some("messages.3.content.2".into()))
    );
}
