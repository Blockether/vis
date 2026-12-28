//! Exercise real provider encoders without opening a connection.
use serde_json::{Value, json};
use vis_engine::{
    cache::{Checkpoint, Miss, Namespace, Target},
    fold::{Intent, TransportReason},
    transcript::{Step, ToolResult, fold_message, project_history, text_message},
};
use vis_llm_providers::{
    canonical::{CanonicalRequest, Content, Message, MessageKind, Part, Role, Route, ToolCall},
    codec::{chat, messages, responses},
    presets::{ApiStyle, preset},
};

const ROUTES: [(&str, &str); 4] = [
    ("openai-codex", "gpt-6-luna"),
    ("anthropic", "claude-sonnet-5"),
    ("opencode-go", "deepseek-v4.1-flash"),
    ("lmstudio", "local"),
];

fn encode(route: &Route, messages: &[Message]) -> Vec<u8> {
    let preset = *preset(&route.provider).unwrap();
    let facts = preset.facts(None, preset.style, None, None);
    let request = CanonicalRequest {
        model: route.model.clone(),
        messages: messages.to_vec(),
        cache_key: Some("fixture".into()),
        ..Default::default()
    };
    match preset.style {
        ApiStyle::Messages => messages::build_request(&request, &facts),
        ApiStyle::Chat => chat::build_request(&request, &facts),
        ApiStyle::Responses => responses::build_request(&request, &facts),
        other => panic!("unexpected style {other:?}"),
    }
    .body
}

#[test]
fn a_mixed_fold_leaves_the_replayed_call_and_its_result_says_so() {
    let intent = Intent {
        issued_turn: 1,
        issued_iteration: Some(2),
        compaction: None,
        scopes: ["t1/i1".into()].into(),
        turns: Default::default(),
        gist: Some("Łódź checked".into()),
    };
    for (tool, code, kept) in [
        (
            "py3",
            "work()\nawait fold_session('t1/i1', 'Łódź checked')\nmore()",
            "work()\nmore()",
        ),
        (
            "py3",
            "await session.fold_session('t1/i1', 'Łódź checked')\nmore()",
            "more()",
        ),
        (
            "py3",
            "work(); await fold_session('t1/i1', '''Łódź checked'''); more()",
            "work(); more()",
        ),
        (
            "py3",
            r#"work(); print(await session.fold_session("t1/i1", """Łódź checked""")); more()"#,
            "work(); more()",
        ),
        (
            "eval",
            "(work)\n(println (fold-session \"t1/i1\" \"Łódź checked\"))\n(more)",
            "(work)\n(more)",
        ),
    ] {
        let source_key = if tool == "eval" { "source" } else { "code" };
        let call = ToolCall {
            id: "call_m".into(),
            name: tool.into(),
            input: json!({(source_key):code}),
        };
        let start = code.find("Łódź checked").unwrap();
        let span = start..start + "Łódź checked".len();
        let step: Step = serde_json::from_value(json!({
            "position": 2, "turn_position": 1, "input": [], "follow_up": [],
            "assistant": Message::new(Role::Assistant, vec![Content::ToolCall(call.clone()).into()]),
            "forms": [{"call": call, "code": code, "finished_at": 1, "result": ToolResult {
                fold_count: 1, fold_span: Some(span.clone()), stdout: Some("real result".into()), ..ToolResult::default()
            }}]
        })).unwrap();
        let mut first = step.clone();
        first.position = 1;
        let mut steps = [first, step];
        let before = steps[1].stored_calls();
        assert_eq!(before[0].fold_span, Some(span));
        let messages = project_history(&[], &steps, 1, None, std::slice::from_ref(&intent));
        let Content::ToolCall(sent) = &messages[1].parts[0].content else {
            panic!("missing call")
        };
        assert_eq!(sent.input, json!({(source_key): kept}));
        assert_eq!(steps[1].stored_calls(), before);
        let block = vis_engine::step_view::form_block("b".into(), 0, &steps[1].forms[0]);
        assert_eq!(block.code.value().unwrap(), &code);
        assert_eq!(
            messages,
            project_history(&[], &steps, 1, None, std::slice::from_ref(&intent))
        );
        let reasoning = Content::Thinking {
            text: "route reasoning".into(),
            signature: Some("signed".into()),
            redacted: false,
        };
        steps[1].assistant.parts.insert(0, reasoning.clone().into());
        for (provider, model) in ROUTES {
            let route = Route {
                provider: provider.into(),
                model: model.into(),
            };
            steps[1].assistant.origin = Some(route.clone().into());
            let signed =
                project_history(&[], &steps, 1, Some(&route), std::slice::from_ref(&intent));
            assert_eq!(signed[1].parts[0].content, reasoning);
            let wire = String::from_utf8(encode(&route, &signed)).unwrap();
            for value in [
                "Łódź checked",
                "folded t1/i1",
                "real result",
                "more",
                "route reasoning",
            ] {
                assert_eq!(wire.matches(value).count(), 1, "{provider}: {value}");
            }
            for gone in ["fold_session", "fold-session", "gist omitted"] {
                assert!(!wire.contains(gone), "{provider}: {gone}");
            }
        }
    }
}

fn finding(gist: &str) -> Intent {
    Intent {
        issued_turn: 2,
        issued_iteration: Some(2),
        compaction: Some(TransportReason::Overflow),
        scopes: ["t2/i1".into()].into(),
        turns: Default::default(),
        gist: Some(gist.into()),
    }
}

/// A call and its result. The store keeps no thinking and gives the call another name.
fn step(id: &str, thinking: Option<Content>) -> [Message; 2] {
    let call = Content::ToolCall(ToolCall {
        id: id.into(),
        name: "read".into(),
        input: json!({}),
    });
    let parts: Vec<Part> = thinking.into_iter().chain([call]).map(Into::into).collect();
    let result = Content::ToolResult {
        id: id.into(),
        text: "read result".into(),
        is_error: false,
    };
    [
        Message::new(Role::Assistant, parts).with_kind(MessageKind::ToolCall),
        Message::new(Role::User, vec![result.into()]).with_kind(MessageKind::ToolResult),
    ]
}

fn talk(steps: [Message; 2]) -> Vec<Message> {
    let mut messages = vec![
        text_message(Role::System, "fixed rules").with_kind(MessageKind::SystemInstruction),
        text_message(Role::User, "initial request").with_kind(MessageKind::UserRequest),
        fold_message(&finding("prior finding")).unwrap(),
    ];
    messages.extend(steps);
    messages.push(text_message(Role::Assistant, "done").with_kind(MessageKind::AssistantResponse));
    messages
}

/// A request after a rescue summary, with its answer.
fn rescue(route: &Route) -> Checkpoint {
    let thinking = Content::Thinking {
        text: "route reasoning".into(),
        signature: Some("signed".into()),
        redacted: false,
    };
    let mut steps = step("call_a", Some(thinking));
    steps[0].origin = Some(route.clone().into());
    Checkpoint {
        route: route.clone(),
        context: Namespace::from_material(&route.provider, "fixed rules"),
        at_ms: 1000,
        messages: talk(steps),
        ends: Vec::new(),
    }
}

fn target<'a>(route: &'a Route, prior: &'a Checkpoint) -> Target<'a> {
    Target {
        route,
        context: &prior.context,
        now_ms: 1001,
    }
}

#[test]
fn a_new_fold_keeps_the_signed_prefix_and_a_changed_one_cuts_it_there() {
    for (provider, model) in ROUTES {
        let route = Route {
            provider: provider.into(),
            model: model.into(),
        };
        let prior = rescue(&route);
        let mut history = talk(step("vis_t2_i2_0", None));
        let count = history.len();
        history.push(text_message(Role::User, "new request"));
        history.push(fold_message(&finding("fresh finding")).unwrap());
        let resumed = prior.resume(target(&route, &prior), &history).unwrap();
        assert_eq!(resumed.kept, count);
        let mut expected = prior.messages.clone();
        expected.extend_from_slice(&history[count..]);
        assert_eq!(
            encode(&route, &resumed.messages),
            encode(&route, &expected),
            "{provider}"
        );

        history[2] = fold_message(&finding("newer finding")).unwrap();
        let resumed = prior.resume(target(&route, &prior), &history).unwrap();
        assert_eq!(resumed.kept, 2, "{provider}");
        assert_eq!(resumed.messages, history);
    }
}

#[test]
fn resumed_rescue_keeps_wire_order_and_local_marks_private() {
    for (provider, model) in ROUTES {
        let route = Route {
            provider: provider.into(),
            model: model.into(),
        };
        let prior = rescue(&route);
        let saved: Checkpoint = serde_json::from_value(json!(prior)).unwrap();
        let mut next =
            text_message(Role::User, "current request").with_kind(MessageKind::UserRequest);
        next.parts.push(
            Content::Image {
                url: "data:image/png;base64,bmV3".into(),
                detail: None,
            }
            .into(),
        );
        let mut history = talk(step("vis_t2_i2_0", None));
        history.push(next);
        let resumed = |from: &Checkpoint| {
            let resumed = from.resume(target(&route, &prior), &history);
            resumed.unwrap().messages
        };
        let messages = resumed(&saved);
        let bytes = encode(&route, &messages);
        assert_eq!(bytes, encode(&route, &resumed(&prior)), "{provider}");
        // Removing every local mark cannot change one byte of provider input.
        let plain: Vec<Message> = serde_json::from_value(json!(messages)).unwrap();
        assert_eq!(bytes, encode(&route, &plain), "{provider}");
        let body: Value = serde_json::from_slice(&bytes).unwrap();
        check_wire(provider, &body);
        let before: Value = serde_json::from_slice(&encode(&route, &prior.messages)).unwrap();
        let key = if provider == "openai-codex" {
            "input"
        } else {
            "messages"
        };
        let prefix = before[key].as_array().unwrap();
        assert!(
            body[key].as_array().unwrap().starts_with(prefix),
            "{provider}"
        );
        let other_provider = if provider == "anthropic" {
            "lmstudio"
        } else {
            "anthropic"
        };
        for foreign in [
            Route {
                model: "other".into(),
                ..route.clone()
            },
            Route {
                provider: other_provider.into(),
                ..route.clone()
            },
        ] {
            assert_eq!(
                saved.resume(target(&foreign, &prior), &history),
                Err(Miss::Route)
            );
            let fallback = String::from_utf8(encode(&foreign, &messages)).unwrap();
            assert!(!fallback.contains("route reasoning") && !fallback.contains("signed"));
            assert_eq!(fallback.matches("call_a").count(), 2);
        }
    }
}

fn check_wire(provider: &str, body: &Value) {
    let rows = match provider {
        "openai-codex" => {
            assert_eq!(body["instructions"], "fixed rules");
            let rows = body["input"].as_array().unwrap();
            assert_eq!(rows[2]["type"], "reasoning");
            assert_eq!(rows[3]["type"], "function_call");
            assert_eq!(rows[4]["type"], "function_call_output");
            assert_eq!(rows[3]["call_id"], "call_a");
            assert_eq!(rows[4]["call_id"], "call_a");
            assert_eq!(rows[6]["content"][1]["type"], "input_image");
            rows.as_slice()
        }
        "opencode-go" => {
            let rows = body["messages"].as_array().unwrap();
            assert_eq!(rows[0], json!({"role":"system","content":"fixed rules"}));
            let rows = &rows[1..];
            assert_eq!(rows[2]["role"], "assistant");
            assert_eq!(rows[2]["reasoning_content"], "route reasoning");
            assert_eq!(rows[2]["tool_calls"][0]["id"], "call_a");
            assert_eq!(rows[3]["role"], "tool");
            assert_eq!(rows[3]["tool_call_id"], "call_a");
            assert_eq!(rows[5]["content"][1]["type"], "image_url");
            rows
        }
        "anthropic" | "lmstudio" => {
            assert_eq!(body["system"], "fixed rules");
            let rows = body["messages"].as_array().unwrap();
            assert_eq!(rows[2]["role"], "assistant");
            assert_eq!(rows[2]["content"][0]["type"], "thinking");
            assert_eq!(rows[2]["content"][0]["signature"], "signed");
            assert_eq!(rows[2]["content"][1]["id"], "call_a");
            assert_eq!(rows[3]["role"], "user");
            assert_eq!(rows[3]["content"][0]["tool_use_id"], "call_a");
            assert_eq!(rows[5]["content"][1]["type"], "image");
            rows.as_slice()
        }
        _ => unreachable!(),
    };
    assert_eq!(rows[0]["role"], "user");
    assert!(rows[0].to_string().contains("initial request"));
    assert_eq!(rows[1]["role"], "user");
    assert!(rows[1].to_string().contains("[Working memory: t2/i1]"));
    assert_eq!(rows[rows.len() - 2]["role"], "assistant");
    let last = rows.last().unwrap();
    assert_eq!(last["role"], "user");
    assert!(last.to_string().contains("current request") && last.to_string().contains("bmV3"));
    for token in ["prior finding", "route reasoning", "read result"] {
        assert_eq!(
            body.to_string().matches(token).count(),
            1,
            "{provider}: {token}"
        );
    }
}
