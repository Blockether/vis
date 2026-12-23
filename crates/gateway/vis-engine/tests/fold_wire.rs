//! Exercise real provider encoders without opening a connection.
use serde_json::{Value, json};
use vis_engine::{
    cache::{Checkpoint, Completion, Miss, Namespace, Pending, Resume, Standing},
    fold::{Intent, TransportReason},
    transcript::{Step, ToolResult, fold_message, project_history, text_message},
};
use vis_llm_providers::{
    canonical::{CanonicalRequest, Content, Message, MessageKind, Role, Route, ToolCall},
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
fn mixed_fold_changes_only_the_gist_in_the_replayed_call() {
    let intent = Intent {
        issued_turn: 1,
        issued_iteration: Some(2),
        compaction: None,
        scopes: ["t1/i1".into()].into(),
        turns: Default::default(),
        gist: Some("Łódź checked".into()),
    };
    for (tool, code) in [
        (
            "py3",
            "work()\nawait fold_session('t1/i1', 'Łódź checked')\nmore()",
        ),
        (
            "py3",
            "await session.fold_session('t1/i1', 'Łódź checked')\nmore()",
        ),
        (
            "py3",
            "work(); await fold_session('t1/i1', '''Łódź checked'''); more()",
        ),
        (
            "py3",
            r#"work(); print(await session.fold_session("t1/i1", """Łódź checked""")); more()"#,
        ),
        (
            "eval",
            "(work)\n(println (fold-session \"t1/i1\" \"Łódź checked\"))\n(more)",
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
        let before = steps[1].stored_forms();
        assert_eq!(before[0]["vis/fold-span"], json!(span));
        let messages = project_history(&[], &steps, 1, None, std::slice::from_ref(&intent));
        let Content::ToolCall(sent) = &messages[1].parts[0].content else {
            panic!("missing call")
        };
        assert_eq!(
            sent.input,
            json!({(source_key):code.replace("Łódź checked", "[gist omitted]")})
        );
        assert_eq!(steps[1].stored_forms(), before);
        assert_eq!(
            vis_engine::step_view::from_step("turn", &steps[1])["blocks"][0]["code"],
            code
        );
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
            steps[1].assistant.origin = Some(route.clone());
            let signed =
                project_history(&[], &steps, 1, Some(&route), std::slice::from_ref(&intent));
            assert_eq!(signed[1].parts[0].content, reasoning);
            let wire = String::from_utf8(encode(&route, &signed)).unwrap();
            for value in [
                "Łódź checked",
                "[gist omitted]",
                "real result",
                "more",
                "route reasoning",
            ] {
                assert_eq!(wire.matches(value).count(), 1, "{provider}: {value}");
            }
        }
    }
}

fn rescue(route: &Route) -> Checkpoint {
    let intent = Intent {
        issued_turn: 2,
        issued_iteration: Some(2),
        compaction: Some(TransportReason::Overflow),
        scopes: ["t2/i1".into()].into(),
        turns: Default::default(),
        gist: Some("prior finding".into()),
    };
    let mut call = Message::new(
        Role::Assistant,
        vec![
            Content::Thinking {
                text: "route reasoning".into(),
                signature: Some("signed".into()),
                redacted: false,
            }
            .into(),
            Content::ToolCall(ToolCall {
                id: "call_a".into(),
                name: "read".into(),
                input: json!({}),
            })
            .into(),
        ],
    )
    .with_kind(MessageKind::ToolCall);
    call.origin = Some(route.clone());
    let result = Message::new(
        Role::User,
        vec![
            Content::ToolResult {
                id: "call_a".into(),
                text: "read result".into(),
                is_error: false,
            }
            .into(),
        ],
    )
    .with_kind(MessageKind::ToolResult);
    let messages = vec![
        text_message(Role::System, "fixed rules").with_kind(MessageKind::SystemInstruction),
        text_message(Role::User, "initial request").with_kind(MessageKind::UserRequest),
        fold_message(&intent).unwrap(),
        call,
        result,
    ];
    Checkpoint {
        route: route.clone(),
        prompt_cache_context: Namespace::from_material(&route.provider, "fixed rules"),
        weights: vec![1; messages.len()],
        messages,
        input_tokens: 100,
        at_ms: 1000,
        completed_turn: Completion {
            turn_position: 2,
            stable_message_count: 1,
            summaries: vec![intent],
            canonical_tail: vec![
                text_message(Role::Assistant, "done").with_kind(MessageKind::AssistantResponse),
            ],
        },
        standing_ctx: Standing {
            block: String::new(),
            baseline: Default::default(),
        },
    }
}

#[test]
fn current_folds_keep_the_signed_prefix_but_history_edits_drop_it() {
    for (provider, model) in ROUTES {
        let route = Route {
            provider: provider.into(),
            model: model.into(),
        };
        let prior = std::sync::Arc::new(rescue(&route));
        let mut pending = Pending {
            prior: Some(prior.clone()),
            turn_position: 3,
            stable_count: 1,
            history_end: 2,
            summaries: prior.completed_turn.summaries.clone(),
            base: CanonicalRequest {
                messages: vec![
                    prior.messages[0].clone(),
                    text_message(Role::User, "rebuilt history without signatures"),
                ],
                ..Default::default()
            }
            .into(),
            standing: prior.standing_ctx.clone(),
        };
        let mut canonical = pending.base.messages.clone();
        canonical.push(text_message(Role::User, "new request"));
        let current = Intent {
            issued_turn: 3,
            issued_iteration: Some(3),
            compaction: None,
            scopes: ["t3/i1".into(), "t3/i2".into()].into(),
            turns: Default::default(),
            gist: Some("fresh finding".into()),
        };
        canonical.push(fold_message(&current).unwrap());
        let carry = |pending: &Pending| {
            pending
                .verify(&canonical)?
                .carry(&route, &prior.prompt_cache_context, 1001, 200)
        };
        pending.summaries.push(current);
        let messages = carry(&pending).expect("only this turn changed");
        let mut expected = prior.messages.clone();
        expected.extend(prior.completed_turn.canonical_tail.clone());
        expected.extend_from_slice(&canonical[pending.history_end..]);
        assert_eq!(
            encode(&route, &messages),
            encode(&route, &expected),
            "{provider}"
        );

        pending.summaries[1].scopes.insert("t2/i2".into());
        assert!(carry(&pending).is_none());
        pending.summaries[1].scopes.remove("t2/i2");
        pending.summaries[1].turns.insert(1);
        assert!(carry(&pending).is_none());
        pending.summaries[1].turns.clear();
        pending.summaries.remove(0);
        assert!(carry(&pending).is_none());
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
        let saved = Checkpoint::from_stored(&prior.to_stored().unwrap()).unwrap();
        let mut next =
            text_message(Role::User, "current request").with_kind(MessageKind::UserRequest);
        next.parts.push(
            Content::Image {
                url: "data:image/png;base64,bmV3".into(),
                detail: None,
            }
            .into(),
        );
        let resume = Resume {
            route: &route,
            context: &prior.prompt_cache_context,
            now_ms: 1001,
            ttl_ms: 100,
            turn_position: 3,
            summaries: &prior.completed_turn.summaries,
            stable: &prior.messages[..1],
            turn_input: &[next],
        };
        let messages = saved.resume(resume).unwrap();
        let bytes = encode(&route, &messages);
        assert_eq!(
            bytes,
            encode(&route, &prior.resume(resume).unwrap()),
            "{provider}"
        );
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
                saved.resume(Resume {
                    route: &foreign,
                    ..resume
                }),
                Err(Miss::Route)
            );
            let fallback = String::from_utf8(encode(&foreign, &messages)).unwrap();
            assert!(!fallback.contains("route reasoning") && !fallback.contains("signed"));
            assert_eq!(fallback.matches("call_a").count(), 2);
        }
        let mut changed = prior.completed_turn.summaries.clone();
        changed[0].gist = Some("newer finding".into());
        assert_eq!(
            saved.resume(Resume {
                summaries: &changed,
                ..resume
            }),
            Err(Miss::Folds)
        );
        let mut rebuilt = messages;
        rebuilt[2] = fold_message(&changed[0]).unwrap();
        let updated = String::from_utf8(encode(&route, &rebuilt)).unwrap();
        let original = String::from_utf8(bytes).unwrap();
        assert_eq!(
            original.split_once("prior finding").unwrap().0,
            updated.split_once("newer finding").unwrap().0
        );
        assert!(!updated.contains("prior finding"));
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
