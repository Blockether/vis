use super::*;
use serde_json::json;

#[test]
fn a_title_that_arrives_after_the_project_changes_is_not_saved() {
    use std::{
        pin::Pin,
        sync::atomic::{AtomicBool, Ordering},
        task::{Context, Waker},
    };
    use vis_gateway_core::{
        Config, Ports,
        ports::Readiness,
        services::Services,
        store::{Store, StoreFuture},
        testing::{CountedIds, InlineSpawner, ManualClock},
    };
    use vis_llm_providers::{canonical::StreamFailure, ports::BoxFuture};

    #[derive(Default)]
    struct Titles {
        moved: AtomicBool,
        written: Lock<Vec<String>>,
    }
    impl Store for Titles {
        fn session_auto_title(&self, _: String, title: String, _: u64) -> StoreFuture<'_, bool> {
            Box::pin(async move {
                self.written.lock().push(title);
                Ok(true)
            })
        }
    }
    struct Answer(bool);
    impl Provider for Answer {
        fn request(
            &self,
            _: CallRequest,
        ) -> BoxFuture<'_, Result<Pin<Box<dyn crate::driver::ProviderStream>>, StreamFailure>>
        {
            Box::pin(async {
                Ok(Box::pin(Self(false)) as Pin<Box<dyn crate::driver::ProviderStream>>)
            })
        }
    }
    impl crate::driver::ProviderStream for Answer {
        fn poll_frame(
            mut self: Pin<&mut Self>,
            _: &mut Context<'_>,
        ) -> Poll<Option<ProviderFrame>> {
            if !self.0 {
                self.0 = true;
                return Poll::Pending;
            }
            Poll::Ready(Some(ProviderFrame::Reply(Box::new(FinalResponse {
                parts: vec![
                    Content::Text {
                        text: r#"{"title":"Late title"}"#.into(),
                    }
                    .into(),
                ]
                .into(),
                ..FinalResponse::default()
            }))))
        }
    }
    let titles = Arc::new(Titles::default());
    let gw = Arc::new(Gateway::with_services(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: titles.clone(),
            ..Services::default()
        },
    ));
    let titler = Titler {
        provider: Arc::new(Answer(false)),
        fleet: vec![vis_llm_providers::router::Provider {
            id: "openai".into(),
            label: String::new(),
            base_url: None,
            models: vec![vis_llm_providers::catalog::Model {
                name: "gpt-6-luna".into(),
                ..Default::default()
            }]
            .into(),
            reachable: true,
            available: true,
            managed: false,
            shared: None,
            reasoning_level: None,
            reasoning_effort: None,
            accounts: Vec::new(),
        }],
    };
    let titling = Arc::new(Titling::default());
    let access = titles.clone();
    let mut work = pin!(titling.after_turn(
        gw,
        Some(titler),
        ("sid".into(), 0),
        "…".into(),
        String::new(),
        move |_, _| { !access.moved.load(Ordering::SeqCst) }
    ));
    let mut cx = Context::from_waker(Waker::noop());
    assert!(work.as_mut().poll(&mut cx).is_pending());
    titles.moved.store(true, Ordering::SeqCst);
    assert!(work.as_mut().poll(&mut cx).is_ready());
    assert!(
        titles
            .written
            .lock()
            .iter()
            .all(|title| title != "Late title")
    );
}

#[test]
fn next_prompt_is_short_optional_and_not_a_command() {
    for model in ["gpt-6-luna", "claude-haiku-5-5", "deepseek-v4-flash"] {
        assert!(small_model(model));
    }
    assert!(!small_model("claude-opus-5-5"));
    assert_eq!(
        suggestion(r#"{"suggestion":" Dodaj testy "}"#).as_deref(),
        Some("Dodaj testy")
    );
    let limit = "ę".repeat(240);
    assert_eq!(
        suggestion(&json!({"suggestion":limit}).to_string()),
        Some(limit)
    );
    for text in ["", " /quit", "!echo", "a\nb", &"a".repeat(241)] {
        assert_eq!(suggestion(&json!({"suggestion":text}).to_string()), None);
    }
    assert_eq!(suggestion(r#"{"suggestion":null}"#), None);
}

#[test]
fn sanitize_keeps_the_first_real_line() {
    for (raw, want) in [
        ("```text\nRust gateway port\n```", Some("Rust gateway port")),
        ("Title: \"Fix the queue.\"", Some("Fix the queue")),
        ("  new TITLE —  **Plan B**  ", Some("Plan B")),
        ("\n\n```\n# Heading -- \n", Some("Heading")),
        ("titles: many", Some("titles: many")),
        ("Untitled Session", None),
        ("  ...  ", None),
        ("", None),
    ] {
        assert_eq!(sanitize(raw).as_deref(), want, "{raw:?}");
    }
    let long = format!("{}😀tail", "a".repeat(79));
    assert_eq!(sanitize(&long), Some("a".repeat(79)));
    assert_eq!(sanitize(&"b".repeat(90)), Some("b".repeat(80)));
}

#[test]
fn local_titles_follow_the_mode() {
    let mode = |mode: &str| Settings::of(&json!({"titling":{"mode":mode}}));
    let request = "Fix 123e4567-e89b-12d3-a456-426614174000 now! Then the rest.\nMore";
    assert_eq!(
        local_title(&Settings::default(), request).as_deref(),
        Some("Fix   now!")
    );
    assert_eq!(
        local_title(
            &mode("first_words"),
            "one two-three it's 4 five six seven eight"
        )
        .as_deref(),
        Some("one two-three it's 4 five six seven")
    );
    assert_eq!(
        local_title(&Settings::default(), "?! ...").as_deref(),
        Some("?!")
    );
    assert_eq!(local_title(&Settings::default(), " ... ").as_deref(), None);
    assert_eq!(
        local_title(
            &Settings::default(),
            "x123e4567-e89b-12d3-a456-426614174000"
        )
        .as_deref(),
        Some("x123e4567-e89b-12d3-a456-426614174000")
    );
    assert_eq!(
        local_title(&Settings::default(), "hello").as_deref(),
        Some("hello")
    );
}

#[test]
fn the_source_drops_commands_fences_and_image_tokens() {
    let only = "```vis-image\n/tmp/clip-1.png\n```";
    let open = "```vis-image\n/tmp/a.png\n````\nstill open";
    for (input, expected) in [
        ("/new-session  Plan the port", "Plan the port"),
        ("/new-session", "/new-session"),
        ("/usr/bin/foo is slow", "/usr/bin/foo is slow"),
        (
            "[IMAGE:abcdefghijkl] [IMAGE:mnopqrstuvwx]",
            "Image attachment",
        ),
        (
            "Look at [IMAGE:abcdefghijkl] [IMAGE:bad]",
            "Look at   [IMAGE:bad]",
        ),
        (
            "Check this\n```vis-image\n/tmp/clip-1.png\nimage/png\n```\nplease",
            "Check this\n\n\nplease",
        ),
        (only, only),
        (open, open),
    ] {
        assert_eq!(title_source(input), expected, "{input:?}");
    }
}

#[test]
fn settings_and_routes_follow_the_titling_block() {
    let settings = Settings::of(
        &json!({"titling":{"mode":" LLM ","provider":" zai-coding-plan ","model":""}}),
    );
    assert_eq!(settings.mode(), TitleMode::Llm);
    assert_eq!(settings.provider.as_deref(), Some("zai-coding-plan"));
    assert_eq!(settings.model, None);
    assert_eq!(Settings::of(&json!({"titling":"x"})).mode(), TitleMode::Llm);
    for (word, mode) in [
        (" Disabled ", TitleMode::Disabled),
        ("no-such-mode", TitleMode::FirstSentence),
    ] {
        let settings = Settings::of(&json!({"titling":{"mode":word}}));
        assert_eq!(settings.mode(), mode, "{word}");
    }
    let odd = Settings::of(&json!({"titling":{"mode":null,"provider":5,"model":["a"],"x":1}}));
    assert_eq!(odd.mode(), TitleMode::Llm);
    assert_eq!(odd.provider.as_deref(), Some("5"));
    assert_eq!(odd.model.as_deref(), Some("[\"a\"]"));
    let model = |name: &str, input: f64| vis_llm_providers::catalog::Model {
        name: name.into(),
        pricing: Some(vis_contract::provider::Pricing::new(input, 0.0)),
        ..Default::default()
    };
    let provider = |id: &str| vis_llm_providers::router::Provider {
        id: id.into(),
        label: String::new(),
        base_url: None,
        models: vec![model("big", 0.0), model("gpt-6-luna", 1.0)].into(),
        reachable: true,
        available: true,
        managed: false,
        shared: None,
        reasoning_level: None,
        reasoning_effort: None,
        accounts: Vec::new(),
    };
    use tests_support::Silent;
    let titler = Titler {
        provider: Arc::new(Silent),
        fleet: vec![
            provider("openai"),
            provider("github-copilot"),
            provider("zai-coding-plan"),
        ],
    };
    let route = |p: &str, m: &str| Route {
        provider: p.into(),
        model: m.into(),
    };
    assert_eq!(
        title_route(&titler, &Settings::default()),
        Some(route("zai-coding-plan", "gpt-6-luna"))
    );
    assert_eq!(
        title_route(&titler, &settings),
        Some(route("zai-coding-plan", "gpt-6-luna"))
    );
    let pinned = Settings::of(&json!({"titling":{"provider":"openai","model":"big"}}));
    assert_eq!(title_route(&titler, &pinned), None);
    assert!(title_call(&titler, &pinned, "sid", "hello", None, "").is_none());
    let plain = Titler {
        provider: Arc::new(Silent),
        fleet: vec![provider("openai")],
    };
    assert_eq!(
        title_route(&plain, &Settings::default()),
        Some(route("openai", "gpt-6-luna"))
    );
}

#[test]
fn the_title_is_the_json_field_of_the_answer() {
    assert_eq!(
        json_title("```json\n{\"title\": \"Queue repair\"}\n```").as_deref(),
        Some("Queue repair")
    );
    assert_eq!(json_title("Queue repair"), None);
    for loose in [
        "{title: \"Queue repair\"}",
        "{ 'title': 'Queue repair', }",
        "{\n  title: Queue repair,\n}",
        "{note: \"x\", title: \"Queue repair\"}",
    ] {
        assert_eq!(
            json_title(loose).as_deref(),
            Some("Queue repair"),
            "{loose}"
        );
    }
    assert_eq!(json_title("{\"name\":\"x\"}"), None);
}

#[test]
fn the_title_model_is_the_cheapest_then_the_fastest() {
    let model = |name: &str, price: Option<f64>| vis_llm_providers::catalog::Model {
        name: name.into(),
        pricing: price.map(|p| vis_contract::provider::Pricing::new(p, p)),
        ..Default::default()
    };
    let titler = |models: Vec<vis_llm_providers::catalog::Model>| Titler {
        provider: Arc::new(tests_support::Silent),
        fleet: vec![vis_llm_providers::router::Provider {
            id: "zai-coding-plan".into(),
            label: String::new(),
            base_url: None,
            models: models.into(),
            reachable: true,
            available: true,
            managed: false,
            shared: None,
            reasoning_level: None,
            reasoning_effort: None,
            accounts: Vec::new(),
        }],
    };
    let pick = |models| title_route(&titler(models), &Settings::default()).map(|r| r.model);
    assert_eq!(
        pick(vec![
            model("free-unknown", None),
            model("claude-opus-4.8", Some(1.0)),
            model("claude-haiku-4-5", Some(1.0)),
            model("glm-5.1", Some(1.0)),
        ])
        .as_deref(),
        Some("claude-haiku-4-5")
    );
    assert_eq!(
        pick(vec![
            model("glm-5.1", Some(1.0)),
            model("glm-5.2", Some(1.0))
        ])
        .as_deref(),
        None
    );
    assert_eq!(
        pick(vec![
            model("claude-opus-4.8", Some(0.0)),
            model("gpt-6-luna", None)
        ])
        .as_deref(),
        Some("gpt-6-luna")
    );
    assert_eq!(speed::rank("claude-opus-4.8"), 1);
    assert_eq!(speed::rank("gemini-9-flash"), 3);
    assert_eq!(speed::rank("o9-thinking"), 1);
    assert_eq!(speed::rank("unknown"), 2);
}

mod tests_support {
    use super::*;
    pub(super) struct Silent;
    impl crate::driver::Provider for Silent {
        fn request(
            &self,
            _: CallRequest,
        ) -> vis_llm_providers::ports::BoxFuture<
            '_,
            Result<
                std::pin::Pin<Box<dyn crate::driver::ProviderStream>>,
                vis_llm_providers::canonical::StreamFailure,
            >,
        > {
            unreachable!("Route choice sends nothing.")
        }
    }
}

/// Another account or model has no cache of the conversation.
#[test]
fn a_suggestion_asks_the_route_and_the_account_that_answered() {
    let route = |model: &str| Route {
        provider: "openai-codex".into(),
        model: model.into(),
    };
    let mut call = background_call(
        "turn".into(),
        Some(route("first")),
        TurnFeatures::default(),
        Vec::new(),
    );
    let features = json!({"model_priority":[{"provider":"openai-codex","model":"first"}],
        "prefer_providers":["zai"],"pin_account":"a","thinking_display":"omitted"});
    call.turn_features = serde_json::from_value(features).unwrap();
    for (account, pinned) in [(Some("b"), json!("b")), (None, Value::Null)] {
        let mut reply = FinalResponse {
            route: Some(route("second")),
            ..FinalResponse::default()
        };
        reply.continuation.account = account.map(str::to_owned);
        let sample = ThreadSample::from_reply(&call, &reply).unwrap();
        let sent = sample.prediction("t1");
        assert_eq!(sent.route, reply.route);
        let mut expected =
            json!({"provider_fallback":false,"retry":false,"thinking_display":"omitted"});
        if !pinned.is_null() {
            expected["pin_account"] = pinned;
        }
        assert_eq!(json!(sent.turn_features), expected);
    }
}
