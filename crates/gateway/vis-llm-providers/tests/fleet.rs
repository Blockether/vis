use serde_json::json;
use std::sync::Arc;
use vis_contract::{
    config::DefaultModels,
    provider::{
        AuthState, AuthStatus, LimitsReport, RecordingInput, ReportError, ReportErrorData,
        ReportStatus, ResetCreditsStatus,
    },
};
use vis_llm_providers::ports::Header;
use vis_llm_providers::{
    catalog::{CODEX_MODELS, Catalog, Model, model_request, parse_models},
    limits::{empty_report, parse_usage, present_report, rate_windows, reset_credit_detail},
    presets::{ApiStyle, PRESETS, effective_base, picker, preset},
    router::{
        Accounts, Admission, Health, Listed, Pick, Probe, ProbeCache, ProbeKey, Provider,
        RoutePolicy, VERDICT_FRESH_MS, candidates, fleet_row, model_key, selections,
    },
};
use vis_testkit::assert_schema;

#[test]
fn every_format_word_of_the_config_schema_names_an_api() {
    let root = vis_testkit::current_workspace().unwrap();
    let text = std::fs::read(root.join("contract/schema/config.json")).unwrap();
    let schema: serde_json::Value = serde_json::from_slice(&text).unwrap();
    let formats = schema["$defs"]["apiStyle"]["oneOf"].as_array().unwrap();
    assert_eq!(formats.len(), 4);
    for format in formats {
        for word in format["enum"].as_array().unwrap() {
            let word = word.as_str().unwrap();
            for word in [word.to_owned(), word.to_uppercase()] {
                let style = ApiStyle::from_word(&word).map(ApiStyle::wire);
                assert_eq!(style, format["x-vis-runtime"].as_str(), "{word}");
            }
        }
    }
    assert_eq!(ApiStyle::from_word("other"), None);
}

#[test]
fn picker_and_model_metadata_have_contract_shape() {
    assert_eq!(PRESETS.len(), 37);
    let rows = json!(picker(&["openai", "github-copilot"]));
    assert_schema("gateway", "provider_presets", &rows);
    let rows = rows["presets"].as_array().unwrap();
    assert_eq!(rows.len(), PRESETS.len() - 2);
    assert_eq!(rows[0]["id"], "anthropic");
    assert_eq!(rows[11]["id"], "mistral");
    assert_eq!(rows[12]["id"], "opencode-go");
    let alibaba = *preset("alibaba-token-plan").unwrap();
    let catalog = Catalog::default();
    let m = catalog.lookup(alibaba, "qwen3.8-max");
    assert_eq!(m.context, Some(1_000_000));
    assert_eq!(m.output_limit, Some(131_072));
    let openai = *preset("openai").unwrap();
    let m = catalog.lookup(openai, "gpt-6.2-sol");
    assert_eq!(m.style, Some(ApiStyle::Responses));
    assert_eq!(
        m.detail(Some(openai)).reasoning_effort_options,
        ["low", "medium", "high", "xhigh", "max"]
    );
    assert_schema(
        "provider",
        "model",
        &json!(m.wire(
            openai,
            true,
            true,
            &empty_report("openai", ReportStatus::Unsupported, 17),
        )),
    );
    let anthropic = *preset("anthropic").unwrap();
    let haiku = catalog.lookup(anthropic, "claude-haiku-5-5");
    assert_schema("provider", "pricing", &json!(haiku.pricing.unwrap()));
}

#[test]
fn listing_uses_vendor_path_and_live_caps() {
    let lm = *preset("lmstudio").unwrap();
    let facts = lm.facts(
        Some("http://localhost:9000/v1/"),
        ApiStyle::Messages,
        None,
        None,
    );
    assert_eq!(facts.headers.get(Header::ApiKey).unwrap(), "lmstudio");
    assert_eq!(
        model_request(lm, &facts, None).unwrap().url,
        "http://localhost:9000/api/v0/models"
    );
    let body = json!({"data":[{"id":"local-id","loaded_context_length":16000,"max_context_length":262144,"capabilities":["vision","tool_use"],"state":"loaded"}]});
    let rows = parse_models(lm.catalog, 200, &body.to_string()).unwrap();
    assert_eq!(rows[0].context, Some(16000));
    assert_eq!(rows[0].vision, Some(true));
    assert_eq!(rows[0].loaded, Some(true));
    let cp = *preset("github-copilot").unwrap();
    let token_base = "https://api.business.githubcopilot.com/v1";
    assert_eq!(
        effective_base(cp, Some(cp.base_url), Some(token_base)),
        token_base
    );
    assert_eq!(
        effective_base(cp, Some("https://custom.test/"), Some(token_base)),
        "https://custom.test"
    );
    assert_eq!(
        model_request(
            cp,
            &cp.facts(Some(token_base), ApiStyle::Messages, Some("stub"), None),
            None
        )
        .unwrap()
        .url,
        "https://api.business.githubcopilot.com/models"
    );
    let rows=parse_models(cp.catalog,200,&json!({"data":[{"id":"new-model","supported_endpoints":["/v1/responses"]},{"id":"gpt-5.2-codex"},{"id":"other-model","supported_endpoints":["/chat/completions"]}]}).to_string()).unwrap();
    assert_eq!(
        cp.model_style(&rows[0].name, rows[0].style, &rows[0].endpoints),
        ApiStyle::Responses
    );
    assert!(rows[0].visible(cp));
    assert!(!rows[1].visible(cp));
    assert!(!rows[2].visible(cp));
    let p = *preset("openai-codex").unwrap();
    assert!(
        model_request(p, &p.facts(None, p.style, Some("test"), Some("acct")), None)
            .unwrap()
            .url
            .ends_with("/codex/models?client_version=1.0.0")
    );
}

// Reported: the Anthropic subscription showed "Limits are temporarily unavailable."
// The model probe had no anthropic-version header, so Anthropic answered 400.
#[test]
fn anthropic_model_probe_sends_api_version() {
    for id in ["anthropic", "anthropic-coding-plan"] {
        let p = *preset(id).unwrap();
        let facts = p.facts(None, p.style, Some("sk-ant-oat-test"), None);
        let request = model_request(p, &facts, None).unwrap();
        assert_eq!(request.url, "https://api.anthropic.com/v1/models");
        assert_eq!(
            request.headers.get(Header::AnthropicVersion).unwrap(),
            "2023-06-01"
        );
    }
}

fn row(provider: &Provider) -> serde_json::Value {
    let status = AuthStatus::new(AuthState::Verified, true);
    let limits = empty_report(&provider.id, ReportStatus::Unsupported, 17);
    json!(fleet_row(provider, None, None, status, limits))
}

fn provider(id: &str, models: &[&str]) -> Provider {
    Provider {
        id: id.into(),
        label: id.into(),
        models: Arc::new(models.iter().map(|name| Model::from_name(*name)).collect()),
        reachable: true,
        available: true,
        ..Provider::default()
    }
}

#[test]
fn qualified_model_and_literal_slash_keep_the_correct_route() {
    let fleet = [
        provider("openai", &["one", "two"]),
        provider("openrouter", &["first", "openai/two"]),
        provider("mistral", &["other"]),
    ];
    let defaults = DefaultModels {
        default_provider: Some("openrouter".into()),
        default_model: Some("openai/two".into()),
        fallback_provider: Some("mistral".into()),
        fallback_model: Some("bad".into()),
    };
    let pick = Pick {
        provider: "openrouter".into(),
        account: None,
        model: "openai/two".into(),
    };
    assert_eq!(selections(&fleet, &defaults).0.as_ref(), Some(&pick));
    let ordered = candidates(&fleet, &defaults, &RoutePolicy::default());
    assert_eq!(ordered[0], pick);
    assert_eq!(ordered[1].provider, "mistral");
    let ordered = candidates(
        &fleet,
        &defaults,
        &RoutePolicy {
            fallback: Some(false),
            pin: Some(&pick),
            ..RoutePolicy::default()
        },
    );
    assert_eq!(ordered, vec![pick]);
    let (main, fallback) = selections(
        &fleet,
        &DefaultModels {
            default_provider: Some("openrouter".into()),
            default_model: Some("openai/one".into()),
            fallback_provider: Some("openai".into()),
            ..DefaultModels::default()
        },
    );
    assert_eq!(main.unwrap().provider, "openai");
    assert!(fallback.is_none());
}

#[test]
fn custom_models_need_no_capability_declaration_to_offer_tools() {
    let mut custom = provider("private-api", &["unknown", "never", "yes"]);
    Arc::make_mut(&mut custom.models)[1].tool_call = Some(false);
    Arc::make_mut(&mut custom.models)[2].tool_call = Some(true);
    let registered = provider("openai", &["unknown"]);
    let fleet = [custom, registered];
    let ordered = candidates(
        &fleet,
        &DefaultModels::default(),
        &RoutePolicy {
            needs_tools: true,
            ..RoutePolicy::default()
        },
    );
    assert_eq!(
        ordered.iter().map(|p| p.model).collect::<Vec<_>>(),
        ["unknown", "yes"]
    );
    assert!(ordered.iter().all(|p| p.provider == "private-api"));
}

fn probe_key(model: &str) -> ProbeKey {
    ProbeKey {
        models: vec![model.into()],
        ..ProbeKey::default()
    }
}

/// A plain read of the fleet asked every provider each time, so it took as long as the
/// slowest one.
#[test]
fn a_recent_probe_asks_again_after_a_bad_check_or_a_long_time() {
    let definition = probe_key("one");
    let mut cache = ProbeCache::default();
    let recent =
        |cache: &ProbeCache, now| cache.needs_probe("openai", &definition, Probe::Recent, now);
    assert!(recent(&cache, 5));
    cache.record(
        "openai".into(),
        definition.clone(),
        AuthStatus::new(AuthState::Verified, true),
        5,
    );
    assert!(!recent(&cache, 5));
    assert!(!recent(&cache, 4 + VERDICT_FRESH_MS));
    assert!(recent(&cache, 5 + VERDICT_FRESH_MS));
    assert!(cache.needs_probe("openai", &probe_key("two"), Probe::Recent, 5));
    use AuthState::{Degraded, Rejected, SignedOut, Unverified};
    for state in [Rejected, Degraded, Unverified, SignedOut] {
        cache.record(
            "openai".into(),
            definition.clone(),
            AuthStatus::new(state, false),
            5,
        );
        assert!(recent(&cache, 5), "{state:?}");
    }
}

#[test]
fn changed_probe_keeps_verdict_for_same_definition_until_auth_change() {
    let definition = probe_key("one");
    let status = AuthStatus::new(AuthState::Verified, true);
    let mut cache = ProbeCache::default();
    assert!(cache.needs_probe("openai", &definition, Probe::Changed, 0));
    cache.record("openai".into(), definition.clone(), status.clone(), 0);
    assert!(!cache.needs_probe("openai", &definition, Probe::Changed, 0));
    assert!(cache.needs_probe("openai", &definition, Probe::Live, 0));
    assert!(cache.needs_probe("openai", &probe_key("two"), Probe::Changed, 0));
    assert!(!cache.needs_probe("openai", &ProbeKey::default(), Probe::Cached, 0));
    assert_eq!(cache.cached("openai"), Some(&status));
    cache.forget("openai");
    assert!(cache.needs_probe("openai", &definition, Probe::Changed, 0));
    let mut p = provider("openai", &["one"]);
    p.shared = Some("Two projects register this provider.".into());
    let row = row(&p);
    assert_eq!(row["auth_kind"], "managed");
    assert_eq!(row["status"]["auth_state"], "unverified");
    assert_schema("gateway", "router_fleet", &json!({"providers":[row]}));
}

#[test]
fn half_open_claim_and_auth_health_are_independent() {
    let mut h = Health::default();
    for i in 0..5 {
        h.transient_failure("primary", i);
    }
    assert_eq!(
        h.admission("primary", 50_000, true),
        Admission::WaitUntil(60_004)
    );
    assert_eq!(h.claim("primary", 60_004, true), Admission::Trial);
    assert_eq!(h.claim("primary", 60_004, true), Admission::Busy);
    h.transient_failure("primary", 60_004);
    assert_eq!(h.claim("primary", 120_004, true), Admission::Trial);
    h.accepted("primary");
    assert_eq!(h.admission("primary", 120_004, true), Admission::Ready);
    for _ in 0..6 {
        assert!(h.grant_forced_refresh("primary", 140_000));
    }
    assert!(!h.grant_forced_refresh("primary", 199_999));
    assert!(h.grant_forced_refresh("primary", 200_000));
    h.refreshed("primary", 200_000);
    assert!(h.propagation("primary", 229_999));
    assert!(!h.propagation("primary", 230_000));
    assert_eq!(h.auth_failure("primary", 200_000), 500_000);
    assert_eq!(h.admission("primary", 310_000, false), Admission::Ready);
    assert_eq!(h.auth_failure("primary", 500_001), 1_100_001);
    h.accepted("primary");
    assert_eq!(h.auth_failure("primary", 600_000), 900_000);
}

#[test]
fn quota_rows_without_display_value_are_dropped() {
    let value = json!({"usage":{"rolling":{"status":"ok","percent":0,"resetsAt":"2026-11-02T03:04:05.321Z"},"weekly":{"status":"ok","resetsAt":"2026-11-08T03:04:05Z"}}});
    let report = parse_usage("opencode-go", 200, &value.to_string(), None, None, 17);
    assert_eq!(report.dynamic.limits.len(), 2);
    let presented = json!(present_report("OpenCode Go", report));
    let rows = presented["dynamic"]["limits"].as_array().unwrap();
    assert_eq!(rows.len(), 1);
    assert_eq!(rows[0]["presentation"]["value"], "100% left");
    assert_eq!(presented["dynamic"]["quota_mark"], "100%");
    assert_schema("provider", "report", &presented);
}

#[test]
fn quota_pool_lowest_and_codex_spark_are_not_guesses() {
    let value = json!({"models":{"gemini-a":{"quotaInfo":{"remainingFraction":0.72}},"gemini-b":{"quotaInfo":{"remainingFraction":0.15,"resetTime":"2026-11-08T03:04:05Z"}},"gemini-c-disabled":{"quotaInfo":{"remainingFraction":0.0}}}});
    let report = json!(parse_usage(
        "antigravity",
        200,
        &value.to_string(),
        None,
        None,
        17
    ));
    assert_eq!(report["dynamic"]["limits"][0]["remaining"], 15.0);
    assert_eq!(report["dynamic"]["limits"].as_array().unwrap().len(), 1);
    let usage = json!({"rateLimit":{"primaryWindow":{"usedPercent":78}},"additionalRateLimits":[{"limitName":"GPT-5.3-Codex-Spark","rateLimit":{"secondaryWindow":{"usedPercent":3,"limitWindowSeconds":18000,"resetAfterSeconds":2}}}],"rateLimitResetCredits":{"availableCount":0}});
    let report = json!(parse_usage(
        "openai-codex",
        200,
        &usage.to_string(),
        Some("gpt-5.3-codex-spark"),
        Some("acct"),
        17,
    ));
    assert_eq!(report["dynamic"]["limits"][0]["id"], "codex-5h");
    assert_eq!(report["dynamic"]["limits"][0]["used"], 3.0);
    assert_eq!(report["dynamic"]["limits"][0]["window"]["resets_at"], 2017);
    assert_eq!(report["dynamic"]["reset_credits"]["available_count"], 0);
    assert_eq!(
        reset_credit_detail(200, "{}", "acct").status,
        ResetCreditsStatus::Error
    );
    assert_eq!(
        reset_credit_detail(404, "{}", "acct").status,
        ResetCreditsStatus::Unsupported
    );
    assert_schema("provider", "report", &report);
    assert_eq!(
        parse_usage(
            "zai-coding-plan",
            200,
            r#"{"success":false,"code":401}"#,
            None,
            None,
            17
        )
        .status,
        ReportStatus::Unauthenticated
    );
    let rates = rate_windows(
        &[
            ("X-Ratelimit-Reset-Requests", "1m30s"),
            ("Anthropic-Ratelimit-Tokens-Remaining", "10"),
            ("anthropic-ratelimit-unified-reset", "1700003600"),
            ("anthropic-ratelimit-tokens-reset", "1700003600000"),
        ]
        .into_iter()
        .collect(),
        17,
    );
    assert_eq!(rates["requests"].resets_at, Some(90_017));
    assert_eq!(rates["tokens"].remaining, Some(10));
    assert_eq!(rates["tokens"].resets_at, Some(1_700_003_600_000));
    assert_eq!(rates["unified"].resets_at, Some(1_700_003_600_000));
}

#[test]
fn copilot_uses_wire_specific_paths_and_transcript_headers() {
    use vis_llm_providers::{
        canonical::{CanonicalRequest, Content, Message, Role},
        codec::{chat, messages, responses},
    };
    let copilot = *preset("github-copilot").unwrap();
    let mut request = CanonicalRequest {
        model: "fixture".into(),
        messages: vec![Message::new(
            Role::User,
            vec![Content::Text { text: "hi".into() }.into()],
        )],
        ..CanonicalRequest::default()
    };
    let base = "https://api.business.githubcopilot.com/custom/v1";
    for (style, build, suffix) in [
        (
            ApiStyle::Chat,
            chat::build_request
                as fn(
                    &CanonicalRequest,
                    &vis_llm_providers::codec::ProviderFacts,
                ) -> vis_llm_providers::ports::HttpRequest,
            "/chat/completions",
        ),
        (ApiStyle::Messages, messages::build_request, "/v1/messages"),
        (ApiStyle::Responses, responses::build_request, "/responses"),
    ] {
        let facts = copilot.facts(Some(base), style, Some("offline"), None);
        let wire = build(&request, &facts);
        assert_eq!(
            wire.url,
            format!("https://api.business.githubcopilot.com{suffix}")
        );
        assert_eq!(
            wire.headers.get(Header::Authorization).unwrap(),
            "Bearer offline"
        );
        assert_eq!(
            wire.headers.get(Header::OpenaiIntent).unwrap(),
            "conversation-edits"
        );
        assert_eq!(wire.headers.get(Header::Initiator).unwrap(), "user");
        // A call that Vis starts is billed as started by an agent.
        let background = CanonicalRequest {
            background: true,
            ..request.clone()
        };
        assert_eq!(
            build(&background, &facts)
                .headers
                .get(Header::Initiator)
                .unwrap(),
            "agent"
        );
        assert_eq!(
            wire.headers.get(Header::Accept).unwrap(),
            "text/event-stream"
        );
        assert_eq!(
            serde_json::from_slice::<serde_json::Value>(&wire.body).unwrap()["stream"],
            true
        );
    }
    request.messages[0].parts.push(
        Content::Image {
            url: "https://example.test/a.png".into(),
            detail: None,
        }
        .into(),
    );
    request.messages.insert(
        0,
        Message::new(
            Role::Assistant,
            vec![
                Content::Text {
                    text: "prior".into(),
                }
                .into(),
            ],
        ),
    );
    let mut facts = copilot.facts(Some(base), ApiStyle::Messages, Some("offline"), None);
    let wire = messages::build_request(&request, &facts);
    assert_eq!(wire.headers.get(Header::Initiator).unwrap(), "agent");
    assert_eq!(
        wire.headers.get(Header::CopilotVisionRequest).unwrap(),
        "true"
    );
    facts.headers.insert(Header::Initiator, "user");
    assert_eq!(
        messages::build_request(&request, &facts)
            .headers
            .get(Header::Initiator)
            .unwrap(),
        "user"
    );
}

#[test]
fn alibaba_token_plan_checks_key_without_claiming_quota() {
    use vis_llm_providers::limits::{key_plan_report, usage_request};
    let token = *preset("alibaba-token-plan").unwrap();
    let coding = *preset("alibaba-coding-plan").unwrap();
    let facts = |preset: vis_llm_providers::presets::Preset| {
        preset.facts(None, ApiStyle::Chat, Some("offline"), None)
    };
    let (request, timeout) = usage_request(&facts(token), None, None).unwrap();
    assert_eq!(request.url, format!("{}/models", token.base_url));
    assert_eq!(
        request.headers.get(Header::Authorization).unwrap(),
        "Bearer offline"
    );
    assert_eq!(timeout, 30_000);
    assert!(usage_request(&facts(coding), None, None).is_none());
    for (status, verdict) in [
        (200, ReportStatus::Ok),
        (401, ReportStatus::Unauthenticated),
        (500, ReportStatus::Error),
    ] {
        let report = parse_usage(token.id, status, "", None, None, 42);
        assert_eq!(report.status, verdict);
        assert_eq!(report.dynamic.limits, []);
        assert_schema("gateway", "provider_limits", &json!({"report":report}));
    }
    assert_eq!(
        key_plan_report(coding.id, true, Some(200), 42)
            .unwrap()
            .status,
        ReportStatus::Unsupported
    );
    assert_eq!(
        key_plan_report(token.id, false, None, 42).unwrap().status,
        ReportStatus::Unauthenticated
    );
}

#[test]
fn a_refused_usage_check_backs_off_behind_the_last_good_report() {
    use vis_llm_providers::limits::{RETRY_MS, settle};
    let mut good = empty_report("openrouter", ReportStatus::Ok, 17);
    good.dynamic.note = Some("live usage".into());
    let refused = |status: u16| LimitsReport {
        error: Some(ReportError {
            data: Some(ReportErrorData {
                status: Some(status.into()),
            }),
            ..ReportError::new("provider/limits-request-failed".into(), "Refused.".into())
        }),
        ..empty_report("openrouter", ReportStatus::Error, 17)
    };
    let fresh = settle(good.clone(), 1_000, None);
    assert_eq!(fresh.report, good);
    assert!(fresh.is_fresh(180_999) && !fresh.is_fresh(181_000));

    let throttled = settle(refused(429), 181_000, fresh.last_good.clone());
    assert!(throttled.is_fresh(360_999) && !throttled.is_fresh(361_000));
    assert_eq!(throttled.report.status, ReportStatus::Ok);
    assert_eq!(
        throttled.report.dynamic.note.as_deref(),
        Some(
            "Showing the last known usage; the provider's usage endpoint returned HTTP 429, so Vis is backing off."
        )
    );
    // The stand-in keeps the original good report for the next refusal.
    assert_eq!(throttled.last_good, Some(good.clone()));

    // A refusal without a good report still backs off, and shows the refusal.
    let cold = settle(refused(503), 0, None);
    assert_eq!(cold.report, refused(503));
    assert_eq!(cold.expires_at_ms, 180_000);

    // A rejected credential is no refusal: ask again soon, show it as it is.
    let mut rejected = refused(401);
    rejected.status = ReportStatus::Unauthenticated;
    let signed_out = settle(rejected.clone(), 0, Some(good.clone()));
    assert_eq!(signed_out.report, rejected);
    assert_eq!(signed_out.expires_at_ms, RETRY_MS);

    // Another error is no refusal either: show it as it is and ask again soon.
    let failed = settle(refused(400), 0, Some(good.clone()));
    assert_eq!(failed.report, refused(400));
    assert_eq!(failed.expires_at_ms, RETRY_MS);
    assert_eq!(failed.last_good, Some(good.clone()));
}

#[test]
fn router_options_set_the_circuit_breaker_as_in_vis() {
    use vis_contract::foreign;
    use vis_llm_providers::router::Breaker;
    let breaker = Breaker::default().overlay(&foreign::view(json!({
        "failure_threshold": 2, "recovery_ms": 1000, "cooldown_ms": 5000,
        "window_ms": 100, "max_wait_ms": 7
    })));
    assert_eq!(breaker.max_wait_ms, 7);
    let mut h = Health::new(breaker);
    h.transient_failure("p", 0);
    h.transient_failure("p", 200);
    assert_eq!(h.admission("p", 201, true), Admission::Ready);
    h.transient_failure("p", 250);
    assert_eq!(h.admission("p", 251, true), Admission::WaitUntil(1250));
    let mut h = Health::new(breaker);
    // A rate limit waits only for its own delay; a routed failure counts.
    h.rate_limited("p", 0, 10);
    h.rate_limited("p", 1, 10);
    assert_eq!(h.admission("p", 2, true), Admission::WaitUntil(11));
    h.routed_failure("p", 20, true);
    h.routed_failure("p", 21, true);
    assert_eq!(h.admission("p", 22, true), Admission::WaitUntil(5021));
    assert_eq!(
        Breaker::default().overlay(&Default::default()),
        Breaker::default()
    );
}

#[test]
fn subagent_models_run_in_priority_order_and_nothing_else() {
    let fleet = [
        provider("a", &["one"]),
        provider("b", &["two"]),
        provider("c", &["three"]),
    ];
    let pick = |p: &str, m: &str| Pick {
        provider: p.into(),
        account: None,
        model: m.into(),
    };
    let routes = [pick("c", "three"), pick("a", "one")];
    let models = [
        entry("c", Accounts::Each, "three"),
        entry("a", Accounts::Each, "one"),
    ];
    let ordered = candidates(
        &fleet,
        &DefaultModels::default(),
        &RoutePolicy {
            pin: Some(&routes[0]),
            models: &models,
            ..RoutePolicy::default()
        },
    );
    assert_eq!(ordered, routes);
}

#[test]
fn anthropic_subscription_offers_only_curated_models() {
    let plan = *preset("anthropic-coding-plan").unwrap();
    let picks = [
        "claude-fable-5-2",
        "claude-opus-5-6",
        "claude-sonnet-5-6",
        "claude-opus-5-5",
        "claude-sonnet-5-5",
        "claude-haiku-5-5",
    ];
    let mut names = vec!["claude-haiku-5-5", "claude-opus-5-5", "claude-fable-5-2"];
    names.extend([
        "claude-sonnet-5-6",
        "claude-opus-5-6",
        "claude-sonnet-5-5",
        "claude-fable-5-1",
        "claude-opus-5",
        "claude-sonnet-4-6",
    ]);
    let fleet = provider(plan.id, &names);
    let shown = row(&fleet);
    assert_eq!(shown["models"], json!(picks));
    assert_eq!(
        shown["model_details"].as_array().unwrap().len(),
        picks.len()
    );
    assert_eq!(plan.defaults, picks);
    let api = provider("anthropic", &names);
    assert_eq!(row(&api)["models"], json!(names));
}

#[test]
fn recording_inputs_follow_the_model_and_transport() {
    let catalog = Catalog::default();
    let codex = *preset("openai-codex").unwrap();
    let openai = *preset("openai").unwrap();
    let name = "gpt-6.3-astra";
    assert_eq!(
        catalog
            .lookup(codex, name)
            .detail(Some(codex))
            .recording_inputs,
        Some(vec![RecordingInput::Audio])
    );
    assert_eq!(
        catalog
            .lookup(openai, name)
            .detail(Some(openai))
            .recording_inputs,
        Some(vec![])
    );
    let live = parse_models(
        codex.catalog,
        200,
        &json!({"models":[{"slug":name,"input_modalities":["text","image"]}]}).to_string(),
    )
    .unwrap();
    assert_eq!(
        catalog.hydrate(codex, &[], &live)[0]
            .detail(Some(codex))
            .recording_inputs,
        Some(vec![])
    );
}

#[test]
fn model_details_name_what_a_model_reads() {
    let catalog = Catalog::default();
    let codex = *preset("openai-codex").unwrap();
    assert_eq!(
        json!(
            catalog
                .lookup(codex, "gpt-6.3-astra")
                .detail(Some(codex))
                .modalities
        ),
        json!({"input":["audio","image","text"],"output":["text"]})
    );
    let plan = *preset("anthropic-coding-plan").unwrap();
    assert_eq!(
        catalog
            .lookup(plan, "claude-fable-5-2")
            .detail(Some(plan))
            .modalities
            .input,
        ["image", "pdf", "text"]
    );
    // A provider without a preset says them too.
    let mut custom = provider("local", &["m"]);
    Arc::make_mut(&mut custom.models)[0].vision = Some(true);
    assert_eq!(
        row(&custom)["model_details"][0]["modalities"]["input"],
        json!(["image"])
    );
}

#[test]
fn codex_lists_only_its_three_chat_models() {
    let codex = *preset("openai-codex").unwrap();
    assert_eq!(codex.defaults, CODEX_MODELS);
    let live = parse_models(
        codex.catalog,
        200,
        &json!({"models":[
            {"id":"gpt-6.3-astra"},{"id":"gpt-6.2-sol"},{"id":"gpt-6-luna"},
            {"id":"gpt-6.2-astra"},{"id":"codex-auto-review"},{"id":"gpt-reserve"},
            {"id":"gpt-5.3-codex-spark"},{"id":"gpt-image-1"}
        ]})
        .to_string(),
    )
    .unwrap();
    assert_eq!(live.len(), 8);

    let mut fleet = provider("openai-codex", &[]);
    fleet.models = live.into();
    // The live list may come in any order; the picker shows the strongest first.
    let mut shuffled = fleet.clone();
    Arc::make_mut(&mut shuffled.models).swap(0, 1);
    assert_eq!(row(&shuffled)["models"], json!(CODEX_MODELS));
    let row = row(&fleet);
    assert_schema(
        "gateway",
        "router_fleet",
        &json!({"providers":[row.clone()]}),
    );
    assert_eq!(
        row["models"],
        json!(["gpt-6.3-astra", "gpt-6.2-sol", "gpt-6-luna"])
    );
    assert_eq!(row["model_details"].as_array().unwrap().len(), 3);

    // The chat router must not fall back to a crossed-out Codex model.
    let providers = [fleet];
    let routed = candidates(
        &providers,
        &DefaultModels::default(),
        &RoutePolicy::default(),
    );
    assert_eq!(
        routed,
        ["gpt-6.3-astra", "gpt-6.2-sol", "gpt-6-luna"].map(|model| Pick {
            provider: "openai-codex",
            account: None,
            model,
        })
    );
}

fn route(provider: &str, account: Option<&str>, model: &str) -> Pick {
    Pick {
        provider: provider.into(),
        account: account.map(Into::into),
        model: model.into(),
    }
}

fn entry(provider: &str, accounts: Accounts, model: &str) -> Listed {
    Listed {
        provider: provider.into(),
        model: model.into(),
        accounts,
    }
}

/// An entry that names an account gives its model to no other one, pinned or not. After its
/// account the next entry is next, and an entry without an account still lists each account.
#[test]
fn a_priority_entry_can_limit_its_model_to_one_account() {
    let mut codex = provider("p", &["astra", "opus"]);
    codex.accounts = vec!["b".into()];
    let fleet = [codex, provider("q", &["other"])];
    let ordered = |pin: Option<&Pick>, models: &[Listed]| {
        let defaults = DefaultModels {
            default_provider: Some("q".into()),
            ..DefaultModels::default()
        };
        let policy = RoutePolicy {
            pin,
            models,
            ..RoutePolicy::default()
        };
        candidates(&fleet, &defaults, &policy)
    };
    let b = || Accounts::Named("b".into());
    let opus = [route("p", None, "opus"), route("p", Some("b"), "opus")];
    for (accounts, account) in [(b(), Some("b")), (Accounts::Primary, None)] {
        let astra = route("p", account, "astra");
        let models = [
            entry("p", accounts, "astra"),
            entry("p", Accounts::Each, "opus"),
        ];
        let expected = [vec![astra.clone()], opus.to_vec()].concat();
        assert_eq!(ordered(Some(&astra), &models), expected);
        let expected = [vec![route("q", None, "other")], expected].concat();
        assert_eq!(ordered(None, &models), expected);
    }

    // The default model gets no account that its entry does not allow.
    let gone = Accounts::Named("gone".into());
    let models = [
        entry("q", gone, "other"),
        entry("p", Accounts::Each, "opus"),
    ];
    assert_eq!(ordered(None, &models), opus);

    // Two accounts of one model keep their places in the list.
    let models = [
        entry("p", b(), "astra"),
        entry("q", Accounts::Each, "other"),
        entry("p", Accounts::Primary, "astra"),
    ];
    let pin = route("p", Some("b"), "astra");
    let expected = [
        pin.clone(),
        route("q", None, "other"),
        route("p", None, "astra"),
    ];
    assert_eq!(ordered(Some(&pin), &models), expected);

    // Without an account in the list, a pin still goes first and its other accounts follow.
    let models = [
        entry("p", Accounts::Each, "opus"),
        entry("p", Accounts::Each, "astra"),
    ];
    let expected = [vec![pin.clone(), route("p", None, "astra")], opus.to_vec()].concat();
    assert_eq!(ordered(Some(&pin), &models), expected);
}

/// Rule 2: the same model on the next account before the next model.
#[test]
fn candidates_try_the_same_model_on_the_next_account_first() {
    let mut codex = provider("p", &["astra", "opus"]);
    codex.accounts = vec!["b".into()];
    let fleet = [codex, provider("q", &["other"])];
    let ordered = candidates(&fleet, &DefaultModels::default(), &RoutePolicy::default());
    assert_eq!(
        ordered,
        [
            route("p", None, "astra"),
            route("p", Some("b"), "astra"),
            route("p", None, "opus"),
            route("p", Some("b"), "opus"),
            route("q", None, "other"),
        ]
    );

    // A priority entry without an account lists every account of its model.
    let defaults = DefaultModels {
        default_provider: Some("q".into()),
        ..DefaultModels::default()
    };
    let models = [
        entry("p", Accounts::Each, "opus"),
        entry("q", Accounts::Each, "other"),
    ];
    let listed = candidates(
        &fleet,
        &defaults,
        &RoutePolicy {
            models: &models,
            ..RoutePolicy::default()
        },
    );
    assert_eq!(
        listed,
        [
            route("q", None, "other"),
            route("p", None, "opus"),
            route("p", Some("b"), "opus"),
        ]
    );

    // A session that fell back to account b stays there; the primary is next.
    let sticky = [
        entry("p", Accounts::Named("b".into()), "astra"),
        entry("p", Accounts::Each, "astra"),
        entry("p", Accounts::Each, "opus"),
    ];
    let kept = candidates(
        &fleet,
        &defaults,
        &RoutePolicy {
            models: &sticky,
            ..RoutePolicy::default()
        },
    );
    assert_eq!(
        kept,
        [
            route("q", None, "other"),
            route("p", Some("b"), "astra"),
            route("p", None, "astra"),
            route("p", None, "opus"),
            route("p", Some("b"), "opus"),
        ]
    );

    // A pin may name an account; that account goes first.
    let pin = route("p", Some("b"), "opus");
    let pinned = candidates(
        &fleet,
        &DefaultModels::default(),
        &RoutePolicy {
            pin: Some(&pin),
            ..RoutePolicy::default()
        },
    );
    assert_eq!(pinned[..2], [pin.clone(), route("p", None, "opus")]);
    let only = candidates(
        &fleet,
        &DefaultModels::default(),
        &RoutePolicy {
            pin: Some(&pin),
            fallback: Some(false),
            ..RoutePolicy::default()
        },
    );
    assert_eq!(only, [pin]);
}

#[test]
fn health_keys_each_account_apart() {
    let mut health = Health::default();
    let fallback = route("p", Some("b"), "astra");
    health.quota_exhausted(&route("p", None, "astra").key(), 10_000);
    assert_eq!(health.admission("p", 1, true), Admission::WaitUntil(10_000));
    assert_eq!(health.admission(&fallback.key(), 1, true), Admission::Ready);
    assert_eq!(
        vis_llm_providers::router::key_provider(&fallback.key()),
        "p"
    );
}

/// Step 5: after a quota deadline one request tries the route; the others wait for its answer.
#[test]
fn one_trial_request_after_a_quota_reset() {
    let mut h = Health::default();
    h.quota_exhausted("p", 10_000);
    assert_eq!(h.admission("p", 9_999, true), Admission::WaitUntil(10_000));
    assert_eq!(h.claim("p", 10_000, true), Admission::Trial);
    assert_eq!(h.claim("p", 10_000, true), Admission::Busy);
    // The trial is refused again: a new block, then one trial again.
    h.quota_exhausted("p", 20_000);
    assert_eq!(h.admission("p", 15_000, true), Admission::WaitUntil(20_000));
    assert_eq!(h.claim("p", 20_000, true), Admission::Trial);
    h.accepted("p");
    assert_eq!(h.claim("p", 20_000, true), Admission::Ready);
}

/// Step 5: a usage report blocks until its window resets, then one request tries. A report
/// with quota left lifts its own block, and a row whose reset already passed blocks nothing.
#[test]
fn a_report_block_ends_with_one_trial_and_a_stale_row_blocks_nothing() {
    let mut h = Health::default();
    h.report_quota("p", 10_000, 0);
    assert_eq!(h.admission("p", 5_000, true), Admission::WaitUntil(10_000));
    assert_eq!(h.claim("p", 10_000, true), Admission::Trial);
    assert_eq!(h.claim("p", 10_000, true), Admission::Busy);
    h.release("p");
    h.report_quota("p", 0, 10_500);
    assert_eq!(h.claim("p", 10_500, true), Admission::Ready);
    h.report_quota("p", 10_400, 10_500);
    assert_eq!(h.admission("p", 10_500, true), Admission::Ready);
}

/// Step 5: a model block holds one model of an account; the account and its other models run.
#[test]
fn a_model_block_holds_one_model_of_the_account() {
    let mut h = Health::default();
    let astra = model_key("p@a", "astra");
    let opus = model_key("p@a", "opus");
    h.quota_exhausted(&astra, 10_000);
    assert_eq!(
        h.claim_model("p@a", &astra, 1, true),
        Err(Admission::WaitUntil(10_000))
    );
    assert_eq!(h.claim_model("p@a", &opus, 1, true), Ok([false, false]));
    assert_eq!(h.admission("p@a", 1, true), Admission::Ready);
    assert_eq!(
        h.claim_model("p@a", &astra, 10_000, true),
        Ok([false, true])
    );
    assert_eq!(
        h.claim_model("p@a", &astra, 10_000, true),
        Err(Admission::Busy)
    );
    // An account block holds every model of it.
    h.quota_exhausted("p@a", 30_000);
    assert_eq!(
        h.claim_model("p@a", &opus, 20_000, true),
        Err(Admission::WaitUntil(30_000))
    );
    assert_eq!(h.blocked(20_000), ["p@a", "p@a#astra"]);
    // Forgetting an account forgets its models.
    h.forget("p@a");
    assert!(h.blocked(20_000).is_empty());
}

#[test]
fn api_presets_have_model_metadata_and_send_the_selected_key() {
    let catalog = Catalog::default();
    for p in PRESETS.iter().skip_while(|p| p.id != "deepseek") {
        let facts = p.facts(None, p.style, Some("sample"), None);
        let (header, value) = match (p.id, p.style) {
            ("cloudflare-ai-gateway", _) => (Header::CfAigAuthorization, "Bearer sample"),
            (_, ApiStyle::Messages) => (Header::ApiKey, "sample"),
            _ => (Header::Authorization, "Bearer sample"),
        };
        assert_eq!(facts.headers.get(header), Some(value), "{}", p.id);
        for name in p.defaults {
            let model = catalog.lookup(*p, name);
            assert!(
                model.context.is_some() && model.visible(*p),
                "{}/{name}",
                p.id
            );
            assert_eq!(model.tool_call, Some(true), "{}/{name}", p.id);
        }
    }
}
