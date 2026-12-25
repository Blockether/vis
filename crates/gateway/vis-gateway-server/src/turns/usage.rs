//! Native request health and serving tier.

use serde_json::{Map, Value};
pub(crate) use vis_engine::request_health::utilization;
pub(super) use vis_engine::request_health::{CacheMeter, health, observe_cache};

#[derive(Default)]
pub(crate) struct RequestHealth {
    pub fields: Value,
    pub cache: Option<(i64, &'static str)>,
    pub tier: Option<vis_llm_providers::presets::CodexTier>,
}

/// Add one measurement to a request health. An empty health is null.
pub(super) fn add(health: &mut Value, name: &str, value: Value) {
    if health.is_null() {
        *health = Value::Object(Map::new());
    }
    if let Some(fields) = health.as_object_mut() {
        fields.insert(name.into(), value);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use vis_engine::{
        cache::Samples,
        context::Budget,
        driver::{CallRequest, Run},
        transcript::text_message,
    };
    use vis_llm_providers::canonical::{Role, Route, Usage};

    fn request() -> CallRequest {
        CallRequest {
            run: Run {
                session_id: "sid".into(),
                turn_id: "tid".into(),
                run_id: "rid".into(),
            },
            request: Default::default(),
            reasoning_default: Value::Null,
            standing_context: None,
            route: None,
            iteration: 2,
            attempt: 0,
            extra_body: None,
            turn_features: None,
            cache: None,
            history: None,
        }
    }

    #[test]
    fn logical_message_sources_match_the_client_fixture() {
        use vis_llm_providers::canonical::MessageKind;
        let fixture: Value = serde_json::from_str(include_str!(
            "../../../../../contract/fixtures/session-health.json"
        ))
        .unwrap();
        let case = fixture["cases"]
            .as_array()
            .unwrap()
            .iter()
            .find(|row| row["name"] == "logical message sources")
            .unwrap();
        let mut call = request();
        for (role, kind) in [
            (Role::System, MessageKind::SystemInstruction),
            (Role::User, MessageKind::UserRequest),
            (Role::Assistant, MessageKind::AssistantResponse),
            (Role::Assistant, MessageKind::ToolCall),
            (Role::User, MessageKind::ToolResult),
            (Role::User, MessageKind::ToolReplay),
            (Role::User, MessageKind::FoldSummary),
            (Role::User, MessageKind::ProactiveSummary),
            (Role::User, MessageKind::EmergencySummary),
            (Role::User, MessageKind::EmergencyExcerpt),
            (Role::User, MessageKind::PressureHint),
            (Role::User, MessageKind::ContextUpdate),
            (Role::User, MessageKind::DelegatedContext),
            (Role::User, MessageKind::CouncilMessage),
            (Role::User, MessageKind::RuntimeNotice),
        ] {
            call.request_mut()
                .messages
                .push(text_message(role, "same").with_kind(kind));
        }
        let fields = health(
            &call,
            &[],
            None,
            Budget {
                model_input_limit: 250,
                auto_compress_above: 200,
            },
            100,
            None,
        );
        assert_eq!(fields["breakdown"], case["recorded_health"]["breakdown"]);
        assert_eq!(fields["budget_remaining_tokens"], 100);
        assert_eq!(
            vis_engine::request_health::estimate_input(&call.request),
            75
        );
    }

    #[test]
    fn request_health_keeps_exact_count_separate_from_reported_usage() {
        let fixture: Value = serde_json::from_str(include_str!(
            "../../../../../contract/fixtures/session-health.json"
        ))
        .unwrap();
        let prepared = &fixture["cases"][0]["health"];
        let budget = Budget {
            model_input_limit: prepared["model_input_limit"].as_u64().unwrap(),
            auto_compress_above: prepared["budget_tokens"].as_u64().unwrap(),
        };
        let count = vis_llm_providers::canonical::ExactInputCount {
            model: "claude-sonnet-5-5".into(),
            tokens: 165_953,
        };
        let measured = prepared["last_request_tokens"].as_u64().unwrap();
        let section = vis_engine::prompt::Section {
            tag: "system-prompt",
            content: "You are Vis.".into(),
            parts: vec![vis_engine::prompt::PromptPart::new(
                "vis",
                "Agent name",
                "You are Vis.".into(),
            )],
        };
        let mut call = request();
        call.request_mut().messages = vis_engine::prompt::messages(std::slice::from_ref(&section));
        let fields = health(&call, &[], Some(&section), budget, measured, Some(&count));
        for key in ["counted_projection", "budget_used_percent", "budget_state"] {
            assert_eq!(fields[key], prepared[key], "{key}");
        }
        assert_eq!(fields["token_count_source"], "anthropic-count-tokens");
        assert_eq!(fields["token_count_model"], count.model);
        assert_eq!(fields["breakdown"][0]["tokens"], count.tokens);
        assert_eq!(
            utilization(&fields, measured, measured).map(|view| view.last_request_tokens),
            Some(measured)
        );
        let fallback = health(&call, &[], Some(&section), budget, measured, None);
        assert_eq!(fallback["breakdown"][0]["label"], "Agent name");
        assert!(fallback.get("estimated_input_tokens").is_none());
        assert_eq!(fallback["token_count_source"], "byte-estimate");
        assert_eq!(fallback["counted_projection"], "logical-request");
    }

    #[test]
    fn cache_expiry_uses_the_serving_provider_window_and_actual_reads() {
        let mut call = request();
        call.request_mut()
            .messages
            .push(text_message(Role::User, "First"));
        let usage = Usage {
            input: 24,
            ..Default::default()
        };
        let long = Route {
            provider: "anthropic-coding-plan".into(),
            model: "m".into(),
        };
        let short = Route {
            provider: "zai-coding-plan".into(),
            model: "m".into(),
        };
        for (route, expires, recent) in [(short, 300_000, 300_000), (long, 3_600_000, 1_800_000)] {
            let mut samples = Samples::default();
            assert_eq!(
                observe_cache(&mut samples, &call, &route, &usage, 0),
                (0, "initial")
            );
            assert_eq!(
                observe_cache(&mut samples, &call, &route, &usage, recent),
                (24, "append-only")
            );
            assert_eq!(
                observe_cache(&mut samples, &call, &route, &usage, recent + expires + 1),
                (24, "expired")
            );
            let hit = Usage {
                cache_read: 4,
                ..usage
            };
            assert_eq!(
                observe_cache(&mut samples, &call, &route, &hit, recent + 2 * expires + 2),
                (24, "append-only")
            );
        }
    }

    /// The API key of Anthropic gets marks of 5 minutes or of one hour.
    #[test]
    fn cache_expiry_uses_the_marks_that_the_call_wrote() {
        let mut call = request();
        call.request_mut()
            .messages
            .push(text_message(Role::User, "First"));
        let route = Route {
            provider: "anthropic".into(),
            model: "m".into(),
        };
        let written = Usage {
            input: 24,
            cache_write: 20,
            ..Default::default()
        };
        let short = Usage {
            cache_write_5m: 20,
            ..written
        };
        let long = Usage {
            cache_write_1h: 20,
            ..written
        };
        let minute = 60_000;
        for (usage, pause, label) in [
            (&short, 4, "append-only"),
            (&short, 6, "expired"),
            (&long, 6, "append-only"),
            (&long, 61, "expired"),
        ] {
            let mut samples = Samples::default();
            observe_cache(&mut samples, &call, &route, usage, 0);
            assert_eq!(
                observe_cache(&mut samples, &call, &route, usage, pause * minute),
                (24, label),
                "{pause} minutes"
            );
        }
    }

    #[test]
    fn uses_actual_prefix_and_rotates_when_the_cache_key_changes() {
        let mut call = request();
        let route = Route {
            provider: "loopback".into(),
            model: "scripted".into(),
        };
        let usage = Usage {
            input: 24,
            cache_read: 4,
            ..Default::default()
        };
        let mut samples = Samples::default();
        call.request_mut()
            .messages
            .push(text_message(Role::User, "First"));
        assert_eq!(
            observe_cache(&mut samples, &call, &route, &usage, 1),
            (0, "initial")
        );
        call.request_mut()
            .messages
            .push(text_message(Role::Assistant, "Answer"));
        assert_eq!(
            observe_cache(&mut samples, &call, &route, &usage, 2),
            (24, "append-only")
        );
        call.request_mut().messages[0] = text_message(Role::User, "Different");
        assert_eq!(
            observe_cache(&mut samples, &call, &route, &usage, 3),
            (4, "rewrite")
        );
        call.request_mut().cache_key = Some("new root".into());
        assert_eq!(
            observe_cache(&mut samples, &call, &route, &usage, 4),
            (4, "cache-context-changed")
        );
    }

    #[test]
    fn prompt_cache_reports_measured_reads_in_the_fresh_route_window() {
        let first = Route {
            provider: "fixture".into(),
            model: "first".into(),
        };
        let second = Route {
            provider: "fixture".into(),
            model: "second".into(),
        };
        let mut meter = CacheMeter::default();
        let cold = Usage {
            input: 80,
            ..Default::default()
        };
        let warm = Usage {
            input: 20,
            cache_read: 12,
            ..Default::default()
        };
        meter.record(&first, &cold, 1, 150);
        meter.record(&second, &warm, 2, 150);
        let report = meter.record(&first, &warm, 3, 150);
        assert_eq!(
            report,
            json!({
                "kind":"provider-prompt-cache", "provider_id":"fixture", "model":"first",
                "is_fresh":true, "latest_age_ms":147, "fresh_for_ms":300000,
                "window_size":8, "sample_count":2, "hit_requests":1,
                "input_tokens":100,"cache_read_tokens":12,"token_read_percent":12,
                "request_hit_percent":50
            })
        );
        let health = json!({"model_input_limit":100,"budget_tokens":90,"prompt_cache":report});
        let view = utilization(&health, 20, 100).unwrap();
        vis_testkit::assert_schema(
            "gateway",
            "context_updated_payload",
            &json!({"utilization": view}),
        );
        assert_eq!(view.prompt_cache.as_ref(), report.as_object());
        let fresh_ms = report["fresh_for_ms"].as_u64().unwrap();
        let stale = meter.record(&first, &warm, 10, fresh_ms + 11);
        assert_eq!(stale["sample_count"], 0);
        assert_eq!(stale["is_fresh"], false);
        assert!(stale.get("token_read_percent").is_none());
        for start in 1..=10 {
            let at = fresh_ms + 11 + start;
            let report = meter.record(&second, &cold, at, at);
            assert_eq!(report["sample_count"], start.min(8));
        }
    }

    #[test]
    fn fold_reminder_rounds_up_at_the_fractional_boundary() {
        let call = request();
        let budget = Budget {
            model_input_limit: 6144,
            auto_compress_above: 5529,
        };
        let below = health(&call, &[], None, budget, 4146, None);
        assert_eq!(below["reminder_tokens"], 4147);
        assert_eq!(below["budget_state"], "within-budget");
        assert_eq!(
            health(&call, &[], None, budget, 4147, None)["budget_state"],
            "fold-reminder"
        );
    }

    #[test]
    fn usage_names_sent_prompt_parts_in_order_and_keeps_paths_separate() {
        use vis_engine::prompt::{PromptPart, Section};
        let part = |label, path: Option<&str>, content: &str| {
            let mut part = PromptPart::new("fixture", label, content.into());
            part.path = path.map(str::to_owned);
            part
        };
        let sections = [
            Section {
                tag: "system-prompt",
                content: "You are Vis.\n\nRead the rules.\n".into(),
                parts: vec![
                    part("Agent name", None, "You are Vis."),
                    part("Common rules", None, "Read the rules."),
                ],
            },
            Section {
                tag: "project-instructions",
                content: "Guide A.\n\nGuide B.\n\nMore A.\n".into(),
                parts: vec![
                    part("AGENTS.md", Some("/one"), "Guide A."),
                    part("AGENTS.md", Some("/two"), "Guide B."),
                    part("AGENTS.md", Some("/one"), "More A."),
                ],
            },
            Section {
                tag: "omitted",
                content: "Not in this request".into(),
                parts: vec![part("Not sent", None, "Not in this request")],
            },
        ];
        let mut call = request();
        call.request_mut().messages = vis_engine::prompt::messages(&sections[..2]);
        call.request_mut()
            .messages
            .push(text_message(Role::User, "Task"));
        call.request_mut()
            .messages
            .push(text_message(Role::Assistant, "Answer"));
        let health = health(
            &call,
            &sections,
            None,
            Budget {
                model_input_limit: 100,
                auto_compress_above: 90,
            },
            80,
            None,
        );
        assert_eq!(
            health["breakdown"],
            json!([
                {"label":"Agent name", "tokens":3},
                {"label":"Common rules", "tokens":4},
                {"label":"System instructions", "tokens":2},
                {"label":"AGENTS.md", "path":"/one", "tokens":4},
                {"label":"AGENTS.md", "path":"/two", "tokens":2},
                {"label":"User requests", "tokens":1},
                {"label":"Assistant responses", "tokens":2},
                {"label":"Message framing", "tokens":16}
            ])
        );
        assert_eq!(health["budget_remaining_tokens"], 10);
    }

    #[test]
    fn estimates_do_not_replace_measured_usage() {
        let mut call = request();
        call.request_mut().messages.push(text_message(
            Role::User,
            "User text must not appear in health.",
        ));
        let health = health(
            &call,
            &[],
            None,
            Budget {
                model_input_limit: 100,
                auto_compress_above: 90,
            },
            80,
            None,
        );
        assert_eq!(health["budget_state"], "fold-reminder");
        assert_eq!(health["budget_remaining_tokens"], 10);
        assert!(!health.to_string().contains("must not appear"));
        let view = utilization(&health, 80, 140).unwrap();
        assert_eq!(view.last_request_tokens, 80);
        assert_eq!(view.turn_total_tokens, 140);
        assert_eq!(view.headroom_tokens, 20);
    }
}
