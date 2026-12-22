use serde_json::json;
use vis_engine::{
    cache::{self, Checkpoint, Completion, Miss, Namespace, Resume, Reuse, Sample, Standing},
    dispatch::{self, Facts, Path, Slash, Template},
    goal::{self, Goal, Status},
    queue::{self, SessionQueue},
    transcript::text_message,
};
use vis_llm_providers::canonical::{CacheTtl, Role, Route, Usage};
use vis_testkit::assert_schema;

#[test]
fn shared_goal_rules_leave_call_syntax_to_the_runtime() {
    assert!(!goal::RULES.contains("await "));
    assert!(!goal::RULES.contains("update_goal("));
}

#[test]
fn goal_limit_applies_before_next_request_but_completion_allows_final_reply() {
    let started = Goal::replace(None, "g".into(), " verify it ", Some(1), 100).unwrap();
    let accounted = started
        .account_reply(
            &started,
            Some(&Usage {
                input: 5,
                output: 2,
                ..Usage::default()
            }),
            120,
        )
        .unwrap();
    assert_eq!(
        (
            accounted.version,
            accounted.revision,
            accounted.iterations_used,
            accounted.tokens_used
        ),
        (1, 2, 1, 7)
    );
    let limited = accounted.check_budget(&started, 150).unwrap();
    assert_eq!(
        (limited.status, limited.time_used_ms),
        (Status::BudgetLimited, 50)
    );
    assert_eq!(
        goal::halt(&started, Some(&limited)).unwrap().status,
        queue::Status::Completed
    );
    let completed = accounted.update_goal("complete", 150).unwrap();
    assert!(completed.check_budget(&started, 151).is_none());
    assert!(goal::halt(&started, Some(&completed)).is_none());
    assert!(completed.account_reply(&started, None, 152).is_none());
    assert!(goal::prompt(true, Some(Status::Complete)).is_none());
    assert_eq!(goal::prompt(false, None), Some(goal::RULES));
    for row in [started, accounted, limited, completed] {
        assert_schema("gateway", "session_goal", &json!(row));
    }
}

#[test]
fn request_cache_ignores_marks_for_telemetry_not_for_exact_resume() {
    let route = Route {
        provider: "p".into(),
        model: "m".into(),
    };
    let context = Namespace {
        id: "namespace".into(),
        fixed_prefix_weight: 50,
    };
    let stable = text_message(Role::System, "stable");
    let old = text_message(Role::User, "previous");
    let tail = text_message(Role::Assistant, "answer");
    let next = text_message(Role::User, "question");
    let messages = vec![stable.clone(), old.clone()];
    let mut marked = stable.clone();
    marked.parts[0].cache = Some(CacheTtl::FiveMinutes);
    let sample = Sample::new(route.clone(), context.clone(), 20, 40, &messages, vec![0]);
    assert_eq!(cache::fingerprint(&marked), cache::fingerprint(&stable));
    assert_eq!(
        sample.estimate(
            &context,
            &[marked.clone(), old.clone(), next.clone()],
            21,
            10
        ),
        Some(Reuse::Exact(40))
    );
    assert!(
        matches!(sample.estimate(&context,&[stable.clone(),next.clone()],21,10),Some(Reuse::Estimated(n)) if n>0 && n<40)
    );
    let checkpoint = Checkpoint {
        route: route.clone(),
        prompt_cache_context: context.clone(),
        messages,
        weights: vec![10, 10],
        input_tokens: 40,
        at_ms: 20,
        completed_turn: Completion {
            turn_position: 1,
            stable_message_count: 1,
            summaries: vec![],
            canonical_tail: vec![tail.clone()],
        },
        standing_ctx: Standing {
            block: String::new(),
            baseline: Default::default(),
        },
    };
    let resume = Resume {
        route: &route,
        context: &context,
        now_ms: 30,
        ttl_ms: 10,
        turn_position: 2,
        summaries: &[],
        stable: std::slice::from_ref(&stable),
        turn_input: std::slice::from_ref(&next),
    };
    assert_eq!(
        checkpoint.resume(resume).unwrap(),
        [stable.clone(), old, tail, next.clone()]
    );
    assert_eq!(
        checkpoint.resume(Resume {
            now_ms: 31,
            ..resume
        }),
        Err(Miss::Expired)
    );
    assert_eq!(
        checkpoint.resume(Resume {
            stable: &[marked],
            ..resume
        }),
        Err(Miss::Stable)
    );
    assert_eq!(
        checkpoint.resume(Resume {
            turn_position: 3,
            ..resume
        }),
        Err(Miss::Turn)
    );
}

#[test]
fn dispatch_checks_automation_and_resume_before_command_and_template() {
    let template = Template {
        request: "expanded",
        project_root: Some("root"),
    };
    let facts = Facts {
        slash: Slash::Unknown,
        template: Some(template),
        ..Facts::default()
    };
    let request = "  !& command  ";
    assert_eq!(
        dispatch::select(
            request,
            Facts {
                automation: true,
                resume: true,
                ..facts
            }
        ),
        Some(Path::Automation)
    );
    assert_eq!(
        dispatch::select(
            request,
            Facts {
                resume: true,
                ..facts
            }
        ),
        Some(Path::Resume)
    );
    assert_eq!(
        dispatch::select(request, facts),
        Some(Path::Command {
            text: "command",
            background: true
        })
    );
    assert_eq!(
        dispatch::select("/unknown", facts),
        Some(Path::Model {
            request: "expanded",
            project_root: Some("root")
        })
    );
    assert_eq!(
        dispatch::select("!&", Facts::default()),
        Some(Path::Model {
            request: "!&",
            project_root: None
        })
    );
}

#[test]
fn cancel_handler_has_distinct_refusal_and_accepted_wire_forms() {
    let mut queue = SessionQueue::new("s".into());
    let absent = queue.cancel_current("key", 100).unwrap();
    assert_eq!(absent.http_status, 200);
    assert_schema("gateway", "turn_cancel_refusal", &absent.response);
    let submit = |id: &str| queue::Admission {
        turn_id: id.into(),
        now: 42,
        pick: Default::default(),
        previews: Default::default(),
        input: queue::validate_submission(json!({"request":"Hello","idempotency_key":id}), None)
            .unwrap(),
    };
    queue.submit(submit("r")).unwrap();
    queue.submit(submit("q")).unwrap();
    assert_eq!(
        queue.cancel_current("other", 100),
        Err(queue::QueueError::NotOwner)
    );
    let refused = queue.cancel_turn("q", 100).unwrap();
    assert_schema("gateway", "turn_cancel_refusal", &refused.response);
    let accepted = queue.cancel_current("r", 100).unwrap();
    assert_eq!(accepted.http_status, 202);
    assert_eq!(queue.get("r").unwrap().cancelling_at, Some(100));
    queue.cancel_current("r", 101).unwrap();
    assert_eq!(queue.get("r").unwrap().cancelling_at, Some(100));
    assert_eq!(accepted.turn_to_signal.as_deref(), Some("r"));
    assert_schema("gateway", "turn_cancel_success", &accepted.response);
    assert_eq!(accepted.events[0].payload["reason"], "cancelled");
}

#[test]
fn root_cache_key_is_shared_without_disclosing_the_path() {
    let root = Some("/projects/shared");
    let key = cache::root_key(root, Some("leader-a")).unwrap();
    assert_eq!(key.len(), 39);
    assert!(key.starts_with("vis-ws-"));
    assert_eq!(Some(key), cache::root_key(root, Some("leader-b")));
    assert_eq!(
        cache::root_key(Some(""), Some("leader-a")).as_deref(),
        Some("leader-a")
    );
}

#[test]
fn classified_provider_cards_have_stable_wire_kinds() {
    use vis_llm_providers::{canonical::StreamFailure, error::Category::*};
    for (category, kind) in [
        (Auth, "auth"),
        (QuotaExhausted, "quota-exhausted"),
        (RateLimited, "rate-limit"),
        (TransportDrop, "transport"),
        (ConnectTimeout, "upstream-timeout"),
        (UpstreamTimeout, "upstream-timeout"),
        (GatewayUnavailable, "gateway-unavailable"),
        (ModelUnavailable, "model-unavailable"),
        (ResourceMismatch, "resource-mismatch"),
        (ToolSchemaUnsupported, "tool-schema"),
        (ContextLengthExceeded, "context-overflow"),
        (OutputBudgetExhausted, "output-budget-too-small"),
        (ContentFiltered, "content-filter"),
        (StreamInterrupted, "stream-interrupted"),
        (InvalidRequest, "invalid-request"),
        (Unknown, "generic"),
    ] {
        let mut failure = vis_engine::provider_failure::Failure::from_stream(
            StreamFailure {
                code: None,
                message: "Fixture failure".into(),
                status: Some(429),
                reached_output: false,
            },
            42,
        );
        failure.classification.category = category;
        failure.classification.request_id = Some("request-a".into());
        let card = failure.card("turn:error", None, "Fixture failure");
        assert_eq!(card["kind"], kind);
        assert_eq!(card["request_id"], "request-a");
        assert_schema("content", "content", &json!([card]));
    }
}

#[test]
fn a_quiet_stream_has_its_own_error_card() {
    use vis_llm_providers::canonical::StreamFailure;
    let failure = vis_engine::provider_failure::Failure::from_stream(
        StreamFailure {
            code: Some("stream_semantic_timeout".into()),
            message: "Stream semantic timeout (5ms without model/progress event).".into(),
            status: None,
            reached_output: false,
        },
        42,
    );
    let card = failure.card("turn:error", None, &failure.stream.message);
    assert_eq!(card["kind"], "stream-timeout");
    assert!(
        card["next_step"]
            .as_str()
            .unwrap()
            .contains("semantic-timeout-ms")
    );
    assert_schema("content", "content", &json!([card]));
}

#[test]
fn transport_fold_gist_counts_only_the_omitted_work() {
    use vis_engine::fold::{TransportReason::*, transport_gist};
    assert_eq!(
        transport_gist(Overflow, 2, 3, 1),
        "Emergency transport fold omitted 2 earlier turn(s) with their messages and 3 settled iteration(s) (1 tool call) after context overflow; canonical session history remains intact."
    );
    assert_eq!(
        transport_gist(OperatingBudget, 0, 1, 0),
        "Proactive transport fold omitted 1 settled iteration(s) at the operating context budget; canonical session history remains intact."
    );
}

#[test]
fn a_child_gets_one_uncharged_handoff_only_after_a_durable_claim() {
    use vis_engine::council::{ChildBudget, Claim, ClaimFacts};
    let spent = ClaimFacts {
        is_child: true,
        enabled: true,
        durable_claim: false,
        exhausted: true,
        cancelled: false,
        budget_limited: false,
    };
    let mut budget = ChildBudget::default();
    assert_eq!(
        budget.decide(spent),
        Claim::Refused {
            mark_budget_limited: true
        }
    );
    assert_eq!(
        budget.decide(ClaimFacts {
            durable_claim: true,
            exhausted: false,
            ..spent
        }),
        Claim::Charged
    );
    assert_eq!(budget.decide(spent), Claim::Handoff);
    assert_eq!(
        budget.decide(spent),
        Claim::Refused {
            mark_budget_limited: true
        }
    );
    assert_eq!(
        budget.decide(ClaimFacts {
            cancelled: true,
            ..spent
        }),
        Claim::Refused {
            mark_budget_limited: false
        }
    );
}

#[test]
fn child_prefix_reuses_handoff_only_for_the_same_runtime() {
    use vis_engine::council::stable_prefix;
    let checkpoint = [
        text_message(Role::System, "Leader guide"),
        text_message(Role::User, "Parent handoff"),
    ];
    let extension = text_message(Role::System, "Child extension");
    assert!(stable_prefix("example", "other", &checkpoint, None, None, None).is_none());
    let prefix = stable_prefix(
        "example",
        "example",
        &checkpoint,
        Some(extension.clone()),
        Some("Own state"),
        Some(("Leader guide", "Child guide")),
    )
    .unwrap();
    assert_eq!(
        prefix,
        [
            text_message(Role::System, "Child guide"),
            extension,
            checkpoint[1].clone(),
            text_message(Role::User, ";; -- CURRENT-SUBAGENT-CONTEXT --\nOwn state")
                .with_kind(vis_llm_providers::canonical::MessageKind::ContextUpdate)
        ]
    );
}

#[test]
fn goal_history_tracks_transitions_across_reload_without_meter_ticks() {
    let first = Goal::replace(None, "g".into(), "Verify the build", None, 100).unwrap();
    let counted = first.account_reply(&first, None, 125).unwrap();
    let paused = counted.control(goal::Control::Pause, 150).unwrap().unwrap();
    let loaded: Goal = serde_json::from_value(json!(paused)).unwrap();
    let active = loaded.resume_user(&loaded, 200).unwrap();
    let blocked = active.update_goal("blocked", 300).unwrap();
    let wire = json!(blocked);
    assert_eq!(wire["history"].as_array().map(Vec::len), Some(4));
    assert_eq!(wire["history"][1]["reason"], "pause_command");
    assert_eq!(wire["history"][2]["reason"], "new_message");
    assert_eq!(wire["history"][3]["actor"], "model");
    assert_eq!(wire["history"][3]["changed_at"], 300);
    assert_eq!(blocked.time_used_ms, 150);
    assert_schema("gateway", "session_goal", &wire);
    let next = Goal::replace(Some(&blocked), "new".into(), "Another task", None, 400).unwrap();
    assert_eq!(json!(next)["history"].as_array().map(Vec::len), Some(1));
}

#[test]
fn goal_history_preserves_known_causes_and_bounds_the_snapshot() {
    let first = Goal::replace(None, "g".into(), "Build", None, 100).unwrap();
    let mut legacy = json!(first);
    legacy.as_object_mut().unwrap().remove("history");
    let old: Goal = serde_json::from_value(legacy).unwrap();
    assert!(old.history.is_empty());
    let mut row = old
        .pause_on_failure(&old, queue::Status::Failed, 200)
        .unwrap();
    assert_eq!(row.history.len(), 1);
    assert_eq!(row.history[0].reason, goal::Reason::TurnFailed);
    assert_eq!(row.history[0].actor, goal::Actor::Gateway);
    for now in 201..=332 {
        let control = if row.status == Status::Paused {
            goal::Control::Resume
        } else {
            goal::Control::Pause
        };
        row = row.control(control, now).unwrap().unwrap();
    }
    assert_eq!(row.history.len(), 128);
    assert_eq!(row.history[0].changed_at, 205);
    assert_eq!(row.history.last().unwrap().changed_at, 332);
    assert_schema("gateway", "session_goal", &json!(row));
}
