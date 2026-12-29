use serde_json::json;
use vis_contract::{
    nullable::Nullable,
    sessions::GoalEnd,
    turns::{TurnRequest, TurnSettledStatus},
};
use vis_engine::{
    cache::{self, Checkpoint, Loss, Miss, Namespace, Reuse, Sample, Target},
    dispatch::{self, Facts, Path, Slash, Template},
    goal::{self, Goal, Status},
    queue::{self, SessionQueue},
    transcript::text_message,
};
use vis_gateway_core::turns::Submission;
use vis_llm_providers::canonical::{CacheTtl, Content, Message, MessageKind, Role, Route, Usage};
use vis_testkit::assert_schema;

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
        TurnSettledStatus::Completed
    );
    let completed = accounted.update_goal(GoalEnd::Complete, 150).unwrap();
    assert!(completed.check_budget(&started, 151).is_none());
    assert!(goal::halt(&started, Some(&completed)).is_none());
    assert!(completed.account_reply(&started, None, 152).is_none());
    for row in [started, accounted, limited, completed] {
        assert_schema("gateway", "session_goal", &json!(row));
    }
}

#[test]
fn a_saved_request_resumes_only_for_the_same_rules_and_account() {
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
        context: context.clone(),
        at_ms: 20,
        messages: vec![stable.clone(), old.clone(), tail.clone()],
        ends: Vec::new(),
    };
    let target = Target {
        route: &route,
        context: &context,
        now_ms: 20 + cache::ttl_ms("p"),
    };
    let request = [stable, old.clone(), tail.clone(), next.clone()];
    let loss = |route: &Route, now, request: &[_]| checkpoint.loss(route, now, request);
    assert_eq!(loss(&route, 21, &request), Loss::Provider);
    assert_eq!(loss(&route, 21 + target.now_ms, &request), Loss::Expired);
    assert_eq!(loss(&route, 21, &request[1..]), Loss::Rules);
    let gist = text_message(Role::User, "gist").with_kind(MessageKind::FoldSummary);
    let folded = [request[0].clone(), gist, tail.clone()];
    assert_eq!(
        loss(&route, 21, &folded).to_string(),
        "message 1 changed (FoldSummary)"
    );
    let resumed = checkpoint.resume(target, &request).unwrap();
    assert_eq!(resumed.messages, request);
    assert_eq!(resumed.kept, 3);
    let late = Target {
        now_ms: target.now_ms + 1,
        ..target
    };
    assert_eq!(checkpoint.resume(late, &request), Err(Miss::Expired));
    let rules = text_message(Role::System, "other");
    assert_eq!(
        checkpoint.resume(target, &[rules, old, tail, next]),
        Err(Miss::Rules)
    );
    let other = Namespace {
        id: "other".into(),
        ..context.clone()
    };
    let moved = Target {
        context: &other,
        ..target
    };
    assert_eq!(checkpoint.resume(moved, &request), Err(Miss::Context));
}

#[test]
fn changed_rules_follow_the_old_messages() {
    let route = Route {
        provider: "p".into(),
        model: "m".into(),
    };
    let context = Namespace {
        id: "namespace".into(),
        fixed_prefix_weight: 50,
    };
    let target = Target {
        route: &route,
        context: &context,
        now_ms: 21,
    };
    let rules = |second: &str| {
        let guide = format!("Use short words.\n{second}\nRun the tests.");
        [
            text_message(Role::System, "You are Vis."),
            text_message(Role::System, guide),
        ]
    };
    let user = |text: &str| text_message(Role::User, text).with_kind(MessageKind::UserRequest);
    let talk = |turns: usize| -> Vec<Message> {
        let turn = |at| {
            let answer = format!("Answer {at}. {}", "word ".repeat(400));
            [
                user(&format!("Question {at}")),
                text_message(Role::Assistant, answer),
            ]
        };
        (0..turns).flat_map(turn).collect()
    };
    let join = |rules: [Message; 2], talk: Vec<Message>| [rules.to_vec(), talk].concat();
    let sent = |messages: Vec<Message>| Checkpoint {
        route: route.clone(),
        context: context.clone(),
        at_ms: 20,
        messages,
        ends: Vec::new(),
    };
    let words = |messages: &[Message]| -> Vec<String> {
        let updates = messages
            .iter()
            .filter(|m| m.parts.kind() == Some(MessageKind::RulesUpdate));
        updates
            .map(|m| match &m.parts[0].content {
                Content::Text { text } => text.clone(),
                _ => String::new(),
            })
            .collect()
    };

    // The old messages stay as they were. The change comes after them.
    let old = join(rules("Ask first."), talk(2));
    let next = join(rules("Never ask."), talk(3));
    let first = sent(old.clone()).resume(target, &next).unwrap();
    assert_eq!(first.kept, old.len());
    assert_eq!(first.messages[..old.len()], old);
    assert_eq!(first.messages[old.len() + 1..], next[old.len()..]);
    let [told] = words(&first.messages).try_into().unwrap();
    assert!(
        told.contains("\n-Ask first.\n+Never ask.\n") && !told.contains("You are Vis"),
        "{told}"
    );

    // The next turn has the same rules, so it says nothing new.
    let last = sent(first.messages.clone());
    let next = join(rules("Never ask."), talk(4));
    let second = last.resume(target, &next).unwrap();
    assert_eq!(second.kept, first.messages.len());
    assert_eq!(second.messages[..second.kept], first.messages);
    assert_eq!(words(&second.messages).len(), 1);
    assert_eq!(last.loss(&route, 21, &next), Loss::Provider);

    // Each change names the difference to the rules at the start.
    let third = last
        .resume(target, &join(rules("Ask twice."), talk(4)))
        .unwrap();
    assert_eq!(third.kept, first.messages.len());
    let [_, told] = words(&third.messages).try_into().unwrap();
    assert!(told.contains("\n-Ask first.\n+Ask twice.\n"), "{told}");
    let back = last
        .resume(target, &join(rules("Ask first."), talk(4)))
        .unwrap();
    assert_eq!(back.kept, first.messages.len());
    let [_, told] = words(&back.messages).try_into().unwrap();
    assert!(!told.contains("ask."), "{told}");

    // A fold takes the news away, so it comes again after the messages that stay.
    let mut folded = join(rules("Never ask."), talk(4));
    folded[4] = text_message(Role::User, "gist").with_kind(MessageKind::FoldSummary);
    let again = last.resume(target, &folded).unwrap();
    assert_eq!(again.kept, 4);
    assert_eq!(words(&again.messages[4..5]).len(), 1);
    assert_eq!(again.messages[5..], folded[4..]);

    // A short talk starts again with the new rules: the change is longer than the talk.
    let short = sent(join(rules("Ask first."), vec![user("Hello")]));
    let next = join(rules("Never ask."), vec![user("Hello"), user("Now?")]);
    assert_eq!(short.resume(target, &next), Err(Miss::Rules));
    assert_eq!(short.loss(&route, 21, &next), Loss::Rules);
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
    let absent = queue.cancel_current(Some("key"), 100).unwrap();
    assert_eq!(absent.http_status, 200);
    assert_schema("gateway", "turn_cancel_refusal", &json!(absent.response));
    let submit = |id: &str| queue::Admission {
        turn_id: id.into(),
        now: 42,
        previews: Default::default(),
        input: Submission::try_from(TurnRequest {
            request: Nullable::Value("Hello".into()),
            idempotency_key: Some(id.into()),
            ..TurnRequest::default()
        })
        .unwrap(),
    };
    queue.submit(submit("r")).unwrap();
    queue.submit(submit("q")).unwrap();
    assert_eq!(
        queue.cancel_current(Some("other"), 100),
        Err(queue::QueueError::NotOwner)
    );
    let refused = queue.cancel_turn("q", 100).unwrap();
    assert_schema("gateway", "turn_cancel_refusal", &json!(refused.response));
    let accepted = queue.cancel_current(Some("r"), 100).unwrap();
    assert_eq!(accepted.http_status, 202);
    assert_eq!(queue.get("r").unwrap().cancelling_at, Some(100));
    queue.cancel_current(None, 101).unwrap();
    assert_eq!(queue.get("r").unwrap().cancelling_at, Some(100));
    assert_eq!(accepted.turn_to_signal.as_deref(), Some("r"));
    assert_schema("gateway", "turn_cancel_success", &json!(accepted.response));
    assert_eq!(json!(accepted.events[0])["reason"], "cancelled");
}

#[test]
fn a_cancel_without_a_key_stops_the_turn_that_runs() {
    let mut queue = SessionQueue::new("s".into());
    assert_eq!(queue.cancel_current(None, 100).unwrap().http_status, 200);
    let turn = queue::Admission {
        turn_id: "r".into(),
        now: 42,
        previews: Default::default(),
        input: Submission::try_from(TurnRequest {
            request: Nullable::Value("Hello".into()),
            idempotency_key: Some("of another client".into()),
            ..TurnRequest::default()
        })
        .unwrap(),
    };
    queue.submit(turn).unwrap();
    let stopped = queue.cancel_current(None, 100).unwrap();
    assert_eq!(stopped.http_status, 202);
    assert_eq!(stopped.turn_to_signal.as_deref(), Some("r"));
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
    use vis_contract::failure::Category::*;
    use vis_llm_providers::canonical::StreamFailure;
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
        let card = json!(failure.card("turn:error", None, "Fixture failure"));
        assert_eq!(card["kind"], kind);
        assert_eq!(card["request_id"], "request-a");
        assert_schema("content", "content", &json!([card]));
    }
}

/// The database keeps these details with the step.
#[test]
fn the_details_of_a_failure_keep_their_stored_form() {
    use vis_contract::failure::Category;
    use vis_llm_providers::canonical::StreamFailure;
    let mut failure = vis_engine::provider_failure::Failure::from_stream(
        StreamFailure {
            code: None,
            message: "Fixture failure".into(),
            status: None,
            reached_output: false,
        },
        42,
    );
    let known = &mut failure.classification;
    known.category = Category::Unknown;
    known.retryable = false;
    known.reached_model = None;
    let stored = |failure: &vis_engine::provider_failure::Failure| {
        serde_json::to_string(&failure.details()).unwrap()
    };
    assert_eq!(
        stored(&failure),
        r#"{"message":"Fixture failure","category":"unknown","retryable":false}"#
    );
    let known = &mut failure.classification;
    known.category = Category::RateLimited;
    known.retryable = true;
    known.status = Some(429);
    known.request_id = Some("request-a".into());
    known.reached_model = Some(false);
    known.retry_after_ms = Some(1500);
    known.resets_at = Some(-1);
    assert_eq!(
        stored(&failure),
        r#"{"message":"Fixture failure","category":"rate-limited","retryable":true,"status":429,"request_id":"request-a","reached_model":false,"retry_after_ms":1500,"resets_at":-1}"#
    );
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
    let card = json!(failure.card("turn:error", None, &failure.stream.message));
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
    let blocked = active.update_goal(GoalEnd::Blocked, 300).unwrap();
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
    let retired = blocked.retire(400);
    assert_eq!(
        retired.last_change().map(|end| (end.status, end.reason)),
        Some((Status::Cleared, goal::Reason::GoalReplaced))
    );
    assert_schema("gateway", "session_goal", &json!(retired));
    let done = active.update_goal(GoalEnd::Complete, 300).unwrap();
    assert_eq!(done.retire(400), done, "an ended goal keeps its end");
}

#[test]
fn a_cleared_goal_is_told_to_the_model_in_one_turn() {
    let goal = Goal::replace(None, "g".into(), "Build", None, 100).unwrap();
    let clear = |goal: &Goal| goal.control(goal::Control::Clear, 200);
    let cleared = clear(&goal).unwrap().unwrap();
    assert_eq!(clear(&cleared).unwrap(), None);
    assert!(cleared.control(goal::Control::Pause, 300).is_err());
    assert!(cleared.resume(300).is_err());
    let told = cleared.told_in("t2", 300).unwrap();
    assert_eq!(told.time_used_ms, 100);
    assert!(told.is_ended_in("t2") && !told.is_ended_in("t3"));
    assert_eq!(told.told_in("t3", 400), None);
    assert_eq!(goal.told_in("t2", 300), None);
}

/// The store keeps the goal as this JSON, and its type is the one of the wire. When a change of the
/// wire breaks this test, the goals of all sessions need a migration.
#[test]
fn a_stored_goal_reads_and_writes_the_same_json() {
    let stored = r#"{"id":"g","objective":"Build","status":"paused","history":[{"status":"active","changed_at":100,"actor":"user","reason":"goal_set"},{"status":"paused","changed_at":200,"actor":"gateway","reason":"turn_failed","turn_id":"t1"}],"iteration_budget":5,"tokens_used":7,"time_used_ms":9,"revision":2,"version":1,"created_at":100,"updated_at":200,"iterations_used":3}"#;
    let goal: Goal = serde_json::from_str(stored).unwrap();
    assert_eq!(serde_json::to_string(&goal).unwrap(), stored);
    assert_eq!(goal.id, "g");
    assert_eq!((goal.revision, goal.iterations_used), (2, 3));
    let last = goal.last_change().unwrap();
    assert_eq!(last.reason, goal::Reason::TurnFailed);
}

#[test]
fn goal_history_preserves_known_causes_and_bounds_the_snapshot() {
    let first = Goal::replace(None, "g".into(), "Build", None, 100).unwrap();
    let mut row = first
        .pause_on_failure(&first, TurnSettledStatus::Failed, 200)
        .unwrap();
    let history = &row.history;
    assert_eq!(history.len(), 2);
    assert_eq!(history[1].reason, goal::Reason::TurnFailed);
    assert_eq!(history[1].actor, goal::Actor::Gateway);
    for now in 201..=332 {
        let next = if row.status == Status::Paused {
            row.resume(now)
        } else {
            row.control(goal::Control::Pause, now)
        };
        row = next.unwrap().unwrap();
    }
    let history = &row.history;
    assert_eq!(history.len(), 128);
    assert_eq!(history[0].changed_at, 205);
    assert_eq!(history[127].changed_at, 332);
    assert_schema("gateway", "session_goal", &json!(row));
}
