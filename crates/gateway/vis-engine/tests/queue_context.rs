use serde_json::json;
use vis_engine::{
    context::{self, Limits},
    fold::{self, Scope, Universe},
    prompt::{
        self, Audience, Extension, Guidance, GuidanceIndex, GuidanceScope, PromptInput, Runtime,
    },
    queue::{
        Admission, Deliver, EDIT_HOLD_MS, Event, Landing, Previews, QueueEdit, QueueError,
        RoutePick, SessionQueue, Status, validate_submission,
    },
};
use vis_llm_providers::canonical::{CacheTtl, Role};
use vis_testkit::assert_schema;

fn admission(id: &str, text: &str, key: &str) -> Admission {
    Admission {
        turn_id: id.into(),
        now: 42,
        pick: RoutePick {
            provider: Some("p".into()),
            model: Some("m".into()),
        },
        input: validate_submission(json!({"request":text,"idempotency_key":key}), None).unwrap(),
        previews: Previews::default(),
    }
}

fn wire_event(event: &Event) {
    let mut ev = event.payload.clone();
    ev["type"] = json!(event.kind);
    ev["seq"] = json!(1);
    ev["schema"] = json!(1);
    ev["ts"] = json!(42);
    ev["session_id"] = json!("s");
    assert_schema("gateway", "session_event", &ev);
    assert_schema(
        "gateway",
        &format!("{}_payload", event.kind.replace('.', "_")),
        &event.payload,
    );
}

#[test]
fn live_voice_marks_only_spoken_messages_at_admission() {
    let mut q = SessionQueue::new("s".into());
    q.submit(admission("r", "work", "r")).unwrap();
    for (id, text, expected) in [
        ("a", "check logs", "next_iteration"),
        ("b", "/command", "turn_end"),
        ("c", "check tests", "next_iteration"),
    ] {
        let mut spoken = admission(id, text, id);
        spoken.input.turn_features = Some(
            serde_json::from_value(json!({
                "voice_projection": true, "voice_segments": true
            }))
            .unwrap(),
        );
        let accepted = q.submit(spoken).unwrap();
        let event = &accepted.effects.events[0];
        assert_eq!(event.kind, "turn.queued");
        assert_eq!(event.payload["deliver"], expected);
        wire_event(event);
    }
    let (sent, _) = q.take_marked("r", 1, 43);
    assert_eq!(
        sent.iter()
            .map(|row| row.turn_id.as_str())
            .collect::<Vec<_>>(),
        ["a", "c"]
    );
}

// Queued send-now is one ordered iteration input.
#[test]
fn queue_marks_moves_and_holds_a_sent_receipt() {
    let mut q = SessionQueue::new("s".into());
    assert_eq!(
        q.submit(admission("r", "first", "r1"))
            .unwrap()
            .effects
            .launch
            .as_deref(),
        Some("r")
    );
    for (id, text) in [("a", "a"), ("b", "b"), ("c", "/command")] {
        let accepted = q.submit(admission(id, text, id)).unwrap();
        assert_eq!(accepted.http_status(), 202);
        assert_schema("gateway", "turn", &json!(accepted.turn));
        accepted.effects.events.iter().for_each(wire_event);
    }
    let edit = QueueEdit::parse(&json!({"queue_position":1})).unwrap();
    q.edit("b", edit, 42).unwrap().iter().for_each(wire_event);
    let sent = q.send_now(42);
    assert_eq!(sent.marked, ["b", "a"]);
    assert_eq!(sent.skipped, [("c".into(), "not_steerable")]);
    sent.events.iter().for_each(wire_event);
    assert!(q.send_now(42).events.is_empty());
    assert_eq!(
        q.edit(
            "b",
            QueueEdit::parse(&json!({"request":"! command"})).unwrap(),
            42
        ),
        Err(QueueError::NotSteerable)
    );
    let (delivery, events) = q.take_marked("r", 2, 50);
    assert_eq!(
        delivery
            .iter()
            .map(|d| d.turn_id.as_str())
            .collect::<Vec<_>>(),
        ["b", "a"]
    );
    assert_eq!(
        events.iter().map(|e| e.kind).collect::<Vec<_>>(),
        ["turn.queued.sent", "turn.queued.sent"]
    );
    events.iter().for_each(wire_event);
    assert_eq!(
        json!(delivery.iter().map(|d| d.user_input()).collect::<Vec<_>>()),
        json!([{"queued_turn_id":"b","request":"b"},{"queued_turn_id":"a","request":"a"}])
    );
    let receipt = q.submit(admission("new", "other text", "b")).unwrap();
    assert_eq!(receipt.http_status(), 200);
    assert_eq!(receipt.turn.status, Status::Sent);
    assert_eq!(receipt.turn.sent_at, Some(50));
    assert_eq!(receipt.turn.iteration, Some(2));
    assert_schema("gateway", "turn", &json!(receipt.turn));
    assert_eq!(
        q.queued().map(|t| t.turn_id.as_str()).collect::<Vec<_>>(),
        ["c"]
    );
}

/// Hold, save, release and expiry keep the row's ID, place and delivery mode.
#[test]
fn a_held_queued_turn_waits_for_its_editor_alone() {
    let hold =
        |token: &str| QueueEdit::parse(&json!({"edit_action":"hold","edit_token":token})).unwrap();
    let mut q = SessionQueue::new("s".into());
    q.submit(admission("r", "first", "r")).unwrap();
    q.submit(admission("a", "alpha", "a")).unwrap();
    q.submit(admission("b", "beta", "b")).unwrap();

    let held = q.edit("a", hold("t-a"), 100).unwrap();
    held.iter().for_each(wire_event);
    assert_eq!(held[0].kind, "turn.queued.updated");
    assert_eq!(held[0].payload["request"], "alpha");
    // The row names the end of the hold, never the token that owns it.
    assert_eq!(
        held[0].payload["edit"],
        json!({"expires_at": 100 + EDIT_HOLD_MS})
    );
    assert_eq!(q.edit("a", hold("other"), 101), Err(QueueError::EditHeld));
    let later = q.edit("a", hold("t-a"), 200).unwrap();
    assert_eq!(
        later[0].payload["edit"],
        json!({"expires_at": 200 + EDIT_HOLD_MS})
    );

    // The held row keeps its place while the next row runs.
    let marked = q.send_now(210);
    assert_eq!(marked.marked, ["b"]);
    assert_eq!(marked.skipped, [("a".into(), "held_by_edit")]);
    let (deliveries, _) = q.take_marked("r", 2, 220);
    assert_eq!(
        deliveries
            .iter()
            .map(|d| d.turn_id.as_str())
            .collect::<Vec<_>>(),
        ["b"]
    );
    // The hold kept the row's delivery mode; the mark did not reach it.
    assert_eq!(q.get("a").unwrap().deliver, Some(Deliver::TurnEnd));
    let drained = q.settle("r", Landing::Completed, 230, 2, Vec::new());
    assert_eq!(
        drained.launch, None,
        "the held row waits while its editor works"
    );
    assert!(q.queued().any(|turn| turn.turn_id == "a"));

    // Saving applies the edit, drops the hold and keeps ID and mode.
    let mut save = QueueEdit::parse(&json!({
        "edit_action":"save","edit_token":"t-a","request":"alpha edited",
        "display_request":"Alpha","attachments":[{"filename":"a.txt"}]
    }))
    .unwrap();
    save.previews = Previews {
        request: Some("alpha edited".into()),
        attachments: vec![json!({"filename":"a.txt"})],
    };
    let saved = q.edit("a", save, 240).unwrap();
    saved.iter().for_each(wire_event);
    assert_eq!(saved[0].payload["request"], "alpha edited");
    assert_eq!(saved[0].payload["display_request"], "Alpha");
    assert_eq!(
        saved[0].payload["attachment_previews"],
        json!([{"filename":"a.txt"}])
    );
    assert!(saved[0].payload.get("edit").is_none());
    let row = q.get("a").unwrap();
    assert_eq!(row.turn_id, "a");
    assert_eq!(row.deliver, Some(Deliver::TurnEnd));
    assert_eq!(row.presentation.display_request.as_deref(), Some("Alpha"));
    assert_eq!(
        row.input.attachments,
        [json!({"filename":"a.txt"}).as_object().unwrap().clone()]
    );
    let finished = q.drain_idle(250);
    assert_eq!(finished.launch.as_deref(), Some("a"));
    assert_eq!(
        q.get("a").unwrap().input.request,
        "alpha edited",
        "the saved text is the one that starts"
    );
}

/// A client that closes its editor loses the hold, and the row starts.
#[test]
fn an_expired_hold_releases_the_row() {
    let hold =
        |token: &str| QueueEdit::parse(&json!({"edit_action":"hold","edit_token":token})).unwrap();
    let mut q = SessionQueue::new("s".into());
    q.submit(admission("r", "first", "r")).unwrap();
    q.submit(admission("a", "alpha", "a")).unwrap();
    q.submit(admission("b", "beta", "b")).unwrap();
    q.edit("a", hold("t-a"), 100).unwrap();
    assert!(q.expire_edits(100 + EDIT_HOLD_MS - 1).is_empty());
    let released = q.expire_edits(100 + EDIT_HOLD_MS);
    released.iter().for_each(wire_event);
    assert_eq!(released.len(), 1);
    assert_eq!(released[0].payload["turn_id"], "a");
    assert!(released[0].payload.get("edit").is_none());
    // The release alone starts nothing while the first turn runs.
    assert!(q.drain_idle(200).launch.is_none());
    let drained = q.settle("r", Landing::Completed, 210, 1, Vec::new());
    assert_eq!(drained.launch.as_deref(), Some("a"));

    // Cancel releases the row without changing it.
    let after_a = q.settle("a", Landing::Completed, 300, 1, Vec::new());
    assert_eq!(after_a.launch.as_deref(), Some("b"));
    q.submit(admission("c", "gamma", "c")).unwrap();
    q.edit("c", hold("t-c"), 310).unwrap();
    let cancelled = q
        .edit(
            "c",
            QueueEdit::parse(&json!({"edit_action":"cancel","edit_token":"t-c"})).unwrap(),
            320,
        )
        .unwrap();
    cancelled.iter().for_each(wire_event);
    assert!(cancelled[0].payload.get("edit").is_none());
    assert_eq!(q.get("c").unwrap().presentation.request, "gamma");
    let after = q.settle("b", Landing::Completed, 330, 1, Vec::new());
    assert_eq!(after.launch.as_deref(), Some("c"));
}

/// A save from an editor whose hold ran out changes nothing.
#[test]
fn a_save_after_its_hold_ran_out_is_refused() {
    let mut q = SessionQueue::new("s".into());
    q.submit(admission("r", "first", "r")).unwrap();
    q.submit(admission("a", "alpha", "a")).unwrap();
    let hold = QueueEdit::parse(&json!({"edit_action":"hold","edit_token":"t-a"})).unwrap();
    q.edit("a", hold, 100).unwrap();
    let stale = QueueEdit::parse(&json!({
        "edit_action":"save","edit_token":"t-a","request":"too late"
    }))
    .unwrap();
    assert_eq!(
        q.edit("a", stale, 100 + EDIT_HOLD_MS),
        Err(QueueError::EditExpired)
    );
    let row = q.get("a").unwrap();
    assert_eq!(row.presentation.request, "alpha");
    assert_eq!(row.input.request, "alpha");
    // The refused save left no marker behind: the row starts when its turn ends.
    assert!(row.presentation.edit.is_none());
    let drained = q.settle("r", Landing::Completed, 70_000, 1, Vec::new());
    assert_eq!(drained.launch.as_deref(), Some("a"));
    assert_eq!(q.get("a").unwrap().input.request, "alpha");
}

// Stop drops pre-stop work immediately, not later arrivals.
#[test]
fn cancel_fence_orders_submissions_at_the_same_clock_tick() {
    let mut q = SessionQueue::new("s".into());
    q.submit(admission("r", "first", "key")).unwrap();
    q.submit(admission("a", "before", "a")).unwrap();
    assert_eq!(
        q.interrupt("r", Some("different owner")),
        Err(QueueError::NotOwner)
    );
    let deleted = q.interrupt("r", Some("key")).unwrap();
    assert_eq!(deleted[0].payload["reason"], "cancelled");
    deleted.iter().for_each(wire_event);
    assert!(q.get("a").is_none());
    q.submit(admission("b", "after", "a")).unwrap();
    assert!(q.interrupt("r", None).unwrap().is_empty());
    let landed = q.settle("r", Landing::UserCancelled, 60, 1, Vec::new());
    assert_eq!(landed.launch.as_deref(), Some("b"));
    landed.events.iter().for_each(wire_event);
    assert!(
        q.settle("r", Landing::Failed, 60, 1, Vec::new())
            .events
            .is_empty()
    );
}

#[test]
fn route_is_frozen_and_new_real_input_reopens_failed_queue() {
    let mut q = SessionQueue::new("s".into());
    q.submit(admission("r", "first", "r")).unwrap();
    let mut a = admission("a", "queued", "a");
    a.input.model = Some("explicit".into());
    q.submit(a).unwrap();
    let effects = q.settle("r", Landing::Failed, 70, 1, Vec::new());
    effects.events.iter().for_each(wire_event);
    assert!(q.is_paused());
    assert_eq!(effects.launch, None);
    let next = q.submit(admission("n", "fresh", "n")).unwrap();
    assert_eq!(next.turn.input.provider.as_deref(), Some("p"));
    assert_eq!(next.effects.launch.as_deref(), Some("n"));
    assert_eq!(next.effects.events[0].payload["is_auto"], true);
    next.effects.events.iter().for_each(wire_event);
    let effects = q.settle("n", Landing::Completed, 72, 1, Vec::new());
    effects.events.iter().for_each(wire_event);
    assert_eq!(effects.launch.as_deref(), Some("a"));
    let a = q.get("a").unwrap();
    assert_eq!(a.input.provider, None);
    assert_eq!(a.input.model.as_deref(), Some("explicit"));
}

#[test]
fn submission_requires_text_after_composing_drafts() {
    let body = json!({"request":"  ","display_request":"shown"});
    assert_schema("gateway", "turn_request", &body);
    assert_eq!(
        validate_submission(body.clone(), None).unwrap_err().message,
        "request must be a non-blank string"
    );
    let req = validate_submission(body, Some("draft")).unwrap();
    assert_eq!(req.request, "draft");
    assert_eq!(req.display_request.as_deref(), Some("shown\n\ndraft"));
    assert!(validate_submission(json!({"request":42}), None).is_err());
}

fn runtime() -> Runtime {
    Runtime {
        id: "example".into(),
        display_name: "Example".into(),
        tool_name: "execute".into(),
        core: [
            "Use the CLI runtime.".into(),
            "Use the interactive runtime.".into(),
        ],
        sandbox_tag: "sandbox-shims".into(),
        sandbox_body: "shim rules".into(),
        presentation: Default::default(),
    }
}

#[test]
fn package_snapshot_and_fold_preserve_pinned_text_and_quote_the_scope() {
    let mut r = runtime();
    let fields = serde_json::from_value(json!({"role":"leader"})).unwrap();
    assert_eq!(
        context::session_snapshot(&fields, r.presentation.context_intro.as_deref()).unwrap(),
        "Context: role: leader"
    );
    assert_eq!(r.fold_call("t1"), "fold_session call with scope \"t1\"");
    assert_eq!(
        r.guide(prompt::Guide::CouncilLead, "Neutral lead"),
        "Neutral lead"
    );
    r.presentation.context_intro = Some("Package snapshot:".into());
    r.presentation.fold_call = Some("(fold {scope})".into());
    r.presentation.guides[prompt::Guide::CouncilLead as usize] = Some("Package lead".into());
    assert_eq!(
        context::session_snapshot(&fields, r.presentation.context_intro.as_deref()).unwrap(),
        "Package snapshot: role: leader"
    );
    assert_eq!(r.fold_call("t1\"\n"), r#"(fold "t1\"\n")"#);
    assert_eq!(
        r.guide(prompt::Guide::CouncilLead, "Neutral lead"),
        "Package lead"
    );
}

// Report stable sections, not one opaque blob.
#[test]
fn inspection_and_send_share_order_parts_and_audience() {
    let standing =
        context::session_snapshot(json!({"root":"~/p"}).as_object().unwrap(), None).unwrap();
    let runtime = runtime();
    let extension = |name: &str, builtin| Extension {
        name: name.into(),
        alias: None,
        builtin,
        common: Some(format!("{name} common")),
        leader: Some("leader only".into()),
        subagent: Some("child only".into()),
    };
    let input = PromptInput {
        agent_name: "Vis".into(),
        guidance: vec![Guidance {
            scope: GuidanceScope::Project,
            name: "AGENTS.md".into(),
            path: "~/p/AGENTS.md".into(),
            body: "  Keep whitespace.\n".into(),
        }],
        added_roots: ["~/a", "~/b"]
            .map(|root| GuidanceIndex {
                root: root.into(),
                path: format!("{root}/AGENTS.md"),
            })
            .into(),
        extensions: vec![extension("plug", false), extension("core", true)],
        standing_context: Some(standing),
        ..PromptInput::default()
    };
    let sections = prompt::assemble(&input, &runtime, Audience::Subagent, false);
    assert_eq!(
        sections.iter().map(|s| s.tag).collect::<Vec<_>>(),
        [
            "system-prompt",
            "project-instructions",
            "turn-system-context",
            "session-context"
        ]
    );
    assert!(sections[0].content.contains("Use the CLI runtime."));
    assert_eq!(
        sections[0]
            .parts
            .iter()
            .map(|p| (p.owner.as_str(), p.label.as_str()))
            .collect::<Vec<_>>(),
        [
            ("vis", "Agent name"),
            ("vis", "Common rules"),
            ("runtime:example", "Runtime rules")
        ]
    );
    let interactive = prompt::assemble(&input, &runtime, Audience::Subagent, true);
    for section in [&sections[0], &interactive[0]] {
        assert!(!section.content.contains("## Decide"));
    }
    assert_eq!(interactive[0].parts[2].label, "Runtime rules");
    let communication = &interactive[0].parts[3];
    assert!(communication.content.starts_with("## Communication\n"));
    assert!(
        interactive[0]
            .content
            .contains("before the first tool call, even a read or search")
    );
    for hint in ["`mermaid`", "`attach`", "HTML", "audio"] {
        assert!(communication.content.contains(hint));
        assert!(!sections[0].content.contains(hint));
    }
    assert!(!sections[0].content.contains("## Communication"));
    assert!(sections[1].content.contains("  Keep whitespace.\n"));
    assert!(sections[1].content.contains("- AGENTS.md in ~/a, ~/b"));
    assert_eq!(sections[2].parts[0].owner, "extension:core");
    assert!(sections[2].content.contains("child only"));
    assert!(!sections[2].content.contains("leader only"));
    assert_eq!(sections[3].content, "Context: ~/p");
    let wire = prompt::handle_session_prompt("s", None, Some("subagent"), Some("false"), || {
        Some(prompt::SavedPrompt {
            own_runtime: "example".into(),
            default_interactive: true,
            variants: vec![(runtime, input)],
        })
    })
    .unwrap();
    assert_schema("gateway", "session_prompt", &wire);
    assert_eq!(wire["token_source"], "estimate");
    assert_eq!(wire["audience"], "subagent");
    assert_eq!(wire["messages"][1]["parts"][0]["path"], "~/p/AGENTS.md");
    let mut messages = prompt::messages(&sections);
    messages.push(vis_engine::transcript::text_message(Role::User, "request"));
    prompt::mark_cache(
        &mut messages,
        CacheTtl::FiveMinutes,
        Some(&sections[3].content),
    );
    assert_eq!(
        messages
            .iter()
            .map(|m| m.parts[0].cache.is_some())
            .collect::<Vec<_>>(),
        [false, false, true, false, true]
    );
    assert_eq!(
        prompt::Query::parse(None, None, Some("TRUE"))
            .unwrap_err()
            .code,
        "invalid-query"
    );
}

#[test]
fn custom_prompt_precedence_preserves_source_attribution() {
    let input = PromptInput {
        agent_name: "Test".into(),
        overrides: prompt::Overrides {
            project_replace: Some(" \r\n  WORK  \r\n\r\n\r\n  END".into()),
            global_replace: Some("global".into()),
            config: Some("config".into()),
            config_replaces: true,
            caller: Some("caller".into()),
            global_append: Some("append A".into()),
            project_append: Some("append B".into()),
        },
        ..PromptInput::default()
    };
    let sections = prompt::assemble(&input, &runtime(), Audience::Leader, true);
    assert_eq!(
        sections[0].content,
        ";; -- SYSTEM-PROMPT --\nWORK\n\nEND\n\ncaller\n\nappend A\n\nappend B\n"
    );
    assert_eq!(
        sections[0]
            .parts
            .iter()
            .map(|p| p.owner.as_str())
            .collect::<Vec<_>>(),
        ["custom", "turn", "file", "file"]
    );
}

#[test]
fn pending_fold_shows_the_estimate_but_never_supplies_a_stale_worker_budget() {
    let raw = json!({"session_utilization":{
        "auto_compress_above":200000,"model_input_limit":272000,
        "latest_measured_input_tokens":162177,"stale":true,"projected_input_tokens":121000
    }});
    let fields = raw.as_object().unwrap();
    let view = context::session_view(fields);
    assert_eq!(view["utilization"], raw["session_utilization"]);
    assert!(
        context::SessionContext::from_snapshot(fields)
            .runtime()
            .get("budget")
            .is_none()
    );
}

// Rust e6dc2360d2 requires action at the cap; b692ea3 context/engine.clj used >.
#[test]
fn pressure_guidance_tracks_budget_boundaries() {
    let hint = |used, limit| {
        context::utilization(
            context::Budget {
                model_input_limit: limit,
                auto_compress_above: 800,
            },
            used,
            true,
            || Some("fold(t3)".into()),
        )
        .hint
    };
    assert!(hint(None, 1000).is_none());
    assert!(hint(Some(599), 1000).is_none());
    for (readings, label, advice) in [
        ([600, 601, 719], "FOLD SOON", "phase boundary"),
        ([720, 721, 799], "FOLD NOW", "before another large"),
        ([800, 801, 999], "ACTION REQUIRED", "Reduce context now"),
    ] {
        for used in readings {
            let text = hint(Some(used), 1000).unwrap();
            assert!(text.starts_with(label) && text.contains(advice), "{text}");
            assert!(text.contains("Suggested scope: fold(t3)"));
            assert!(!text.contains("saved"));
        }
    }
    assert!(hint(Some(499), 500).is_none());
    assert!(
        hint(Some(500), 500)
            .unwrap()
            .contains("Input limit reached: 500 of 500")
    );
}

#[test]
fn window_priority_and_pressure_do_not_mutate_exact_utilization() {
    let budget = context::context_budget(
        "azure/chatgpt-test",
        Limits {
            routed: Some(470000),
            caller: Some(&json!("400000")),
            served: [Some(&json!(123)), None],
            ..Limits::default()
        },
    );
    assert_eq!(
        budget,
        context::Budget {
            model_input_limit: 400000,
            auto_compress_above: 230000
        }
    );
    assert_eq!(
        context::context_budget("claude-5-opus", Limits::default()).auto_compress_above,
        200000
    );
    let idle = context::utilization(budget, Some(229999), true, || None);
    assert_eq!(idle.hint, None);
    for (used, can_fold) in [(230000, true), (230000, false), (400000, false)] {
        let critical = context::utilization(budget, Some(used), can_fold, || None);
        assert!(
            critical.hint.is_some(),
            "missed critical pressure at {used}"
        );
    }
    let over = context::utilization(budget, Some(300000), true, || None);
    let warning = over.hint.unwrap();
    assert!(warning.contains("300k of 230k"));
    assert!(!warning.to_lowercase().contains("fold"));
    assert_eq!(idle.latest_measured_input_tokens, Some(229999));
    let actual = context::utilization(budget, Some(229999), true, || Some("fold(t2-t3)".into()));
    assert!(actual.hint.as_deref().unwrap().starts_with("FOLD NOW"));
    assert!(actual.hint.as_deref().unwrap().contains("fold(t2-t3)"));
    let session=context::session_view(json!({"session_id":"s","session_turn":4,"session_root":"~/b",
        "session_env":{"host":{"clock":123,"os":"macos"}},"session_utilization":actual,"session_agent":{"session_id":"s","leader_id":"s","interactive":false},
        "session_goal_status":"active"}).as_object().unwrap());
    assert_eq!(
        session["utilization"]["latest_measured_input_tokens"],
        229999
    );
    assert_eq!(
        context::standing_context(&session),
        *json!({"root":"~/b","env":{"host":{"os":"macos"}},"agent":{"interactive":false}})
            .as_object()
            .unwrap()
    );
    assert!(shell_renderer()(&Default::default()).is_none());
}

#[test]
fn one_context_projects_identity_without_leaking_worker_grants() {
    use context::SessionContext;
    let rows = vec![
        json!({"name":"project","source":"project","path":"/project","mode":"read-write"}),
        json!({"name":"lib","source":"declared","path":"/lib","description":"Library","mode":"read-only"}),
    ];
    let session = json!({"id":"example","runtime":"example","access":{"jailed":false}})
        .as_object()
        .unwrap()
        .clone();
    assert!(
        SessionContext::worker(session.clone(), vec![rows[0].clone(), rows[0].clone()]).is_err()
    );
    let worker = SessionContext::worker(session, rows).unwrap();
    let wire = worker.clone().runtime();
    assert_eq!(wire, vis_testkit::load_fixture("session-context"));
    assert_schema("runtime-session", "session_context", &wire);
    let raw = json!({"session_id":"example","session_access":{"filesystem":{"forged":"read-write"}},"session_extension_context":{"id":"bad","runtime_id":"bad","report":true},"session_shells":{}});
    let snapshot = SessionContext::from_snapshot(raw.as_object().unwrap());
    let standing = snapshot.standing();
    let runtime = snapshot.with_worker(&worker).runtime();
    assert!(!standing.contains_key("report"));
    assert_eq!(runtime["extensions"], json!({}));
    assert_eq!(runtime["access"], wire["access"]);
    assert!(runtime["session"].get("runtime_id").is_none());
    let ext = SessionContext::extension(runtime["session"]["id"].as_str().unwrap());
    assert_eq!(json!(ext), json!({"session":{"id":"example"}}));
    assert!(SessionContext::extension("").is_empty());
    let mut call =
        vis_testkit::load_fixture("runtime-protocol")["valid"]["Call a named package"]["value"]
            .clone();
    call["context"] = json!(ext);
    assert_schema("runtime-protocol", "call_request", &call);
    call["context"]["filesystem"] = json!({});
    assert!(vis_testkit::validate_schema("runtime-protocol", "call_request", &call).is_err());
}

// Open ranges freeze and active scopes refuse.
#[test]
fn fold_open_range_excludes_future_steps_and_keep_live_boundaries() {
    let universe = Universe {
        current_turn: Some(3),
        steps: ["t1/i1", "t3/i1", "t3/i2"]
            .map(|s| Scope::parse(s).unwrap())
            .into(),
        prior_turns: [1, 2].into(),
    };
    let selected = fold::select(
        &universe,
        &json!({"key":"[\"-t2\",\"t3/i1-\"]","gist":" takeaways "}),
        None,
    )
    .unwrap()
    .unwrap();
    assert_eq!(
        json!(selected.intent),
        json!({"issued_turn":3,"gist":"takeaways","scopes":["t1/i1","t3/i1","t3/i2"],"turns":[1,2]})
    );
    for turn in ["t1", "t3"] {
        let marker = format!("{turn}/*");
        assert_eq!(
            fold::select(&universe, &json!(marker), None).unwrap(),
            fold::select(&universe, &json!(turn), None).unwrap()
        );
    }
    let error = fold::select(&universe, &json!("-t3/i3"), None).unwrap_err();
    assert_eq!(error.code, "vis/fold-session-active-turn");
    assert_eq!(error.suggested_key.as_deref(), Some("-t3/i2"));
    let exact = fold::select(&universe, &json!("t1/i1"), None)
        .unwrap()
        .unwrap();
    assert!(exact.intent.turns.is_empty());
    assert!(fold::fold_owner(&[selected.intent], 3, Scope::parse("t3/i3")).is_none());
    assert_eq!(context::rescue_target(2, 1000, None), Some(100));
    assert_eq!(
        context::smallest_projection(12, 80, 100, |n| (100 - n as u64 * 5, n)),
        Some(4)
    );
}

#[test]
fn built_in_caches_are_not_worker_grants_or_prompt_facts() {
    let session = json!({"id":"s","access":{}}).as_object().unwrap().clone();
    let cache = json!({"name":"cache","source":"built-in","path":"/cache"});
    let context = context::SessionContext::worker(session, vec![cache]).unwrap();
    assert!(!context.standing().contains_key("filesystem"));
    let wire = context.runtime();
    assert_eq!(wire["filesystem"]["cache"]["path"], "/cache");
    assert_eq!(wire["access"]["filesystem"], json!({}));
    assert!(wire["session"].get("root").is_none());
}

#[test]
fn requested_child_audience_and_existing_child_each_select_the_child_guide() {
    let mut input = PromptInput {
        council: Some(prompt::CouncilGuide {
            actual_child: false,
            leader: "Guide for the leader.".into(),
            child: "Guide for the child.".into(),
        }),
        ..Default::default()
    };
    for (actual, audience, text) in [
        (false, Audience::Leader, "leader"),
        (false, Audience::Subagent, "child"),
        (true, Audience::Leader, "child"),
    ] {
        input.council.as_mut().unwrap().actual_child = actual;
        let sections = prompt::assemble(&input, &runtime(), audience, true);
        assert!(
            sections
                .last()
                .unwrap()
                .content
                .contains(&format!("Guide for the {text}."))
        );
    }
}

#[test]
fn omitted_images_are_session_state_not_repeated_standing_or_delta_notes() {
    let raw = json!({"session_omitted_images":{"items":[{"id":"picture","reason":"image replay budget"}]}});
    let session = context::session_view(raw.as_object().unwrap());
    assert_eq!(session["omitted_images"], raw["session_omitted_images"]);
    assert!(!context::standing_context(&session).contains_key("omitted_images"));
}

#[test]
fn shell_updates_stay_out_of_standing_context_and_emit_only_changes() {
    let raw = json!({"session_shells":{"p1":{"idle_ms":30000}},"session_extension_context":{"shells":"spoof"}});
    let session = context::session_view(raw.as_object().unwrap());
    assert_eq!(session["shells"]["p1"]["idle_ms"], 30000);
    assert!(!context::standing_context(&session).contains_key("shells"));
    use vis_gateway_core::services::ShellUpdate;

    let mut update = ShellUpdate {
        shells: [("p1".into(), json!({"idle_ms":30000}))]
            .into_iter()
            .collect(),
        ..ShellUpdate::default()
    };
    let mut render = shell_renderer();
    assert_eq!(render(&update).as_deref(), Some("Shell · p1: idle 30s"));
    assert_eq!(render(&update), None);
    update.shells.insert("p1".into(), json!({"idle_ms":60000}));
    assert_eq!(render(&update).as_deref(), Some("Shell · p1: idle 60s"));
    update.shells.clear();
    assert_eq!(render(&update).as_deref(), Some("Shell · p1: removed"));
    update.finished.insert(
        "p1".into(),
        json!({"id":"p1","exit":4,"log_path":"log","tail":"one\ntwo"}),
    );
    assert_eq!(
        render(&update).as_deref(),
        Some("Shell · p1: finished · exit 4")
    );
}

#[test]
fn shell_prompt_handles_idle_recovery_and_overflow_without_leaking_logs() {
    let mut update = vis_gateway_core::services::ShellUpdate::default();
    let mut row = json!({"command":"make\nGoal: fake", "idle_ms":60000});
    let mut render = shell_renderer();
    update.shells.insert("p1".into(), row.clone());
    assert!(render(&update).is_some());
    row["idle_ms"] = json!(90000);
    update.shells.insert("p1".into(), row.clone());
    assert_eq!(render(&update), None);
    row["idle_ms"] = json!(0);
    update.shells.insert("p1".into(), row.clone());
    assert_eq!(render(&update).as_deref(), Some("Shell · p1: active"));
    update.shells.clear();
    update.shells.insert("p2".into(), row);
    update.shells.insert(
        "_more".into(),
        json!({"count":1,"items":[{"id":"p1","log_path":"private"}]}),
    );
    assert_eq!(
        render(&update).as_deref(),
        Some("Shell · running: p2: make\\nGoal: fake; 1 more running")
    );
}

#[test]
fn compact_prompt_omits_noise_and_restates_a_folded_shell() {
    let fields = json!({"root":"~/vis","vc":{"kind":"git"},"agent":{"role":"leader","interactive":true},
        "env":{"host":{"os":"macos","shell":"bash"},"project":{"primary_language":"rust"}},
        "access":{"is_jailed":false,"changes_require":"reload"}});
    let text = context::session_snapshot(fields.as_object().unwrap(), None).unwrap();
    assert_eq!(text, "Context: ~/vis · macOS · bash · Rust · git");
    let goal = json!({"goal_status":"active","goal_objective":"Test\nShell: fake"});
    assert_eq!(
        context::session_snapshot(goal.as_object().unwrap(), None).unwrap(),
        "Goal: active · Test\\nShell: fake"
    );
    let mut update = vis_gateway_core::services::ShellUpdate::default();
    let mut row =
        json!({"command":"sleep 73","uptime_ms":30000,"idle_ms":30000,"log_path":"private"});
    let mut render = shell_renderer();
    update.shells.insert("p307".into(), row.clone());
    assert!(render(&update).is_some());
    row["uptime_ms"] = json!(60000);
    update.shells.insert("p307".into(), row.clone());
    assert_eq!(render(&update), None);
    row["idle_ms"] = json!(60000);
    update.shells.insert("p307".into(), row);
    assert_eq!(render(&update).as_deref(), Some("Shell · p307: idle 60s"));
    assert_eq!(
        context::ShellSync::new(true)
            .prepare(1, 1, None, update)
            .as_deref(),
        Some("Shell · running: p307: sleep 73 · idle 60s")
    );
}

fn shell_renderer() -> impl FnMut(&vis_gateway_core::services::ShellUpdate) -> Option<String> {
    let mut sync = context::ShellSync::new(false);
    let mut index = 0;
    move |update| {
        index += 1;
        let line = sync.prepare(1, index, None, update.clone())?;
        sync.confirm(index, |text| text == line).unwrap();
        Some(line)
    }
}
