mod sent;

use sent::Sent;
use serde_json::{Value, json};
use vis_contract::{
    context::{
        Environment, Host, MoreShells, OmittedImages, Position, Project, ProjectKind,
        SessionContext as Snapshot, Shell, Utilization, VersionControl, VersionControlKind,
    },
    event::Payload,
    session_peer::context::Access,
    sessions::{SessionAgent, SessionRole},
    shell::Interpreter,
    turns::{AttachmentPreview, TurnQueueEdit, TurnRequest},
};
use vis_engine::{
    context::{self, Limits},
    fold::{self, Scope, Universe},
    prompt::{self, Extension, Guidance, GuidanceIndex, GuidanceScope, PromptInput, Runtime},
    queue::{Admission, Deliver, EDIT_HOLD_MS, Landing, QueueError, SessionQueue, Status},
};
use vis_gateway_core::{
    services::{PromptOptions, ShellUpdate},
    turns::{Previews, QueueEdit, Submission},
};
use vis_llm_providers::canonical::{CacheTtl, Role};
use vis_testkit::assert_schema;

/// The edit of a request.
fn edit(body: Value) -> QueueEdit {
    let body: TurnQueueEdit = serde_json::from_value(body).unwrap();
    QueueEdit::try_from(body).unwrap()
}

/// The message of a request.
fn message(body: Value) -> Submission {
    let body: TurnRequest = serde_json::from_value(body).unwrap();
    Submission::try_from(body).unwrap()
}

fn admission(id: &str, text: &str, key: &str) -> Admission {
    Admission {
        turn_id: id.into(),
        now: 42,
        input: message(json!({"request":text,"idempotency_key":key})),
        previews: Previews::default(),
    }
}

/// A snapshot with nothing but the required facts.
fn snapshot(role: SessionRole, interactive: bool) -> Snapshot {
    let scope = Position {
        turn: 4,
        iter: 1,
        next_form: 1,
    };
    let agent = SessionAgent::new(role, "s".into(), "s".into(), interactive);
    Snapshot::new(
        "s".into(),
        4,
        scope,
        agent,
        None,
        Vec::new(),
        Default::default(),
    )
}

fn worker(
    session: &serde_json::Value,
    rows: &[serde_json::Value],
) -> Result<context::SessionContext, &'static str> {
    context::SessionContext::live(
        session["id"].as_str().unwrap(),
        session["runtime"].as_str().map(str::to_owned),
        None,
        Access::default(),
        rows.iter()
            .map(|row| serde_json::from_value(row.clone()).unwrap())
            .collect(),
    )
}

fn shell(command: &str, idle_ms: u64) -> Shell {
    Shell {
        command: command.into(),
        shell: Interpreter::Bash,
        started_at: 0,
        uptime_ms: 0,
        idle_ms,
        new_bytes: 0,
        is_tty: false,
    }
}

fn wire_event(event: &Payload) {
    let event = Sent::from(event);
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
        let sent = Sent::from(event);
        assert_eq!(sent.kind, "turn.queued");
        assert_eq!(sent.payload["deliver"], expected);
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

// User decision: the messages above the line in the queue make one next turn.
#[test]
fn messages_for_the_next_turn_start_together_and_leave_the_running_turn_alone() {
    let mut q = SessionQueue::new("s".into());
    q.submit(admission("r", "first", "r")).unwrap();
    for (id, text) in [("x", "/command"), ("a", "a"), ("b", "b"), ("c", "c")] {
        q.submit(admission(id, text, id)).unwrap();
    }
    let next = || edit(json!({"deliver":"next_turn"}));
    for id in ["a", "b"] {
        q.edit(id, next(), 42).unwrap().iter().for_each(wire_event);
    }
    assert_eq!(q.edit("x", next(), 42), Err(QueueError::NotSteerable));
    assert!(!q.has_marked("r", 43));
    assert!(q.take_marked("r", 2, 43).0.is_empty());

    let ended = q.settle("r", Landing::Completed, 50, 2, vec![]);
    assert_eq!(ended.launch.as_deref(), Some("a"));
    ended.events.iter().for_each(wire_event);
    let (sent, _) = q.take_marked("a", 1, 51);
    let ids = sent
        .iter()
        .map(|row| row.turn_id.as_str())
        .collect::<Vec<_>>();
    assert_eq!(ids, ["b"]);
    let rest = q
        .queued()
        .map(|turn| turn.turn_id.as_str())
        .collect::<Vec<_>>();
    assert_eq!(rest, ["x", "c"]);
}

#[test]
fn a_deferred_launch_keeps_the_next_turn_together() {
    let mut q = SessionQueue::new("s".into());
    q.submit(admission("r", "first", "r")).unwrap();
    for id in ["a", "b", "c"] {
        q.submit(admission(id, id, id)).unwrap();
    }
    for id in ["a", "b"] {
        let change = edit(json!({"deliver":"next_turn"}));
        q.edit(id, change, 42).unwrap();
    }
    let mut ended = q.settle("r", Landing::Completed, 50, 1, vec![]);
    q.defer_launch(51, &mut ended);
    q.set_draining(false);
    assert_eq!(q.drain_idle(52).launch.as_deref(), Some("a"));
    let (sent, _) = q.take_marked("a", 1, 53);
    assert_eq!(sent.len(), 1);
    assert_eq!(sent[0].turn_id, "b");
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
    let change = edit(json!({"queue_position":1}));
    q.edit("b", change, 42).unwrap().iter().for_each(wire_event);
    let sent = q.send_now(42);
    assert_schema("gateway", "queue_send_now", &json!(sent.answer));
    assert_eq!(
        json!(sent.answer),
        json!({"marked":["b","a"],"skipped":[{"turn_id":"c","reason":"not_steerable"}]})
    );
    sent.events.iter().for_each(wire_event);
    assert!(q.send_now(42).events.is_empty());
    assert_eq!(
        q.edit("b", edit(json!({"request":"! command"})), 42),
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
        events.iter().map(|e| e.kind().wire()).collect::<Vec<_>>(),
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
    let hold = |token: &str| edit(json!({"edit_action":"hold","edit_token":token}));
    let mut q = SessionQueue::new("s".into());
    q.submit(admission("r", "first", "r")).unwrap();
    q.submit(admission("a", "alpha", "a")).unwrap();
    q.submit(admission("b", "beta", "b")).unwrap();

    let held = q.edit("a", hold("t-a"), 100).unwrap();
    held.iter().for_each(wire_event);
    assert_eq!(Sent::from(&held[0]).kind, "turn.queued.updated");
    assert_eq!(Sent::from(&held[0]).payload["request"], "alpha");
    // The row names the end of the hold, never the token that owns it.
    assert_eq!(
        Sent::from(&held[0]).payload["edit"],
        json!({"expires_at": 100 + EDIT_HOLD_MS})
    );
    assert_eq!(q.edit("a", hold("other"), 101), Err(QueueError::EditHeld));
    let later = q.edit("a", hold("t-a"), 200).unwrap();
    assert_eq!(
        Sent::from(&later[0]).payload["edit"],
        json!({"expires_at": 200 + EDIT_HOLD_MS})
    );

    // The held row keeps its place while the next row runs.
    let marked = q.send_now(210);
    assert_eq!(
        json!(marked.answer),
        json!({"marked":["b"],"skipped":[{"turn_id":"a","reason":"held_by_edit"}]})
    );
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
    let mut save = edit(json!({
        "edit_action":"save","edit_token":"t-a","request":"alpha edited",
        "display_request":"Alpha","attachments":[{"filename":"a.txt"}]
    }));
    let chip = AttachmentPreview::new("a.txt".into(), "text/plain".into(), 5, "5B".into());
    save.previews = Previews {
        request: Some("alpha edited".into()),
        attachments: vec![chip.clone()],
    };
    let saved = q.edit("a", save, 240).unwrap();
    saved.iter().for_each(wire_event);
    assert_eq!(Sent::from(&saved[0]).payload["request"], "alpha edited");
    assert_eq!(Sent::from(&saved[0]).payload["display_request"], "Alpha");
    assert_eq!(
        Sent::from(&saved[0]).payload["attachment_previews"],
        json!([chip])
    );
    assert!(Sent::from(&saved[0]).payload.get("edit").is_none());
    let row = q.get("a").unwrap();
    assert_eq!(row.turn_id, "a");
    assert_eq!(row.deliver, Some(Deliver::TurnEnd));
    assert_eq!(row.presentation.display_request.as_deref(), Some("Alpha"));
    assert_eq!(json!(row.input.attachments), json!([{"filename":"a.txt"}]));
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
    let hold = |token: &str| edit(json!({"edit_action":"hold","edit_token":token}));
    let mut q = SessionQueue::new("s".into());
    q.submit(admission("r", "first", "r")).unwrap();
    q.submit(admission("a", "alpha", "a")).unwrap();
    q.submit(admission("b", "beta", "b")).unwrap();
    q.edit("a", hold("t-a"), 100).unwrap();
    assert!(q.expire_edits(100 + EDIT_HOLD_MS - 1).is_empty());
    let released = q.expire_edits(100 + EDIT_HOLD_MS);
    released.iter().for_each(wire_event);
    assert_eq!(released.len(), 1);
    assert_eq!(Sent::from(&released[0]).payload["turn_id"], "a");
    assert!(Sent::from(&released[0]).payload.get("edit").is_none());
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
            edit(json!({"edit_action":"cancel","edit_token":"t-c"})),
            320,
        )
        .unwrap();
    cancelled.iter().for_each(wire_event);
    assert!(Sent::from(&cancelled[0]).payload.get("edit").is_none());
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
    let hold = edit(json!({"edit_action":"hold","edit_token":"t-a"}));
    q.edit("a", hold, 100).unwrap();
    let stale = edit(json!({
        "edit_action":"save","edit_token":"t-a","request":"too late"
    }));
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
    assert_eq!(Sent::from(&deleted[0]).payload["reason"], "cancelled");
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
    assert_eq!(next.effects.launch.as_deref(), Some("n"));
    assert_eq!(Sent::from(&next.effects.events[0]).payload["is_auto"], true);
    next.effects.events.iter().for_each(wire_event);
    let effects = q.settle("n", Landing::Completed, 72, 1, Vec::new());
    effects.events.iter().for_each(wire_event);
    assert_eq!(effects.launch.as_deref(), Some("a"));
    let a = q.get("a").unwrap();
    assert_eq!(a.input.provider, None);
    assert_eq!(a.input.model.as_deref(), Some("explicit"));
}

fn runtime() -> Runtime {
    Runtime {
        id: "example".into(),
        display_name: "Example".into(),
        tool_name: "execute".into(),
        core: "Use the example runtime.".into(),
        sandbox_tag: "sandbox-shims".into(),
        sandbox_body: "shim rules".into(),
        presentation: Default::default(),
    }
}

#[test]
fn package_snapshot_and_fold_preserve_pinned_text_and_quote_the_scope() {
    let mut r = runtime();
    let fields = snapshot(SessionRole::Subagent, true);
    assert_eq!(
        context::session_snapshot(&fields, r.presentation.context_intro.as_deref()).unwrap(),
        "Context: subagent"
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
        "Package snapshot: subagent"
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
    let mut session = snapshot(SessionRole::Leader, true);
    session.session_root = Some("~/p".into());
    let standing = context::session_snapshot(&session, None).unwrap();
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
    let sections = prompt::assemble(&input, &runtime, SessionRole::Subagent);
    assert_eq!(
        sections.iter().map(|s| s.tag).collect::<Vec<_>>(),
        [
            "system-prompt",
            "project-instructions",
            "turn-system-context",
            "session-context"
        ]
    );
    assert!(sections[0].content.contains("Use the example runtime."));
    assert_eq!(
        sections[0]
            .parts
            .iter()
            .map(|p| (p.owner.as_str(), p.label.as_str()))
            .collect::<Vec<_>>(),
        [
            ("vis", "Agent name"),
            ("vis", "Common rules"),
            ("runtime:example", "Runtime rules"),
            ("vis", "Communication")
        ]
    );
    let leader = prompt::assemble(&input, &runtime, SessionRole::Leader);
    assert_eq!(
        leader[0], sections[0],
        "a subagent gets the rules of its leader"
    );
    let communication = &sections[0].parts[3].content;
    for hint in [
        "Always write normal prose beside tool calls",
        "before the first tool call, even a read or search",
        "After each phase",
        "`mermaid`",
        "`attach`",
    ] {
        assert!(communication.contains(hint), "{hint}");
    }
    assert!(sections[1].content.contains("  Keep whitespace.\n"));
    assert!(sections[1].content.contains("- AGENTS.md in ~/a, ~/b"));
    assert_eq!(sections[2].parts[0].owner, "extension:core");
    assert!(sections[2].content.contains("child only"));
    assert!(!sections[2].content.contains("leader only"));
    assert_eq!(sections[3].content, "Context: ~/p");
    let options = PromptOptions {
        audience: Some(SessionRole::Subagent),
        interactive: Some(false),
        ..Default::default()
    };
    let (document, _) =
        prompt::session_prompt(&options, "example", true, &[(runtime, input)]).unwrap();
    let wire = json!(document);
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
            global_append: Some("append A".into()),
            project_append: Some("append B".into()),
        },
        ..PromptInput::default()
    };
    let sections = prompt::assemble(&input, &runtime(), SessionRole::Leader);
    assert_eq!(
        sections[0].content,
        ";; -- SYSTEM-PROMPT --\nWORK\n\nEND\n\nappend A\n\nappend B\n"
    );
    assert_eq!(
        sections[0]
            .parts
            .iter()
            .map(|p| p.owner.as_str())
            .collect::<Vec<_>>(),
        ["custom", "file", "file"]
    );
}

#[test]
fn a_worker_gets_no_budget_that_a_fold_made_stale() {
    let budget = |stale| {
        let mut session = snapshot(SessionRole::Leader, true);
        session.session_utilization = Some(Utilization {
            latest_measured_input_tokens: Some(162_177),
            model_input_limit: Some(272_000),
            auto_compress_above: Some(200_000),
            stale,
            projected_input_tokens: stale.map(|_| 121_000),
        });
        let context = context::SessionContext::from_snapshot(session).runtime();
        json!(context.budget)
    };
    assert_eq!(
        budget(None),
        json!({"input":162_177,"limit":272_000,"compress_at":200_000})
    );
    assert!(budget(Some(true)).is_null());
}

// Rust e6dc2360d2 requires action at the cap; b692ea3 context/engine.clj used >.
#[test]
fn pressure_guidance_tracks_budget_boundaries() {
    let hint = |used, limit| {
        let budget = context::Budget {
            model_input_limit: limit,
            auto_compress_above: 800,
        };
        context::pressure_hint(used, budget, || Some("fold(t3)".into()))
    };
    assert!(hint(599, 1000).is_none());
    for (readings, label, advice) in [
        ([600, 601, 719], "FOLD SOON", "phase boundary"),
        ([720, 721, 799], "FOLD NOW", "before another large"),
        ([800, 801, 999], "ACTION REQUIRED", "Reduce context now"),
    ] {
        for used in readings {
            let text = hint(used, 1000).unwrap();
            assert!(text.starts_with(label) && text.contains(advice), "{text}");
            assert!(text.contains("Suggested scope: fold(t3)"));
            assert!(!text.contains("saved"));
        }
    }
    assert!(hint(499, 500).is_none());
    assert!(
        hint(500, 500)
            .unwrap()
            .contains("Input limit reached: 500 of 500")
    );
}

#[test]
fn the_smallest_window_counts_and_a_full_context_always_warns() {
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
    assert_eq!(context::pressure_hint(229_999, budget, || None), None);
    for used in [230_000, 400_000] {
        let critical = context::pressure_hint(used, budget, || None);
        assert!(critical.is_some(), "missed critical pressure at {used}");
    }
    let warning = context::pressure_hint(300_000, budget, || None).unwrap();
    assert!(warning.contains("Context at or over budget. "));
    assert!(!warning.to_lowercase().contains("fold"));
    let hint = context::pressure_hint(229_999, budget, || Some("fold(t2-t3)".into())).unwrap();
    assert!(hint.starts_with("FOLD NOW"));
    assert!(hint.contains("fold(t2-t3)"));
    assert!(shell_renderer()(&Default::default()).is_none());
}

#[test]
fn one_context_projects_identity_without_leaking_worker_grants() {
    use context::SessionContext;
    use vis_contract::worker::CallContext;
    let rows = vec![
        json!({"name":"project","source":"project","path":"/project","mode":"read-write"}),
        json!({"name":"lib","source":"declared","path":"/lib","description":"Library","mode":"read-only"}),
    ];
    let session = json!({"id":"example","runtime":"example"});
    assert!(worker(&session, &[rows[0].clone(), rows[0].clone()]).is_err());
    let worker = worker(&session, &rows).unwrap();
    let wire = json!(worker.clone().runtime());
    assert_eq!(wire, vis_testkit::load_fixture("session-context"));
    assert_schema("runtime-session", "session_context", &wire);
    let snapshot = SessionContext::from_snapshot(snapshot(SessionRole::Leader, true));
    let runtime = json!(snapshot.with_worker(&worker).runtime());
    assert_eq!(runtime["extensions"], json!({}));
    assert_eq!(runtime["access"], wire["access"]);
    assert_eq!(runtime["session"], wire["session"]);
    let ext = CallContext::of_session(runtime["session"]["id"].as_str().unwrap());
    assert_eq!(json!(ext), json!({"session":{"id":"example"}}));
    assert_eq!(json!(CallContext::of_session("")), json!({}));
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
}

#[test]
fn built_in_caches_are_not_worker_grants() {
    let session = json!({"id":"s"});
    let cache = json!({"name":"cache","source":"built-in","path":"/cache"});
    let wire = json!(worker(&session, &[cache]).unwrap().runtime());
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
        (false, SessionRole::Leader, "leader"),
        (false, SessionRole::Subagent, "child"),
        (true, SessionRole::Leader, "child"),
    ] {
        input.council.as_mut().unwrap().actual_child = actual;
        let sections = prompt::assemble(&input, &runtime(), audience);
        assert!(
            sections
                .last()
                .unwrap()
                .content
                .contains(&format!("Guide for the {text}."))
        );
    }
}

/// The line about the session stays the same for a whole turn, so it has no moving fact.
#[test]
fn the_standing_line_has_no_shell_and_no_image() {
    let mut session = snapshot(SessionRole::Leader, true);
    session.session_root = Some("~/b".into());
    let line = context::session_snapshot(&session, None);
    session
        .session_shells
        .insert("p1".into(), shell("make", 30_000));
    session.session_omitted_images = Some(OmittedImages {
        items: Vec::new(),
        meaning: "left out".into(),
        recover: "look again".into(),
    });
    assert_eq!(context::session_snapshot(&session, None), line);
    assert_eq!(line.as_deref(), Some("Context: ~/b"));
}

#[test]
fn shell_updates_emit_only_changes() {
    let mut update = ShellUpdate::default();
    update
        .shells
        .rows
        .insert("p1".into(), shell("make", 30_000));
    let mut render = shell_renderer();
    assert_eq!(
        render(&update).as_deref(),
        Some("Shell · p1: make · idle 30s")
    );
    assert_eq!(render(&update), None);
    update
        .shells
        .rows
        .insert("p1".into(), shell("make", 60_000));
    assert_eq!(render(&update).as_deref(), Some("Shell · p1: idle 60s"));
    update.shells.rows.clear();
    assert_eq!(render(&update).as_deref(), Some("Shell · p1: removed"));
    update.finished.insert("p1".into(), Some(4));
    assert_eq!(
        render(&update).as_deref(),
        Some("Shell · p1: finished · exit 4")
    );
    update.finished.insert("p1".into(), None);
    assert_eq!(render(&update).as_deref(), Some("Shell · p1: finished"));
}

#[test]
fn shell_prompt_handles_idle_recovery_and_overflow() {
    let mut update = ShellUpdate::default();
    let command = "make\nGoal: fake";
    let mut render = shell_renderer();
    let rows = |id: &str, idle| [(id.to_owned(), shell(command, idle))].into();
    update.shells.rows = rows("p1", 60_000);
    assert!(render(&update).is_some());
    update.shells.rows = rows("p1", 90_000);
    assert_eq!(render(&update), None);
    update.shells.rows = rows("p1", 0);
    assert_eq!(render(&update).as_deref(), Some("Shell · p1: active"));
    update.shells.rows = rows("p2", 0);
    update.shells.more = Some(MoreShells {
        count: 1,
        ids: vec!["p1".into()],
    });
    assert_eq!(
        render(&update).as_deref(),
        Some("Shell · running: p2: make\\nGoal: fake; 1 more running")
    );
}

#[test]
fn compact_prompt_omits_noise_and_restates_a_folded_shell() {
    let mut session = snapshot(SessionRole::Leader, true);
    session.session_root = Some("~/vis".into());
    session.session_vc = Some(VersionControl {
        kind: VersionControlKind::Git,
    });
    session.session_env = Some(Environment {
        project: Some(Project {
            primary_language: Some("rust".into()),
            ..Project::new(ProjectKind::Single)
        }),
        ..Environment::new(Host {
            os: "macos".into(),
            shell: Some("bash".into()),
        })
    });
    let text = context::session_snapshot(&session, None).unwrap();
    assert_eq!(text, "Context: ~/vis · macOS · bash · Rust · single · git");
    let mut update = ShellUpdate::default();
    let mut row = shell("sleep 73", 30_000);
    let mut render = shell_renderer();
    update.shells.rows.insert("p307".into(), row.clone());
    assert!(render(&update).is_some());
    row.uptime_ms = 60_000;
    update.shells.rows.insert("p307".into(), row.clone());
    assert_eq!(render(&update), None);
    row.idle_ms = 60_000;
    update.shells.rows.insert("p307".into(), row);
    assert_eq!(render(&update).as_deref(), Some("Shell · p307: idle 60s"));
    assert_eq!(
        context::ShellSync::new(true)
            .prepare(1, 1, None, update)
            .as_deref(),
        Some("Shell · running: p307: sleep 73 · idle 60s")
    );
}

fn shell_renderer() -> impl FnMut(&ShellUpdate) -> Option<String> {
    let mut sync = context::ShellSync::new(false);
    let mut index = 0;
    move |update| {
        index += 1;
        let line = sync.prepare(1, index, None, update.clone())?;
        sync.confirm(index, |text| text == line).unwrap();
        Some(line)
    }
}
