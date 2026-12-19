use crate::workspace;

use super::*;
use serde_json::json;

#[test]
fn next_prompt_is_scoped_to_the_last_completed_turn() {
    let mut app = open();
    push(&mut app, json!({"type":"turn.started","turn_id":"t"}), 10);
    push(
        &mut app,
        json!({"type":"turn.completed","turn_id":"t","content":[]}),
        11,
    );
    let hint = |id| json!({"type":"session.prompt_suggested","turn_id":id,"text":"Test it"});
    push(&mut app, hint("old"), 12);
    assert!(session(&app).prediction.is_none());
    push(&mut app, hint("t"), 13);
    assert_eq!(session(&app).prediction.as_deref(), Some("Test it"));
    push(&mut app, json!({"type":"turn.started","turn_id":"u"}), 14);
    push(&mut app, hint("t"), 15);
    assert!(session(&app).prediction.is_none());
}

#[test]
fn clearing_a_draft_restores_the_next_prompt() {
    for late in [false, true] {
        let mut app = open();
        push(&mut app, json!({"type":"turn.started","turn_id":"t"}), 10);
        push(
            &mut app,
            json!({"type":"turn.completed","turn_id":"t","content":[]}),
            11,
        );
        let hint = json!({"type":"session.prompt_suggested","turn_id":"t","text":"Test it"});
        if !late {
            push(&mut app, hint.clone(), 12);
        }
        scoped(
            &mut app,
            SessionMsg::SetDraft(Draft {
                text: "x".into(),
                ..Draft::default()
            }),
        );
        if late {
            push(&mut app, hint, 13);
        }
        scoped(&mut app, SessionMsg::ClearDraft);
        assert_eq!(session(&app).prediction.as_deref(), Some("Test it"));
    }
}

fn row(id: &str) -> Session {
    Session {
        id: id.into(),
        channel: Some("tui".into()),
        title: None,
        agent_name: String::new(),
        turn_count: 0,
        status: "idle".into(),
        live: false,
        modified_at: None,
        created_at: None,
        favorite_rank: None,
        runtime_id: None,
    }
}

#[test]
fn a_closed_draft_remains_scoped_to_its_session() {
    let mut app = App::new(None);
    app.reduce(Message::Opened(row("first")));
    let draft = Draft {
        text: "ready to send".into(),
        ..Draft::default()
    };
    app.reduce(Message::Session {
        id: "first".into(),
        action: SessionMsg::SetDraft(draft.clone()),
    });
    app.reduce(Message::ClosedSession);
    app.reduce(Message::Opened(row("second")));
    assert!(!app.active_session().unwrap().draft.is_dirty());
    app.reduce(Message::Opened(row("first")));
    assert_eq!(app.active_session().unwrap().draft, draft);
    assert_eq!(app.dirty_session_ids().collect::<Vec<_>>(), ["first"]);
}

fn start_build(app: &mut App) -> String {
    let key = app.next_local_key();
    let update = app.reduce(Message::StartLocal {
        key: key.clone(),
        project_id: None,
        root: None,
    });
    assert!(update.effects.is_empty());
    key
}

fn created(key: String) -> Message {
    Message::BindLocal {
        key,
        session: row("built"),
        data: Value::Null,
        now_ms: 100,
    }
}

#[test]
fn a_build_sends_staged_turns_in_order_only_to_the_bound_session() {
    let mut app = open();
    let key = start_build(&mut app);
    for (client_id, text) in [("seed", "First turn"), ("typed", "Next turn")] {
        for action in [
            SessionMsg::SetDraft(Draft {
                text: text.into(),
                ..Draft::default()
            }),
            SessionMsg::Submit {
                client_id: client_id.into(),
                now_ms: 10,
            },
        ] {
            let update = app.reduce(Message::Session {
                id: key.clone(),
                action,
            });
            assert!(update.effects.is_empty());
        }
    }
    app.reduce(Message::Activate("s".into()));
    let update = app.reduce(created(key));
    let submits: Vec<_> = update
        .effects
        .iter()
        .filter_map(|effect| match effect {
            Effect::Session {
                id,
                request: SessionRequest::Submit { row, .. },
                ..
            } => Some((
                id.as_str(),
                row.client_id.as_deref().unwrap(),
                row.draft.text.as_str(),
            )),
            _ => None,
        })
        .collect();
    assert_eq!(
        submits,
        [
            ("built", "seed", "First turn"),
            ("built", "typed", "Next turn")
        ]
    );
    assert!(
        !update
            .effects
            .contains(&Effect::MarkSessionRead("built".into()))
    );
}

#[test]
fn closing_an_in_flight_build_discards_its_late_reply() {
    let mut app = open();
    let key = start_build(&mut app);
    let closed = app.reduce(Message::ClosedSession);
    assert!(!closed.effects.iter().any(|effect| matches!(
        effect,
        Effect::ReleaseSession(_) | Effect::DeleteUnboundSession(_)
    )));
    assert_eq!(
        app.reduce(created(key)).effects,
        [Effect::DeleteUnboundSession("built".into())]
    );
}

#[test]
fn ready_and_team_changes_need_no_team_read() {
    let mut app = App::new(None);
    app.reduce(Message::Opened(row("leader")));
    let update = event(
        &mut app,
        json!({"type":"session.detail","session_id":"leader","agents":[{"session_id":"a","status":"running","task":"Work","activity":"Read"}]}),
        10,
    );
    assert!(update.effects.is_empty());
    event(
        &mut app,
        json!({"type":"session.team_updated","session_id":"leader","changes":[{"session_id":"a","status":"completed","activity":null}]}),
        11,
    );
    assert_eq!(
        app.active_session().unwrap().team.agents,
        [json!({"session_id":"a","status":"completed","task":"Work"})]
    );
}

fn open() -> App {
    let mut app = App::new(None);
    app.reduce(Message::Opened(row("s")));
    app
}

fn scoped(app: &mut App, action: SessionMsg) -> Update {
    app.reduce(Message::Session {
        id: "s".into(),
        action,
    })
}

fn push(app: &mut App, mut data: Value, now_ms: u64) -> Update {
    data["session_id"] = json!("s");
    event(app, data, now_ms)
}

fn event(app: &mut App, raw: Value, now_ms: u64) -> Update {
    app.reduce(Message::Gateway {
        event: ingress::decode(raw, now_ms),
        now_ms,
    })
}

fn snapshot(app: &mut App, stream: u64, frame: Value) -> Update {
    attach_snapshot(app, stream, frame, false)
}

fn attach_snapshot(app: &mut App, stream: u64, mut frame: Value, recovery: bool) -> Update {
    frame["type"] = json!("session.attached");
    frame["session_id"] = json!("s");
    let stamp = Stamp {
        stream,
        attach: 1,
        token: session(app).epoch,
    };
    app.reduce(Message::AttachFrames(vec![(stamp, frame, 100, recovery)]))
}

fn reply(
    app: &mut App,
    request: SessionRequest,
    result: Result<Value, String>,
    now_ms: u64,
) -> Update {
    app.reduce(Message::Response {
        id: "s".into(),
        epoch: app.session("s").unwrap().epoch,
        request,
        result,
        now_ms,
    })
}

fn session(app: &App) -> &SessionState {
    app.session("s").unwrap()
}

fn draft(app: &mut App, text: &str) {
    scoped(
        app,
        SessionMsg::SetDraft(Draft {
            text: text.into(),
            ..Draft::default()
        }),
    );
}

fn request(update: &Update) -> SessionRequest {
    update
        .effects
        .iter()
        .find_map(|effect| match effect {
            Effect::Session { request, .. } => Some(request.clone()),
            _ => None,
        })
        .expect("expected one session request")
}

#[test]
fn dirty_membership_uses_words_or_attachments_not_unused_paste_memory() {
    let mut app = open();
    let mut d = Draft {
        text: " \t\n".into(),
        ..Draft::default()
    };
    d.pastes.insert("paste".into(), "unused".into());
    scoped(&mut app, SessionMsg::SetDraft(d.clone()));
    assert_eq!(app.dirty_session_ids().count(), 0);
    d.attachments.push(json!({"id":"a","path":"picture.png"}));
    scoped(&mut app, SessionMsg::SetDraft(d));
    app.reduce(Message::ClosedSession);
    assert_eq!(app.dirty_session_ids().collect::<Vec<_>>(), ["s"]);
    app.reduce(Message::DeleteSession("s".into()));
    assert_eq!(app.dirty_session_ids().count(), 0);
}

#[test]
fn epoch_blocks_a_hydration_read_after_close_and_reopen() {
    let mut app = App::new(None);
    app.reduce(Message::Opened(row("s")));
    let old = snapshot(
        &mut app,
        1,
        json!({"epoch":"first","seq":0,"reset":true,"turn":null}),
    );
    let old_epoch = session(&app).epoch;
    draft(&mut app, "first draft");
    app.reduce(Message::ClosedSession);
    app.reduce(Message::Opened(row("s")));
    assert_eq!(session(&app).draft.text, "first draft");
    scoped(&mut app, SessionMsg::ClearDraft);
    let repair = old
        .effects
        .into_iter()
        .find_map(|e| match e {
            Effect::Session {
                request: r @ SessionRequest::Repair(_),
                ..
            } => Some(r),
            _ => None,
        })
        .unwrap();
    app.reduce(Message::Response {
        id: "s".into(),
        epoch: old_epoch,
        request: repair,
        result: Ok(json!({"history":{"turns":[{"turn_id":"old","request":"old"}]}})),
        now_ms: 10,
    });
    assert!(session(&app).history.entries().is_empty());
    assert!(!session(&app).draft.is_dirty());
}

#[test]
fn ring_caps_repeats_commands_and_preserves_a_recall_draft() {
    let mut app = open();
    scoped(
        &mut app,
        SessionMsg::SetSaveableCommands(BTreeSet::from(["/goal".into()])),
    );
    for i in 0..24 {
        scoped(&mut app, SessionMsg::RememberInput(format!("prompt {i}")));
    }
    for text in ["prompt 23", "/reload", "/tmp/work", "/goal show all"] {
        scoped(&mut app, SessionMsg::RememberInput(text.into()));
    }
    assert_eq!(session(&app).history.entries().len(), HISTORY_LIMIT);
    assert_eq!(session(&app).history.entries()[0], "prompt 6");
    assert_eq!(
        &session(&app).history.entries()[18..],
        ["/tmp/work", "/goal show all"]
    );
    draft(&mut app, "editable");
    for _ in 0..24 {
        scoped(&mut app, SessionMsg::HistoryPrevious);
    }
    assert_eq!(session(&app).draft.text, "prompt 6");
    for _ in 0..24 {
        scoped(&mut app, SessionMsg::HistoryNext);
    }
    assert_eq!(session(&app).draft.text, "editable");
}

#[test]
fn older_history_preserves_selected_entry_and_archive_clears_only_its_group() {
    let mut history = History::default();
    history.hydrate(["middle", "newest"]);
    let mut d = Draft::default();
    history.previous(&mut d);
    history.prepend(["oldest", "/reload", "older"]);
    assert_eq!(history.index(), Some(3));
    assert_eq!(d.text, "newest");
    history.previous(&mut d);
    assert_eq!(d.text, "middle");
    let mut app = open();
    scoped(&mut app, SessionMsg::Metadata(json!({"group_id":"g"})));
    scoped(&mut app, SessionMsg::RememberInput("s prompt".into()));
    app.reduce(Message::Opened(row("other")));
    app.reduce(Message::Session {
        id: "other".into(),
        action: SessionMsg::RememberInput("o prompt".into()),
    });
    app.reduce(Message::GroupArchived {
        id: "g".into(),
        archived: true,
    });
    scoped(&mut app, SessionMsg::RememberInput("disabled".into()));
    assert!(session(&app).history.entries().is_empty());
    assert_eq!(
        app.active_session().unwrap().history.entries(),
        ["o prompt"]
    );
    app.reduce(Message::GroupArchived {
        id: "g".into(),
        archived: false,
    });
    scoped(&mut app, SessionMsg::RememberInput("enabled".into()));
    assert_eq!(session(&app).history.entries(), ["enabled"]);
}

#[test]
fn queue_ack_and_broadcast_match_by_identity_not_text() {
    let mut app = open();
    push(
        &mut app,
        json!({"type":"turn.started","turn_id":"running","request":"active"}),
        0,
    );
    draft(&mut app, "repeat");
    let post = request(&scoped(
        &mut app,
        SessionMsg::Submit {
            client_id: "mine".into(),
            now_ms: 1,
        },
    ));
    assert_eq!(session(&app).queue.rows.len(), 1);
    reply(
        &mut app,
        post,
        Ok(json!({"status":"queued","turn_id":"y","request":"repeat"})),
        2,
    );
    for (id, client_id) in [("y", "mine"), ("z", "theirs")] {
        push(
            &mut app,
            json!({"type":"turn.queued","turn_id":id,"request":"repeat","idempotency_key":client_id}),
            3,
        );
    }
    let rows = &session(&app).queue.rows;
    assert_eq!(rows.len(), 2);
    assert!(rows[0].owned);
    assert!(!rows[1].owned);
}

#[test]
fn quick_repeat_is_suppressed_but_deliberate_repeat_is_not() {
    let mut app = open();
    push(
        &mut app,
        json!({"type":"turn.started","turn_id":"running"}),
        0,
    );
    for (id, now, n) in [("first", 10, 1), ("repeat", 20, 1), ("second", 760, 2)] {
        draft(&mut app, "same");
        scoped(
            &mut app,
            SessionMsg::Submit {
                client_id: id.into(),
                now_ms: now,
            },
        );
        assert_eq!(session(&app).queue.rows.len(), n);
    }
}

#[test]
fn editing_an_unnamed_queue_row_retracts_both_kinds_of_ack() {
    let mut app = open();
    push(
        &mut app,
        json!({"type":"turn.started","turn_id":"active"}),
        0,
    );
    draft(&mut app, "queued prompt");
    let post = request(&scoped(
        &mut app,
        SessionMsg::Submit {
            client_id: "local".into(),
            now_ms: 1,
        },
    ));
    scoped(&mut app, SessionMsg::HistoryPrevious);
    assert_eq!(session(&app).draft.text, "queued prompt");
    assert!(session(&app).queue.rows.is_empty());
    let ack = reply(
        &mut app,
        post,
        Ok(json!({"status":"queued","turn_id":"retracted","request":"queued prompt"})),
        2,
    );
    assert_eq!(
        request(&ack),
        SessionRequest::Queue(QueueCommand::Delete("retracted".into()))
    );
    let started = push(
        &mut app,
        json!({"type":"turn.started","turn_id":"retracted","idempotency_key":"local"}),
        3,
    );
    assert_eq!(
        request(&started),
        SessionRequest::Cancel {
            turn_id: "retracted".into(),
            generation: 0
        }
    );
    assert!(session(&app).queue.rows.is_empty());
}

#[test]
fn queue_delete_restores_sibling_words_once_into_the_owner_draft() {
    let mut app = open();
    draft(&mut app, "typing");
    app.reduce(Message::Opened(row("other")));
    push(
        &mut app,
        json!({"type":"turn.queued","turn_id":"q","request":"from sibling"}),
        0,
    );
    let event = json!({"type":"turn.queued.deleted","turn_id":"q","reason":"cancelled","request":"from sibling","attachments":[{"id":"img"}]});
    push(&mut app, event.clone(), 1);
    push(&mut app, event, 2);
    assert_eq!(session(&app).draft.text, "typing\n\nfrom sibling");
    assert_eq!(session(&app).draft.attachments, [json!({"id":"img"})]);
    assert!(!app.active_session().unwrap().draft.is_dirty());
}

#[test]
fn queue_move_echo_keeps_selection_during_a_burst() {
    let mut app = open();
    for turn_id in ["a", "b", "c"] {
        push(&mut app, json!({"type":"turn.queued","turn_id":turn_id}), 0);
    }
    scoped(&mut app, SessionMsg::Queue(QueueMsg::SelectNewest));
    for _ in 0..2 {
        scoped(&mut app, SessionMsg::Queue(QueueMsg::MoveSelected(-1)));
    }
    let order = |app: &App| {
        session(app)
            .queue
            .rows
            .iter()
            .map(|r| r.turn_id.clone().unwrap())
            .collect::<Vec<_>>()
    };
    assert_eq!(order(&app), ["c", "a", "b"]);
    for queue in [json!(["a", "c", "b"]), json!(["c", "a", "b"])] {
        push(
            &mut app,
            json!({"type":"turn.queued.moved","turn_id":"c","queue":queue}),
            0,
        );
        assert_eq!(order(&app), ["c", "a", "b"]);
        assert_eq!(session(&app).queue.focus, Some(0));
    }
    push(
        &mut app,
        json!({"type":"turn.queued.moved","turn_id":"a","queue":["a","c","b"]}),
        0,
    );
    assert_eq!(session(&app).queue.focus, Some(1));
}

#[test]
fn queue_focus_sets_delivery_for_marked_messages_and_skips_commands() {
    let mut app = open();
    for (turn_id, text) in [("a", "one"), ("b", "!run"), ("c", "three")] {
        push(
            &mut app,
            json!({"type":"turn.queued","turn_id":turn_id,"request":text}),
            0,
        );
    }
    for msg in [
        QueueMsg::SelectNewest,
        QueueMsg::ToggleSelection,
        QueueMsg::FocusIndex(1),
        QueueMsg::ToggleSelection,
    ] {
        scoped(&mut app, SessionMsg::Queue(msg));
    }
    let update = scoped(
        &mut app,
        SessionMsg::Queue(QueueMsg::SetFocusedDelivery(Delivery::NextIteration)),
    );
    assert!(
        matches!(request(&update), SessionRequest::Queue(QueueCommand::Deliver { turn_id, delivery: Delivery::NextIteration }) if turn_id == "c")
    );
    assert!(session(&app).queue.selected_keys().is_empty());
    let update = scoped(&mut app, SessionMsg::Queue(QueueMsg::SendNow));
    assert_eq!(
        request(&update),
        SessionRequest::Queue(QueueCommand::SendNow)
    );
    assert_eq!(
        session(&app)
            .queue
            .rows
            .iter()
            .map(|row| row.delivery)
            .collect::<Vec<_>>(),
        [
            Delivery::NextIteration,
            Delivery::TurnEnd,
            Delivery::NextIteration
        ]
    );
}

#[test]
fn queue_delivery_refusal_rolls_back_the_mark() {
    let mut app = open();
    push(
        &mut app,
        json!({"type":"turn.queued","turn_id":"q","deliver":"turn_end"}),
        0,
    );
    let mark = request(&scoped(
        &mut app,
        SessionMsg::Queue(QueueMsg::ToggleDelivery(Some(0))),
    ));
    assert_eq!(
        session(&app).queue.rows[0].delivery,
        Delivery::NextIteration
    );
    reply(&mut app, mark, Ok(json!({"accepted":false})), 0);
    assert_eq!(session(&app).queue.rows[0].delivery, Delivery::TurnEnd);
}

#[test]
fn live_trace_stays_visible_during_terminal_handoff_and_after_resend() {
    let mut app = open();
    push(
        &mut app,
        json!({"type":"turn.started","turn_id":"first","request":"hello","position":1}),
        10,
    );
    push(
        &mut app,
        json!({"type":"block.output","turn_id":"first","iteration":1,"form_index":0,"code":"check()","stdout":"ok"}),
        11,
    );
    push(
        &mut app,
        json!({"type":"content.block.delta","turn_id":"first","iteration":1,"block_id":"a","field":"markdown","offset":0,"text":"Answer"}),
        12,
    );
    let terminal = request(&push(
        &mut app,
        json!({"type":"turn.completed","turn_id":"first"}),
        13,
    ));
    assert!(!session(&app).is_loading());
    assert_eq!(
        session(&app).transcript_turns()[0].trace[0].forms[0]
            .stdout
            .as_deref(),
        Some("ok")
    );
    draft(&mut app, "next");
    scoped(
        &mut app,
        SessionMsg::Submit {
            client_id: "next".into(),
            now_ms: 40,
        },
    );
    draft(&mut app, "words after resend");
    reply(
        &mut app,
        terminal,
        Ok(
            json!({"turn_id":"first","status":"completed","content":[{"type":"prose","markdown":"Host answer"}],"iterations":[]}),
        ),
        50,
    );
    assert_eq!(
        session(&app).active_turn.as_ref().unwrap().turn.request,
        "next"
    );
    assert_eq!(session(&app).draft.text, "words after resend");
    let settled = &session(&app).turns[0];
    assert_eq!(settled.content[0]["markdown"], "Host answer");
    assert_eq!(settled.trace[0].forms[0].stdout.as_deref(), Some("ok"));
}

#[test]
fn a_completed_reply_waits_for_saved_usage_and_keeps_the_live_trace() {
    let mut app = open();
    push(&mut app, json!({"type":"turn.started", "turn_id":"t"}), 10);
    push(
        &mut app,
        json!({"type":"block.output", "turn_id":"t", "iteration":1, "form_index":0, "stdout":"ok"}),
        11,
    );
    let update = push(
        &mut app,
        json!({"type":"turn.completed", "turn_id":"t", "content":[{"type":"prose", "markdown":"Done"}]}),
        12,
    );
    assert!(!session(&app).is_loading());
    // Like the reference, the reply waits for its saved usage. The trace stays visible.
    assert!(session(&app).turns.is_empty());
    let parked = session(&app).transcript_turns();
    assert!(parked[0].parked);
    assert_eq!(
        parked[0].content[0]["message"],
        "Sending request to provider..."
    );
    assert_eq!(parked[0].trace[0].forms[0].stdout.as_deref(), Some("ok"));
    reply(
        &mut app,
        request(&update),
        Ok(json!({"turn_id":"t", "status":"completed", "input_tokens":1200})),
        13,
    );
    let turn = &session(&app).turns[0];
    assert_eq!(turn.content[0]["markdown"], "Done");
    assert_eq!(turn.trace[0].forms[0].stdout.as_deref(), Some("ok"));
    assert_eq!(turn.wire["input_tokens"], 1200);
}

#[test]
fn a_fleet_title_does_not_hide_the_next_session_frames() {
    let mut app = open();
    push(
        &mut app,
        json!({"type":"turn.started", "turn_id":"t1", "seq":1}),
        10,
    );
    // The fleet stream numbers its frames on its own cursor.
    let fleet = Message::fleet(
        json!({"type":"session.title_updated", "scope":"fleet", "session_id":"s",
               "title":"Named", "seq":40}),
        11,
    );
    app.reduce(fleet.expect("a title frame"));
    assert_eq!(session(&app).summary.title.as_deref(), Some("Named"));
    push(
        &mut app,
        json!({"type":"turn.completed", "turn_id":"t1", "seq":3,
               "content":[{"type":"prose", "markdown":"Done"}]}),
        12,
    );
    assert!(!session(&app).is_loading());
}

#[test]
fn a_late_saved_reply_keeps_its_place_before_newer_turns() {
    let mut app = open();
    push(
        &mut app,
        json!({"type":"turn.started", "turn_id":"t1", "position":1}),
        10,
    );
    let update = push(
        &mut app,
        json!({"type":"turn.completed", "turn_id":"t1", "position":1,
               "content":[{"type":"prose", "markdown":"First"}]}),
        12,
    );
    // The queue drains at once: the next turn starts and ends before the saved read of t1.
    push(
        &mut app,
        json!({"type":"turn.started", "turn_id":"t2", "position":2}),
        13,
    );
    let order = |app: &App| -> Vec<String> {
        session(app)
            .transcript_turns()
            .iter()
            .filter_map(|t| t.id.clone())
            .collect()
    };
    assert_eq!(order(&app), ["t1", "t2"]);
    let second = push(
        &mut app,
        json!({"type":"turn.completed", "turn_id":"t2", "position":2,
               "content":[{"type":"prose", "markdown":"Second"}]}),
        14,
    );
    reply(
        &mut app,
        request(&second),
        Ok(json!({"turn_id":"t2", "position":2, "status":"completed",
                  "content":[{"type":"prose", "markdown":"Second"}]})),
        15,
    );
    assert_eq!(order(&app), ["t1", "t2"]);
    reply(
        &mut app,
        request(&update),
        Ok(json!({"turn_id":"t1", "position":1, "status":"completed",
                  "content":[{"type":"prose", "markdown":"First"}]})),
        16,
    );
    assert_eq!(order(&app), ["t1", "t2"]);
}

#[test]
fn terminal_uses_exact_correlation_and_does_not_clear_new_editor_text() {
    let mut app = open();
    draft(&mut app, "local request");
    scoped(
        &mut app,
        SessionMsg::Submit {
            client_id: "ours".into(),
            now_ms: 0,
        },
    );
    draft(&mut app, "unrelated typing");
    push(
        &mut app,
        json!({"type":"turn.cancelled","turn_id":"not-ours","idempotency_key":"other"}),
        1,
    );
    assert!(session(&app).is_loading());
    push(
        &mut app,
        json!({"type":"turn.cancelled","turn_id":"ours-turn","idempotency_key":"ours"}),
        2,
    );
    assert!(!session(&app).is_loading());
    assert_eq!(session(&app).turns[0].status, TurnStatus::Cancelled);
    assert_eq!(session(&app).draft.text, "unrelated typing");
}

#[test]
fn stranded_completion_promotes_streamed_prose_without_painting_it_twice() {
    let mut app = open();
    push(&mut app, json!({"type":"turn.started","turn_id":"t"}), 0);
    let event = |kind, id, text| json!({"type":"content.block.delta","turn_id":"t","iteration":1,"block_id":id,"field":kind,"offset":0,"text":text});
    push(&mut app, event("text", "reason", "Thought."), 1);
    push(
        &mut app,
        event("markdown", "reply:assistant-prose:1", "Visible answer"),
        2,
    );
    push(&mut app, json!({"type":"turn.completed","turn_id":"t"}), 3);
    app.reduce(Message::Tick(503));
    let turn = &session(&app).turns[0];
    assert_eq!(turn.content[0]["markdown"], "Visible answer");
    assert_eq!(turn.trace[0].assistant_prose, None);
    assert_eq!(turn.trace[0].thinking.as_deref(), Some("Thought."));
}

#[test]
fn cancel_stops_spinner_and_returns_owned_but_not_sibling_queue_words() {
    for event_first in [false, true] {
        check_cancel_returns_owned_queue(event_first);
    }
}

fn check_cancel_returns_owned_queue(event_first: bool) {
    let mut app = open();
    push(
        &mut app,
        json!({"type":"turn.started","turn_id":"active","request":"keep in transcript"}),
        0,
    );
    draft(&mut app, "mine");
    scoped(
        &mut app,
        SessionMsg::Submit {
            client_id: "mine".into(),
            now_ms: 1,
        },
    );
    push(
        &mut app,
        json!({"type":"turn.queued","turn_id":"other","request":"sibling"}),
        2,
    );
    let cancel = request(&scoped(&mut app, SessionMsg::Cancel { now_ms: 3 }));
    draft(&mut app, "still typing");
    assert!(
        scoped(
            &mut app,
            SessionMsg::Submit {
                client_id: "refused".into(),
                now_ms: 4
            }
        )
        .effects
        .is_empty()
    );
    let terminal = json!({"type":"turn.cancelled","turn_id":"active"});
    if event_first {
        push(&mut app, terminal.clone(), 5);
    }
    reply(&mut app, cancel, Ok(json!({"status":"cancelling"})), 6);
    if !event_first {
        push(&mut app, terminal, 7);
    }
    assert_eq!(app.notices.len(), 1);
    assert_eq!(app.notices[0]["text"], "Queue restored to input — not sent");
    assert_eq!(app.notices[0]["ttl_ms"], 2000);
    assert_eq!(session(&app).draft.text, "still typing\n\nmine");
    assert_eq!(session(&app).queue.rows.len(), 1);
    assert_eq!(session(&app).turns[0].request, "keep in transcript");
    assert!(!session(&app).is_loading());
}

#[test]
fn input_view_events_keep_the_form_out_of_the_live_panes() {
    let mut app = App::new(None);
    app.reduce(Message::Opened(row("s")));
    push(
        &mut app,
        json!({"type":"view.open","seq":1,"kind":"input","view_id":"ask","view":{"id":"ask"}}),
        1,
    );
    let views = &app.active_session().unwrap().views;
    assert!(views.live.is_empty());
    assert_eq!(views.input[0]["id"], "ask");
    app.reduce(Message::Session {
        id: "s".into(),
        action: SessionMsg::View(ViewMsg::Close {
            id: "ask".into(),
            result: Value::Null,
        }),
    });
    assert!(app.active_session().unwrap().views.input.is_empty());
}

#[test]
fn repair_cannot_restore_a_closed_view_or_a_drained_queue_row() {
    let mut app = App::new(None);
    app.reduce(Message::Opened(row("s")));
    let initial = snapshot(
        &mut app,
        1,
        json!({"epoch":"first","seq":0,"reset":true,"turn":null}),
    );
    let repair = initial
        .effects
        .into_iter()
        .find_map(|e| match e {
            Effect::Session {
                request: r @ SessionRequest::Repair(_),
                ..
            } => Some(r),
            _ => None,
        })
        .unwrap();
    push(
        &mut app,
        json!({"type":"turn.queued","seq":1,"turn_id":"q","request":"words"}),
        1,
    );
    push(
        &mut app,
        json!({"type":"turn.queued.drained","seq":2,"turn_id":"q"}),
        2,
    );
    push(
        &mut app,
        json!({"type":"view.open","seq":3,"view_kind":"live","view":{"id":"v","seq":1}}),
        3,
    );
    push(
        &mut app,
        json!({"type":"view.close","seq":4,"view_kind":"live","view_id":"v"}),
        4,
    );
    reply(
        &mut app,
        repair,
        Ok(
            json!({"live":[{"id":"v","seq":1}],"input":[],"queue":{"turns":[{"turn_id":"q"}]},"history":{"turns":[]}}),
        ),
        5,
    );
    assert!(session(&app).views.live.is_empty());
    assert!(session(&app).queue.rows.is_empty());
}

#[test]
fn a_quiet_session_without_a_provider_has_no_deadline() {
    assert_eq!(open().next_tick_ms(17_000), None);
}

#[test]
fn liveness_ignores_a_fresh_stream_then_reads_one_turn_after_silence() {
    let mut app = open();
    push(
        &mut app,
        json!({"type":"turn.started","turn_id":"active","seq":1}),
        1000,
    );
    push(
        &mut app,
        json!({"type":"turn.progress","turn_id":"active","seq":2,"progress":"provider-call"}),
        2000,
    );
    assert!(app.reduce(Message::Tick(10_999)).effects.is_empty());
    assert!(app.reduce(Message::Tick(16_999)).effects.is_empty());
    assert_eq!(app.next_tick_ms(16_999), Some(17_000));
    let probe = request(&app.reduce(Message::Tick(17_000)));
    assert!(
        matches!(probe, SessionRequest::Turn { ref turn_id, purpose: TurnRead::Probe { .. } } if turn_id == "active")
    );
    assert!(app.reduce(Message::Tick(17_500)).effects.is_empty());
    reply(
        &mut app,
        probe,
        Ok(
            json!({"turn_id":"active","status":"failed","content":[{"id":"error","type":"error","message":"Provider rejected request"}]}),
        ),
        18_000,
    );
    assert_eq!(
        session(&app).turns[0].content[0]["message"],
        "Provider rejected request"
    );
}

#[test]
fn limits_poll_starts_for_the_active_provider_and_keeps_the_report_on_refresh() {
    let mut app = open();
    push(
        &mut app,
        json!({"type":"session.model_updated","provider":"p","model":"m"}),
        0,
    );
    let first = request(&app.reduce(Message::Tick(1000)));
    assert!(
        matches!(first, SessionRequest::ProviderLimits { ref provider, .. } if provider == "p")
    );
    reply(&mut app, first, Ok(json!({"status":"ok"})), 1001);
    assert!(app.reduce(Message::Tick(60_999)).effects.is_empty());
    assert_eq!(app.next_tick_ms(60_999), Some(61_000));
    let refresh = request(&app.reduce(Message::Tick(61_000)));
    reply(&mut app, refresh, Err("offline".into()), 61_001);
    assert_eq!(session(&app).provider_limits["p"]["status"], "ok");
}

#[test]
fn provider_limits_invalidate_on_an_idle_tab_and_ignore_stale_result() {
    let mut app = open();
    let changed = json!({"type":"provider.limits_changed","provider_id":"provider"});
    let first = request(&push(&mut app, changed.clone(), 1));
    let second = request(&push(&mut app, changed, 2));
    assert!(!session(&app).is_loading());
    reply(&mut app, second, Ok(json!({"answer":"new"})), 3);
    reply(&mut app, first, Ok(json!({"answer":"old"})), 4);
    assert_eq!(session(&app).provider_limits["provider"]["answer"], "new");
}

#[test]
fn ready_replaces_team_and_disconnect_marks_it_stale() {
    let mut app = open();
    push(
        &mut app,
        json!({"type":"session.detail","cursor":10,"agents":[{"session_id":"c1","status":"running"}]}),
        10,
    );
    app.reduce(Message::StreamDisconnected);
    assert!(session(&app).team.stale);
    push(&mut app, json!({"type":"session.detail","cursor":11}), 11);
    assert!(
        session(&app).team.stale,
        "the former generation is not proof"
    );
    snapshot(
        &mut app,
        2,
        json!({"epoch":"same","seq":11,"reset":false,"missed":[],"turn":null}),
    );
    push(&mut app, json!({"type":"session.detail","cursor":12}), 12);
    assert!(!session(&app).team.stale);
    assert!(session(&app).team.agents.is_empty());
}

#[test]
fn a_resume_applies_missed_rows_once_then_uses_the_snapshot_head() {
    let mut app = open();
    push(
        &mut app,
        json!({"type":"turn.queued","seq":7,"turn_id":"q","request":"recent"}),
        0,
    );
    snapshot(
        &mut app,
        2,
        json!({"epoch":"e1","seq":11,"reset":false,"turn":null,"missed":[
            {"type":"turn.queued.updated","session_id":"s","seq":6,"turn_id":"q","request":"old"},
            {"type":"turn.queued.updated","session_id":"s","seq":9,"turn_id":"q","request":"missed"}
        ]}),
    );
    assert_eq!(session(&app).cursor, 11);
    push(
        &mut app,
        json!({"type":"turn.queued.updated","seq":10,"turn_id":"q","request":"duplicate"}),
        1,
    );
    assert_eq!(session(&app).queue.rows[0].draft.text, "missed");
    snapshot(
        &mut app,
        3,
        json!({"epoch":"e2","seq":2,"reset":true,"turn":null}),
    );
    assert_eq!(session(&app).cursor, 2);
    assert!(session(&app).queue.rows.is_empty());
    push(
        &mut app,
        json!({"type":"turn.queued","seq":3,"turn_id":"q","request":"new era"}),
        3,
    );
    assert_eq!(session(&app).queue.rows[0].draft.text, "new era");
}

#[test]
fn extension_shells_stay_available_but_out_of_background_tasks() {
    let mut tasks = TaskState::default();
    let shell = json!({"id":"a","session_id":"s","kind":"shell","state":"running","started_at":1,"origin":{"extension":"vis-lang-rust"}});
    tasks.ready("s", &json!({"tasks":[shell],"tasks_seq":1}), false);
    assert_eq!(tasks.rows.len(), 1);
    assert_eq!(tasks.shown(4000, false).count(), 0);
    assert_eq!(tasks.shown(4000, true).count(), 1);
}

#[test]
fn running_tasks_stage_during_rewind_and_decline_a_legacy_snapshot() {
    let mut tasks = TaskState::default();
    let a = json!({"id":"a","session_id":"s","state":"running","detached":true});
    let b = json!({"id":"b","session_id":"s","state":"running","started_at":6});
    tasks.ready("s", &json!({"tasks":[a],"tasks_seq":9}), false);
    tasks.ready("s", &Value::Null, true);
    tasks.apply("s", 3, false, b.clone());
    tasks.ready("s", &json!({"tasks":[],"tasks_seq":2}), false);
    assert_eq!(tasks.rows, [b]);
    assert_eq!(tasks.shown(3005, false).count(), 0);
    assert_eq!(tasks.shown(3006, false).count(), 1);
    tasks.ready("s", &json!({"tasks":[],"tasks_seq":2}), false);
    assert_eq!(tasks.rows.len(), 1);
}

#[tokio::test]
async fn cancellation_keeps_first_origin_and_interrupts_late_registration() {
    use cancellation::{CancelReason, Cancellation};
    let cancel = Cancellation::default();
    assert!(cancel.cancel(CancelReason::User));
    assert!(!cancel.cancel(CancelReason::Watchdog));
    let worker = tokio::spawn(std::future::pending::<()>());
    cancel.set_worker(worker.abort_handle());
    assert!(worker.await.unwrap_err().is_cancelled());
    assert_eq!(cancel.cancelled().await, CancelReason::User);
}

#[test]
fn iteration_states_match_live_and_resume() {
    fn read(path: &std::path::Path) -> Value {
        serde_json::from_slice(&std::fs::read(path).unwrap()).unwrap()
    }
    fn compare(entry: &iteration::IterationEntry, expected: &Value, id: &str) {
        use iteration::IterationStatus;
        let p = entry.compare_entry();
        let status = match p.status {
            IterationStatus::Ok => "ok",
            IterationStatus::Error => "error",
            IterationStatus::Running => "running",
            IterationStatus::Cancelled => "cancelled",
            IterationStatus::Timeout => "timeout",
        };
        let actual = json!({"position":p.position,"scope":p.scope,"thinking":p.thinking,"assistant-prose":p.assistant_prose,
            "code":p.code,"status":status,"duration-ms":p.duration_ms,"error":p.error});
        for (key, value) in actual.as_object().unwrap() {
            assert_eq!(value, &expected["entry"][key], "{id} {key}");
        }
        let forms = expected["forms"].as_array().unwrap();
        assert_eq!(entry.forms.len(), forms.len(), "{id} forms");
        for (index, (got, expected_form)) in entry.forms.iter().zip(forms).enumerate() {
            for (key, value) in [
                ("scope", json!(got.scope)),
                ("code", json!(got.code)),
                ("stdout", json!(got.stdout)),
                ("duration-ms", json!(got.duration_ms)),
                ("display-code", json!(got.display_str("display_code"))),
                (
                    "display-language",
                    json!(got.display_str("display_language")),
                ),
            ] {
                assert_eq!(value, expected_form[key], "{id} form {index} {key}");
            }
            assert_eq!(
                got.activity.is_some(),
                expected["has-activity"][index] == true,
                "{id} Activity"
            );
        }
    }
    let root = workspace::current_workspace()
        .unwrap()
        .join("apps/vis-tui/fixtures/state");
    let mut matched = 0;
    for file in std::fs::read_dir(&root)
        .unwrap()
        .map(Result::unwrap)
        .filter(|e| e.path().extension().is_some_and(|ext| ext == "json"))
    {
        let expected = read(&file.path());
        let id = expected["id"].as_str().unwrap();
        let input = read(&root.join(expected["input"].as_str().unwrap()));
        let mut app = open();
        push(&mut app, json!({"type":"turn.started", "turn_id":"t"}), 0);
        for event in input["events"].as_array().unwrap() {
            push(&mut app, event.clone(), 1);
        }
        let mut trace = session(&app).active_turn.as_ref().unwrap().trace.entries();
        assert_eq!(trace.len(), 1, "{id} trace");
        let live = trace.pop().unwrap();
        compare(&live, &expected["live"], id);
        if !input["row"].is_null() {
            let resume = iteration::resume_entry(&input["row"], false);
            compare(&resume, &expected["resume"], id);
            assert_eq!(
                live.compare_entry(),
                resume.compare_entry(),
                "{id} live and resume"
            );
            assert_eq!(
                live.forms
                    .iter()
                    .map(|form| &form.activity)
                    .collect::<Vec<_>>(),
                resume
                    .forms
                    .iter()
                    .map(|form| &form.activity)
                    .collect::<Vec<_>>(),
                "{id} Activity payload"
            );
        }
        matched += 1;
    }
    assert_eq!(matched, 7);
    println!("{matched}/7 iteration states checked");
}

#[test]
fn package_runtime_uses_wire_display_language_not_python() {
    let fixture: Value = serde_json::from_str(include_str!(
        "../../../../../../contract/fixtures/runtime-block.json"
    ))
    .unwrap();
    let entry = iteration::resume_entry(&fixture["iterations"][0], false);
    let form = &entry.forms[0];
    assert_eq!(form.display_str("display_language"), Some("Toy"));
    assert_eq!(form.display_str("block_kind"), Some("code"));
    assert_eq!(form.code.as_deref(), Some("set"));
}

#[test]
fn content_deltas_use_utf16_offsets_and_reset_on_gap() {
    use ingress::{IterationDelta, TextBlocks, TextKind};
    use iteration::Chunk;
    let mut blocks = TextBlocks::default();
    let delta = |offset, text: &str| IterationDelta::Text {
        block: "one".into(),
        offset,
        text: text.into(),
        kind: TextKind::Content,
    };
    assert_eq!(
        blocks.apply(delta(0, "A😀")),
        Some(Chunk::Content("A😀".into()))
    );
    for _ in 0..2 {
        assert_eq!(
            blocks.apply(delta(3, "中")),
            Some(Chunk::Content("A😀中".into()))
        );
    }
    assert_eq!(
        blocks.apply(delta(10, "gap")),
        Some(Chunk::Content("gap".into()))
    );
    assert_eq!(
        blocks.apply(delta(13, " tail")),
        Some(Chunk::Content("gap tail".into()))
    );
    blocks.apply(IterationDelta::TextDone("one".into()));
    assert_eq!(
        blocks.apply(delta(13, "new")),
        Some(Chunk::Content("new".into()))
    );
}

#[test]
fn repaired_trace_keeps_suffix_until_live_tracker_catches_up() {
    use iteration::{Chunk, Trace};
    let mut trace = Trace::default();
    trace.apply(0, Chunk::Reasoning("Prefix".into()));
    trace.repair(vec![iteration::resume_entry(
        &json!({"position":1,"thinking":"Prefix and recovered"}),
        false,
    )]);
    assert_eq!(
        trace.entries()[0].thinking.as_deref(),
        Some("Prefix and recovered")
    );
    trace.apply(0, Chunk::Reasoning("Prefix and recovered plus more".into()));
    assert_eq!(
        trace.entries()[0].thinking.as_deref(),
        Some("Prefix and recovered plus more")
    );
    trace.repair(vec![iteration::resume_entry(
        &json!({"position":1,"thinking":"Prefix"}),
        false,
    )]);
    assert_eq!(
        trace.entries()[0].thinking.as_deref(),
        Some("Prefix and recovered plus more")
    );
}

#[test]
fn only_successful_human_answers_mark_background_tabs_unread() {
    for (role, kind, event, unread) in [
        ("leader", "user", "turn.completed", true),
        ("leader", "council", "turn.completed", false),
        ("subagent", "user", "turn.completed", false),
        ("leader", "user", "turn.failed", false),
        ("leader", "user", "turn.cancelled", false),
    ] {
        let mut app = App::new(None);
        app.reduce(Message::OpenedAt {
            session: row("s"),
            data: json!({"agent":{"role":role}}),
        });
        app.reduce(Message::Opened(row("foreground")));
        push(
            &mut app,
            json!({"type":"turn.started","turn_id":"t","request":"Work","request_kind":kind}),
            1,
        );
        let out = push(
            &mut app,
            json!({"type":event,"turn_id":"t","content":[{"id":"answer","type":"prose","markdown":"Finished"}]}),
            2,
        );
        assert_eq!(session(&app).unread, unread, "{role} {kind} {event}");
        assert!(!out.effects.contains(&Effect::MarkSessionRead("s".into())));
        let out = app.reduce(Message::Activate("s".into()));
        assert!(!session(&app).unread);
        assert!(out.effects.contains(&Effect::MarkSessionRead("s".into())));
    }
}

#[test]
fn focused_completion_reports_read_once_without_a_local_dot() {
    let mut app = open();
    push(
        &mut app,
        json!({"type":"turn.started","turn_id":"t","seq":1,"request_kind":"user"}),
        1,
    );
    let frame = json!({"type":"turn.completed","turn_id":"t","seq":2,"content":[{"id":"answer","type":"prose","markdown":"Finished"}]});
    let first = push(&mut app, frame.clone(), 2);
    let repeated = push(&mut app, frame, 3);
    assert!(matches!(
        first.effects.as_slice(),
        [Effect::MarkSessionRead(sid), Effect::Session {
            request: SessionRequest::Turn { purpose: TurnRead::Terminal { .. }, .. },
            ..
        }] if sid == "s"
    ));
    assert!(repeated.effects.is_empty());
    assert!(!session(&app).unread);
}

#[test]
fn pushed_team_clock_replaces_the_clock_of_the_same_turn() {
    let mut app = open();
    push(
        &mut app,
        json!({"type":"session.detail","team_clocks":[{"turn_id":"t","spent_ms":20},{"turn_id":"other","spent_ms":99}]}),
        1,
    );
    push(
        &mut app,
        json!({"type":"session.team_updated","team_clocks":[{"turn_id":"t","spent_ms":40}]}),
        2,
    );
    assert_eq!(
        session(&app).team.clocks,
        [
            json!({"turn_id":"t","spent_ms":40}),
            json!({"turn_id":"other","spent_ms":99})
        ]
    );
}

#[test]
fn queue_repair_removes_missing_rows_and_respects_authoritative_order() {
    let mut queue = QueueState::default();
    for id in ["first", "missing", "second"] {
        queue.upsert(&json!({"turn_id":id,"request":id}));
    }
    let baseline = queue.revision;
    queue.repair(
        &[
            json!({"turn_id":"second","request":"second"}),
            json!({"turn_id":"first","request":"first"}),
        ],
        baseline,
    );
    assert_eq!(
        queue
            .rows
            .iter()
            .filter_map(|row| row.turn_id.as_deref())
            .collect::<Vec<_>>(),
        ["second", "first"]
    );
}

#[test]
fn late_history_page_cannot_duplicate_or_overwrite_a_live_turn() {
    let mut app = App::new(None);
    app.reduce(Message::Opened(row("s")));
    let initial = snapshot(
        &mut app,
        1,
        json!({"epoch":"first","seq":0,"reset":true,"turn":null}),
    );
    let repair = initial
        .effects
        .into_iter()
        .find_map(|effect| match effect {
            Effect::Session {
                request: request @ SessionRequest::Repair(_),
                ..
            } => Some(request),
            _ => None,
        })
        .unwrap();
    push(
        &mut app,
        json!({"type":"turn.started","turn_id":"known"}),
        1,
    );
    push(
        &mut app,
        json!({"type":"turn.completed","turn_id":"known","content":[{"id":"fresh","type":"prose","markdown":"Current answer"}]}),
        2,
    );
    push(
        &mut app,
        json!({"type":"turn.started","turn_id":"active"}),
        3,
    );
    reply(
        &mut app,
        repair,
        Ok(json!({"history":{"turns":[
            {"turn_id":"known","status":"completed","content":[{"id":"stale","type":"prose","markdown":"Old answer"}]},
            {"turn_id":"active","status":"completed","content":[{"id":"premature","type":"prose","markdown":"Not terminal yet"}]},
            {"turn_id":"historic","status":"completed","request":"History loaded"}
        ]}})),
        4,
    );
    let turns = session(&app).transcript_turns();
    assert_eq!(turns.len(), 3);
    assert_eq!(turns[0].content[0]["markdown"], "Current answer");
    assert_eq!(turns[1].request, "History loaded");
    assert_eq!(turns[2].status, TurnStatus::Running);
}

#[test]
fn a_new_reset_rejects_an_older_read_and_acknowledges_only_complete_state() {
    let mut app = open();
    let first = snapshot(
        &mut app,
        1,
        json!({"epoch":"e1","seq":5,"reset":true,"turn":null}),
    );
    let second = snapshot(
        &mut app,
        2,
        json!({"epoch":"e2","seq":2,"reset":true,"turn":null}),
    );
    let read = |out: Update| {
        out.effects
            .into_iter()
            .find_map(|effect| match effect {
                Effect::Session {
                    request: request @ SessionRequest::Repair(_),
                    ..
                } => Some(request),
                _ => None,
            })
            .unwrap()
    };
    assert!(
        reply(
            &mut app,
            read(first),
            Ok(json!({"history":{"turns":[]},"live":[],"input":[],"queue":{"turns":[{"turn_id":"old","request":"stale"}]}})),
            101
        )
        .effects
        .is_empty()
    );
    assert!(session(&app).queue.rows.is_empty());
    let out = reply(
        &mut app,
        read(second),
        Ok(
            json!({"history":{"turns":[]},"live":[],"input":[],"queue":{"turns":[{"turn_id":"new","request":"fresh"}]}}),
        ),
        102,
    );
    assert_eq!(session(&app).queue.rows[0].draft.text, "fresh");
    assert!(out.effects.iter().any(|e| matches!(
        e,
        Effect::Applied(Ack {
            stamp: Stamp { stream: 2, .. },
            resume: ResumeStatus::Ready,
            ..
        })
    )));
}

#[test]
fn a_failed_queue_read_blocks_resume_until_the_new_attach_reads_the_queue() {
    let mut app = open();
    let repair = |out: Update, queue_only: bool| {
        out.effects
            .into_iter()
            .find_map(|effect| match effect {
                Effect::Session {
                    request: SessionRequest::Repair(base),
                    ..
                } if base.queue_only == queue_only => Some(SessionRequest::Repair(base)),
                _ => None,
            })
            .unwrap()
    };
    let active = json!({"epoch":"same","seq":5,"reset":true,"turn":null});
    let initial = repair(snapshot(&mut app, 1, active.clone()), false);
    reply(
        &mut app,
        initial,
        Ok(
            json!({"history":{"turns":[]},"live":[],"input":[],"queue":{"turns":[
                {"turn_id":"one","request":"First"}, {"turn_id":"two","request":"Second"}
            ]}}),
        ),
        101,
    );
    scoped(&mut app, SessionMsg::Queue(QueueMsg::SelectNewest));
    scoped(&mut app, SessionMsg::Queue(QueueMsg::MoveSelected(-1)));
    let out = reply(
        &mut app,
        SessionRequest::Queue(QueueCommand::Move {
            turn_id: "two".into(),
            position: 0,
        }),
        Err("move failed".into()),
        102,
    );
    assert!(out.effects.iter().any(|e| matches!(
        e,
        Effect::Applied(Ack {
            stamp: Stamp { stream: 1, .. },
            resume: ResumeStatus::Blocked,
            ..
        })
    )));
    let failed = repair(out, true);
    assert!(
        reply(&mut app, failed, Err("queue read failed".into()), 103)
            .effects
            .is_empty()
    );

    let fresh = repair(snapshot(&mut app, 2, active), false);
    let out = reply(
        &mut app,
        fresh,
        Ok(
            json!({"history":{"turns":[]},"live":[],"input":[],"queue":{"turns":[
                {"turn_id":"canonical","request":"Canonical row"}
            ]}}),
        ),
        104,
    );
    assert_eq!(session(&app).queue.rows[0].draft.text, "Canonical row");
    assert!(out.effects.iter().any(|e| matches!(
        e,
        Effect::Applied(Ack {
            stamp: Stamp { stream: 2, .. },
            resume: ResumeStatus::Ready,
            ..
        })
    )));
}

#[test]
fn a_cold_baseline_stays_incomplete_after_partial_success_and_stops_retrying() {
    fn repair(update: Update) -> Option<SessionRequest> {
        update.effects.into_iter().find_map(|effect| match effect {
            Effect::Session {
                request: request @ SessionRequest::Repair(_),
                ..
            } => Some(request),
            _ => None,
        })
    }
    let mut app = open();
    let cold = snapshot(
        &mut app,
        1,
        json!({"epoch":"same","seq":5,"reset":true,"turn":null}),
    );
    let req = repair(cold).unwrap();
    let partial = reply(
        &mut app,
        req,
        Ok(json!({"queue":{"turns":[]},"history":{"turns":[]},"live":[]})),
        100,
    );
    assert!(!partial.effects.iter().any(|e| matches!(
        e,
        Effect::Applied(Ack {
            resume: ResumeStatus::Ready,
            ..
        })
    )));
    let second = repair(app.reduce(Message::Tick(600))).unwrap();
    let SessionRequest::Repair(parts) = &second else {
        unreachable!()
    };
    assert!(parts.needs(RepairPart::Input));
    assert!(!parts.needs(RepairPart::Queue));
    assert!(!parts.needs(RepairPart::History));
    assert!(!parts.needs(RepairPart::Live));
    reply(&mut app, second, Err("input read failed".into()), 601);
    let third = repair(app.reduce(Message::Tick(1601))).unwrap();
    reply(&mut app, third, Err("input read failed again".into()), 1602);
    assert!(repair(app.reduce(Message::Tick(6602))).is_none());
}

#[test]
fn a_live_queue_row_proves_an_elision_before_a_failed_read_can_retry() {
    let mut app = open();
    snapshot(
        &mut app,
        1,
        json!({"epoch":"same","seq":5,"reset":false,"missed":[],"turn":null}),
    );
    let out = push(
        &mut app,
        json!({"type":"event.elided","event_type":"turn.queued","turn_id":"queued","seq":6}),
        100,
    );
    let req = out
        .effects
        .into_iter()
        .find_map(|effect| match effect {
            Effect::Session {
                request: request @ SessionRequest::Repair(_),
                ..
            } => Some(request),
            _ => None,
        })
        .unwrap();
    let not_proof = push(
        &mut app,
        json!({"type":"turn.queued","turn_id":"other","request":"Same text","seq":7}),
        110,
    );
    assert!(!not_proof.effects.iter().any(|e| matches!(
        e,
        Effect::Applied(Ack {
            resume: ResumeStatus::Ready,
            ..
        })
    )));
    let proof = push(
        &mut app,
        json!({"type":"turn.queued","turn_id":"queued","request":"Same text","seq":8}),
        120,
    );
    assert!(proof.effects.iter().any(|e| matches!(
        e,
        Effect::Applied(Ack {
            resume: ResumeStatus::Ready,
            ..
        })
    )));
    reply(&mut app, req, Err("queue read failed".into()), 121);
    assert!(
        !app.reduce(Message::Tick(621))
            .effects
            .iter()
            .any(|e| matches!(
                e,
                Effect::Session {
                    request: SessionRequest::Repair(_),
                    ..
                }
            ))
    );
}

#[test]
fn the_transcript_keeps_gateway_window_order_when_positions_repeat() {
    let mut app = open();
    let cold = snapshot(
        &mut app,
        1,
        json!({"epoch":"same","seq":5,"reset":true,"turn":null}),
    );
    let req = cold
        .effects
        .into_iter()
        .find_map(|effect| match effect {
            Effect::Session {
                request: request @ SessionRequest::Repair(_),
                ..
            } => Some(request),
            _ => None,
        })
        .unwrap();
    reply(
        &mut app,
        req,
        Ok(json!({"history":{"turns":[
        {"turn_id":"first","status":"completed","position":10},
        {"turn_id":"second","status":"completed","position":1},
        {"turn_id":"third","status":"completed","position":10}
    ]},"queue":{"turns":[]},"live":[],"input":[]})),
        100,
    );
    assert_eq!(
        session(&app)
            .transcript_turns()
            .iter()
            .map(|t| t.id.as_deref().unwrap())
            .collect::<Vec<_>>(),
        ["first", "second", "third"]
    );
}

#[test]
fn elided_queue_rows_and_starts_use_separate_recovery_paths() {
    let mut app = open();
    snapshot(
        &mut app,
        1,
        json!({"epoch":"same","seq":5,"reset":false,"missed":[],"turn":null}),
    );
    let queue_mark = |app: &mut App, kind: &str, seq| {
        push(
            app,
            json!({"type":"event.elided","reason":"frame_size","event_type":kind,"turn_id":"queued","seq":seq}),
            seq * 100,
        )
    };
    for (kind, seq, expected) in [("turn.queued", 6, 1), ("turn.queued.deleted", 7, 0)] {
        let mark = queue_mark(&mut app, kind, seq);
        assert!(mark.effects.iter().any(|e| matches!(
            e,
            Effect::Applied(Ack {
                resume: ResumeStatus::Blocked,
                ..
            })
        )));
        let read = request(&mark);
        assert!(matches!(&read, SessionRequest::Repair(base) if base.queue_only));
        let rows = if expected == 1 {
            json!([{"turn_id":"queued","request":"Full stored request"}])
        } else {
            json!([])
        };
        let out = reply(&mut app, read, Ok(json!({"turns":rows})), seq * 100 + 1);
        assert_eq!(session(&app).queue.rows.len(), expected);
        assert!(out.effects.iter().any(|e| matches!(
            e,
            Effect::Applied(Ack {
                resume: ResumeStatus::Ready,
                ..
            })
        )));
    }
    let mark = push(
        &mut app,
        json!({"type":"event.elided","reason":"frame_size","event_type":"turn.started","turn_id":"running","seq":8}),
        800,
    );
    assert!(mark.effects.iter().any(|e| matches!(
        e,
        Effect::Applied(Ack {
            resume: ResumeStatus::Recover,
            ..
        })
    )));
    assert!(
        !mark
            .effects
            .iter()
            .any(|e| matches!(e, Effect::Session { .. }))
    );
    let cold = snapshot(
        &mut app,
        2,
        json!({"epoch":"same","seq":9,"reset":true,"turn":{
            "turn_id":"running","iteration":1,"is_truncated":false,"frames":[
                {"type":"turn.started","seq":8,"turn_id":"running","request":"Stored start"},
                {"type":"turn.progress","seq":9,"turn_id":"running","iteration":1,"progress":"running-block"}
            ]
        }}),
    );
    assert_eq!(
        session(&app).active_turn.as_ref().unwrap().turn.request,
        "Stored start"
    );
    assert!(cold.effects.iter().any(|effect| matches!(
        effect,
        Effect::Session { request: SessionRequest::Repair(base), .. } if !base.queue_only
    )));
}

#[test]
fn a_sibling_start_with_equal_words_does_not_claim_a_local_submit() {
    let mut app = open();
    snapshot(
        &mut app,
        1,
        json!({"epoch":"same","seq":5,"reset":false,"missed":[],"turn":null}),
    );
    draft(&mut app, "Same words");
    let submit = request(&scoped(
        &mut app,
        SessionMsg::Submit {
            client_id: "mine".into(),
            now_ms: 110,
        },
    ));
    push(
        &mut app,
        json!({"type":"turn.started","turn_id":"sibling","idempotency_key":"theirs","request":"Same words","seq":6}),
        120,
    );
    assert!(
        session(&app)
            .active_turn
            .as_ref()
            .unwrap()
            .turn
            .id
            .is_none()
    );
    reply(
        &mut app,
        submit,
        Ok(json!({"turn_id":"local","status":"running"})),
        130,
    );
    assert_eq!(
        session(&app)
            .active_turn
            .as_ref()
            .unwrap()
            .turn
            .id
            .as_deref(),
        Some("local")
    );
}

#[test]
fn a_cold_read_parks_trace_only_for_rows_in_the_mirror() {
    check_parked_read("iteration.completed");
}

#[test]
fn a_cold_read_requests_an_elided_terminal_only_for_a_held_row() {
    check_parked_read("turn.completed");
}

fn proves_resume(update: &Update) -> bool {
    update.effects.iter().any(|effect| {
        matches!(
            effect,
            Effect::Applied(Ack {
                resume: ResumeStatus::Ready,
                ..
            })
        )
    })
}

#[test]
fn a_queue_row_or_removal_is_not_start_proof() {
    let mut app = open();
    snapshot(
        &mut app,
        1,
        json!({"epoch":"same","seq":5,"reset":false,"missed":[],"turn":null}),
    );
    push(
        &mut app,
        json!({"type":"event.elided","event_type":"turn.started","turn_id":"t","seq":6}),
        600,
    );
    let cold = snapshot(
        &mut app,
        2,
        json!({"epoch":"same","seq":7,"reset":true,"turn":null}),
    );
    let baseline = json!({"history":{"turns":[]},"queue":{"turns":[{"turn_id":"t","request":"Still queued"}]},"live":[],"input":[]});
    let repair = cold
        .effects
        .into_iter()
        .find_map(|effect| match effect {
            Effect::Session {
                request: request @ SessionRequest::Repair(_),
                ..
            } => Some(request),
            _ => None,
        })
        .expect("cold baseline");
    let repaired = reply(&mut app, repair, Ok(baseline), 700);
    assert!(!proves_resume(&repaired));
    assert!(!proves_resume(&push(
        &mut app,
        json!({"type":"turn.queued.drained","turn_id":"t","seq":8}),
        800
    )));
    assert!(proves_resume(&push(
        &mut app,
        json!({"type":"turn.started","turn_id":"t","seq":9,"request":"Start body"}),
        900
    )));
}

#[test]
fn a_live_terminal_body_is_terminal_proof() {
    let mut app = open();
    snapshot(
        &mut app,
        1,
        json!({"epoch":"same","seq":5,"reset":false,"missed":[],"turn":null}),
    );
    push(
        &mut app,
        json!({"type":"event.elided","event_type":"turn.completed","turn_id":"t","seq":6}),
        600,
    );
    let finished = push(
        &mut app,
        json!({"type":"turn.completed","turn_id":"t","seq":7,"request":"Work","content":[{"type":"prose","markdown":"Complete answer"}]}),
        700,
    );
    assert!(proves_resume(&finished));
}

fn check_parked_read(kind: &str) {
    let mut app = open();
    reply(
        &mut app,
        SessionRequest::History {
            offset: 0,
            limit: 1,
        },
        Ok(json!({"turns":[
            {"turn_id":"in-window","status":"completed","request":"Held row"}
        ]})),
        1,
    );
    snapshot(
        &mut app,
        1,
        json!({"epoch":"same","seq":5,"reset":false,"missed":[],"turn":null}),
    );
    for (seq, id) in [(6, "in-window"), (7, "out-of-window")] {
        let gap = push(
            &mut app,
            json!({"type":"event.elided","event_type":kind,"turn_id":id,"seq":seq}),
            100,
        );
        assert!(gap.effects.iter().any(|e| matches!(
            e,
            Effect::Applied(Ack {
                resume: ResumeStatus::Recover,
                ..
            })
        )));
    }
    let read = snapshot(
        &mut app,
        2,
        json!({"epoch":"same","seq":8,"reset":true,"turn":null}),
    );
    let baseline = read
        .effects
        .into_iter()
        .find_map(|effect| match effect {
            Effect::Session {
                request: request @ SessionRequest::Repair(_),
                ..
            } => Some(request),
            _ => None,
        })
        .expect("cold baseline");
    let complete = reply(
        &mut app,
        baseline,
        Ok(json!({"history":{"turns":[]}, "queue":{"turns":[]}, "live":[], "input":[]})),
        200,
    );
    assert!(complete.effects.iter().any(|e| matches!(
        e,
        Effect::Applied(Ack {
            resume: ResumeStatus::Ready,
            ..
        })
    )));
    let reads = complete
        .effects
        .into_iter()
        .filter_map(|effect| match effect {
            Effect::Session {
                request:
                    request @ SessionRequest::Turn {
                        purpose: TurnRead::Recovery { .. },
                        ..
                    },
                ..
            } => Some(request),
            _ => None,
        })
        .collect::<Vec<_>>();
    let [req] = reads.as_slice() else {
        panic!("expected one trace read: {reads:?}")
    };
    assert!(matches!(req, SessionRequest::Turn { turn_id, .. } if turn_id == "in-window"));
    assert!(
        reply(&mut app, req.clone(), Err("404".into()), 201)
            .effects
            .is_empty()
    );
    assert_eq!(session(&app).turns.len(), 1);
    assert!(
        !app.reduce(Message::Tick(1000))
            .effects
            .iter()
            .any(|e| matches!(
                e,
                Effect::Session {
                    request: SessionRequest::Turn { .. },
                    ..
                }
            ))
    );
}

fn voice_message(app: &mut App, verb: &str) -> Update {
    let action = app.voice_action(verb, "voice test").expect("voice command");
    app.reduce(Message::Voice(action))
}

fn simulated_transcription(app: &mut App, before_finish: impl FnOnce(&mut App)) -> Update {
    use crate::voice::{VoiceEffect, VoiceMsg};
    let started = voice_message(app, "toggle-voice-recording");
    let [VoiceEffect::StartCapture { id, .. }] = started.voice.as_slice() else {
        panic!("{:?}", started.voice);
    };
    app.reduce(Message::Voice(VoiceMsg::CaptureStarted {
        id: *id,
        result: Ok(()),
    }));
    assert!(matches!(
        voice_message(app, "toggle-voice-recording")
            .voice
            .as_slice(),
        [VoiceEffect::FinishCapture {
            transcribe: true,
            ..
        }]
    ));
    app.reduce(Message::Voice(VoiceMsg::CaptureStopped {
        id: *id,
        result: Ok(()),
    }));
    before_finish(app);
    app.reduce(Message::Voice(VoiceMsg::Transcript {
        id: *id,
        result: Ok("spoken text".into()),
    }))
}

#[test]
fn voice_appends_only_to_its_original_tab_and_auto_submits_only_if_focused() {
    let mut app = open();
    draft(&mut app, "first line");
    voice_message(&mut app, "toggle-voice-conversation");
    let update = simulated_transcription(&mut app, |app| {
        app.reduce(Message::Opened(row("other")));
    });
    assert!(update.effects.is_empty());
    assert_eq!(session(&app).draft.text, "first line\nspoken text");
    assert_eq!(app.active_session().unwrap().draft.text, "");
    app.reduce(Message::Activate("s".into()));
    let update = simulated_transcription(&mut app, |_| {});
    assert!(
        matches!(request(&update), SessionRequest::Submit { row, .. }
        if row.draft.text == "first line\nspoken text\nspoken text")
    );
    assert!(session(&app).draft.text.is_empty());
}

#[test]
fn dictated_chunks_replace_their_own_span_in_the_composer() {
    use crate::voice::{VoiceEffect, VoiceMsg};
    let mut app = open();
    draft(&mut app, "first line");
    let started = voice_message(&mut app, "toggle-voice-recording");
    let [VoiceEffect::StartCapture { id, .. }] = started.voice.as_slice() else {
        panic!("{:?}", started.voice);
    };
    let id = *id;
    app.reduce(Message::Voice(VoiceMsg::CaptureStarted {
        id,
        result: Ok(()),
    }));
    let update = app.reduce(Message::Voice(VoiceMsg::Partial {
        id,
        text: " hello".into(),
    }));
    assert!(update.voice.is_empty());
    assert_eq!(session(&app).draft.text, "first line\nhello");
    app.reduce(Message::Voice(VoiceMsg::Partial {
        id,
        text: "hello there".into(),
    }));
    assert_eq!(session(&app).draft.text, "first line\nhello there");
    app.reduce(Message::Voice(VoiceMsg::CancelCapture));
    assert_eq!(session(&app).draft.text, "first line");
}

#[test]
fn dictation_boundary_keeps_a_polish_letter_typed_over_the_separator() {
    use crate::voice::{VoiceEffect, VoiceMsg};
    let mut app = open();
    draft(&mut app, "a");
    let started = voice_message(&mut app, "toggle-voice-recording");
    let [VoiceEffect::StartCapture { id, .. }] = started.voice.as_slice() else {
        panic!("{:?}", started.voice);
    };
    let id = *id;
    app.reduce(Message::Voice(VoiceMsg::CaptureStarted {
        id,
        result: Ok(()),
    }));
    app.reduce(Message::Voice(VoiceMsg::Partial {
        id,
        text: "hello".into(),
    }));
    assert_eq!(session(&app).draft.text, "a\nhello");
    draft(&mut app, "ąhello");
    app.reduce(Message::Voice(VoiceMsg::CancelCapture));
    assert_eq!(session(&app).draft.text, "ą");
}

#[test]
fn a_typed_edit_during_dictation_is_not_overwritten() {
    use crate::voice::{VoiceEffect, VoiceMsg};
    let mut app = open();
    let started = voice_message(&mut app, "toggle-voice-recording");
    let [VoiceEffect::StartCapture { id, .. }] = started.voice.as_slice() else {
        panic!("{:?}", started.voice);
    };
    let id = *id;
    app.reduce(Message::Voice(VoiceMsg::CaptureStarted {
        id,
        result: Ok(()),
    }));
    app.reduce(Message::Voice(VoiceMsg::Partial {
        id,
        text: "hello".into(),
    }));
    draft(&mut app, "hand written");
    app.reduce(Message::Voice(VoiceMsg::Partial {
        id,
        text: "hello there".into(),
    }));
    // The typed text stays, and the dictation continues as a fresh span under it.
    assert_eq!(session(&app).draft.text, "hand written\nhello there");
}

#[test]
fn the_full_recording_transcript_replaces_the_preview_in_place() {
    use crate::voice::{VoiceEffect, VoiceMsg};
    let mut app = open();
    draft(&mut app, "first line");
    let started = voice_message(&mut app, "toggle-voice-recording");
    let [VoiceEffect::StartCapture { id, .. }] = started.voice.as_slice() else {
        panic!("{:?}", started.voice);
    };
    let id = *id;
    app.reduce(Message::Voice(VoiceMsg::CaptureStarted {
        id,
        result: Ok(()),
    }));
    app.reduce(Message::Voice(VoiceMsg::Partial {
        id,
        text: "hello".into(),
    }));
    app.reduce(Message::Voice(VoiceMsg::Partial {
        id,
        text: "hello there".into(),
    }));
    assert_eq!(session(&app).draft.text, "first line\nhello there");
    voice_message(&mut app, "toggle-voice-recording");
    app.reduce(Message::Voice(VoiceMsg::CaptureStopped {
        id,
        result: Ok(()),
    }));
    app.reduce(Message::Voice(VoiceMsg::Transcript {
        id,
        result: Ok("Hello there, and the rest of the recording.".into()),
    }));
    assert_eq!(
        session(&app).draft.text,
        "first line\nHello there, and the rest of the recording."
    );
}

#[test]
fn a_typed_edit_survives_the_full_recording_transcript_without_a_duplicate() {
    use crate::voice::{VoiceEffect, VoiceMsg};
    let mut app = open();
    let started = voice_message(&mut app, "toggle-voice-recording");
    let [VoiceEffect::StartCapture { id, .. }] = started.voice.as_slice() else {
        panic!("{:?}", started.voice);
    };
    let id = *id;
    app.reduce(Message::Voice(VoiceMsg::CaptureStarted {
        id,
        result: Ok(()),
    }));
    app.reduce(Message::Voice(VoiceMsg::Partial {
        id,
        text: "hello".into(),
    }));
    scoped(
        &mut app,
        SessionMsg::SetDraft(Draft {
            text: "hand written".into(),
            cursor: Some(4),
            ..Draft::default()
        }),
    );
    voice_message(&mut app, "toggle-voice-recording");
    app.reduce(Message::Voice(VoiceMsg::CaptureStopped {
        id,
        result: Ok(()),
    }));
    app.reduce(Message::Voice(VoiceMsg::Transcript {
        id,
        result: Ok("Hello there, and the rest of the recording.".into()),
    }));
    // The person replaced those words, so the second transcript is dropped, not appended,
    // and their caret stays where they left it.
    assert_eq!(session(&app).draft.text, "hand written");
    assert_eq!(session(&app).draft.cursor, Some(4));
}

#[test]
fn armed_dictation_only_sends_a_draft_that_still_contains_its_preview() {
    use crate::voice::{VoiceEffect, VoiceMsg};
    for revise in [false, true] {
        for replaced in [false, true] {
            let mut app = open();
            voice_message(&mut app, "toggle-voice-conversation");
            let started = voice_message(&mut app, "toggle-voice-recording");
            let [VoiceEffect::StartCapture { id, .. }] = started.voice.as_slice() else {
                panic!("{:?}", started.voice);
            };
            let id = *id;
            app.reduce(Message::Voice(VoiceMsg::CaptureStarted {
                id,
                result: Ok(()),
            }));
            app.reduce(Message::Voice(VoiceMsg::Partial {
                id,
                text: "hello".into(),
            }));
            voice_message(&mut app, "toggle-voice-recording");
            app.reduce(Message::Voice(VoiceMsg::CaptureStopped {
                id,
                result: Ok(()),
            }));
            if replaced {
                draft(&mut app, "hand written");
            }
            let update = app.reduce(Message::Voice(if revise {
                VoiceMsg::Transcript {
                    id,
                    result: Ok("Hello!".into()),
                }
            } else {
                VoiceMsg::Dictated { id, result: Ok(()) }
            }));
            if replaced {
                assert!(update.effects.is_empty(), "{:?}", update.effects);
                assert_eq!(session(&app).draft.text, "hand written");
            } else {
                let expected = if revise { "Hello!" } else { "hello" };
                assert!(
                    matches!(request(&update), SessionRequest::Submit { row, .. }
                    if row.draft.text == expected)
                );
            }
        }
    }
}

#[test]
fn live_voice_answer_is_spoken_once_and_snapshots_do_not_speak() {
    use crate::voice::VoiceEffect;
    let mut app = open();
    assert!(
        voice_message(&mut app, "toggle-voice-conversation")
            .voice
            .is_empty()
    );
    push(
        &mut app,
        json!({"type":"turn.started", "seq":1, "turn_id":"live", "request":"question"}),
        5,
    );
    let terminal = json!({"type":"turn.completed", "seq":2, "turn_id":"live", "content":[{"type":"prose","markdown":"hello\nthere"}]});
    let update = push(&mut app, terminal.clone(), 10);
    // The answer is spoken when the parked reply settles.
    assert!(update.voice.is_empty());
    let update = reply(
        &mut app,
        request(&update),
        Ok(json!({"turn_id":"live", "status":"completed"})),
        11,
    );
    assert!(
        matches!(update.voice.as_slice(), [VoiceEffect::Speak { text, owner, .. }]
        if text == "hello there" && owner.session_id == "s")
    );
    assert!(push(&mut app, terminal, 12).voice.is_empty());
    push(
        &mut app,
        json!({"type":"turn.started", "seq":3, "turn_id":"child", "request_kind":"council"}),
        20,
    );
    let update = push(
        &mut app,
        json!({"type":"turn.completed", "seq":4, "turn_id":"child", "content":[{"type":"prose","markdown":"do not speak"}]}),
        25,
    );
    assert!(update.voice.is_empty());
}

#[test]
fn escape_before_started_cancels_the_locally_owned_submit() {
    let mut app = open();
    draft(&mut app, "send now");
    scoped(
        &mut app,
        SessionMsg::Submit {
            client_id: "owned".into(),
            now_ms: 10,
        },
    );
    let first = scoped(&mut app, SessionMsg::Cancel { now_ms: 11 });
    let SessionRequest::CancelCurrent {
        owner_key,
        generation,
    } = request(&first)
    else {
        panic!("expected a cancel with the submit owner key");
    };
    assert_eq!(owner_key, "owned");
    assert!(
        scoped(&mut app, SessionMsg::Cancel { now_ms: 12 })
            .effects
            .is_empty()
    );
    reply(
        &mut app,
        SessionRequest::CancelCurrent {
            owner_key,
            generation,
        },
        Ok(json!({"status":"cancelling", "turn_id":"t"})),
        13,
    );
    assert!(session(&app).active_turn.is_none());
}

#[test]
fn a_resume_with_idle_queued_rows_requests_a_drain() {
    let mut app = App::new(None);
    let update = app.reduce(Message::OpenedAt { session: row("s"), data: json!({"resume":{"queued_turns":[{"turn_id":"head", "status":"queued", "request":"next"}]}}) });
    assert!(update.effects.iter().any(|effect| matches!(
        effect,
        Effect::Session {
            request: SessionRequest::DrainIdle,
            ..
        }
    )));
}

#[test]
fn bare_keybinding_command_sends_no_draft_attachments_or_pastes() {
    let mut app = open();
    let draft = Draft {
        text: "Unsent draft".into(),
        attachments: vec![json!({"id":"a", "filename":"image.png"})],
        pastes: [("[PASTE #1]".into(), "draft paste".into())].into(),
        ..Draft::default()
    };
    scoped(&mut app, SessionMsg::SetDraft(draft.clone()));
    let update = scoped(
        &mut app,
        SessionMsg::SubmitCommand {
            text: "/reload".into(),
            client_id: "binding-1".into(),
            now_ms: 5,
        },
    );
    let SessionRequest::Submit { row, .. } = request(&update) else {
        panic!("expected a submit request");
    };
    assert_eq!(queue::request_body(&row)["request"], "/reload");
    assert!(row.draft.attachments.is_empty());
    assert!(row.draft.pastes.is_empty());
    assert_eq!(session(&app).draft, draft);
}

#[test]
fn a_tab_holds_its_canonical_root_before_it_paints() {
    let mut app = App::new(None);
    app.reduce(Message::OpenedAt {
        session: row("s"),
        data: json!({"root":"/project"}),
    });
    let session = app.active_session().unwrap();
    assert_eq!(session.root.as_deref(), Some("/project"));
}

#[test]
fn cancel_task_does_not_replace_a_newer_stream_row() {
    let mut app = open();
    let row = json!({"id":"t1", "session_id":"s", "state":"running", "name":"Search"});
    app.models
        .get_mut("s")
        .unwrap()
        .tasks
        .apply("s", 1, false, row.clone());
    let update = scoped(&mut app, SessionMsg::CancelTask("t1".into()));
    let [Effect::Session { request, .. }] = update.effects.as_slice() else {
        panic!("expected one cancel request")
    };
    assert!(session(&app).tasks.pending.contains("t1"));
    assert!(
        scoped(&mut app, SessionMsg::CancelTask("t1".into()))
            .effects
            .is_empty()
    );
    let mut newer = row;
    newer["cancel_reason"] = json!("stopping");
    app.models
        .get_mut("s")
        .unwrap()
        .tasks
        .apply("s", 2, false, newer.clone());
    reply(&mut app, request.clone(), Ok(json!({"row":null})), 3);
    assert_eq!(session(&app).tasks.rows, [newer]);
    assert!(!session(&app).tasks.pending.contains("t1"));
}

#[test]
fn terminal_cancel_refusal_probes_without_showing_an_error() {
    let mut app = open();
    push(
        &mut app,
        json!({"type":"turn.started", "turn_id":"t", "request":"Test"}),
        0,
    );
    let cancel = request(&scoped(&mut app, SessionMsg::Cancel { now_ms: 1 }));
    let failed = reply(
        &mut app,
        cancel.clone(),
        Ok(json!({"cancel_error":"gateway-unreachable"})),
        2,
    );
    assert!(failed.effects.is_empty());
    assert!(session(&app).cancelling());
    assert_eq!(app.next_tick_ms(8000), Some(8001));
    let retry = app.reduce(Message::Tick(8001));
    assert!(matches!(request(&retry), SessionRequest::Cancel { .. }));
    let refused = reply(
        &mut app,
        cancel,
        Ok(json!({"cancel_error":"not-running"})),
        8002,
    );
    assert!(matches!(
        request(&refused),
        SessionRequest::Turn {
            purpose: TurnRead::Probe { .. },
            ..
        }
    ));
    assert!(!session(&app).cancelling());
    assert!(session(&app).notice.is_none());
}

#[test]
fn replayed_turn_start_keeps_the_first_local_clock() {
    let mut app = open();
    let first = json!({"type":"turn.started", "turn_id":"t", "request":"Test",
        "started_at":900, "ts":1000, "seq":1});
    push(&mut app, first.clone(), 1000);
    push(
        &mut app,
        json!({"type":"session.detail", "cursor":0,
        "current_turn_id":"t", "is_live":true, "is_repair":true}),
        1050,
    );
    push(&mut app, first, 1100);
    let active = session(&app).active_turn.as_ref().unwrap();
    assert_eq!(active.local_started_ms, 900);
}

#[test]
fn first_submit_waits_even_when_the_gateway_queues_it() {
    let mut app = open();
    draft(&mut app, "send now");
    let submit = request(&scoped(
        &mut app,
        SessionMsg::Submit {
            client_id: "mine".into(),
            now_ms: 10,
        },
    ));
    let ack = reply(
        &mut app,
        submit,
        Ok(json!({"turn_id":"t", "status":"queued"})),
        20,
    );
    assert!(ack.effects.is_empty());
    push(
        &mut app,
        json!({"type":"turn.queued", "turn_id":"t", "request":"send now", "seq":1}),
        30,
    );
    assert!(session(&app).queue.rows.is_empty());
    assert!(session(&app).is_loading());
    let start = json!({"session_id":"s", "type":"turn.started", "turn_id":"t", "seq":2,
        "started_at":20, "ts":30});
    push(&mut app, start, 40);
    assert_eq!(
        session(&app).active_turn.as_ref().unwrap().local_started_ms,
        30
    );
    push(
        &mut app,
        json!({"type":"turn.completed", "turn_id":"t", "seq":3, "content":[{"type":"prose","markdown":"answer"}]}),
        50,
    );
    assert!(!session(&app).is_loading());
    // No saved read arrives in the grace period. The event body settles the turn.
    app.reduce(Message::Tick(50 + super::turn::TERMINAL_GRACE_MS));
    assert_eq!(session(&app).turns[0].request, "send now");
    assert_eq!(session(&app).turns[0].content[0]["markdown"], "answer");
}

#[test]
fn the_attach_seed_replaces_the_open_step_and_retains_earlier_steps() {
    let mut app = open();
    push(
        &mut app,
        json!({"type":"turn.started","turn_id":"t","seq":1,"request":"work"}),
        80,
    );
    push(
        &mut app,
        json!({"type":"iteration.completed","turn_id":"t","seq":2,"iteration":1,"thinking":"earlier","done":true}),
        81,
    );
    push(
        &mut app,
        json!({"type":"content.block.delta","turn_id":"t","seq":3,"iteration":2,"block_id":"b","field":"text","offset":0,"text":"old"}),
        82,
    );
    let out = snapshot(
        &mut app,
        1,
        json!({"epoch":"e1","seq":6,"reset":true,"turn":{"turn_id":"t","iteration":2,"is_truncated":true,"frames":[
            {"type":"turn.started","session_id":"s","seq":1,"turn_id":"t","request":"work"},
            {"type":"notification","session_id":"s","seq":4,"text":"not an effect"},
            {"type":"content.block.delta","session_id":"s","seq":5,"turn_id":"t","iteration":2,"block_id":"b","field":"text","offset":40,"text":"seed"}
        ]}}),
    );
    let entries = session(&app).active_turn.as_ref().unwrap().trace.entries();
    assert_eq!(entries[0].thinking.as_deref(), Some("earlier"));
    assert_eq!(entries[1].thinking.as_deref(), Some("seed"));
    assert!(app.notices.is_empty());
    assert!(out.effects.iter().any(|e| matches!(
        e,
        Effect::Session {
            request: SessionRequest::Turn {
                purpose: TurnRead::Seed { .. },
                ..
            },
            ..
        }
    )));
    push(
        &mut app,
        json!({"type":"content.block.delta","turn_id":"t","seq":7,"iteration":2,"block_id":"b","field":"text","offset":44,"text":" and live"}),
        103,
    );
    let entries = session(&app).active_turn.as_ref().unwrap().trace.entries();
    assert_eq!(entries[1].thinking.as_deref(), Some("seed and live"));
}

// Regression: the first message of a new session made its row blink out of the
// session list and back. Send took the draft at once, and the gateway hides an
// untitled session with no turns unless the overlay names it.
#[test]
fn a_session_stays_in_the_list_overlay_while_its_message_is_sent() {
    let mut app = open();
    draft(&mut app, "first words");
    assert_eq!(app.dirty_session_ids().collect::<Vec<_>>(), ["s"]);
    let submit = request(&scoped(
        &mut app,
        SessionMsg::Submit {
            client_id: "mine".into(),
            now_ms: 1,
        },
    ));
    assert!(session(&app).draft.text.is_empty());
    assert_eq!(app.dirty_session_ids().collect::<Vec<_>>(), ["s"]);
    reply(
        &mut app,
        submit,
        Ok(json!({"turn_id":"t1","status":"running"})),
        2,
    );
    assert!(app.dirty_session_ids().next().is_none());
}

#[test]
fn submit_refusal_does_not_repeat_the_write_or_hide_gateway_text() {
    let mut app = open();
    draft(&mut app, "send this");
    let submit = request(&scoped(
        &mut app,
        SessionMsg::Submit {
            client_id: "mine".into(),
            now_ms: 1,
        },
    ));
    let update = reply(&mut app, submit, Err("Check the selected model.".into()), 2);
    assert!(update.effects.is_empty());
    assert!(session(&app).notice.is_none());
    assert_eq!(session(&app).draft.text, "send this");
    let turn = session(&app).turns.last().unwrap();
    assert_eq!(turn.request, "send this");
    assert_eq!(turn.status, TurnStatus::Failed);
    assert_eq!(
        turn.content[0]["message"],
        "ERROR: Check the selected model."
    );
}

#[test]
fn a_new_session_opens_with_eight_tabs_already_open() {
    let mut app = App::new(None);
    for i in 0..8 {
        app.reduce(Message::Opened(row(&format!("saved-{i}"))));
    }
    let key = start_build(&mut app);
    app.reduce(created(key));
    assert_eq!(app.tabs().count(), 9);
    assert_eq!(app.active_session().unwrap().id, "built");
}

#[test]
fn a_saved_tab_opens_past_the_new_tab_limit() {
    let mut app = App::new(None);
    for i in 1..=24 {
        app.reduce(Message::Opened(row(&format!("saved-{i}"))));
    }
    let update = app.reduce(Message::Opened(row("saved-25")));
    assert_eq!(app.tabs().count(), 25);
    assert_eq!(app.active_session().unwrap().id, "saved-25");
    assert!(
        update
            .effects
            .iter()
            .rev()
            .find_map(|effect| match effect {
                Effect::Subscribe(watches) =>
                    Some(watches.len() == 25 && watches[0].session == "saved-25"),
                _ => None,
            })
            .unwrap()
    );
}

#[test]
fn older_history_reads_from_the_oldest_offset_down_to_explicit_zero() {
    let mut app = open();
    let make_page = |offset, limit| {
        json!({
            "turns": (offset..offset + limit).map(|i| json!({
                "turn_id": format!("turn-{i}"), "request": format!("Prompt {i:03}"),
                "status":"completed"
            })).collect::<Vec<_>>(),
            "offset": offset, "has_more": offset > 0, "total":96
        })
    };
    let start = snapshot(
        &mut app,
        1,
        json!({"epoch":"same","seq":0,"reset":true,"turn":null}),
    );
    let repair = start
        .effects
        .into_iter()
        .find_map(|effect| match effect {
            Effect::Session {
                request: request @ SessionRequest::Repair(_),
                ..
            } => Some(request),
            _ => None,
        })
        .unwrap();
    reply(
        &mut app,
        repair,
        Ok(json!({
            "history":make_page(86,10),"queue":{"turns":[]},"live":[],"input":[]
        })),
        100,
    );
    let older = |app: &mut App| {
        scoped(app, SessionMsg::ReadOlder)
            .effects
            .into_iter()
            .find_map(|effect| match effect {
                Effect::Session {
                    request: request @ SessionRequest::History { .. },
                    ..
                } => Some(request),
                _ => None,
            })
    };
    for (offset, limit) in [
        (76, 10),
        (66, 10),
        (56, 10),
        (46, 10),
        (36, 10),
        (26, 10),
        (16, 10),
        (6, 10),
        (0, 6),
    ] {
        let request = older(&mut app).unwrap();
        assert!(
            matches!(request, SessionRequest::History { offset: got, limit: take } if got == offset && take == limit),
            "{request:?}"
        );
        reply(&mut app, request, Ok(make_page(offset, limit)), 101);
    }
    assert!(older(&mut app).is_none());
    let turns = session(&app).transcript_turns();
    assert_eq!(turns.len(), 96);
    assert_eq!(turns.first().unwrap().request, "Prompt 000");
    assert_eq!(turns.last().unwrap().request, "Prompt 095");
}

#[path = "attach_recovery_tests.rs"]
mod attach_recovery;

#[test]
fn editing_a_picture_only_row_moves_the_caret_past_the_existing_draft() {
    let mut draft = Draft {
        text: "już napisane".into(),
        cursor: Some(0),
        ..Draft::default()
    };
    draft.append_queued(Draft {
        attachments: vec![json!({"filename":"shot.png"})],
        ..Draft::default()
    });
    assert_eq!(draft.cursor, Some(draft.text.len()));
}

// User report: editing a row that another device queued with a picture brought back
// only the text. The gateway holds the bytes; read them before the row is deleted.
#[test]
fn editing_another_devices_row_reads_its_images_before_it_deletes_the_row() {
    let mut app = open();
    push(
        &mut app,
        json!({"type":"turn.started","turn_id":"active"}),
        0,
    );
    push(
        &mut app,
        json!({"type":"turn.queued","turn_id":"q","request":"look at this","attachment_previews":[{"filename":"shot.png","media_type":"image/png"}]}),
        1,
    );
    let edit = scoped(&mut app, SessionMsg::Queue(QueueMsg::EditRow("q".into())));
    let fetch = request(&edit);
    assert_eq!(
        fetch,
        SessionRequest::Queue(QueueCommand::FetchThenDelete("q".into()))
    );
    assert_eq!(session(&app).draft.text, "", "no text before the bytes");
    let image = json!({"filename":"shot.png","media_type":"image/png","base64":"iVBORw0KGgo="});
    reply(
        &mut app,
        fetch,
        Ok(json!({"attachments":[image.clone()],"deleted":{"accepted":true}})),
        2,
    );
    assert_eq!(session(&app).draft.text, "look at this");
    assert_eq!(session(&app).draft.cursor, Some("look at this".len()));
    assert_eq!(session(&app).draft.attachments, [image]);
    assert!(session(&app).queue.rows.is_empty());
}

#[test]
fn a_failed_image_read_keeps_the_row_queued_and_the_composer_empty() {
    let mut app = open();
    push(
        &mut app,
        json!({"type":"turn.started","turn_id":"active"}),
        0,
    );
    push(
        &mut app,
        json!({"type":"turn.queued","turn_id":"q","request":"look","attachment_previews":[{"filename":"a.png"}]}),
        1,
    );
    let fetch = request(&scoped(
        &mut app,
        SessionMsg::Queue(QueueMsg::EditRow("q".into())),
    ));
    reply(&mut app, fetch, Err("offline".into()), 2);
    assert_eq!(session(&app).draft.text, "");
    assert_eq!(session(&app).queue.rows.len(), 1);
}

// The trash control on a row deletes that row, not the focused one.
#[test]
fn the_row_remove_control_deletes_that_row() {
    let mut app = open();
    push(
        &mut app,
        json!({"type":"turn.started","turn_id":"active"}),
        0,
    );
    for id in ["a", "b"] {
        push(
            &mut app,
            json!({"type":"turn.queued","turn_id":id,"request":id}),
            1,
        );
    }
    let update = scoped(
        &mut app,
        SessionMsg::Queue(QueueMsg::RemoveRow {
            key: "b".into(),
            now_ms: 2,
        }),
    );
    assert_eq!(
        request(&update),
        SessionRequest::Queue(QueueCommand::Delete("b".into()))
    );
    assert_eq!(session(&app).draft.text, "");
    let left: Vec<_> = session(&app)
        .queue
        .rows
        .iter()
        .map(|r| r.turn_id.clone().unwrap())
        .collect();
    assert_eq!(left, ["a"]);
}

// Lab report: after Settings removed the default provider, the footer still named it.
// A route change must read the model of each open session again.
#[test]
fn a_route_change_reads_the_session_model_again() {
    let mut app = open();
    scoped(
        &mut app,
        SessionMsg::Model(json!({"provider":"spare","model":"spare-small"})),
    );
    let update = app.reduce(Message::RoutesChanged);
    let refresh = request(&update);
    assert!(matches!(refresh, SessionRequest::RefreshModel { .. }));
    let details = reply(
        &mut app,
        refresh,
        Ok(json!({"model":null,"default":{"provider":"golden","model":"golden-chat"}})),
        100,
    );
    let model = session(&app).model.as_ref().unwrap();
    assert_eq!(model["provider"], "golden");
    assert_eq!(model["model"], "golden-chat");
    let details = request(&details);
    assert!(matches!(details, SessionRequest::ModelDetails { .. }));
    let poll = request(&app.reduce(Message::Tick(100)));
    assert!(
        matches!(poll, SessionRequest::ProviderLimits { provider, .. } if provider == "golden")
    );
    app.reduce(Message::RoutesChanged);
    reply(&mut app, details, Ok(json!({"provider":"stale"})), 101);
    assert_eq!(session(&app).model.as_ref().unwrap()["provider"], "golden");
}

#[test]
fn an_opened_session_reads_version_control_after_it_opens() {
    let mut app = App::new(None);
    let update = app.reduce(Message::OpenedAt {
        session: row("s"),
        data: json!({"resume":{"cursor":0,"root":"/repo"}}),
    });
    assert!(update.effects.iter().any(|effect| matches!(
        effect,
        Effect::Session {
            request: SessionRequest::Vc,
            ..
        }
    )));
    assert_eq!(session(&app).root.as_deref(), Some("/repo"));
    assert!(session(&app).vc.is_null());
    let cold = json!({"kind":"git","computed_at":null,"stale":false,"computing":true});
    reply(&mut app, SessionRequest::Vc, Ok(cold.clone()), 1);
    assert_eq!(session(&app).vc, cold);
    push(
        &mut app,
        json!({"type":"session.vc","seq":1,"kind":"git","repo":"repo","branch":"main","created":1,"computed_at":5,"stale":false,"computing":false}),
        2,
    );
    assert_eq!(session(&app).vc["branch"], "main");
    // A late answer with an older state does not replace the pushed state.
    reply(&mut app, SessionRequest::Vc, Ok(cold), 3);
    assert_eq!(session(&app).vc["branch"], "main");
}

#[test]
fn a_cold_attach_reads_each_catalog_once_until_invalidated() {
    let mut app = App::new(None);
    let reads = |update: Update| {
        update
            .effects
            .into_iter()
            .filter(|effect| {
                matches!(
                    effect,
                    Effect::Session {
                        request: SessionRequest::RefreshModel { .. }
                            | SessionRequest::Slashes { .. }
                            | SessionRequest::Keybindings { .. },
                        ..
                    }
                )
            })
            .count()
    };
    assert_eq!(reads(app.reduce(Message::Opened(row("s")))), 3);
    for (stream, epoch, reset, expected) in [
        (1, "old", true, 0),  // first cold attach
        (1, "old", true, 0),  // reset on the same stream
        (2, "old", false, 0), // warm reconnect
        (3, "old", true, 0),  // cold reset bundles the catalogs
        (4, "new", true, 0),  // new epoch
    ] {
        let frame = json!({"reset":reset,"epoch":epoch,"seq":0});
        assert_eq!(reads(snapshot(&mut app, stream, frame)), expected);
    }
    let reload = Message::fleet(
        json!({"type":"extensions.reloaded","reload_id":"reload"}),
        101,
    )
    .unwrap();
    assert_eq!(reads(app.reduce(reload)), 3);
    let replay = push(
        &mut app,
        json!({"type":"extensions.reloaded","reload_id":"reload","seq":1}),
        102,
    );
    assert_eq!(reads(replay), 0);
    app.reduce(Message::Opened(row("other")));
    let targeted = push(
        &mut app,
        json!({"type":"extensions.reloaded","reload_id":"targeted","seq":2}),
        103,
    );
    assert_eq!(reads(targeted), 3);
}

#[test]
fn bundled_open_uses_the_snapshot_and_requests_no_cold_reads() {
    let mut app = App::new(None);
    let opened = app.reduce(Message::OpenedAt {
        session: row("s"),
        data: json!({
            "attach":{"epoch":"e","cursor":7},
            "queued_turns":[], "queue_paused":true,
            "transcript":{"turns":[{"turn_id":"t", "request":"/saved", "status":"completed"}]},
            "live_views":{"views":[]}, "input_views":{"requests":[]},
            "model_settings":{"model":null,"default":null},
            "slashes":{"commands":[{"name":"saved","is_saveable":true}]},
            "keybindings":{"keybindings":[{"key":"test"}]}
        }),
    });
    assert!(opened.effects.iter().all(|effect| !matches!(
        effect,
        Effect::Session {
            request: SessionRequest::Repair(_)
                | SessionRequest::RefreshModel { .. }
                | SessionRequest::Slashes { .. }
                | SessionRequest::Keybindings { .. },
            ..
        }
    )));
    assert_eq!(session(&app).cursor, 7);
    assert_eq!(session(&app).history.entries(), &["/saved"]);
    assert_eq!(session(&app).queue.paused, Some(json!(true)));
    assert_eq!(session(&app).keybindings, vec![json!({"key":"test"})]);
    let warm = snapshot(&mut app, 1, json!({"epoch":"e","reset":false,"seq":8}));
    assert!(!warm.effects.iter().any(|e| matches!(
        e,
        Effect::Session {
            request: SessionRequest::Repair(_),
            ..
        }
    )));
}

#[test]
fn stored_secrets_stay_out_of_notices() {
    let mut app = open();
    push(
        &mut app,
        json!({"type":"secrets.stored","origin":"request","secrets":[{"name":"GITHUB_TOKEN","kind":"github-pat"}]}),
        1,
    );
    assert!(session(&app).notice.is_none());
    assert!(app.notices.is_empty());
}

// A provider with several accounts can move an unpinned session to another account
// during a turn; the footer reads the route again when the turn ends.
#[test]
fn a_turn_end_reads_the_account_the_session_runs_on() {
    let mut app = open();
    scoped(
        &mut app,
        SessionMsg::Model(json!({"provider":"codex","model":"gpt","account_label":"work"})),
    );
    let ended = push(
        &mut app,
        json!({"type":"turn.completed","turn_id":"t","content":[]}),
        1,
    );
    assert!(ended.effects.iter().any(|e| matches!(
        e,
        Effect::Session {
            request: SessionRequest::RefreshModel { .. },
            ..
        }
    )));
    let pinned = push(
        &mut app,
        json!({"type":"session.model_updated","provider":"codex","model":"gpt","account":"b"}),
        2,
    );
    assert!(matches!(
        request(&pinned),
        SessionRequest::RefreshModel { .. }
    ));
    assert_eq!(session(&app).model.as_ref().unwrap()["account"], "b");
}
