use super::*;

fn cold(seq: u64) -> Value {
    json!({"epoch":"same","seq":seq,"reset":true,"turn":null})
}
fn repair(out: &Update) -> SessionRequest {
    out.effects
        .iter()
        .find_map(|e| match e {
            Effect::Session {
                request: r @ SessionRequest::Repair(_),
                ..
            } => Some(r.clone()),
            _ => None,
        })
        .expect("canonical repair")
}
fn baseline(turns: Value) -> Value {
    json!({"history":{"turns":turns},"queue":{"turns":[]},"live":[],"input":[]})
}
fn stub(app: &mut App, event_type: &str, id: &str, seq: u64) -> Update {
    let stamp = Stamp {
        stream: 1,
        attach: 1,
        token: session(app).epoch,
    };
    let frame = json!({"type":"event.elided","reason":"frame_size","event_type":event_type,"session_id":"s","turn_id":id,"seq":seq});
    app.reduce(Message::AttachFrames(vec![(
        stamp,
        frame,
        seq * 100,
        false,
    )]))
}
fn status(out: &Update, wanted: ResumeStatus) -> bool {
    out.effects
        .iter()
        .any(|e| matches!(e,Effect::Applied(ack) if ack.resume == wanted))
}
fn attached(app: &mut App) {
    let initial = repair(&snapshot(app, 1, cold(5)));
    assert!(status(
        &reply(app, initial, Ok(baseline(json!([]))), 101),
        ResumeStatus::Ready
    ));
}

fn reads(out: &Update) -> Vec<SessionRequest> {
    out.effects
        .iter()
        .filter_map(|e| match e {
            Effect::Session {
                request:
                    r @ SessionRequest::Turn {
                        purpose: TurnRead::Recovery { .. },
                        ..
                    },
                ..
            } => Some(r.clone()),
            _ => None,
        })
        .collect()
}
fn history_rows(app: &mut App, rows: Value) {
    reply(
        app,
        SessionRequest::History {
            offset: 0,
            limit: 10,
        },
        Ok(json!({"turns":rows})),
        110,
    );
}
fn warm(app: &mut App, stream: u64, seq: u64) -> Update {
    snapshot(
        app,
        stream,
        json!({"epoch":"same","seq":seq,"reset":false,"missed":[],"turn":null}),
    )
}
#[test]
fn cold_view_summary_is_not_proof_of_elided_view_patch_body() {
    let mut app = open();
    attached(&mut app);
    let stamp = Stamp {
        stream: 1,
        attach: 1,
        token: session(&app).epoch,
    };
    let mark = json!({"type":"event.elided","reason":"frame_size","event_type":"view.patch","session_id":"s","view_id":"v","seq":6});
    assert!(status(
        &app.reduce(Message::AttachFrames(vec![(stamp, mark, 600, false)])),
        ResumeStatus::Recover
    ));
    let read = repair(&snapshot(&mut app, 2, cold(7)));
    let mut body = baseline(json!([]));
    body["live"] = json!([{"view_id":"v","title":"Running","is_summary":true,"seq":6}]);
    let out = reply(&mut app, read, Ok(body), 701);
    assert!(
        !status(&out, ResumeStatus::Ready),
        "a view summary supplied no body"
    );
    let read = out
        .effects
        .iter()
        .find_map(|effect| match effect {
            Effect::Session {
                request: read @ SessionRequest::RecoverView { id, .. },
                ..
            } if id == "v" => Some(read.clone()),
            _ => None,
        })
        .expect("recover the full view");
    let body =
        json!({"id":"v","seq":6,"nodes":[{"id":"label","type":"plaintext","text":"Latest"}]});
    let out = reply(&mut app, read, Ok(json!({"view":body})), 702);
    assert!(status(&out, ResumeStatus::Ready));
    assert_eq!(session(&app).views.live["v"].data, body);
}
#[test]
fn parked_trace_scheduler_does_not_starve_fourth_held_turn() {
    let mut app = open();
    attached(&mut app);
    history_rows(
        &mut app,
        json!([{"turn_id":"a","status":"completed"},{"turn_id":"b","status":"completed"},{"turn_id":"c","status":"completed"},{"turn_id":"d","status":"completed"}]),
    );
    for (i, id) in ["a", "b", "c", "d"].into_iter().enumerate() {
        stub(&mut app, "iteration.completed", id, 6 + i as u64);
    }
    let read = repair(&snapshot(&mut app, 2, cold(10)));
    let mut out = reply(&mut app, read, Ok(baseline(json!([]))), 1001);
    let mut saw_d = false;
    for i in 0..5 {
        for read in reads(&out) {
            if matches!(&read,SessionRequest::Turn{turn_id,..} if turn_id=="d") {
                saw_d = true;
            }
            reply(&mut app, read, Err("404".into()), 1002);
        }
        out = warm(&mut app, 3 + i, 11 + i);
    }
    assert!(
        saw_d,
        "three missing IDs at the head exhaust every attach slot"
    );
}
#[test]
fn automatic_cold_baseline_does_not_spend_parked_trace_work_again() {
    let mut app = open();
    attached(&mut app);
    history_rows(&mut app, json!([{"turn_id":"a","status":"completed"}]));
    stub(&mut app, "iteration.completed", "a", 6);
    let read = repair(&snapshot(&mut app, 2, cold(7)));
    let out = reply(&mut app, read, Ok(baseline(json!([]))), 701);
    assert_eq!(reads(&out).len(), 1);
    reply(&mut app, reads(&out).pop().unwrap(), Err("404".into()), 702);
    let stamp = Stamp {
        stream: 2,
        attach: 1,
        token: session(&app).epoch,
    };
    let mark = json!({"type":"event.elided","reason":"frame_size","event_type":"turn.started","session_id":"s","turn_id":"b","seq":8});
    assert!(status(
        &app.reduce(Message::AttachFrames(vec![(stamp, mark, 800, false)])),
        ResumeStatus::Recover
    ));
    let read = repair(&attach_snapshot(&mut app, 2, cold(9), true));
    assert!(
        reads(&reply(&mut app, read, Ok(baseline(json!([]))), 901)).is_empty(),
        "automatic repair must not read already parked marks"
    );
}
#[test]
fn last_queue_flight_keeps_one_trailing_read_for_new_mark() {
    let mut app = open();
    attached(&mut app);
    let first = repair(&stub(&mut app, "turn.queued", "a", 6));
    reply(&mut app, first, Err("read failed".into()), 601);
    let second = repair(&app.reduce(Message::Tick(1101)));
    reply(&mut app, second, Err("read failed".into()), 1102);
    let third = repair(&app.reduce(Message::Tick(2102)));
    let out = stub(&mut app, "turn.queued", "b", 7);
    assert!(!out.effects.iter().any(|e| matches!(
        e,
        Effect::Session {
            request: SessionRequest::Repair(_),
            ..
        }
    )));
    reply(&mut app, third, Err("read failed".into()), 2103);
    assert!(
        app.reduce(Message::Tick(10000))
            .effects
            .iter()
            .any(|e| matches!(
                e,
                Effect::Session {
                    request: SessionRequest::Repair(_),
                    ..
                }
            )),
        "new mark never got its trailing flight"
    );
}
#[test]
fn quiet_live_turn_probes_by_id_after_stream_silence() {
    let mut app = open();
    attached(&mut app);
    push(
        &mut app,
        json!({"type":"turn.started","turn_id":"t","seq":6,"request":"Work"}),
        120,
    );
    push(
        &mut app,
        json!({"type":"turn.progress","turn_id":"t","seq":7,"progress":"provider-call"}),
        2_000,
    );
    assert!(find_probe(&app.reduce(Message::Tick(16_999))).is_none());
    let read = find_probe(&app.reduce(Message::Tick(17_000))).expect("quiet turn probe");
    assert!(matches!(&read, SessionRequest::Turn { turn_id, .. } if turn_id == "t"));
    reply(
        &mut app,
        read,
        Ok(json!({"turn_id":"t","status":"running"})),
        17_001,
    );
    assert!(find_probe(&app.reduce(Message::Tick(31_999))).is_none());
    let read = find_probe(&app.reduce(Message::Tick(32_000))).expect("probe after one heartbeat");
    reply(
        &mut app,
        read,
        Ok(json!({"turn_id":"t","status":"completed","content":[]})),
        32_001,
    );
    assert!(session(&app).active_turn.is_none());
    assert!(find_probe(&app.reduce(Message::Tick(600_000))).is_none());
}

#[test]
fn missing_attach_removes_the_cached_session_and_stops_its_watchdog() {
    let mut app = open();
    app.reduce(Message::Sessions(vec![row("s"), row("other")]));
    attached(&mut app);
    push(
        &mut app,
        json!({"type":"turn.started","turn_id":"t","seq":6,"request":"Work"}),
        120,
    );
    let tab = Watch {
        session: "s".into(),
        token: session(&app).epoch,
        floor: None,
    };
    app.reduce(Message::SessionNotLive {
        tab: tab.clone(),
        missing: false,
    });
    assert!(find_probe(&app.reduce(Message::Tick(17_000))).is_some());

    app.reduce(Message::SessionNotLive {
        tab: Watch {
            token: tab.token - 1,
            ..tab.clone()
        },
        missing: true,
    });
    assert!(app.tabs.iter().any(|id| id == "s"));

    let gone = app.reduce(Message::SessionNotLive { tab, missing: true });
    assert!(find_probe(&app.reduce(Message::Tick(32_000))).is_none());
    assert!(
        gone.effects
            .iter()
            .any(|e| matches!(e, Effect::Subscribe(watches) if watches.is_empty()))
    );
    assert!(app.tabs.is_empty());
    assert_eq!(
        app.sessions
            .iter()
            .map(|r| r.id.as_str())
            .collect::<Vec<_>>(),
        ["other"]
    );
    assert!(!app.models.contains_key("s"));
}

#[test]
fn held_start_outside_cold_tail_requests_stored_turn() {
    let mut app = open();
    attached(&mut app);
    history_rows(
        &mut app,
        json!([{"turn_id":"held","status":"completed","request":"Earlier loaded row"}]),
    );
    assert!(
        session(&app)
            .transcript_turns()
            .iter()
            .any(|t| t.id.as_deref() == Some("held"))
    );
    assert!(status(
        &stub(&mut app, "turn.started", "held", 6),
        ResumeStatus::Recover
    ));
    let req = repair(&snapshot(&mut app, 2, cold(50)));
    let out = reply(&mut app, req, Ok(baseline(json!([]))), 5100);
    assert!(!status(&out, ResumeStatus::Ready));
    let [read] = reads(&out).try_into().expect("one held turn read");
    assert!(matches!(&read, SessionRequest::Turn { turn_id, .. } if turn_id == "held"));
    let response = json!({"turn_id":"held","status":"completed","request":"Earlier loaded row","content":[{"id":"body","type":"prose","markdown":"Recovered answer"}]});
    let out = reply(&mut app, read, Ok(response), 5200);
    assert!(status(&out, ResumeStatus::Ready));
    let rows = session(&app).transcript_turns();
    assert_eq!(rows.len(), 1);
    assert_eq!(rows[0].content[0]["markdown"], "Recovered answer");
}

fn find_repair(out: &Update) -> Option<SessionRequest> {
    out.effects.iter().find_map(|e| match e {
        Effect::Session {
            request: r @ SessionRequest::Repair(_),
            ..
        } => Some(r.clone()),
        _ => None,
    })
}
fn recover_view(out: &Update) -> Option<SessionRequest> {
    out.effects.iter().find_map(|e| match e {
        Effect::Session {
            request: r @ SessionRequest::RecoverView { .. },
            ..
        } => Some(r.clone()),
        _ => None,
    })
}
fn view_mark(app: &mut App, seq: u64) -> Update {
    push(
        app,
        json!({"type":"event.elided","reason":"frame_size","event_type":"view.patch","view_id":"v","seq":seq}),
        seq * 100,
    )
}

fn repair_flights_after_epoch_change(fail: bool) -> usize {
    let mut app = open();
    attached(&mut app);
    let old = repair(&stub(&mut app, "queue.paused", "q", 6));
    let out = reply(&mut app, old, Err("500".into()), 601);
    assert!(!status(&out, ResumeStatus::Ready));
    app.reduce(Message::StreamDisconnected);
    let frame = json!({"epoch":"new","seq":1,"reset":true,"turn":null});
    let r = repair(&snapshot(&mut app, 2, frame));
    let good = baseline(json!([]));
    let mut requests = 1;
    reply(
        &mut app,
        r,
        if fail {
            Err("500".into())
        } else {
            Ok(good.clone())
        },
        1000,
    );
    for now in (1001..=601000).step_by(100) {
        let out = app.reduce(Message::Tick(now));
        if let Some(r) = find_repair(&out) {
            requests += 1;
            let good = if matches!(&r,SessionRequest::Repair(b) if b.queue_only) {
                good["queue"].clone()
            } else {
                good.clone()
            };
            reply(
                &mut app,
                r,
                if fail { Err("500".into()) } else { Ok(good) },
                now,
            );
        }
    }
    requests
}
#[test]
fn old_epoch_queue_marks_cannot_keep_repair_alive() {
    assert_eq!(repair_flights_after_epoch_change(false), 1);
    assert_eq!(repair_flights_after_epoch_change(true), 3);
}

#[test]
fn slow_parked_read_is_not_dispatched_again_by_explicit_reattach() {
    let mut app = open();
    attached(&mut app);
    history_rows(&mut app, json!([{"turn_id":"a","status":"completed"}]));
    stub(&mut app, "iteration.completed", "a", 6);
    let r = repair(&snapshot(&mut app, 2, cold(7)));
    let out = reply(&mut app, r, Ok(baseline(json!([]))), 701);
    let [first] = reads(&out).try_into().expect("one parked read");
    let out = attach_snapshot(
        &mut app,
        3,
        json!({"epoch":"same","seq":8,"reset":false,"missed":[],"turn":null}),
        true,
    );
    assert!(
        reads(&out).is_empty(),
        "automatic attach does not repeat the read"
    );
    let late = reply(&mut app, first, Err("500".into()), 801);
    assert!(reads(&late).is_empty());
    assert_eq!(reads(&warm(&mut app, 4, 9)).len(), 1);
}

fn find_probe(out: &Update) -> Option<SessionRequest> {
    out.effects.iter().find_map(|e| match e {
        Effect::Session {
            request:
                r @ SessionRequest::Turn {
                    purpose: TurnRead::Probe { .. },
                    ..
                },
            ..
        } => Some(r.clone()),
        _ => None,
    })
}

#[test]
fn input_view_proof_from_canonical_inputs_does_not_need_a_live_view_get() {
    let mut app = open();
    attached(&mut app);
    let out = push(
        &mut app,
        json!({"type":"event.elided","reason":"frame_size","event_type":"view.open","view_id":"v","seq":6}),
        600,
    );
    let r = recover_view(&out).unwrap();
    reply(
        &mut app,
        r,
        Err("404 view-not-found: input is not a live view".into()),
        601,
    );
    let r = repair(&attach_snapshot(&mut app, 2, cold(7), true));
    let mut data = baseline(json!([]));
    data["input"] = json!([{"request_id":"v","kind":"input","nodes":[{"id":"n","type":"plaintext","text":"Question"}]}]);
    let out = reply(&mut app, r, Ok(data), 701);
    assert_eq!(session(&app).views.input[0]["request_id"], "v");
    assert!(recover_view(&out).is_none());
    assert!(
        status(&out, ResumeStatus::Ready),
        "the recovered input body is in the mirror but the mark did not clear"
    );
}

#[test]
fn a_view_followup_does_not_dispatch_while_detached() {
    let mut app = open();
    attached(&mut app);
    let r = recover_view(&view_mark(&mut app, 6)).unwrap();
    assert!(recover_view(&view_mark(&mut app, 7)).is_none());
    app.reduce(Message::StreamDisconnected);
    let out = reply(&mut app, r, Err("500".into()), 701);
    assert!(
        recover_view(&out).is_none(),
        "old response started a trailing view GET after stream disconnect"
    );
}

#[test]
fn cold_history_settles_missed_terminal_even_if_one_by_id_read_failed() {
    let mut app = open();
    attached(&mut app);
    push(
        &mut app,
        json!({"type":"turn.started","turn_id":"t","seq":6,"request":"Work"}),
        120,
    );
    app.reduce(Message::StreamDisconnected);
    let out = snapshot(&mut app, 2, cold(7));
    reply(&mut app, find_probe(&out).unwrap(), Err("500".into()), 701);
    let terminal = json!({"turn_id":"t","status":"completed","request":"Work","content":[{"type":"prose","markdown":"Stored answer"}]});
    let turns = json!([
        {"turn_id":"prev","status":"completed","request":"Earlier"},
        terminal,
        {"turn_id":"next","status":"completed","request":"Later"}
    ]);
    reply(&mut app, repair(&out), Ok(baseline(turns)), 702);
    assert!(find_probe(&app.reduce(Message::Tick(600_000))).is_none());
    assert!(
        session(&app).active_turn.is_none(),
        "canonical cold transcript shows terminal but UI never leaves running"
    );
    let rows = session(&app).transcript_turns();
    assert_eq!(
        rows.iter()
            .filter_map(|row| row.id.as_deref())
            .collect::<Vec<_>>(),
        ["prev", "t", "next"]
    );
    assert_eq!(rows[1].content[0]["markdown"], "Stored answer");
}

#[test]
fn cold_history_settles_pending_turn_without_touching_new_active_turn() {
    let mut app = open();
    attached(&mut app);
    push(
        &mut app,
        json!({"type":"turn.started","turn_id":"t","seq":6,"request":"Work"}),
        120,
    );
    app.reduce(Message::StreamDisconnected);
    let snap = json!({"epoch":"same","seq":9,"reset":true,"turn":{"turn_id":"new","iteration":1,"frames":[{"type":"turn.started","turn_id":"new","seq":9,"request":"New question"}]}});
    let out = snapshot(&mut app, 2, snap);
    let pending = out
        .effects
        .iter()
        .find_map(|effect| match effect {
            Effect::Session {
                request:
                    r @ SessionRequest::Turn {
                        turn_id,
                        purpose: TurnRead::Terminal { .. },
                    },
                ..
            } if turn_id == "t" => Some(r.clone()),
            _ => None,
        })
        .expect("read prior turn");
    reply(&mut app, pending, Err("500".into()), 901);
    let record = json!({"turn_id":"t","status":"completed","request":"Work","content":[{"type":"prose","markdown":"Stored answer"}]});
    let turns = json!([
        {"turn_id":"prev","status":"completed","request":"Earlier"},
        record,
        {"turn_id":"next","status":"completed","request":"Later"}
    ]);
    reply(&mut app, repair(&out), Ok(baseline(turns)), 902);
    app.reduce(Message::Tick(600_000));
    let s = session(&app);
    let live = s.active_turn.as_ref().unwrap();
    assert_eq!(live.turn.id.as_deref(), Some("new"));
    assert_eq!(live.turn.status, TurnStatus::Running);
    let rows = s.transcript_turns();
    assert_eq!(
        rows.iter()
            .filter_map(|row| row.id.as_deref())
            .collect::<Vec<_>>(),
        ["prev", "t", "next", "new"]
    );
    assert_eq!(rows[1].status, TurnStatus::Completed);
    assert_eq!(rows[1].content[0]["markdown"], "Stored answer");
}

fn missed_terminal_read(out: &Update) -> Option<SessionRequest> {
    out.effects.iter().find_map(|effect| match effect {
        Effect::Session {
            request:
                r @ SessionRequest::Turn {
                    turn_id,
                    purpose: TurnRead::Terminal { .. },
                },
            ..
        } if turn_id == "t" => Some(r.clone()),
        _ => None,
    })
}

#[test]
fn off_window_pending_turn_retries_only_on_explicit_attach() {
    let mut app = open();
    attached(&mut app);
    push(
        &mut app,
        json!({"type":"turn.started","turn_id":"t","seq":6,"request":"Work"}),
        120,
    );
    app.reduce(Message::StreamDisconnected);
    let running = |seq| json!({"epoch":"same","seq":seq,"reset":true,"turn":{"turn_id":"new","iteration":1,"frames":[{"type":"turn.started","turn_id":"new","seq":seq,"request":"New question"}]}});
    let tail = baseline(json!([{"turn_id":"tail","status":"completed"}]));
    let first = snapshot(&mut app, 2, running(9));
    reply(
        &mut app,
        missed_terminal_read(&first).unwrap(),
        Err("500".into()),
        901,
    );
    reply(&mut app, repair(&first), Ok(tail.clone()), 902);
    assert!(missed_terminal_read(&app.reduce(Message::Tick(60_000))).is_none());
    let auto = attach_snapshot(&mut app, 3, running(10), true);
    assert!(missed_terminal_read(&auto).is_none());
    let after = reply(&mut app, repair(&auto), Ok(tail.clone()), 60100);
    assert!(missed_terminal_read(&after).is_none());
    let restored = json!({"turn_id":"t","status":"completed","content":[{"type":"prose","markdown":"Stored answer"}]});
    let next = snapshot(&mut app, 4, running(11));
    let after = reply(&mut app, repair(&next), Ok(tail), 60110);
    let retry = missed_terminal_read(&next)
        .or_else(|| missed_terminal_read(&after))
        .expect("explicit attach retries a failed off-window read");
    reply(&mut app, retry, Ok(restored), 60111);
    let s = session(&app);
    assert_eq!(
        s.active_turn.as_ref().unwrap().turn.id.as_deref(),
        Some("new")
    );
    let turns = s.transcript_turns();
    let prior = turns
        .iter()
        .find(|row| row.id.as_deref() == Some("t"))
        .unwrap();
    assert_eq!(prior.status, TurnStatus::Completed);
    assert_eq!(prior.content[0]["markdown"], "Stored answer");
}

#[test]
fn cancelling_unsent_view_reads_does_not_spend_the_read_budget() {
    let mut app = open();
    attached(&mut app);
    let mut out = view_mark(&mut app, 6);
    for i in 0..3 {
        let SessionRequest::RecoverView { permit, .. } =
            recover_view(&out).expect("scheduled View read")
        else {
            unreachable!()
        };
        app.reduce(Message::ClosedSession);
        assert!(!permit.needed()); // This effect never reached the HTTP worker.
        out = reopen_with_summary(&mut app, i);
    }
    let fresh = recover_view(&out).expect("unused attempts after three closes");
    let out = reply(
        &mut app,
        fresh,
        Ok(json!({"view":{"id":"v","seq":2,"nodes":[]}})),
        900,
    );
    assert!(status(&out, ResumeStatus::Ready));
    assert!(session(&app).views.live.contains_key("v"));
}

#[test]
fn cancelling_dispatched_view_reads_spends_the_read_budget() {
    let mut app = open();
    attached(&mut app);
    let mut out = view_mark(&mut app, 6);
    for i in 0..3 {
        let SessionRequest::RecoverView { permit, .. } =
            recover_view(&out).expect("scheduled View read")
        else {
            unreachable!()
        };
        assert!(permit.begin_dispatch());
        app.reduce(Message::ClosedSession);
        assert!(!permit.needed());
        out = reopen_with_summary(&mut app, i);
    }
    assert!(recover_view(&out).is_none());
}

fn reopen_with_summary(app: &mut App, i: u64) -> Update {
    app.reduce(Message::Opened(row("s")));
    let req = repair(&snapshot(app, 2 + i, cold(7 + i)));
    let mut data = baseline(json!([]));
    data["live"] = json!([{"id":"v","seq":2,"title":"View from summary","is_summary":true}]);
    reply(app, req, Ok(data), 801 + i)
}

#[path = "attach_dispatch_tests.rs"]
mod dispatch;

#[test]
fn a_cold_full_view_body_proves_its_elided_patch() {
    let mut app = open();
    attached(&mut app);
    view_mark(&mut app, 6);
    let read = repair(&snapshot(&mut app, 2, cold(7)));
    let view =
        json!({"view_id":"v","seq":6,"nodes":[{"id":"label","type":"plaintext","text":"Latest"}]});
    let mut body = baseline(json!([]));
    body["live"] = json!([view]);
    let out = reply(&mut app, read, Ok(body), 701);
    assert_eq!(session(&app).views.live["v"].data, view);
    assert!(status(&out, ResumeStatus::Ready));
    assert!(recover_view(&out).is_none());
}

#[test]
fn an_active_stream_gap_needs_the_uncut_frame_in_its_snapshot() {
    for truncated in [false, true] {
        let mut app = open();
        attached(&mut app);
        let start = json!({"type":"turn.started","turn_id":"t","seq":6,"request":"Work"});
        let completed = json!({"type":"iteration.completed","turn_id":"t","seq":7,"iteration":1,"thinking":"earlier","done":true});
        push(&mut app, start.clone(), 600);
        stub(&mut app, "iteration.completed", "t", 7);
        let mut frame = cold(8);
        frame["turn"] = json!({"turn_id":"t","iteration":1,"is_truncated":truncated,"frames":[start,completed]});
        let read = repair(&snapshot(&mut app, 2, frame));
        let out = reply(&mut app, read, Ok(baseline(json!([]))), 801);
        assert_eq!(status(&out, ResumeStatus::Ready), !truncated);
    }
}

#[test]
fn a_partial_trace_does_not_spend_the_other_marks_proof() {
    let mut app = open();
    attached(&mut app);
    let row = json!({"turn_id":"a","status":"completed","iteration_count":2,"content":[],"iterations":[{"position":1,"thinking":"first"}]});
    history_rows(&mut app, json!([{"turn_id":"a","status":"completed"}]));
    stub(&mut app, "iteration.completed", "a", 6);
    let read = repair(&snapshot(&mut app, 2, cold(7)));
    let out = reply(&mut app, read, Ok(baseline(json!([row]))), 701);
    let [first] = reads(&out)
        .try_into()
        .expect("partial history is not trace proof");
    reply(&mut app, first, Ok(row), 702);
    assert_eq!(
        reads(&warm(&mut app, 3, 8)).len(),
        1,
        "partial by-ID trace is not proof either"
    );
}

#[test]
fn explicit_attach_during_parked_read_keeps_one_trailing_retry() {
    let mut app = open();
    attached(&mut app);
    history_rows(&mut app, json!([{"turn_id":"a","status":"completed"}]));
    stub(&mut app, "iteration.completed", "a", 6);
    let r = repair(&snapshot(&mut app, 2, cold(7)));
    let [first] = reads(&reply(&mut app, r, Ok(baseline(json!([]))), 701))
        .try_into()
        .unwrap();
    for i in 0..2 {
        assert!(reads(&warm(&mut app, 3 + i, 8 + i)).is_empty());
    }
    let [again] = reads(&reply(&mut app, first, Err("500".into()), 901))
        .try_into()
        .expect("one trailing explicit attach");
    assert!(reads(&reply(&mut app, again, Err("500".into()), 902)).is_empty());
    let out = attach_snapshot(
        &mut app,
        5,
        json!({"epoch":"same","seq":10,"reset":false,"missed":[],"turn":null}),
        true,
    );
    assert!(reads(&out).is_empty());
    let [last] = reads(&warm(&mut app, 6, 11))
        .try_into()
        .expect("third and last try");
    reply(&mut app, last, Err("500".into()), 1101);
    assert!(reads(&warm(&mut app, 7, 12)).is_empty());
}

#[test]
fn a_successful_queue_flight_dispatches_one_trailing_read() {
    let mut app = open();
    attached(&mut app);
    let first = repair(&stub(&mut app, "queue.paused", "unused", 6));
    assert!(find_repair(&stub(&mut app, "queue.resumed", "unused", 7)).is_none());
    assert!(find_repair(&stub(&mut app, "queue.paused", "unused", 8)).is_none());
    let out = reply(&mut app, first, Ok(json!({"turns":[]})), 801);
    let next = repair(&out);
    let out = reply(
        &mut app,
        next,
        Ok(json!({"turns":[],"queue_paused":{"reason":"held"}})),
        802,
    );
    assert!(status(&out, ResumeStatus::Ready));
    assert!(find_repair(&out).is_none());
    assert!(find_repair(&app.reduce(Message::Tick(600_000))).is_none());
}

#[test]
fn a_view_still_open_is_not_proof_of_an_elided_close() {
    let mut app = open();
    attached(&mut app);
    push(
        &mut app,
        json!({"type":"event.elided","event_type":"view.close","view_id":"v","seq":6}),
        600,
    );
    let read = repair(&snapshot(&mut app, 2, cold(7)));
    let mut body = baseline(json!([]));
    body["live"] = json!([{"view_id":"v","seq":1,"nodes":[]}]);
    let out = reply(&mut app, read, Ok(body), 701);
    assert!(!status(&out, ResumeStatus::Ready));
    let read = recover_view(&out).expect("look for the close body");
    let out = reply(
        &mut app,
        read,
        Ok(json!({"view":{"view_id":"v","is_closed":true}})),
        702,
    );
    assert!(status(&out, ResumeStatus::Ready));
}

#[test]
fn a_detached_parked_read_needs_an_explicit_attach_to_retry() {
    let mut app = open();
    attached(&mut app);
    history_rows(&mut app, json!([{"turn_id":"a","status":"completed"}]));
    stub(&mut app, "iteration.completed", "a", 6);
    let r = repair(&snapshot(&mut app, 2, cold(7)));
    let [first] = reads(&reply(&mut app, r, Ok(baseline(json!([]))), 701))
        .try_into()
        .unwrap();
    assert!(reads(&warm(&mut app, 3, 8)).is_empty());
    app.reduce(Message::StreamDisconnected);
    assert!(reads(&reply(&mut app, first, Err("500".into()), 801)).is_empty());
    assert!(reads(&app.reduce(Message::Tick(100_000))).is_empty());
    assert_eq!(reads(&warm(&mut app, 4, 9)).len(), 1);
}

fn displaced_snapshot(seq: u64) -> Value {
    json!({"epoch":"same","seq":seq,"reset":true,"turn":{"turn_id":"new","iteration":1,"frames":[{"type":"turn.started","turn_id":"new","seq":seq,"request":"Next"}]}})
}

fn stored_answer(answer: &str) -> Value {
    json!({"turn_id":"t","status":"completed","request":"Work","content":[{"type":"prose","markdown":answer}]})
}

fn start_before_displacement(app: &mut App) {
    attached(app);
    push(
        app,
        json!({"type":"turn.started","turn_id":"t","seq":6,"request":"Work"}),
        600,
    );
}

fn queue_displaced_retry(app: &mut App) -> Update {
    start_before_displacement(app);
    let next = snapshot(app, 2, displaced_snapshot(9));
    reply(
        app,
        missed_terminal_read(&next).unwrap(),
        Err("500".into()),
        901,
    );
    reply(app, repair(&next), Ok(baseline(json!([]))), 902);
    let next = snapshot(app, 3, displaced_snapshot(10));
    reply(app, repair(&next), Ok(baseline(json!([]))), 1001)
}

fn settle_displaced_from_history(app: &mut App) {
    let newest = snapshot(app, 4, displaced_snapshot(11));
    reply(
        app,
        repair(&newest),
        Ok(baseline(json!([stored_answer("Canonical")]))),
        1101,
    );
}

#[test]
fn a_late_terminal_retry_cannot_overwrite_cold_history() {
    let mut app = open();
    let retry = missed_terminal_read(&queue_displaced_retry(&mut app)).unwrap();
    settle_displaced_from_history(&mut app);
    reply(&mut app, retry, Ok(stored_answer("Stale")), 1102);
    assert_eq!(session(&app).turns[0].content[0]["markdown"], "Canonical");
}

#[test]
fn parked_recovery_does_not_duplicate_a_displaced_terminal_read() {
    let mut app = open();
    start_before_displacement(&mut app);
    stub(&mut app, "turn.completed", "t", 7);
    let next = snapshot(&mut app, 2, displaced_snapshot(9));
    let read = missed_terminal_read(&next).unwrap();
    let out = reply(&mut app, repair(&next), Ok(baseline(json!([]))), 901);
    assert!(reads(&out).is_empty());
    let later = snapshot(&mut app, 3, displaced_snapshot(10));
    let out = reply(&mut app, repair(&later), Ok(baseline(json!([]))), 1001);
    assert!(reads(&out).is_empty() && missed_terminal_read(&out).is_none());
    reply(&mut app, read, Ok(stored_answer("Stored")), 1002);
    assert_eq!(session(&app).turns[0].content[0]["markdown"], "Stored");
}
