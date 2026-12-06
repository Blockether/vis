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
    json!({"history":{"turns":turns},"queue":{"turns":[]},"live":[],"input":[],"apps":[]})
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
fn cold_app_summary_is_not_proof_of_elided_view_patch_body() {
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
    body["apps"] = json!([{"view_id":"v","title":"Running","is_summary":true,"seq":6}]);
    let out = reply(&mut app, read, Ok(body), 701);
    assert!(
        !status(&out, ResumeStatus::Ready),
        "app summary supplied no body"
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
fn quiet_live_turn_without_debt_does_not_issue_periodic_turn_reads() {
    let mut app = open();
    attached(&mut app);
    push(
        &mut app,
        json!({"type":"turn.started","turn_id":"t","seq":6,"request":"Work"}),
        120,
    );
    let mut count = 0;
    for time in [60_000, 120_000, 180_000] {
        count += app
            .reduce(Message::Tick(time))
            .effects
            .iter()
            .filter(|e| {
                matches!(
                    e,
                    Effect::Session {
                        request: SessionRequest::Turn {
                            purpose: TurnRead::Probe { .. },
                            ..
                        },
                        ..
                    }
                )
            })
            .count();
    }
    assert_eq!(
        count, 0,
        "canonical by-ID liveness reads without proof debt"
    );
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

#[path = "attach_dispatch_tests.rs"]
mod dispatch;
