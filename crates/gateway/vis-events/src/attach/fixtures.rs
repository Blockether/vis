use super::*;
use serde_json::Value;

fn attached_event(attached: SessionAttached) -> Frame {
    Frame::stream(None, Payload::SessionAttached(Box::new(attached)))
}

fn override_limits(case: &Value) -> AttachLimits {
    let mut limits = AttachLimits::default();
    macro_rules! fields {
        ($($field:ident),*) => { $(if let Some(value) = case["limits"][stringify!($field)].as_u64() {
            limits.$field = value.try_into().unwrap();
        })* };
    }
    fields!(
        max_step_bytes,
        max_seed_bytes,
        max_missed_events,
        max_missed_bytes,
        max_sse_frame_bytes
    );
    limits
}

#[test]
fn contract_attach_stream_fixture() {
    let fixture: Value = serde_json::from_str(include_str!(
        "../../../../../contract/fixtures/attach-stream.json"
    ))
    .unwrap();
    for case in fixture["compactions"].as_array().unwrap() {
        let limits = override_limits(case);
        let mut step = None;
        for raw in case["log"].as_array().unwrap() {
            LiveTurn::apply(&mut step, &event(raw), limits);
        }
        assert_eq!(
            json!(step.as_deref().map(LiveTurn::transcript)),
            case["state"],
            "{}",
            case["name"]
        );
    }
    for case in fixture["attaches"].as_array().unwrap() {
        let limits = override_limits(case);
        let (given, body) = (&case["given"], &case["request"]);
        let request = AttachRequest {
            session_id: body["session_id"].as_str().unwrap().into(),
            attach_id: body["attach_id"].as_u64().unwrap(),
            resume: body["after"]
                .as_u64()
                .map(|after| (after, body["epoch"].as_str().unwrap().into())),
        };
        let (epoch, floor, head) = (
            given["epoch"].as_str().unwrap(),
            given["floor"].as_u64().unwrap(),
            given["head"].as_u64().unwrap(),
        );
        let missed = request.after(epoch, floor, head).and_then(|_| {
            let stored = given["stored"].as_array()?.iter();
            Some(
                stored
                    .map(|row| (row["seq"].as_u64().unwrap(), Frame::from(&event(row))))
                    .collect(),
            )
        });
        let attached = attached_frame(
            limits,
            &request,
            epoch,
            head,
            0,
            serde_json::from_value(given["state"].clone()).unwrap(),
            missed,
        );
        let mut frame = json!(attached_event(attached));
        vis_testkit::assert_schema("gateway", "session_attached", &frame);
        frame
            .as_object_mut()
            .unwrap()
            .shift_remove("server_time_ms");
        assert_eq!(frame, case["attached"], "{}", case["name"]);
    }
}

#[test]
fn snapshot_plus_tail_matches_full_replay_for_interleavings() {
    use crate::{Attachment, Hub, hub::attach::AttachItem};
    use std::{
        future::Future,
        task::{Context, Poll, Waker},
    };

    fn take(
        stream: &mut Attachment,
        cx: &mut Context<'_>,
        tail: &mut Option<Arc<LiveTurn>>,
        seq: &mut u64,
    ) {
        let Poll::Ready(Some(item)) = stream.poll_item(cx) else {
            panic!("expected captured or live frame")
        };
        match item {
            AttachItem::Snapshot(capture) => {
                *tail = None;
                *seq = capture.head;
                tail.clone_from(&capture.step);
            }
            AttachItem::Live(event) => {
                assert_eq!(event.seq(), *seq + 1);
                *seq = event.seq();
                LiveTurn::apply(tail, &event, AttachLimits::default());
            }
            other => panic!("unexpected item: {other:?}"),
        }
    }

    for seed in 1u32..48 {
        let hub = Hub::default();
        let mut random = seed;
        let mut next = || {
            random = random.wrapping_mul(1_664_525).wrapping_add(1_013_904_223);
            random
        };
        let sid = "A";
        let mut full = None;
        let mut tail = None;
        let mut through = 0;
        let mut turn = 0;
        let mut iteration = 0;
        let mut sse = hub
            .open_attach("key".into(), "epoch".into(), None, false, 0)
            .unwrap();
        let mut cx = Context::from_waker(Waker::noop());
        assert!(matches!(
            sse.poll_item(&mut cx),
            Poll::Ready(Some(AttachItem::Ready(_)))
        ));
        let cut = u64::from(next() % 80) + 1;
        let mut pending = 0;
        for seq in 1..=100 {
            let choice = next() % 17;
            let (kind, body) = if choice == 0 || seq == 1 {
                turn += 1;
                iteration = 1;
                (Kind::TurnStarted, json!({"turn_id":format!("turn-{turn}")}))
            } else if choice < 3 {
                (
                    Kind::TurnCompleted,
                    json!({"turn_id":format!("turn-{turn}"),"status":"completed"}),
                )
            } else {
                iteration += u64::from(choice == 4);
                (
                    Kind::StepUpdated,
                    json!({"turn_id":format!("turn-{turn}"),"step":{"id":format!("turn-{turn}:{iteration}"),"position":iteration,"revision":seq,"status":"running","blocks":[]}}),
                )
            };
            let event = hub
                .publish(sid, seq, Payload::read(kind, &body).unwrap(), true)
                .unwrap();
            LiveTurn::apply(&mut full, &event, AttachLimits::default());
            if seq == cut {
                let handle = hub.attach_handle("key", None).unwrap();
                let mut permit = std::pin::pin!(handle.control());
                let Poll::Ready(Ok(permit)) = permit.as_mut().poll(&mut cx) else {
                    panic!("expected lease")
                };
                let entry = AttachRequest {
                    session_id: sid.into(),
                    attach_id: 1,
                    resume: None,
                };
                assert!(
                    permit
                        .begin(std::slice::from_ref(&entry), &[])
                        .unwrap()
                        .is_empty()
                );
                assert!(permit.register(&hub, entry, true, false).unwrap());
            }
            if seq >= cut {
                pending += 1;
            }
            if pending > 0 && next() % 3 == 0 {
                take(&mut sse, &mut cx, &mut tail, &mut through);
                pending -= 1;
            }
        }
        for _ in 0..pending {
            take(&mut sse, &mut cx, &mut tail, &mut through);
        }
        assert_eq!(through, 100);
        assert!(sse.poll_item(&mut cx).is_pending());
        assert_eq!(
            full.as_deref().map(LiveTurn::transcript),
            tail.as_deref().map(LiveTurn::transcript),
            "seed {seed}"
        );
    }
}

#[test]
fn seed_preserves_maximum_length_identity_and_correlation() {
    let limits = AttachLimits::default();
    let body = json!({"turn_id":"漢".repeat(1024),"idempotency_key":"字".repeat(1024),
            "created_at":0,"started_at":1,"request_kind":"council",
            "display_request":"請".repeat(80_000),"request":"a".repeat(80_000)});
    let start: TurnStarted = serde_json::from_value(body).unwrap();
    let (seed, is_truncated) = super::seed(&start, limits.max_seed_bytes);
    assert!(is_truncated);
    assert!(json_len(&seed) <= limits.max_seed_bytes);
    // The texts take the room that is left.
    assert!(json_len(&seed) > limits.max_seed_bytes / 2);
    let (cut, whole) = (json!(seed), json!(start));
    for key in ["turn_id", "created_at", "started_at", "idempotency_key"] {
        assert_eq!(cut[key], whole[key], "{key}");
    }
    vis_testkit::assert_schema("gateway", "turn_started_payload", &cut);
}

#[test]
fn a_queued_large_live_event_does_not_keep_its_body_alive() {
    use crate::{Hub, Limits, hub::attach::AttachItem};
    use std::{
        future::Future,
        task::{Context, Poll, Waker},
    };
    use vis_contract::event::TitleUpdated;

    let hub = Hub::new(Limits {
        ring_count: 1,
        ..Limits::default()
    });
    hub.ensure_session("A");
    let mut stream = hub
        .open_attach("key".into(), "epoch".into(), None, false, 0)
        .unwrap();
    let handle = hub.attach_handle("key", None).unwrap();
    let mut cx = Context::from_waker(Waker::noop());
    assert!(matches!(
        stream.poll_item(&mut cx),
        Poll::Ready(Some(AttachItem::Ready(_)))
    ));
    let mut permit = std::pin::pin!(handle.control());
    let Poll::Ready(Ok(permit)) = permit.as_mut().poll(&mut cx) else {
        panic!("expected control permit")
    };
    let request = AttachRequest {
        session_id: "A".into(),
        attach_id: 1,
        resume: None,
    };
    permit.begin(std::slice::from_ref(&request), &[]).unwrap();
    assert!(permit.register(&hub, request, true, false).unwrap());
    assert!(matches!(
        stream.poll_item(&mut cx),
        Poll::Ready(Some(AttachItem::Snapshot(_)))
    ));
    let large = hub
        .publish(
            "A",
            1,
            Payload::read(
                Kind::TurnQueued,
                &json!({"turn_id":"large","request":"r".repeat(1_100_000),"deliver":"turn_end"}),
            )
            .unwrap(),
            true,
        )
        .unwrap();
    let seq = large.seq();
    let reference = Arc::downgrade(&large);
    drop(large);
    let title = Payload::SessionTitleUpdated(TitleUpdated::new("Next".into()));
    hub.publish("A", 2, title, true).unwrap();
    assert!(reference.upgrade().is_none());
    let Poll::Ready(Some(AttachItem::Reference(body, marker))) = stream.poll_item(&mut cx) else {
        panic!("expected a reference, not a queued event body")
    };
    assert!(body.upgrade().is_none());
    assert_eq!(marker.seq(), seq);
    assert_eq!(json!(marker)["event_type"], "turn.queued");
    assert!(json_len(&marker) < 1024);
}

fn step_cases() -> Vec<Value> {
    let fixture = vis_testkit::load_fixture("transcript-steps");
    fixture["cases"].as_array().unwrap().clone()
}

/// An event from its JSON, with the envelope.
fn event(raw: &Value) -> Event {
    let kind = Kind::from_wire(raw["type"].as_str().unwrap()).unwrap();
    let payload = Payload::read(kind, raw).unwrap();
    let number = |key: &str| raw[key].as_u64().unwrap();
    let sid = raw["session_id"].as_str().unwrap();
    Event::new(sid, number("seq"), number("ts"), payload)
}

fn revisions(steps: &Value) -> Vec<StepRevision> {
    let steps = steps.as_array().unwrap().iter();
    steps
        .map(|step| serde_json::from_value(step.clone()).unwrap())
        .collect()
}

fn open_step(steps: &Value) -> Option<&Value> {
    steps
        .as_array()
        .unwrap()
        .last()
        .filter(|step| step["status"] == "running")
}

/// The state that attach has after a restart before `log[at]`: the resumed start and the
/// stored revisions.
fn restarted(log: &[Value], stored: &Value) -> Option<Arc<LiveTurn>> {
    let mut state = None;
    LiveTurn::apply(&mut state, &event(&log[0]), AttachLimits::default());
    Arc::make_mut(state.as_mut().unwrap()).seed_steps(revisions(stored));
    state
}

#[test]
fn every_attach_point_gives_the_steps_of_the_transcript_fixture() {
    for case in step_cases() {
        let log = case["log"].as_array().unwrap();
        let mut state = None;
        for (at, raw) in log.iter().enumerate() {
            let expected = &case["states"][at];
            if case["restart"] == at {
                state = restarted(log, expected);
            }
            // The end of a turn that the restart did not resume comes to the same state.
            if case["restart"] != at || at + 1 == log.len() {
                LiveTurn::apply(&mut state, &event(raw), AttachLimits::default());
            }
            let name = format!("{} {at}", case["name"]);
            if at + 1 == log.len() {
                assert!(state.is_none(), "{name}");
                break;
            }
            let wire = json!(state.as_deref().unwrap().transcript());
            vis_testkit::assert_schema("gateway", "attach_transcript", &wire);
            assert_eq!(wire["turn_id"], log[0]["turn_id"], "{name}");
            assert_eq!(wire["start"], json!(event(&log[0]).payload()), "{name}");
            assert_eq!(wire["steps"], json!(revisions(expected)), "{name}");
            assert_eq!(wire.get("open_step"), open_step(expected), "{name}");
        }
    }
}

#[test]
fn a_lost_event_never_gives_a_wrong_open_step() {
    for case in step_cases() {
        let log = case["log"].as_array().unwrap();
        let last = log.len() - 1;
        for lost in 1..last {
            if case["restart"] == lost {
                continue;
            }
            let mut state = None;
            for at in 0..last {
                let expected = &case["states"][at];
                if at == lost {
                    continue;
                }
                if case["restart"] == at {
                    state = restarted(log, expected);
                } else {
                    LiveTurn::apply(&mut state, &event(&log[at]), AttachLimits::default());
                }
                let name = format!("{} lost {lost}, at {at}", case["name"]);
                let wire = json!(state.as_deref().unwrap().transcript());
                if let Some(held) = wire.get("open_step") {
                    assert_eq!(Some(held), open_step(expected), "{name}");
                }
                // A whole step repairs its row and, by `previous`, the row before it.
                if log[at]["type"] == "step.updated" {
                    assert_eq!(wire["steps"], json!(revisions(expected)), "{name}");
                    assert_eq!(wire.get("open_step"), open_step(expected), "{name}");
                }
            }
            LiveTurn::apply(&mut state, &event(&log[last]), AttachLimits::default());
            assert!(state.is_none());
        }
    }
}

fn long_turn(positions: u64, code: usize) -> Arc<LiveTurn> {
    let mut state = None;
    let mut feed = |kind, body: Value| {
        let event = Event::new("A", 1, 1, Payload::read(kind, &body).unwrap());
        LiveTurn::apply(&mut state, &event, AttachLimits::default());
    };
    feed(
        Kind::TurnStarted,
        json!({"turn_id":"t","request":"Check.","created_at":0,"started_at":0}),
    );
    for position in 1..=positions {
        let is_open = position == positions;
        let blocks = if is_open {
            json!([{"id":format!("t:{position}:0"),"index":0,"status":"running","code":"x".repeat(code)}])
        } else {
            json!([])
        };
        feed(
            Kind::StepUpdated,
            json!({"turn_id":"t","step":{"id":format!("t:{position}"),"position":position,
                "revision":1,"status":if is_open { "running" } else { "done" },"blocks":blocks}}),
        );
    }
    state.unwrap()
}

#[test]
fn an_open_step_that_does_not_fit_is_absent_and_its_revision_stays() {
    let limits = AttachLimits::default();
    let wire = json!(long_turn(2, limits.max_step_bytes).transcript());
    vis_testkit::assert_schema("gateway", "attach_transcript", &wire);
    assert!(wire.get("open_step").is_none());
    assert_eq!(wire["steps"][1]["id"], "t:2");
    assert_eq!(wire["steps"][1]["status"], "running");
    // The step fits its own limit, but not the frame beside many revisions.
    let request = AttachRequest {
        session_id: "00000000-0000-0000-0000-000000000001".into(),
        attach_id: 1,
        resume: None,
    };
    for (positions, is_sent) in [(2, true), (5000, false)] {
        let turn = long_turn(positions, limits.max_step_bytes - 1000).transcript();
        assert!(turn.open_step.is_some());
        let attached = attached_frame(limits, &request, "epoch", 1, 1, Some(turn), None);
        let frame = attached_event(attached);
        assert!(!frame.encode().unwrap().1);
        let frame = json!(frame);
        vis_testkit::assert_schema("gateway", "session_attached", &frame);
        assert_eq!(frame["turn"].get("open_step").is_some(), is_sent);
        assert_eq!(
            frame["turn"]["steps"].as_array().unwrap().len() as u64,
            positions
        );
    }
}

#[test]
fn an_elided_step_frame_names_its_turn_and_step() {
    let large = "x".repeat(vis_codec::sse::MAX_FRAME_BYTES);
    let step = json!({"id":"t:3","position":3,"revision":2,"status":"running","thinking":large,"blocks":[]});
    for (kind, body) in [
        (Kind::StepUpdated, json!({"turn_id":"t","step":step})),
        (
            Kind::StepText,
            json!({"turn_id":"t","step_id":"t:3","base_revision":1,"revision":2,
                "field":"thinking","offset":0,"text":large}),
        ),
        (
            Kind::BlockUpdated,
            json!({"turn_id":"t","step_id":"t:3","base_revision":1,"revision":2,
                "block":{"id":"t:3:0","index":0,"status":"running","code":large}}),
        ),
    ] {
        let event = Event::new("A", 7, 1, Payload::read(kind, &body).unwrap());
        let (bytes, is_elided) = Frame::from(&event).encode().unwrap();
        assert!(is_elided);
        let mut items = vis_codec::sse::Decoder::default().push(&bytes).unwrap();
        let Some(vis_codec::sse::Item::Event(sent)) = items.pop() else {
            panic!("expected one event")
        };
        let sent: Value = serde_json::from_str(&sent.data).unwrap();
        for marker in [&sent, &json!(event.replay_elision())] {
            assert_eq!(marker["type"], "event.elided");
            assert_eq!(marker["event_type"], kind.wire());
            assert_eq!(marker["turn_id"], "t");
            assert_eq!(marker["step_id"], "t:3");
            vis_testkit::assert_schema("gateway", "event_elided_payload", marker);
        }
    }
}
