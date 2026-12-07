use super::*;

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
        max_delta_text_bytes,
        max_step_keys,
        max_frame_bytes,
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
            OpenStep::apply(
                &mut step,
                &Rc::new(Event::from_wire(raw.clone()).unwrap()),
                limits,
            );
        }
        assert_eq!(
            step.as_deref().map_or(Value::Null, OpenStep::wire),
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
        let missed = request
            .after(epoch, floor, head)
            .and_then(|_| given["stored"].as_array().cloned());
        let mut frame = attached_frame(
            limits,
            &request,
            epoch,
            head,
            0,
            given["state"].clone(),
            missed,
        );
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
        tail: &mut Option<Rc<OpenStep>>,
        seq: &mut u64,
    ) {
        let Poll::Ready(Some((_, item))) = stream.poll_item(cx) else {
            panic!("expected captured or live frame")
        };
        match item {
            AttachItem::Snapshot(capture) => {
                *tail = None;
                *seq = capture.head;
                if let Some(step) = &capture.step {
                    for row in step.wire()["frames"].as_array().unwrap() {
                        OpenStep::apply(
                            tail,
                            &Rc::new(Event::from_wire(row.clone()).unwrap()),
                            AttachLimits::default(),
                        );
                    }
                }
            }
            AttachItem::Live(event) => {
                assert_eq!(event.seq(), *seq + 1);
                *seq = event.seq();
                OpenStep::apply(tail, &event, AttachLimits::default());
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
            Poll::Ready(Some((0, AttachItem::Wire(_))))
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
                    json!({"turn_id":format!("turn-{turn}")}),
                )
            } else {
                iteration += u64::from(choice == 4);
                (
                    Kind::BlockOutput,
                    json!({"turn_id":format!("turn-{turn}"),"iteration":iteration,"form_index":choice % 3,"stdout":seq.to_string()}),
                )
            };
            let event = hub
                .publish(kind, sid, seq, body.as_object().unwrap().clone(), true)
                .unwrap();
            OpenStep::apply(&mut full, &event, AttachLimits::default());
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
            full.as_deref().map(OpenStep::wire),
            tail.as_deref().map(OpenStep::wire),
            "seed {seed}"
        );
    }
}

#[test]
fn seed_preserves_maximum_length_identity_and_correlation() {
    let limits = AttachLimits::default();
    let frame = Rc::new(Event::new(
        Kind::TurnStarted,
        "00000000-0000-0000-0000-000000000001",
        42,
        1,
        json!({"turn_id":"漢".repeat(1024),"idempotency_key":"字".repeat(1024),
            "created_at":0,"started_at":1,"request_kind":"文".repeat(1024),
            "display_request":"請".repeat(80_000),"request":"a".repeat(80_000)})
        .as_object()
        .unwrap()
        .clone(),
    ));
    let (seed, len, truncated) = super::seed(&frame, limits.max_seed_bytes).unwrap();
    assert!(truncated);
    assert_eq!(len, bytes(seed.as_wire()));
    assert!(len <= limits.max_seed_bytes);
    for key in IDENTITY
        .into_iter()
        .chain(["started_at", "idempotency_key"])
    {
        assert_eq!(seed.as_wire()[key], frame.as_wire()[key], "{key}");
    }
    let mut payload = seed.as_wire().as_object().unwrap().clone();
    for key in ["schema", "type", "seq", "session_id", "ts"] {
        payload.shift_remove(key);
    }
    vis_testkit::assert_schema("gateway", "turn_started_payload", &Value::Object(payload));
}

#[test]
fn a_queued_large_live_event_does_not_keep_its_body_alive() {
    use crate::{Fields, Hub, Limits, hub::attach::AttachItem};
    use std::{
        future::Future,
        task::{Context, Poll, Waker},
    };

    let hub = Hub::new(Limits {
        ring_count: 1,
        ..Limits::default()
    });
    hub.ensure_session("A", 0);
    let mut stream = hub
        .open_attach("key".into(), "epoch".into(), None, false, 0)
        .unwrap();
    let handle = hub.attach_handle("key", None).unwrap();
    let mut cx = Context::from_waker(Waker::noop());
    assert!(matches!(
        stream.poll_item(&mut cx),
        Poll::Ready(Some((0, AttachItem::Wire(_))))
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
        Poll::Ready(Some((1, AttachItem::Snapshot(_))))
    ));
    let large = hub
        .publish(
            Kind::TurnQueued,
            "A",
            1,
            json!({"turn_id":"large","request":"r".repeat(1_100_000)})
                .as_object()
                .unwrap()
                .clone(),
            true,
        )
        .unwrap();
    let seq = large.seq();
    let reference = Rc::downgrade(&large);
    drop(large);
    hub.publish(Kind::SessionTitleUpdated, "A", 2, Fields::new(), true)
        .unwrap();
    assert!(reference.upgrade().is_none());
    let Poll::Ready(Some((1, AttachItem::Reference(body, marker)))) = stream.poll_item(&mut cx)
    else {
        panic!("expected a reference, not a queued event body")
    };
    assert!(body.upgrade().is_none());
    assert_eq!(marker.seq(), seq);
    assert_eq!(marker.as_wire()["event_type"], "turn.queued");
    assert!(bytes(marker.as_wire()) < 1024);
}
