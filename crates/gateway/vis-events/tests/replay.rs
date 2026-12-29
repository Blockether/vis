use serde_json::{Value, json};
use std::{
    task::{Context, Poll, Waker},
    time::{Duration, Instant},
};
use vis_contract::event::{SessionCreated, SessionDeleted, TitleUpdated};
use vis_events::{AttachOwner, AttachRequest, Hub, Kind, Limits, Payload, Subscription};
use vis_testkit::assert_schema;

const A: &str = "00000000-0000-0000-0000-000000000001";
const B: &str = "00000000-0000-0000-0000-000000000002";

fn next(sub: &mut Subscription) -> Poll<Option<Value>> {
    let frame = sub.poll_event(&mut Context::from_waker(Waker::noop()), 100);
    frame.map(|frame| frame.map(|frame| json!(frame)))
}

fn item(sub: &mut Subscription) -> Value {
    let Poll::Ready(Some(v)) = next(sub) else {
        panic!("expected a subscription event")
    };
    v
}

fn publish(hub: &Hub, kind: Kind, body: Value, store: bool) -> u64 {
    let payload = Payload::read(kind, &body).unwrap();
    hub.publish(A, 100, payload, store).unwrap().seq()
}

fn title(size: usize) -> Payload {
    Payload::SessionTitleUpdated(TitleUpdated::new("x".repeat(size)))
}

/// A page as a client gets it.
fn since(hub: &Hub, cursor: i64) -> Value {
    json!(hub.raw_since(A, cursor, 100))
}

fn seq(page: &Value) -> Vec<u64> {
    let events = page["events"].as_array().unwrap().iter();
    events.map(|e| e["seq"].as_u64().unwrap()).collect()
}

#[test]
fn activity_counts_follow_live_turns_and_owned_subscriptions() {
    let hub = Hub::default();
    hub.ensure_session(A);
    let _owned = hub.subscribe_raw((A.into(), 0), 100, Some("client"));
    let anonymous = hub.subscribe_raw((A.into(), 0), 100, None);
    publish(&hub, Kind::TurnStarted, json!({"turn_id":"t"}), true);
    assert_eq!(hub.activity_counts(), (2, 1));
    drop(anonymous);
    assert_eq!(hub.activity_counts(), (1, 1));
    hub.release_client("client");
    publish(
        &hub,
        Kind::TurnCompleted,
        json!({"turn_id":"t", "status":"completed"}),
        true,
    );
    assert_eq!(hub.activity_counts(), (0, 0));
}

#[test]
fn the_global_ring_budget_evicts_idle_replay_before_live_replay() {
    let hub = Hub::new(Limits {
        total_ring_bytes: 2000,
        ..Limits::default()
    });
    let _watch = hub.subscribe_raw((A.into(), 0), 0, None);
    hub.publish(A, 0, title(1200), true).unwrap();
    hub.publish(B, 0, title(1200), true).unwrap();
    assert_eq!(hub.retention_counts(), (2, 1));
    assert_eq!(hub.floor(A), Some(0));
    assert_eq!(hub.floor(B), Some(1));
}

/// A member can watch many sessions, so an open stream must not hold their replay.
#[test]
fn a_stream_of_a_member_keeps_no_replay_above_the_budget() {
    for (is_member, kept) in [(true, 1), (false, 0)] {
        let owner = || {
            if is_member {
                AttachOwner::Member("bob".into())
            } else {
                AttachOwner::Lease("alice".into())
            }
        };
        let hub = Hub::new(Limits {
            total_ring_bytes: 2000,
            ..Limits::default()
        });
        hub.ensure_session(A);
        let _stream = hub
            .open_attach("key".into(), "epoch".into(), Some(owner()), false, 0)
            .unwrap();
        let handle = hub.attach_handle("key", Some(&owner())).unwrap();
        let mut control = std::pin::pin!(handle.control());
        let mut cx = Context::from_waker(Waker::noop());
        let Poll::Ready(Ok(permit)) = control.as_mut().poll(&mut cx) else {
            panic!("expected a permit")
        };
        let entry = AttachRequest {
            session_id: A.into(),
            attach_id: 1,
            resume: None,
        };
        permit.begin(std::slice::from_ref(&entry), &[]).unwrap();
        assert!(permit.register(&hub, entry, true, false).unwrap());
        assert!(hub.is_watched(A));
        assert_eq!(hub.held_sessions().contains(A), !is_member);
        hub.publish(A, 0, title(1200), true).unwrap();
        hub.publish(B, 0, title(1200), true).unwrap();
        assert_eq!(hub.floor(A), Some(kept), "is_member {is_member}");
    }
}

#[test]
fn replay_pressure_discards_the_whole_oldest_idle_ring() {
    let hub = Hub::new(Limits {
        total_ring_bytes: 1900,
        ..Limits::default()
    });
    let first = hub.publish(A, 0, title(500), true).unwrap();
    let last = hub.publish(A, 0, title(500), true).unwrap();
    hub.publish(B, 0, title(700), true).unwrap();
    assert!(last.seq() > first.seq());
    assert_eq!(hub.floor(A), Some(last.seq()));
    assert_eq!(hub.floor(B), Some(0));
    assert_eq!(hub.retention_counts(), (2, 1));
}

#[test]
fn replay_pressure_preserves_a_running_turn_even_if_it_exceeds_the_budget() {
    let hub = Hub::new(Limits {
        total_ring_bytes: 500,
        ..Limits::default()
    });
    let start = publish(&hub, Kind::TurnStarted, json!({"turn_id":"t"}), true);
    publish(
        &hub,
        Kind::SessionTitleUpdated,
        json!({"title":"x".repeat(800)}),
        true,
    );
    assert_eq!(hub.floor(A), Some(0));
    assert_eq!(hub.turn_start_seq(A, "t"), Some(start));
    assert_eq!(hub.retention_counts(), (1, 2));
    publish(
        &hub,
        Kind::TurnCompleted,
        json!({"turn_id":"t", "status":"completed"}),
        true,
    );
    assert_eq!(hub.retention_counts(), (1, 0));
}

#[test]
fn reconnecting_after_idle_eviction_repairs_then_receives_live_events() {
    let hub = Hub::default();
    publish(&hub, Kind::SessionCreated, json!({}), true);
    let idle = Duration::from_secs(60);
    let future = Instant::now().checked_add(idle).unwrap();
    let watch = hub.subscribe_raw((A.into(), 0), 0, None);
    hub.expire_replay(future, idle);
    assert_eq!(hub.retention_counts(), (1, 1));
    drop(watch);
    hub.expire_replay(future, idle);
    assert_eq!(hub.retention_counts(), (1, 0));
    let mut stream = hub.subscribe_raw((A.into(), 0), 0, None);
    assert_eq!(item(&mut stream)["type"], "subscription.ready");
    assert_eq!(item(&mut stream)["type"], "event.elided");
    assert!(next(&mut stream).is_pending());
    assert_eq!(
        publish(
            &hub,
            Kind::SessionTitleUpdated,
            json!({"title":"Ready"}),
            true
        ),
        2
    );
    assert_eq!(item(&mut stream)["seq"], 2);
}

/// No store has a task event, so the ring must keep each end for a client that comes back.
#[test]
fn a_cursor_gets_each_end_of_a_task_after_it() {
    let hub = Hub::default();
    let task = || json!({"task":vis_testkit::load_fixture("task")});
    let started = publish(&hub, Kind::TaskStarted, task(), false);
    publish(&hub, Kind::TaskUpdated, task(), false);
    let ended = publish(&hub, Kind::TaskEnded, task(), false);
    let page = json!(hub.tasks_since(A, i64::try_from(started).unwrap(), 100));
    assert_eq!(seq(&page), [ended]);
    assert_eq!(page["events"][0]["type"], "task.ended");
}

#[test]
fn a_cursor_below_the_floor_reports_a_gap_at_head_even_during_a_turn() {
    let hub = Hub::new(Limits {
        ring_count: 3,
        ..Limits::default()
    });
    let turn = json!({"turn_id":"t"});
    publish(&hub, Kind::SessionCreated, json!({}), true);
    publish(
        &hub,
        Kind::SessionTitleUpdated,
        json!({"title":"Ready"}),
        true,
    );
    let started = publish(&hub, Kind::TurnStarted, turn.clone(), true);
    publish(
        &hub,
        Kind::TurnProgress,
        json!({"turn_id":"t", "progress":"next"}),
        false,
    );
    publish(
        &hub,
        Kind::StepText,
        json!({"turn_id":"t", "step_id":"t:1", "base_revision":1, "revision":2, "field":"thinking", "offset":0, "text":"x"}),
        true,
    );
    assert_eq!(hub.floor(A), Some(2));
    assert_eq!(started, 3);
    let mut live = hub.subscribe_raw((A.into(), 1), 100, None);
    let ready = item(&mut live);
    assert_eq!(ready["cursor"], 5);
    assert!(ready.get("latest_iteration").is_none());
    assert_eq!(ready["current_turn_id"], "t");
    let gap = item(&mut live);
    assert_eq!((gap["seq"].as_u64(), gap.get("cursor")), (Some(5), None));
    assert!(next(&mut live).is_pending());
    publish(
        &hub,
        Kind::TurnCompleted,
        json!({"turn_id":"t", "status":"completed"}),
        true,
    );
    let mut idle = hub.subscribe_raw((A.into(), 1), 100, None);
    assert_eq!(item(&mut idle)["cursor"], 6);
    assert_eq!(item(&mut idle)["type"], "event.elided");
    assert!(next(&mut idle).is_pending());
}

#[test]
fn raw_replay_keeps_completed_turn_frames_and_live_delivery_is_not_filtered() {
    let hub = Hub::default();
    publish(&hub, Kind::TurnStarted, json!({"turn_id":"t"}), true);
    let mut sub = hub.subscribe_raw((A.into(), 1), 100, None);
    publish(
        &hub,
        Kind::StepText,
        json!({"turn_id":"t", "step_id":"t:1", "base_revision":1, "revision":2, "field":"thinking", "offset":0, "text":"x"}),
        true,
    );
    publish(
        &hub,
        Kind::TurnCompleted,
        json!({"turn_id":"t", "status":"completed"}),
        true,
    );
    assert_eq!(item(&mut sub)["type"], "subscription.ready");
    assert_eq!(item(&mut sub)["type"], "step.text");
    assert_eq!(item(&mut sub)["type"], "turn.completed");
    assert_eq!(seq(&since(&hub, 0)), [1, 2, 3]);
}

#[test]
fn ring_keeps_only_the_latest_progress_and_running_block() {
    let hub = Hub::default();
    publish(
        &hub,
        Kind::TurnProgress,
        json!({"turn_id":"t","progress":"first"}),
        false,
    );
    let ticking = publish(
        &hub,
        Kind::TurnProgress,
        json!({"turn_id":"t","progress":"tick", "silent_ms":1}),
        false,
    );
    let last = publish(
        &hub,
        Kind::TurnProgress,
        json!({"turn_id":"t","progress":"last"}),
        false,
    );
    let receipt = |index| {
        json!({"turn_id":"t", "step_id":"t:1", "base_revision":1, "revision":2,
            "block":{"id":format!("t:1:{index}"),"index":index,"status":"running"}})
    };
    publish(&hub, Kind::BlockUpdated, receipt(0), false);
    let second = publish(&hub, Kind::BlockUpdated, receipt(1), false);
    let replace = publish(&hub, Kind::BlockUpdated, receipt(0), false);
    let queued = publish(
        &hub,
        Kind::TurnQueuedDeleted,
        json!({"turn_id":"u","request":"Send","attachments":[{"filename":"a.txt","media_type":"text/plain","size":1,"size_label":"1 B"}]}),
        false,
    );
    let page = since(&hub, 0);
    assert_eq!(seq(&page), [last, second, replace, queued]);
    assert!(page["events"][3].get("attachments").is_none());
    assert_ne!(last, ticking);
    assert_eq!(hub.floor(A), Some(0));
}

#[test]
fn paging_is_bounded_and_a_retired_descriptor_causes_one_gap() {
    let hub = Hub::new(Limits {
        ring_count: 2,
        page_count: 1,
        page_bytes: 128,
        ..Limits::default()
    });
    publish(
        &hub,
        Kind::SessionTitleUpdated,
        json!({"title":"x".repeat(200)}),
        true,
    );
    publish(&hub, Kind::SessionDeleted, json!({}), true);
    let page = since(&hub, 0);
    assert_eq!(page["cursor"], 1);
    assert_eq!(page["events"][0]["event_type"], "session.title_updated");
    assert_eq!(page["events"][0]["reason"], "replay_unavailable");
    assert_schema("gateway.json", "session_events", &page);
    let mut sub = hub.subscribe_raw((A.into(), 0), 100, None);
    assert_eq!(item(&mut sub)["cursor"], 0);
    publish(&hub, Kind::SessionCreated, json!({}), true);
    let gap = item(&mut sub);
    assert_eq!(gap["seq"], 2);
    assert_eq!(gap["event_type"], "replay");
    assert_eq!(item(&mut sub)["seq"], 3);
    assert!(next(&mut sub).is_pending());
}

#[test]
fn overflow_drops_only_the_slow_raw_connection() {
    let limits = Limits {
        queue_count: 2,
        ..Limits::default()
    };
    let hub = Hub::starting_at(12, limits);
    hub.ensure_session(A);
    hub.ensure_session(B);
    let repair = since(&hub, 0);
    assert_eq!(repair["events"][0]["reason"], "replay_unavailable");
    assert_eq!(repair["cursor"], 12);
    let mut slow = hub.subscribe_raw((A.into(), 12), 100, None);
    let mut fast = hub.subscribe_raw((A.into(), 12), 100, None);
    assert_eq!(item(&mut fast)["cursor"], 12);
    assert_eq!(item(&mut slow)["cursor"], 12);
    publish(&hub, Kind::SessionCreated, json!({}), true);
    assert_eq!(item(&mut fast)["seq"], 13);
    hub.publish_fleet(Some(B), 100, Payload::SessionDeleted(SessionDeleted {}))
        .unwrap();
    hub.publish(
        B,
        100,
        Payload::SessionCreated(SessionCreated::default()),
        true,
    )
    .unwrap();
    assert!(next(&mut fast).is_pending());
    for seq in 14..=15 {
        publish(&hub, Kind::SessionCreated, json!({}), true);
        assert_eq!(item(&mut fast)["seq"], seq);
    }
    assert_eq!(next(&mut slow), Poll::Ready(None));
}

#[test]
fn an_idle_session_keeps_its_numbers_and_a_new_process_goes_above_them() {
    let hub = Hub::starting_at(1_000, Limits::default());
    assert_eq!(hub.cursor(A), 1_000);
    publish(&hub, Kind::SessionCreated, json!({}), true);
    publish(&hub, Kind::SessionCreated, json!({}), true);
    assert!(hub.forget_idle(A));
    assert_eq!(hub.head(A), None);
    // The client has every event, so it needs no repair.
    assert_eq!(hub.cursor(A), 1_002);
    assert!(seq(&since(&hub, 1_002)).is_empty());
    hub.ensure_session(A);
    let mut sub = hub.subscribe_raw((A.into(), 1_002), 0, None);
    assert_eq!(item(&mut sub)["cursor"], 1_002);
    assert!(next(&mut sub).is_pending());
    publish(&hub, Kind::SessionCreated, json!({}), true);
    assert_eq!(item(&mut sub)["seq"], 1_003);
    // The next process starts later. An old cursor is below its floor.
    let after = Hub::starting_at(5_000, Limits::default());
    let page = since(&after, 1_003);
    assert_eq!(page["events"][0]["event_type"], "replay");
    assert_eq!(page["cursor"], 5_000);
    // Also when the clock went back.
    let back = Hub::starting_at(500, Limits::default());
    let page = since(&back, 1_003);
    assert_eq!(page["events"][0]["event_type"], "replay");
    assert_eq!(page["cursor"], 500);
}
