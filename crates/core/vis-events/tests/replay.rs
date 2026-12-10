use serde_json::{Value, json};
use std::{
    task::{Context, Poll, Waker},
    time::{Duration, Instant},
};
use vis_events::{Fields, Hub, Kind, Limits, Subscription};
use vis_testkit::assert_schema;

const A: &str = "00000000-0000-0000-0000-000000000001";
const B: &str = "00000000-0000-0000-0000-000000000002";

fn next(sub: &mut Subscription) -> Poll<Option<Value>> {
    sub.poll_event(&mut Context::from_waker(Waker::noop()), 100)
}

fn item(sub: &mut Subscription) -> Value {
    let Poll::Ready(Some(v)) = next(sub) else {
        panic!("expected a subscription event")
    };
    v
}

fn publish(hub: &Hub, kind: Kind, body: Value, store: bool) -> u64 {
    hub.publish(kind, A, 100, body.as_object().unwrap().clone(), store)
        .unwrap()
        .seq()
}

fn seq(events: &[Value]) -> Vec<u64> {
    events.iter().map(|e| e["seq"].as_u64().unwrap()).collect()
}

#[test]
fn activity_counts_follow_live_turns_and_owned_subscriptions() {
    let hub = Hub::default();
    hub.ensure_session(A, 0);
    let _owned = hub.subscribe_raw((A.into(), 0), 100, Some("client"));
    let anonymous = hub.subscribe_raw((A.into(), 0), 100, None);
    publish(&hub, Kind::TurnStarted, json!({"turn_id":"t"}), true);
    assert_eq!(hub.activity_counts(), (2, 1));
    drop(anonymous);
    assert_eq!(hub.activity_counts(), (1, 1));
    hub.release_client("client");
    publish(&hub, Kind::TurnCompleted, json!({"turn_id":"t"}), true);
    assert_eq!(hub.activity_counts(), (0, 0));
}

#[test]
fn the_global_ring_budget_evicts_idle_replay_before_live_replay() {
    let hub = Hub::new(Limits {
        total_ring_bytes: 2000,
        ..Limits::default()
    });
    let text = "x".repeat(1200);
    let title = || json!({"title":text}).as_object().unwrap().clone();
    let _watch = hub.subscribe_raw((A.into(), 0), 0, None);
    hub.publish(Kind::SessionTitleUpdated, A, 0, title(), true)
        .unwrap();
    hub.publish(Kind::SessionTitleUpdated, B, 0, title(), true)
        .unwrap();
    assert_eq!(hub.retention_counts(), (2, 1));
    assert_eq!(hub.floor(A), Some(0));
    assert_eq!(hub.floor(B), Some(1));
}

#[test]
fn replay_pressure_discards_the_whole_oldest_idle_ring() {
    let hub = Hub::new(Limits {
        total_ring_bytes: 1900,
        ..Limits::default()
    });
    let title = |size| {
        json!({"title":"x".repeat(size)})
            .as_object()
            .unwrap()
            .clone()
    };
    let first = hub
        .publish(Kind::SessionTitleUpdated, A, 0, title(500), true)
        .unwrap();
    let last = hub
        .publish(Kind::SessionTitleUpdated, A, 0, title(500), true)
        .unwrap();
    hub.publish(Kind::SessionTitleUpdated, B, 0, title(700), true)
        .unwrap();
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
    publish(&hub, Kind::TurnCompleted, json!({"turn_id":"t"}), true);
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
        Kind::IterationCompleted,
        json!({"turn_id":"t", "iteration":1}),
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
        Kind::IterationCompleted,
        json!({"turn_id":"t", "iteration":1}),
        true,
    );
    publish(
        &hub,
        Kind::TurnCompleted,
        json!({"turn_id":"t", "status":"completed"}),
        true,
    );
    assert_eq!(item(&mut sub)["type"], "subscription.ready");
    assert_eq!(item(&mut sub)["type"], "iteration.completed");
    assert_eq!(item(&mut sub)["type"], "turn.completed");
    assert_eq!(seq(&hub.raw_since(A, 0, 100).unwrap().events), [1, 2, 3]);
}

#[test]
fn ring_keeps_only_the_latest_transient_progress_and_activity_per_form() {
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
    let receipt =
        |form_index| json!({"turn_id":"t", "iteration":1, "form_index":form_index, "activity":{}});
    publish(&hub, Kind::BlockActivity, receipt(0), false);
    let second = publish(&hub, Kind::BlockActivity, receipt(1), false);
    let replace = publish(&hub, Kind::BlockActivity, receipt(0), false);
    let queued = publish(
        &hub,
        Kind::TurnQueued,
        json!({"turn_id":"u","request":"Send","deliver":"turn_end","attachments":["large"]}),
        false,
    );
    let page = hub.raw_since(A, 0, 100).unwrap();
    assert_eq!(seq(&page.events), [last, second, replace, queued]);
    assert!(page.events.last().unwrap().get("attachments").is_none());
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
    let page = hub.raw_since(A, 0, 100).unwrap();
    assert_eq!(page.cursor, 1);
    assert_eq!(page.events[0]["event_type"], "session.title_updated");
    assert_eq!(page.events[0]["reason"], "replay_unavailable");
    assert_schema("gateway.json", "session_events", &page.into_wire());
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
fn raw_ring_evicts_the_oldest_rows_even_during_an_open_step() {
    let hub = Hub::new(Limits {
        ring_count: 3,
        ..Limits::default()
    });
    publish(&hub, Kind::TurnStarted, json!({"turn_id":"t"}), true);
    publish(
        &hub,
        Kind::IterationCompleted,
        json!({"turn_id":"t","iteration":1}),
        true,
    );
    let newest = publish(
        &hub,
        Kind::IterationCompleted,
        json!({"turn_id":"t","iteration":2}),
        true,
    );
    publish(&hub, Kind::SessionTitleUpdated, json!({"title":"a"}), true);
    publish(&hub, Kind::SessionTitleUpdated, json!({"title":"b"}), true);
    publish(&hub, Kind::SessionTitleUpdated, json!({"title":"c"}), true);
    let floor = hub.floor(A).unwrap();
    assert_eq!(floor, newest);
    assert_eq!(
        seq(&hub.raw_since(A, floor as i64, 100).unwrap().events),
        [4, 5, 6]
    );
    let mut sub = hub.subscribe_raw((A.into(), (newest - 1) as i64), 100, None);
    assert_eq!(item(&mut sub)["current_turn_id"], "t");
    assert_eq!(item(&mut sub)["seq"], hub.head(A).unwrap());
}

#[test]
fn overflow_drops_only_the_slow_raw_connection() {
    let hub = Hub::new(Limits {
        queue_count: 2,
        ..Limits::default()
    });
    hub.ensure_session(A, 12);
    hub.ensure_session(B, 0);
    let repair = hub.raw_since(A, 0, 100).unwrap();
    assert_eq!(repair.events[0]["reason"], "replay_unavailable");
    assert_eq!(repair.cursor, 12);
    let mut slow = hub.subscribe_raw((A.into(), 12), 100, None);
    let mut fast = hub.subscribe_raw((A.into(), 12), 100, None);
    assert_eq!(item(&mut fast)["cursor"], 12);
    assert_eq!(item(&mut slow)["cursor"], 12);
    publish(&hub, Kind::SessionCreated, json!({}), true);
    assert_eq!(item(&mut fast)["seq"], 13);
    hub.publish_fleet(Kind::SessionDeleted, Some(B), 100, Fields::new())
        .unwrap();
    hub.publish(Kind::SessionCreated, B, 100, Fields::new(), true)
        .unwrap();
    assert!(next(&mut fast).is_pending());
    for seq in 14..=15 {
        publish(&hub, Kind::SessionCreated, json!({}), true);
        assert_eq!(item(&mut fast)["seq"], seq);
    }
    assert_eq!(next(&mut slow), Poll::Ready(None));
}
