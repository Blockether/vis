//! Exercise real admission and lease handling behind a simulated request link.
//!
//! The gateways, leases and timers are current code. The link between the two
//! gateways is a model for the future federation: no production transport exists yet.
//! Keep it until the federation code has its own tests for these rules.
use serde_json::{Value, json};
use std::{
    sync::{
        Arc,
        atomic::{AtomicUsize, Ordering},
    },
    task::{Context, Wake, Waker},
};
use vis_gateway_core::{
    Body, Config, Gateway, Header, Ports, Request,
    ports::{Clock, Readiness},
    testing::{CountedIds, InlineSpawner, ManualClock, ready},
};
use vis_testkit::link::{
    Delivery::{After, Drop, Twice},
    Link,
};

fn node() -> (Gateway, Arc<ManualClock>) {
    let clock = Arc::new(ManualClock::new(1000));
    let gateway = Gateway::new(
        Config {
            token: "fixture".into(),
            ..Config::default()
        },
        Ports {
            clock: clock.clone(),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
    );
    (gateway, clock)
}

fn register(g: &Gateway, body: Vec<u8>) -> String {
    let mut request =
        Request::new("POST", "/v1/clients").with_body_reader(Box::pin(async move { Ok(body) }));
    request
        .headers
        .insert(Header::Protocol, g.protocol().protocol.to_string());
    request.headers.insert(Header::GatewaySecret, "fixture");
    let response = ready(g.handle(request));
    assert_eq!(response.status, 200);
    let Body::Bytes(bytes) = response.body else {
        panic!("expected a registration")
    };
    let answer: Value = serde_json::from_slice(&bytes).unwrap();
    answer["client_id"].as_str().unwrap().to_owned()
}

struct Alarm(AtomicUsize);
impl Wake for Alarm {
    fn wake(self: Arc<Self>) {
        self.0.fetch_add(1, Ordering::SeqCst);
    }
}

#[test]
fn only_the_local_monotonic_clock_expires_timers_and_leases() {
    let (a, ca) = node();
    let (b, cb) = node();
    let id_a = register(&a, b"{}".to_vec());
    let id_b = register(&b, b"{}".to_vec());
    let mut timer_a = a.ports().clock.sleep(120_001);
    let mut timer_b = b.ports().clock.sleep(120_001);
    let alarm = Arc::new(Alarm(AtomicUsize::new(0)));
    let waker = Waker::from(alarm.clone());
    let mut cx = Context::from_waker(&waker);
    assert!(timer_a.as_mut().poll(&mut cx).is_pending());
    assert!(timer_b.as_mut().poll(&mut cx).is_pending());
    ca.set_wall(u64::MAX);
    ca.advance_monotonic(120_000);
    assert!(a.reap_leases(&|_| true).is_empty());
    assert_eq!(alarm.0.load(Ordering::SeqCst), 0);
    ca.set_wall(5);
    ca.advance_monotonic(1);
    assert_eq!(ca.wall_ms(), 5);
    assert_eq!(alarm.0.load(Ordering::SeqCst), 1);
    ready(timer_a);
    assert_eq!(a.reap_leases(&|_| true), [id_a]);
    assert_eq!((cb.wall_ms(), cb.monotonic_ms()), (1000, 0));
    assert!(timer_b.as_mut().poll(&mut cx).is_pending());
    assert!(b.reap_leases(&|_| true).is_empty());
    cb.advance(120_001);
    assert_eq!(alarm.0.load(Ordering::SeqCst), 2);
    ready(timer_b);
    assert_eq!(b.reap_leases(&|_| true), [id_b]);
    assert_eq!((ca.wall_ms(), ca.monotonic_ms()), (5, 120_001));
}

fn deliveries(seed: u64) -> Vec<(u64, i64, String)> {
    let (a, ca) = node();
    let (b, cb) = node();
    let mut link = Link::new(|| b.ports().clock.monotonic_ms(), seed, 3);
    let mut back = Link::new(|| a.ports().clock.monotonic_ms(), seed, 0);
    let packet = |pid: i64| json!({"pid":pid}).to_string().into_bytes();
    link.send(packet(11), After(6));
    link.send(packet(22), Twice(1, 7));
    link.send(packet(33), Drop);
    ca.advance(1000);
    cb.set_wall(99_000);
    assert!(link.receive().is_none());
    let mut trace = Vec::new();
    for _ in 0..=11 {
        while let Some(body) = link.receive() {
            let pid = serde_json::from_slice::<Value>(&body).unwrap()["pid"]
                .as_i64()
                .unwrap();
            trace.push((cb.monotonic_ms(), pid, register(&b, body)));
        }
        cb.advance_monotonic(1);
    }
    let ids = |pid| {
        trace
            .iter()
            .filter(|row| row.1 == pid)
            .map(|row| row.2.clone())
            .collect::<Vec<_>>()
    };
    // A second registration for the same PID replaces its previous lease.
    let copies = ids(22);
    let [first, last] = copies.as_slice() else {
        panic!("expected two registrations for PID 22");
    };
    assert_ne!(first, last);
    assert_eq!(b.reap_leases(&|pid| pid != 22), std::slice::from_ref(last));
    assert_eq!(b.reap_leases(&|_| false), ids(11));

    link.send(packet(44), After(1));
    link.partition(true);
    link.send(packet(55), After(0));
    back.send(packet(66), After(0));
    back.send(packet(77), After(0));
    let first = register(&a, back.receive().unwrap());
    let second = register(&a, back.receive().unwrap());
    assert_eq!(a.reap_leases(&|pid| pid == 77), [first]);
    assert_eq!(a.reap_leases(&|_| false), [second]);
    cb.advance_monotonic(20);
    assert!(link.receive().is_none());
    link.partition(false);
    link.send(packet(88), After(0));
    cb.advance_monotonic(4);
    let last = register(&b, link.receive().unwrap());
    assert_eq!(b.reap_leases(&|pid| pid != 88), [last]);
    assert!(link.receive().is_none());
    trace
}

#[test]
fn replay_delivery_order_and_lease_effects() {
    let trace = deliveries(42);
    assert_eq!(trace, deliveries(42));
    let order = |trace: &[(u64, i64, String)]| {
        trace
            .iter()
            .map(|(ms, pid, _)| (*ms, *pid))
            .collect::<Vec<_>>()
    };
    assert_eq!(order(&trace), [(2, 22), (8, 11), (10, 22)]);
    assert_eq!(order(&deliveries(43)), [(4, 22), (8, 22), (9, 11)]);
}
