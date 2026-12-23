use super::*;
use serde_json::{Value, json};
use std::{
    rc::Rc,
    sync::{
        Arc,
        atomic::{AtomicUsize, Ordering},
        mpsc,
    },
    task::{Context, Poll, Waker},
};
use vis_gateway_core::{
    Body, Config, Gateway, Ports, Request, Response,
    ports::Readiness,
    services::{ApiFuture, Services, ShellHost},
    testing::{CountedIds, InlineSpawner, ManualClock},
};

struct Host {
    cache: Cache,
    scans: Arc<AtomicUsize>,
    release: RefCell<Option<mpsc::Receiver<()>>>,
}

impl ShellHost for Host {
    fn processes(&self) -> ApiFuture<'_, ResourceReport> {
        let scans = self.scans.clone();
        let release = self.release.take();
        Box::pin(async move {
            Ok(self.cache.read(move || {
                scans.fetch_add(1, Ordering::SeqCst);
                if let Some(release) = release {
                    release.recv_timeout(Duration::from_secs(5)).unwrap();
                }
                let rows: Vec<_> = (0..256).map(|id| json!({
                    "session_id": format!("s{}",id/4),"id":format!("p{id}"),"label":"test", "pid":id+10,
                    "is_tty":false,"cpu_percent":0.5,"rss_bytes":1024,
                })).collect();
                ResourceReport::new(&json!({"processes":rows,"partial":false,"host_memory_bytes":1024,"host_used_bytes":512,"host_cpu_count":8,"host_cpu_percent":120.5,"host_swap_bytes":0,"host_swap_used_bytes":0,
                    "gateway":{"pid":1,"cpu_percent":1,"rss_bytes":123},
                    "other":{"cpu_percent":0,"rss_bytes":0}}))
            }).await)
        })
    }
}

fn fixture() -> (Gateway, Rc<Host>, mpsc::Sender<()>) {
    let (release, wait) = mpsc::channel();
    let host = Rc::new(Host {
        cache: Cache::default(),
        scans: Arc::default(),
        release: RefCell::new(Some(wait)),
    });
    let gateway = Gateway::with_services(
        Config::default(),
        Ports {
            clock: Rc::new(ManualClock::default()),
            random: Rc::new(CountedIds::default()),
            spawner: Rc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            shell: host.clone(),
            ..Services::default()
        },
    );
    (gateway, host, release)
}

fn request(path: &str) -> Request {
    let mut request = Request::new("GET", path);
    request
        .headers
        .insert("x-vis-protocol", crate::client::PROTOCOL.to_string());
    request
}

fn body(response: Response) -> Value {
    assert_eq!(response.status, 200);
    let Body::Bytes(bytes) = response.body else {
        panic!("expected JSON");
    };
    serde_json::from_slice(&bytes).unwrap()
}

#[tokio::test]
async fn resource_burst_shares_one_scan_and_does_not_block_health() {
    let (gateway, host, release) = fixture();
    let mut requests = Vec::new();
    let start = Instant::now();
    for i in 0..512 {
        let mut req = request("/v1/resources");
        if i % 2 == 0 {
            req.headers.insert("accept-encoding", "gzip");
        }
        let mut read = Box::pin(gateway.handle(req));
        assert!(matches!(
            read.as_mut().poll(&mut Context::from_waker(Waker::noop())),
            Poll::Pending
        ));
        if i % 4 != 0 {
            requests.push((i, read));
        }
    }
    // The first reader has gone away and the worker is still blocked.
    assert_eq!(gateway.handle(request("/healthz")).await.status, 200);
    release.send(()).unwrap();
    for (i, read) in requests {
        let response = read.await;
        assert_eq!(response.status, 200);
        if i % 2 == 0 {
            assert_eq!(response.headers.get("content-encoding"), Some("gzip"));
        } else {
            assert!(response.headers.get("content-encoding").is_none());
        }
    }
    let latest = body(gateway.handle(request("/v1/resources")).await);
    assert_eq!(latest["processes"].as_array().unwrap().len(), 256);
    assert_eq!(host.scans.load(Ordering::SeqCst), 1);
    eprintln!(
        "512 requests, 128 cancelled, 256 rows, 1 scan: {:?}",
        start.elapsed()
    );
}

#[tokio::test]
async fn timeout_never_detaches_a_second_sampler() {
    let (gateway, host, release) = fixture();
    let mut first = Box::pin(gateway.handle(request("/v1/resources")));
    assert!(matches!(
        first.as_mut().poll(&mut Context::from_waker(Waker::noop())),
        Poll::Pending
    ));
    drop(first);
    let mut flight = host.cache.0.borrow().clone().unwrap();
    host.cache.0.borrow_mut().as_mut().unwrap().deadline = Instant::now();
    let result = body(gateway.handle(request("/v1/resources")).await);
    assert_eq!(result["partial"], true);
    release.send(()).unwrap();
    flight.result.changed().await.unwrap();
    let published = flight.result.borrow().as_ref().unwrap().0;
    let recovered = body(gateway.handle(request("/v1/resources")).await);
    assert_eq!(recovered["partial"], false);
    let hit = host
        .cache
        .select(published + TTL - Duration::from_nanos(1), || {
            panic!("early refresh")
        });
    assert!(hit.result.same_channel(&flight.result));
    let expired = host
        .cache
        .select(published + TTL, ResourceReport::unavailable);
    assert!(!expired.result.same_channel(&flight.result));
    assert_eq!(host.scans.load(Ordering::SeqCst), 1);
}
