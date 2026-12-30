use super::*;
use serde_json::Value;
use std::{
    sync::{
        Arc,
        atomic::{AtomicUsize, Ordering},
        mpsc,
    },
    task::{Context, Poll, Waker},
};
use vis_contract::runtime::{RunningProcess, RunningProcesses};
use vis_gateway_core::{
    Body, Config, Gateway, Header, Ports, Request, Response,
    ports::Readiness,
    services::{ApiFuture, Services, ShellHost},
    testing::{CountedIds, InlineSpawner, ManualClock},
};

struct Host {
    cache: Cache,
    scans: Arc<AtomicUsize>,
    release: Lock<Option<mpsc::Receiver<()>>>,
}

impl ShellHost for Host {
    fn processes(&self) -> ApiFuture<'_, ResourceReport> {
        let scans = self.scans.clone();
        let release = self.release.take();
        Box::pin(async move {
            Ok(self
                .cache
                .read(move || {
                    scans.fetch_add(1, Ordering::SeqCst);
                    if let Some(release) = release {
                        release.recv_timeout(Duration::from_secs(5)).unwrap();
                    }
                    let rows = (0..256).map(|id| RunningProcess {
                        session_id: format!("s{}", id / 4).as_str().into(),
                        id: format!("p{id}"),
                        label: "test".into(),
                        pid: id + 10,
                        is_tty: false,
                        cpu_percent: Some(0.5),
                        rss_bytes: Some(1024),
                    });
                    ResourceReport::new(&RunningProcesses {
                        processes: rows.collect(),
                        host_memory_bytes: Some(1024),
                        host_used_bytes: Some(512),
                        host_cpu_count: Some(8),
                        host_cpu_percent: Some(120.5),
                        ..RunningProcesses::default()
                    })
                })
                .await)
        })
    }
}

fn fixture() -> (Gateway, Arc<Host>, mpsc::Sender<()>) {
    let (release, wait) = mpsc::channel();
    let host = Arc::new(Host {
        cache: Cache::default(),
        scans: Arc::default(),
        release: Lock::new(Some(wait)),
    });
    let gateway = Gateway::with_services(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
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
        .insert(Header::Protocol, crate::client::PROTOCOL.to_string());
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
            req.headers.insert(Header::AcceptEncoding, "gzip");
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
    // A slow machine can need more time for the answers than the sample lives, so ask nothing new.
    let mut latest = Value::Null;
    for (i, read) in requests {
        let response = read.await;
        if i % 2 == 0 {
            assert_eq!(response.status, 200);
            assert_eq!(response.headers.get(Header::ContentEncoding), Some("gzip"));
        } else {
            assert!(response.headers.get(Header::ContentEncoding).is_none());
            latest = body(response);
        }
    }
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
    let mut flight = host.cache.0.lock().clone().unwrap();
    host.cache.0.lock().as_mut().unwrap().deadline = Instant::now();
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
