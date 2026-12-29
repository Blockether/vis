use serde_json::{Value, json};
use std::sync::{
    Arc,
    atomic::{AtomicBool, Ordering},
};
use vis_contract::runtime::RuntimeDescriptor;
use vis_gateway_core::{
    Body, Config, Gateway, Header, Ports, Request,
    ports::Readiness,
    services::{ApiFuture, Services, SessionHost},
    testing::{CountedIds, InlineSpawner, ManualClock, ready},
};

struct Host(AtomicBool);

impl SessionHost for Host {
    fn runtimes(&self) -> ApiFuture<'_, Vec<RuntimeDescriptor>> {
        Box::pin(async {
            Ok(vec![
                serde_json::from_value(json!({
                    "id": "example", "display_name": "Example", "language": "example",
                    "version": "1.0.0", "guest_protocol": 1, "tool_name": "eval",
                    "persistence": "persistent", "available": self.0.load(Ordering::SeqCst)
                }))
                .unwrap(),
            ])
        })
    }
}

#[test]
fn runtime_cache_revalidates_current_availability_after_auth() {
    let host = Arc::new(Host(AtomicBool::new(true)));
    let gateway = Gateway::with_services(
        Config {
            token: "secret".into(),
            force_token: true,
            ..Config::default()
        },
        Ports {
            clock: Arc::new(ManualClock::new(1000)),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            sessions: host.clone(),
            ..Services::default()
        },
    );
    let get = |token: Option<&str>, tag: Option<&str>| {
        let mut request = Request::new("GET", "/v1/runtimes");
        request.headers.insert(Header::Protocol, "26");
        if let Some(token) = token {
            request
                .headers
                .insert(Header::Authorization, token.to_owned());
        }
        if let Some(tag) = tag {
            request.headers.insert(Header::IfNoneMatch, tag.to_owned());
        }
        ready(gateway.handle(request))
    };
    let auth = Some("Bearer secret");
    let first = get(auth, None);
    assert_eq!(first.status, 200);
    let tag = first
        .headers
        .get(Header::Etag)
        .expect("runtime list validator");
    let cached = get(auth, Some(tag));
    assert_eq!(cached.status, 304);
    assert!(matches!(cached.body, Body::Empty));
    for response in [&first, &cached] {
        assert_eq!(response.headers.get(Header::Etag), Some(tag));
        assert_eq!(
            response.headers.get(Header::CacheControl),
            Some("private, max-age=1, must-revalidate")
        );
        let vary = response.headers.get(Header::Vary).unwrap();
        for name in [
            "Authorization",
            "X-Vis-Gateway-Secret",
            "X-Vis-Protocol",
            "X-Vis-Client-Id",
        ] {
            assert!(vary.split(',').any(|v| v.trim().eq_ignore_ascii_case(name)));
        }
    }
    let denied = get(None, Some(tag));
    assert_eq!(denied.status, 401);
    assert_eq!(denied.headers.get(Header::Etag), None);

    host.0.store(false, Ordering::SeqCst);
    let changed = get(auth, Some(tag));
    assert_eq!(changed.status, 200);
    assert_ne!(changed.headers.get(Header::Etag).unwrap(), tag);
    let Body::Bytes(bytes) = changed.body else {
        panic!("expected a fresh runtime list")
    };
    let body: Value = serde_json::from_slice(&bytes).unwrap();
    assert_eq!(body["runtimes"][0]["available"], false);
}
