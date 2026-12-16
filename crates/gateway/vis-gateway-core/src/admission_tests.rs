//! Exercise real dispatch with fixture identities, never a production credential format.
use super::*;
use crate::{
    services::{Events, Services},
    testing::{CountedIds, InlineSpawner, ManualClock, ready},
};
use std::{
    future::{Future, poll_fn},
    task::{Context, Poll, Waker},
};

#[derive(PartialEq, Eq)]
pub(super) struct Principal {
    audience: String,
    subject: &'static str,
    client: &'static str,
    binding: &'static str,
}

pub(super) type Verifier = fn(&Request) -> Result<Principal, ApiError>;

fn verify(req: &Request) -> Result<Principal, ApiError> {
    if req.path != "/v1/events" || !matches!(req.method.as_str(), "GET" | "POST") {
        return Err(unauthorized());
    }
    let actor = match req.headers.get("authorization") {
        Some("Bearer a") => alice("local"),
        Some("Bearer b") => bob("local"),
        Some("Bearer foreign") => alice("remote"),
        Some("Bearer stale") => Principal {
            binding: "retired",
            ..alice("local")
        },
        Some("Bearer other-client") => Principal {
            client: "tablet",
            ..alice("local")
        },
        _ => return Err(unauthorized()),
    };
    if actor.audience != "local" {
        return Err(unauthorized());
    }
    Ok(actor)
}

fn alice(audience: &str) -> Principal {
    Principal {
        audience: audience.into(),
        subject: "alice",
        client: "phone",
        binding: "key-a",
    }
}

fn bob(audience: &str) -> Principal {
    Principal {
        audience: audience.into(),
        subject: "bob",
        client: "desktop",
        binding: "key-b",
    }
}

#[derive(Debug, Default)]
struct Source {
    reads: Cell<usize>,
    pause: Cell<bool>,
}

impl Source {
    async fn read(&self, req: &Request) -> Result<Vec<u8>, ApiError> {
        poll_fn(|cx| {
            if self.pause.replace(false) {
                cx.waker().wake_by_ref();
                Poll::Pending
            } else {
                Poll::Ready(())
            }
        })
        .await;
        let Some(Admission::Actor(actor)) = &req.admission else {
            return Err(unauthorized());
        };
        let (owner, data) = match req.query_str("topic").as_deref() {
            Some("one") => (alice(&actor.audience), b"data: one\n\n"),
            Some("two") => (bob(&actor.audience), b"data: two\n\n"),
            _ => return Err(unauthorized()),
        };
        if actor != &owner {
            return Err(unauthorized());
        }
        self.reads.set(self.reads.get() + 1);
        Ok(data.to_vec())
    }
}

impl events::Sources for Source {
    fn topic<'a>(
        &'a self,
        req: &'a Request,
    ) -> LocalBoxFuture<'a, Result<events::ByteStream, ApiError>> {
        Box::pin(async move {
            let mut chunk = Some(self.read(req).await?);
            let Body::Stream(stream) = Body::from_poll(move |_| Poll::Ready(chunk.take())) else {
                unreachable!()
            };
            Ok(stream)
        })
    }
    fn sdk<'a>(
        &'a self,
        req: &'a Request,
        _: Params<'a>,
    ) -> LocalBoxFuture<'a, Result<Response, ApiError>> {
        Box::pin(async move { Ok(Response::bytes(200, "text/plain", self.read(req).await?)) })
    }
    fn job<'a>(
        &'a self,
        _: vis_events::JobKind,
        _: &'a str,
    ) -> LocalBoxFuture<'a, Result<Option<events::JobWatch>, ApiError>> {
        unreachable!()
    }
}

#[derive(Default)]
struct Bus {
    hub: vis_events::Hub,
    source: Rc<Source>,
}
impl Events for Bus {
    fn hub(&self) -> &vis_events::Hub {
        &self.hub
    }
    fn sources(&self) -> Option<Rc<dyn events::Sources>> {
        Some(self.source.clone())
    }
}

fn fixture() -> (Gateway, Rc<Source>) {
    let bus = Rc::new(Bus::default());
    let source = bus.source.clone();
    let mut gateway = Gateway::with_services(
        Config::default(),
        Ports {
            clock: Rc::new(ManualClock::default()),
            random: Rc::new(CountedIds::default()),
            spawner: Rc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            events: bus,
            ..Services::default()
        },
    );
    gateway.verify_actor = Some(verify);
    (gateway, source)
}

fn request(method: &str, topic: &str, proof: &str) -> Request {
    let mut req = Request::new(method, &format!("/v1/events?topic={topic}"));
    req.headers
        .insert("x-vis-protocol", contract_data::PROTOCOL.to_string());
    if !proof.is_empty() {
        req.headers
            .insert("authorization", format!("Bearer {proof}"));
    }
    req.headers.insert("x-vis-role", "admin");
    req.headers.insert("x-vis-owner", "bob");
    req.headers.insert("x-vis-client-id", "desktop");
    req
}

#[test]
fn a_target_or_host_transport_cannot_replace_the_actor() {
    let (gateway, source) = fixture();
    for method in ["POST", "GET"] {
        for (proof, target) in [
            ("a", "two"),
            ("b", "one"),
            ("foreign", "one"),
            ("stale", "one"),
            ("other-client", "one"),
            ("unknown", "one"),
            ("", "one"),
        ] {
            for native in [false, true] {
                let req = request(method, target, proof);
                let response = ready(gateway.handle(if native { req.owned_stdio() } else { req }));
                assert_eq!(response.status, 401);
                assert_eq!(response.headers.get("x-vis-client-lease-unknown"), None);
            }
        }
    }
    assert_eq!(source.reads.get(), 0);
    for method in ["POST", "GET"] {
        for (proof, target) in [("a", "one"), ("b", "two")] {
            for native in [false, true] {
                let req = request(method, target, proof);
                let response = ready(gateway.handle(if native { req.owned_stdio() } else { req }));
                assert_eq!(response.status, 200);
                assert_eq!(response.headers.get("x-vis-client-lease-unknown"), None);
            }
        }
    }
    assert_eq!(source.reads.get(), 8);
}

#[test]
fn a_pending_stream_keeps_its_actor_across_a_native_call() {
    let (gateway, source) = fixture();
    source.pause.set(true);
    let mut first = std::pin::pin!(gateway.handle(request("GET", "one", "a")));
    let mut cx = Context::from_waker(Waker::noop());
    assert!(first.as_mut().poll(&mut cx).is_pending());
    let second = ready(gateway.handle(request("POST", "two", "b").owned_stdio()));
    assert!(matches!(second.body, Body::Bytes(ref data) if data == b"data: two\n\n"));
    let Body::Stream(mut stream) = ready(first).body else {
        panic!("expected a stream")
    };
    assert_eq!(
        stream.as_mut().poll_next(&mut cx),
        Poll::Ready(Some(b": ready\n\n".to_vec()))
    );
    assert_eq!(
        stream.as_mut().poll_next(&mut cx),
        Poll::Ready(Some(b"data: one\n\n".to_vec()))
    );
    assert_eq!(source.reads.get(), 2);
}
