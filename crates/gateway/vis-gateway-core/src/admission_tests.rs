//! Exercise real dispatch with fixture identities, never a production credential format.
mod oracle;

use super::*;
use crate::{
    Header, QueryKey,
    services::{Events, Services},
    testing::{CountedIds, InlineSpawner, ManualClock, ready},
};
use serde_json::{Value, json};
use std::{
    future::{Future, poll_fn},
    sync::atomic::{AtomicUsize, Ordering},
    task::{Context, Poll, Waker},
};

#[derive(PartialEq, Eq)]
pub(super) struct Principal {
    audience: String,
    subject: &'static str,
    role: Option<crate::membership::Role>,
    client: &'static str,
    binding: &'static str,
}

pub(super) type Verifier = fn(&Request) -> Result<Principal, ApiError>;

fn verify(req: &Request) -> Result<Principal, ApiError> {
    let allowed = match req.method.as_str() {
        "GET" => {
            matches!(req.path.as_str(), "/v1/events" | "/v1/attach")
                || match_path("/v1/sessions/:sid/events-since", &req.path).is_some()
        }
        "POST" => {
            req.path == "/v1/events"
                || match_path("/v1/attach/:stream_id", &req.path).is_some()
                || match_path("/v1/sessions/:sid/run", &req.path).is_some()
        }
        _ => false,
    };
    if !allowed {
        return Err(unauthorized());
    }
    let actor = match req.headers.get(Header::Authorization) {
        Some("Bearer a") => alice("local"),
        Some("Bearer b") => bob("local"),
        Some("Bearer foreign") => alice("remote"),
        Some("Bearer foreign-b") => bob("remote"),
        Some("Bearer alternate-key") => Principal {
            binding: "key-c",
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

impl Principal {
    pub(super) fn owns(&self, sid: &str) -> bool {
        use crate::membership::{Action, Actor, allows};
        let owner = match sid {
            A => alice("local"),
            B => bob("local"),
            _ => return false,
        };
        let members = self
            .role
            .map(|role| (self.subject, role))
            .into_iter()
            .collect();
        allows(
            "local",
            &members,
            Actor::User {
                audience: &self.audience,
                subject: self.subject,
            },
            Action::ReadPrivate {
                gateway: &owner.audience,
                owner: owner.subject,
            },
        ) && self.client == owner.client
            && self.binding == owner.binding
    }

    pub(super) fn binding_fields(&self) -> (String, String, String, String) {
        (
            self.audience.clone(),
            self.subject.into(),
            self.client.into(),
            self.binding.into(),
        )
    }

    pub(super) fn stream_owner(&self) -> vis_events::AttachOwner {
        vis_events::AttachOwner::Bound {
            gateway: self.audience.clone(),
            subject: self.subject.into(),
            client: self.client.into(),
            credential_id: self.binding.into(),
        }
    }
}

fn alice(audience: &str) -> Principal {
    Principal {
        audience: audience.into(),
        subject: "alice",
        role: Some(crate::membership::Role::Admin),
        client: "phone",
        binding: "key-a",
    }
}

fn bob(audience: &str) -> Principal {
    Principal {
        audience: audience.into(),
        subject: "bob",
        role: Some(crate::membership::Role::Member),
        client: "desktop",
        binding: "key-b",
    }
}

#[derive(Debug, Default)]
struct Source {
    reads: AtomicUsize,
    pause: AtomicBool,
    context_reads: AtomicUsize,
    pause_notice: AtomicBool,
    published: AtomicUsize,
    block_scope: Lock<Option<VerifiedBlock>>,
    pause_block: AtomicBool,
}

impl Source {
    async fn read(&self, req: &Request) -> Result<Vec<u8>, ApiError> {
        poll_fn(|cx| {
            if self.pause.swap(false, Ordering::SeqCst) {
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
        let (owner, data) = match req.query_str(QueryKey::Topic).as_deref() {
            Some("one") => (alice(&actor.audience), b"data: one\n\n"),
            Some("two") => (bob(&actor.audience), b"data: two\n\n"),
            _ => return Err(unauthorized()),
        };
        if actor != &owner {
            return Err(unauthorized());
        }
        self.reads.fetch_add(1, Ordering::SeqCst);
        Ok(data.to_vec())
    }
}

impl events::Sources for Source {
    fn topic<'a>(
        &'a self,
        req: &'a Request,
    ) -> BoxFuture<'a, Result<events::ByteStream, ApiError>> {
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
    ) -> BoxFuture<'a, Result<Response, ApiError>> {
        Box::pin(async move { Ok(Response::bytes(200, "text/plain", self.read(req).await?)) })
    }
    fn job<'a>(
        &'a self,
        _: vis_events::JobKind,
        _: &'a str,
    ) -> BoxFuture<'a, Result<Option<events::JobWatch>, ApiError>> {
        unreachable!()
    }
}

impl store::Store for Source {
    fn session_get(&self, id: String) -> store::StoreFuture<'_, Option<store::SessionFacts>> {
        Box::pin(async move {
            Ok(Some(store::SessionFacts {
                session: store::SessionRecord {
                    id,
                    kind: "main".into(),
                    channel: "tui".into(),
                    runtime_id: "fixture".into(),
                    external_id: None,
                    title: None,
                    goal: None,
                    model: None,
                    version: 1,
                    created_at: 0,
                    owner_id: None,
                    project_id: None,
                    project_position: 0,
                    space_ids: Vec::new(),
                    favorite_rank: None,
                    archived_at: None,
                    origin: None,
                    imported_from: None,
                    provider: None,
                    project_name: None,
                    model_pref: None,
                    forked_from: None,
                },
                root: None,
                last_activity_ms: 0,
                answer_count: 0,
                turn_count: 0,
                is_claimed: false,
                was_failed: false,
                was_interrupted: false,
                project_epoch: 0,
                team: vis_contract::agents::TeamCounts::default(),
            }))
        })
    }
    fn session_context(
        &self,
        id: String,
    ) -> store::StoreFuture<'_, Option<vis_contract::context::SessionContext>> {
        self.context_reads.fetch_add(1, Ordering::SeqCst);
        Box::pin(async move {
            Ok(Some(store::context::snapshot(store::context::Facts {
                sid: &id,
                channel: "web",
                root: None,
                parent: None,
                scope: (1, 1),
                goal: None,
            })))
        })
    }
}

#[derive(Default)]
struct Bus {
    hub: vis_events::Hub,
    source: Arc<Source>,
}
impl Events for Bus {
    fn publish_view<'a>(
        &'a self,
        _: Option<&'a str>,
        _: u64,
        _: vis_events::Payload,
        _: bool,
    ) -> services::ApiFuture<'a, ()> {
        Box::pin(async move {
            poll_fn(|cx| {
                if self.source.pause_notice.swap(false, Ordering::SeqCst) {
                    cx.waker().wake_by_ref();
                    Poll::Pending
                } else {
                    Poll::Ready(())
                }
            })
            .await;
            self.source.published.fetch_add(1, Ordering::SeqCst);
            Ok(())
        })
    }

    fn load_session<'a>(
        &'a self,
        sid: &'a str,
    ) -> services::ApiFuture<'a, Option<services::LoadedSession>> {
        self.source.reads.fetch_add(1, Ordering::SeqCst);
        Box::pin(async move { Ok(self.hub.head(sid).map(|_| Default::default())) })
    }
    fn hub(&self) -> &vis_events::Hub {
        &self.hub
    }
    fn sources(&self) -> Option<Arc<dyn events::Sources>> {
        Some(self.source.clone())
    }
}

fn fixture() -> (Gateway, Arc<Source>) {
    fixture_with(false)
}

impl services::SessionHost for Source {
    fn supports_verified_blocks(&self) -> bool {
        true
    }

    fn run_block(
        &self,
        _: store::SessionFacts,
        _: String,
        _: String,
    ) -> services::ApiFuture<'_, (String, bool)> {
        panic!("a verified actor fell back to the single-user host");
    }

    fn run_verified_block(
        &self,
        authority: VerifiedBlock,
        facts: store::SessionFacts,
        code: String,
    ) -> services::ApiFuture<'_, (String, bool)> {
        assert_eq!(authority.session(), facts.session.id);
        assert_eq!(code, "pass");
        self.block_scope.replace(Some(authority));
        Box::pin(async {
            if self.pause_block.load(Ordering::SeqCst) {
                std::future::pending::<()>().await;
            }
            Ok(("fixture block".into(), false))
        })
    }
}

fn fixture_with(blocks: bool) -> (Gateway, Arc<Source>) {
    let bus = Arc::new(Bus::default());
    let source = bus.source.clone();
    let mut gateway = Gateway::with_services(
        Config::default(),
        Ports {
            clock: Arc::new(ManualClock::default()),
            random: Arc::new(CountedIds::default()),
            spawner: Arc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            events: bus,
            store: source.clone(),
            sessions: if blocks {
                source.clone()
            } else {
                Services::default().sessions
            },
            ..Services::default()
        },
    );
    gateway.verify_actor = Some(verify);
    (gateway, source)
}

fn event_request(method: &str, path: &str, proof: &str) -> Request {
    let mut req = Request::new(method, path);
    req.headers
        .insert(Header::Protocol, contract_data::PROTOCOL.to_string());
    if !proof.is_empty() {
        req.headers
            .insert(Header::Authorization, format!("Bearer {proof}"));
    }
    req.headers.insert_named("x-vis-role", "admin");
    req.headers.insert_named("x-vis-owner", "bob");
    req
}

fn request(method: &str, topic: &str, proof: &str) -> Request {
    let mut req = event_request(method, &format!("/v1/events?topic={topic}"), proof);
    req.headers.insert(Header::ClientId, "desktop");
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
                assert_eq!(response.headers.get(Header::LeaseUnknown), None);
            }
        }
    }
    assert_eq!(source.reads.load(Ordering::SeqCst), 0);
    for method in ["POST", "GET"] {
        for (proof, target) in [("a", "one"), ("b", "two")] {
            for native in [false, true] {
                let req = request(method, target, proof);
                let response = ready(gateway.handle(if native { req.owned_stdio() } else { req }));
                assert_eq!(response.status, 200);
                assert_eq!(response.headers.get(Header::LeaseUnknown), None);
            }
        }
    }
    assert_eq!(source.reads.load(Ordering::SeqCst), 8);
}

#[test]
fn a_pending_stream_keeps_its_actor_across_a_native_call() {
    let (gateway, source) = fixture();
    source.pause.store(true, Ordering::SeqCst);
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
    assert_eq!(source.reads.load(Ordering::SeqCst), 2);
}

const A: &str = "00000000-0000-0000-0000-000000000001";
const B: &str = "00000000-0000-0000-0000-000000000002";

fn sessions() -> (Gateway, Arc<Source>) {
    let (gw, source) = fixture();
    for sid in [A, B] {
        gw.events().ensure_session(sid);
    }
    (gw, source)
}

#[test]
fn replay_checks_the_session_before_loading_or_subscribing() {
    let (gw, source) = sessions();
    for (sid, owner, other) in [(A, "a", "b"), (B, "b", "a")] {
        for path in [
            format!("/v1/events?sids={sid}:1&replay=full"),
            format!("/v1/sessions/{sid}/events-since?cursor=1"),
            format!("/v1/sessions/{sid}/events-since?tasks=true&cursor=1"),
        ] {
            let before = source.reads.load(Ordering::SeqCst);
            for proof in [
                other,
                "other-client",
                "alternate-key",
                "stale",
                "foreign",
                "",
            ] {
                let mut req = event_request("GET", &path, proof);
                req.headers.insert(Header::LastEventId, "1");
                assert_eq!(ready(gw.handle(req)).status, 401);
            }
            assert_eq!(source.reads.load(Ordering::SeqCst), before);
            assert_eq!(
                ready(gw.handle(event_request("GET", &path, owner))).status,
                200
            );
            assert_eq!(source.reads.load(Ordering::SeqCst), before + 1);
        }
    }
}

#[test]
fn extension_reader_is_limited_to_one_live_session() {
    let (gw, source) = sessions();
    let live = Arc::new(AtomicBool::new(true));
    let scope = gw
        .extension_session(A, {
            let live = live.clone();
            Arc::new(move || live.load(Ordering::SeqCst))
        })
        .unwrap();
    for path in [
        format!("/v1/sessions/{B}/context"),
        format!("/v1/sessions/{A}/events-since"),
        format!("/v1/sessions/{A}/prompt?runtime=other"),
    ] {
        assert_eq!(ready(scope.read(&path)).unwrap_err().status, 401);
    }
    let own = format!("/v1/sessions/{A}/context");
    assert_eq!(source.context_reads.load(Ordering::SeqCst), 0);
    let Body::Bytes(bytes) = ready(scope.read(&own)).unwrap().body else {
        panic!("expected context")
    };
    assert_eq!(
        serde_json::from_slice::<Value>(&bytes).unwrap()["session_id"],
        A
    );
    assert_eq!(source.context_reads.load(Ordering::SeqCst), 1);
    let mut stream = ready(scope.stream(0)).unwrap();
    assert_eq!(source.reads.load(Ordering::SeqCst), 1);
    assert_eq!(gw.events().activity_counts().0, 1);
    live.store(false, Ordering::SeqCst);
    assert_eq!(ready(scope.read(&own)).unwrap_err().status, 401);
    assert_eq!(source.context_reads.load(Ordering::SeqCst), 1);
    assert!(matches!(ready(scope.stream(0)), Err(error) if error.status == 401));
    assert_eq!(source.reads.load(Ordering::SeqCst), 1);
    assert_eq!(
        stream
            .as_mut()
            .poll_next(&mut Context::from_waker(Waker::noop())),
        Poll::Ready(None)
    );
    assert_eq!(gw.events().activity_counts().0, 0);
}

#[test]
fn revocation_stops_a_suspended_extension_stream_open() {
    let (gw, source) = sessions();
    let live = Arc::new(AtomicBool::new(true));
    let scope = gw
        .extension_session(A, {
            let live = live.clone();
            Arc::new(move || live.load(Ordering::SeqCst))
        })
        .unwrap();
    use vis_contract::{
        event::{NoticeLevel, Notification},
        sessions::Reach,
    };
    let notice = Notification::new("Ready".into(), NoticeLevel::Info, Reach::Session);
    assert!(gw.events().hold_notice(A, notice).is_none());
    source.pause_notice.store(true, Ordering::SeqCst);
    let mut open = std::pin::pin!(scope.stream(0));
    let mut cx = Context::from_waker(Waker::noop());
    assert!(open.as_mut().poll(&mut cx).is_pending());
    assert_eq!(source.published.load(Ordering::SeqCst), 0);
    live.store(false, Ordering::SeqCst);
    assert!(matches!(open.as_mut().poll(&mut cx), Poll::Ready(Err(error)) if error.status == 401));
    assert_eq!(source.published.load(Ordering::SeqCst), 0);
    assert_eq!(gw.events().activity_counts().0, 0);
    let next = gw.extension_session(A, Arc::new(|| true)).unwrap();
    let _stream = ready(next.stream(0)).unwrap();
    assert_eq!(source.published.load(Ordering::SeqCst), 1);
}

#[test]
fn an_unsupported_host_refuses_a_verified_block_before_reading_it() {
    let (gw, _) = fixture();
    let req = event_request("POST", &format!("/v1/sessions/{A}/run"), "a").with_body_reader(
        Box::pin(async { panic!("unsupported block body was read") }),
    );
    assert_eq!(ready(gw.handle(req)).status, 403);
}

#[test]
fn a_foreign_actor_cannot_start_a_direct_block() {
    let (gw, _) = sessions();
    let mut req = event_request("POST", &format!("/v1/sessions/{A}/run"), "b");
    req.headers.insert_named("x-vis-owner", "alice");
    req.headers.insert_named("x-vis-caller-session", A);
    let req = req.with_body_reader(Box::pin(async { panic!("foreign block body was read") }));
    assert_eq!(ready(gw.handle(req)).status, 401);
}

#[test]
fn a_direct_block_carries_only_the_admitted_actor() {
    let (gw, source) = fixture_with(true);
    let mut previous = None;
    for (proof, sid, subject, client, key) in [
        ("a", A, "alice", "phone", "key-a"),
        ("b", B, "bob", "desktop", "key-b"),
    ] {
        let res = ready(gw.handle(block_request(sid, proof)));
        assert_eq!(res.status, 200);
        let authority = source.block_scope.take().unwrap();
        assert_eq!(
            (
                authority.gateway(),
                authority.subject(),
                authority.client(),
                authority.credential_id(),
                authority.session()
            ),
            ("local", subject, client, key, sid)
        );
        assert!(!authority.activation().is_empty());
        assert_ne!(previous.as_deref(), Some(authority.activation()));
        assert_eq!(
            authority
                .check_scope(&gw, sid, authority.activation())
                .unwrap_err()
                .status,
            403
        );
        previous = Some(authority.activation().to_owned());
    }
    let (gw, _) = fixture();
    assert_eq!(ready(gw.handle(block_request(A, "a"))).status, 403);
}

#[test]
fn a_direct_block_authority_ends_when_its_request_is_dropped() {
    let (gw, source) = fixture_with(true);
    let (other, _) = fixture_with(true);
    assert_eq!(gw.instance_id(), other.instance_id());
    source.pause_block.store(true, Ordering::SeqCst);
    let authority = {
        let mut pending = std::pin::pin!(gw.handle(block_request(A, "a")));
        assert!(
            pending
                .as_mut()
                .poll(&mut Context::from_waker(Waker::noop()))
                .is_pending()
        );
        let authority = source.block_scope.take().unwrap();
        let activation = authority.activation();
        assert!(authority.check_scope(&gw, A, activation).is_ok());
        for (target, sid, block) in [
            (&other, A, activation),
            (&gw, B, activation),
            (&gw, A, "other"),
        ] {
            assert_eq!(
                authority
                    .check_scope(target, sid, block)
                    .unwrap_err()
                    .status,
                403
            );
        }
        authority
    };
    assert_eq!(
        authority
            .check_scope(&gw, A, authority.activation())
            .unwrap_err()
            .status,
        403
    );
}

fn block_request(sid: &str, proof: &str) -> Request {
    let mut req = event_request("POST", &format!("/v1/sessions/{sid}/run"), proof);
    req.headers.insert(Header::ClientId, "forged");
    req.with_body(br#"{"code":"pass"}"#.to_vec())
}

fn open_stream(gw: &Gateway) -> (events::ByteStream, String) {
    let mut req = event_request("GET", "/v1/attach", "a");
    req.headers.insert(Header::ClientId, "desktop");
    let response = ready(gw.handle(req));
    let Body::Stream(mut stream) = response.body else {
        panic!("expected stream")
    };
    let Poll::Ready(Some(bytes)) = stream
        .as_mut()
        .poll_next(&mut Context::from_waker(Waker::noop()))
    else {
        panic!("expected ready")
    };
    let mut frames = vis_codec::sse::Decoder::default().push(&bytes).unwrap();
    let vis_codec::sse::Item::Event(frame) = frames.pop().unwrap() else {
        panic!("expected event")
    };
    let data: Value = serde_json::from_str(&frame.data).unwrap();
    (
        stream,
        format!("/v1/attach/{}", data["stream_id"].as_str().unwrap()),
    )
}

#[test]
fn a_stream_id_is_not_authority_to_control_it() {
    let (gw, source) = sessions();
    let (_stream, path) = open_stream(&gw);
    for proof in ["b", "alternate-key", "other-client"] {
        let mut req = event_request("POST", &path, proof)
            .with_body_reader(Box::pin(async { panic!("read foreign control body") }));
        req.headers.insert(Header::ClientId, "phone");
        assert_eq!(ready(gw.handle(req)).status, 404);
    }
    let id = path.strip_prefix("/v1/attach/").unwrap();
    let lease = vis_events::AttachOwner::Lease("phone".into());
    assert!(gw.events().attach_handle(id, Some(&lease)).is_none());
    assert!(gw.events().attach_handle(id, None).is_none());
    assert_eq!(source.reads.load(Ordering::SeqCst), 0);
}

#[test]
fn check_every_session_before_applying_control() {
    let (gw, source) = sessions();
    let (_stream, path) = open_stream(&gw);
    let send = |body: Value| {
        ready(gw.handle(event_request("POST", &path, "a").with_body(body.to_string().into_bytes())))
            .status
    };
    let own = json!({"session_id":A,"attach_id":1});
    let other = json!({"session_id":B,"attach_id":2,"after":0,"epoch":"copied"});
    assert_eq!(send(json!({"attach":[own,other]})), 401);
    assert_eq!(send(json!({"attach":[own],"detach":[B]})), 401);
    assert_eq!(source.reads.load(Ordering::SeqCst), 0);
    assert_eq!(send(json!({"attach":[own]})), 200);
    assert_eq!(source.reads.load(Ordering::SeqCst), 1);
    assert_eq!(send(json!({"detach":[A]})), 200);
    assert_eq!(
        ready(gw.handle(event_request("GET", "/v1/attach?fleet=true", "a"))).status,
        401
    );
}
