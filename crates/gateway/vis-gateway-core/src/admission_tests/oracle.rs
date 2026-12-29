//! A private session admits just its active local owner. Role labels select
//! trusted fixture rows, never request headers. No production credential parser.
use super::*;
use crate::membership::{Action, Actor, Role, allows};
use std::sync::atomic::{AtomicUsize, Ordering};

// Expected subjects are fixture data, not derived from the membership map.
const ROLES: [(&str, Option<Role>, bool); 6] = [
    ("owner", Some(Role::Owner), true),
    ("admin", Some(Role::Admin), true),
    ("member", Some(Role::Member), true),
    ("guest", Some(Role::Guest), true),
    ("removed", None, false),
    ("unrelated", None, false),
];

fn verifier<const I: usize>(req: &Request) -> Result<Principal, ApiError> {
    let mut principal = verify(req)?;
    principal.role = ROLES[I].1;
    Ok(principal)
}

const VERIFIERS: [Verifier; 6] = [
    verifier::<0>,
    verifier::<1>,
    verifier::<2>,
    verifier::<3>,
    verifier::<4>,
    verifier::<5>,
];

fn publish_title(gw: &Gateway, sid: &str, title: &str) -> u64 {
    gw.events()
        .publish(
            sid,
            1,
            vis_events::Payload::SessionTitleUpdated(vis_contract::event::TitleUpdated::new(
                title.into(),
            )),
            true,
        )
        .unwrap()
        .seq()
}

fn next_event(stream: &mut events::ByteStream) -> Value {
    let Poll::Ready(Some(bytes)) = stream
        .as_mut()
        .poll_next(&mut Context::from_waker(Waker::noop()))
    else {
        panic!("expected a queued event")
    };
    let frames = vis_codec::sse::Decoder::default().push(&bytes).unwrap();
    let [vis_codec::sse::Item::Event(frame)] = frames.as_slice() else {
        panic!("expected one event")
    };
    serde_json::from_str(&frame.data).unwrap()
}

// The fixture supplies the grant generation and the new replay floor. This
// checks stream lifetime, not issuance or server selection of that floor.
#[test]
fn readmission_starts_a_new_subscription_after_the_gap() {
    for ((label, role, _), check) in ROLES.into_iter().zip(VERIFIERS) {
        for (direction, subject, proof, sid, owner) in [
            ("alice_to_bob", "alice", "a", B, "bob"),
            ("bob_to_alice", "bob", "b", A, "alice"),
        ] {
            let id = format!("sse.readmit.{label}.{direction}");
            let (mut gw, source) = sessions();
            gw.verify_actor = Some(check);
            let generation = Arc::new(AtomicUsize::new(1));
            let current = |expected| {
                let generation = generation.clone();
                Arc::new(move || generation.load(Ordering::SeqCst) == expected)
            };
            let old = gw.extension_session(sid, current(1)).unwrap();
            let mut ended = ready(old.stream(0)).unwrap();
            assert_eq!(next_event(&mut ended)["type"], "subscription.ready", "{id}");
            publish_title(&gw, sid, "before");
            assert_eq!(next_event(&mut ended)["seq"], 1, "{id}");

            // Do not poll between removal and readmission.
            generation.store(0, Ordering::SeqCst);
            assert_eq!(publish_title(&gw, sid, "gap"), 2, "{id}");
            generation.store(2, Ordering::SeqCst);
            let fresh = gw.extension_session(sid, current(2)).unwrap();
            let mut live = ready(fresh.stream(2)).unwrap();
            assert_eq!(next_event(&mut live)["type"], "subscription.ready", "{id}");
            publish_title(&gw, sid, "after");
            assert_eq!(next_event(&mut live)["seq"], 3, "{id}");
            assert_eq!(
                ended
                    .as_mut()
                    .poll_next(&mut Context::from_waker(Waker::noop())),
                Poll::Ready(None),
                "{id}"
            );

            // The new scoped subscription confers no private HTTP read.
            let members = role.map(|r| (subject, r)).into_iter().collect();
            assert!(
                !allows(
                    "local",
                    &members,
                    Actor::User {
                        audience: "local",
                        subject
                    },
                    Action::ReadPrivate {
                        gateway: "local",
                        owner
                    }
                ),
                "policy: {id}"
            );
            let before = source.reads.load(Ordering::SeqCst);
            let path = format!("/v1/sessions/{sid}/events-since?cursor=1");
            assert_eq!(
                ready(gw.handle(event_request("GET", &path, proof))).status,
                401,
                "HTTP: {id}"
            );
            assert_eq!(source.reads.load(Ordering::SeqCst), before, "effect: {id}");
            eprintln!("policy-case: {id}");
        }
    }
}

// A scoped extension can lose its grant while a separate owner HTTP stream
// stays open. The HTTP denial below checks a new request, not a live lease.
#[test]
fn revocation_discards_queued_events_only_for_the_scoped_reader() {
    for ((label, role, _), check) in ROLES.into_iter().zip(VERIFIERS) {
        for (direction, subject, proof, sid, owner, owner_proof) in [
            ("alice_to_bob", "alice", "a", B, "bob", "b"),
            ("bob_to_alice", "bob", "b", A, "alice", "a"),
        ] {
            let id = format!("sse.cutoff.{label}.{direction}");
            let (mut gw, source) = sessions();
            let path = format!("/v1/events?sids={sid}:0&replay=full");
            let response = ready(gw.handle(event_request("GET", &path, owner_proof)));
            assert_eq!(response.status, 200, "{id}");
            let Body::Stream(mut unaffected) = response.body else {
                panic!("expected owner stream")
            };
            assert_eq!(
                next_event(&mut unaffected)["type"],
                "subscription.ready",
                "{id}"
            );
            gw.verify_actor = Some(check);
            let grant = Arc::new(Lock::new(label != "unrelated"));
            let current = {
                let grant = grant.clone();
                Arc::new(move || grant.get())
            };
            let scope = gw.extension_session(sid, current);
            if label == "unrelated" {
                assert!(matches!(scope, Err(error) if error.status == 401), "{id}");
                publish_title(&gw, sid, "first");
                publish_title(&gw, sid, "queued");
            } else {
                let scope = scope.unwrap();
                let mut stream = ready(scope.stream(0)).unwrap();
                assert_eq!(
                    next_event(&mut stream)["type"],
                    "subscription.ready",
                    "{id}"
                );
                publish_title(&gw, sid, "first");
                assert_eq!(next_event(&mut stream)["seq"], 1, "{id}");
                publish_title(&gw, sid, "queued");
                grant.set(false);
                assert_eq!(
                    stream
                        .as_mut()
                        .poll_next(&mut Context::from_waker(Waker::noop())),
                    Poll::Ready(None),
                    "buffer: {id}"
                );
                assert!(
                    matches!(ready(scope.stream(1)), Err(error) if error.status == 401),
                    "{id}"
                );
                // Replacing a grant cannot resurrect a closed subscription.
                grant.set(true);
                assert_eq!(
                    stream
                        .as_mut()
                        .poll_next(&mut Context::from_waker(Waker::noop())),
                    Poll::Ready(None),
                    "closed: {id}"
                );
                grant.set(false);
            }
            let members = role.map(|r| (subject, r)).into_iter().collect();
            assert!(
                !allows(
                    "local",
                    &members,
                    Actor::User {
                        audience: "local",
                        subject
                    },
                    Action::ReadPrivate {
                        gateway: "local",
                        owner
                    }
                ),
                "policy: {id}"
            );
            let before = source.reads.load(Ordering::SeqCst);
            assert_eq!(
                ready(gw.handle(event_request("GET", &path, proof))).status,
                401,
                "HTTP: {id}"
            );
            assert_eq!(source.reads.load(Ordering::SeqCst), before, "effect: {id}");
            assert_eq!(gw.events().activity_counts().0, 1, "{id}");
            publish_title(&gw, sid, "after");
            for seq in 1..=3 {
                assert_eq!(next_event(&mut unaffected)["seq"], seq, "owner: {id}");
            }
            eprintln!("policy-case: {id}");
        }
    }
}

// Role claims cannot substitute for a trusted actor. This exercises private
// reads, not the separate bootstrap and invitation redemption protocols.
#[test]
fn claimed_role_never_transfers_a_private_session() {
    for ((label, role, active), check) in ROLES.into_iter().zip(VERIFIERS) {
        let (mut gw, source) = sessions();
        gw.verify_actor = Some(check);
        for (dir, user, proof, own, peer) in [
            ("alice_to_bob", "alice", "a", A, B),
            ("bob_to_alice", "bob", "b", B, A),
        ] {
            let id = format!("http.role.{label}.{dir}");
            let members = role.map(|r| (user, r)).into_iter().collect();
            let invite = Action::Invite {
                subject: "new",
                role: Role::Member,
            };
            let can_invite = matches!(label, "owner" | "admin");
            for (who, expected) in [
                (
                    Actor::User {
                        audience: "local",
                        subject: user,
                    },
                    can_invite,
                ),
                (Actor::MachineOperator, false),
                (Actor::Unidentified, false),
            ] {
                assert_eq!(allows("local", &members, who, invite), expected, "{id}");
            }
            for (sid, credential, allow) in [
                (own, proof, active),
                (peer, proof, false),
                (own, "legacy", false),
            ] {
                let mut req = event_request(
                    "GET",
                    &format!("/v1/sessions/{sid}/events-since?cursor=1"),
                    credential,
                );
                req.headers.insert_named("x-vis-role", "owner");
                let before = source.reads.load(Ordering::SeqCst);
                assert_eq!(
                    ready(gw.handle(req)).status,
                    if allow { 200 } else { 401 },
                    "{id}"
                );
                assert_eq!(
                    source.reads.load(Ordering::SeqCst),
                    before + usize::from(allow),
                    "{id}"
                );
            }
            eprintln!("policy-case: {id}");
        }
    }
}
