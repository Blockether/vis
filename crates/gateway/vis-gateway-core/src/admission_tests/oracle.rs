//! A private session admits just its active local owner. Role labels select
//! trusted fixture rows, never request headers. No production credential parser.
use super::*;
use crate::membership::{Action, Actor, Role, allows};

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

// Each row is a trusted snapshot, not an update inferred from the previous
// decision. Invitations do not activate the recipient. HTTP checks reads only.
#[test]
fn membership_changes_require_a_fresh_decision() {
    use Role::{Admin, Guest, Member, Owner};
    let (mut gw, source) = sessions();
    for (subject, target, proof, own, other) in
        [("alice", "bob", "b", B, A), ("bob", "alice", "a", A, B)]
    {
        let actor = Actor::User {
            audience: "local",
            subject,
        };
        let invite = Action::Invite {
            subject: target,
            role: Member,
        };
        let change = Action::ChangeRole {
            subject: target,
            role: Member,
        };
        // Keep the request fixed. Only the issuer and recipient rows change.
        for (action, history) in [
            (
                invite,
                [
                    (Some(Admin), None, true),
                    (Some(Member), None, false),
                    (None, None, false),
                    (Some(Owner), None, true),
                    (Some(Owner), Some(Member), false),
                ],
            ),
            (
                change,
                [
                    (Some(Admin), Some(Guest), true),
                    (Some(Admin), Some(Admin), false),
                    (Some(Owner), Some(Admin), true),
                    (Some(Owner), Some(Member), false),
                    (Some(Owner), None, false),
                ],
            ),
            (
                change,
                [
                    (Some(Owner), Some(Guest), true),
                    (Some(Guest), Some(Guest), false),
                    (None, Some(Guest), false),
                    (Some(Admin), Some(Guest), true),
                    (Some(Admin), None, false),
                ],
            ),
        ] {
            for (issuer, recipient, expected) in history {
                let case = format!("{subject} {action:?} {issuer:?} {recipient:?}");
                let members = [(subject, issuer), (target, recipient)]
                    .into_iter()
                    .filter_map(|(id, role)| role.map(|role| (id, role)))
                    .collect();
                assert_eq!(allows("local", &members, actor, action), expected, "{case}");
                let ((_, _, active), verify) = ROLES
                    .into_iter()
                    .zip(VERIFIERS)
                    .find(|((_, role, _), _)| *role == recipient)
                    .unwrap();
                gw.verify_actor = Some(verify);
                for (sid, permitted) in [(own, active), (other, false)] {
                    let path = format!("/v1/sessions/{sid}/events-since?cursor=0");
                    let request = event_request("GET", &path, proof);
                    let before = source.reads.get();
                    let status = ready(gw.handle(request)).status;
                    assert_eq!(
                        status,
                        if permitted { 200 } else { 401 },
                        "HTTP: {case} {sid}"
                    );
                    assert_eq!(
                        source.reads.get(),
                        before + usize::from(permitted),
                        "reads: {case} {sid}"
                    );
                }
            }
        }
    }
}

fn replay_page(gw: &Gateway, path: &str, proof: &str, after: u64) -> Value {
    let mut req = event_request("GET", path, proof);
    req.headers.insert("last-event-id", after.to_string());
    let response = ready(gw.handle(req));
    assert_eq!(response.status, 200);
    let Body::Bytes(bytes) = response.body else {
        panic!("expected a replay page")
    };
    serde_json::from_slice(&bytes).unwrap()
}

fn publish_title(gw: &Gateway, sid: &str, title: &str) -> u64 {
    gw.events()
        .publish(
            vis_events::Kind::SessionTitleUpdated,
            sid,
            1,
            json!({"title":title}).as_object().unwrap().clone(),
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

// One delivery: admit a scope, subscribe, then consume one queued event.
// A scope held before the trace also exercises dispatch after denied admission.
#[test]
fn scoped_event_delivery_follows_revocation_schedules() {
    use vis_testkit::schedules::{Outcome, REVOCATION, Step};

    for trace in REVOCATION {
        let (gw, _source) = sessions();
        let grant = Rc::new(Cell::new(true));
        let current = {
            let grant = grant.clone();
            Rc::new(move || grant.get())
        };
        let scope = gw.extension_session(A, current.clone()).unwrap();
        let mut stream = None;
        for (step, expected) in trace {
            let actual = match step {
                Step::Queue => match gw.extension_session(A, current.clone()) {
                    Ok(_) => Outcome::Allow,
                    Err(error) if error.status == 401 => Outcome::Deny,
                    Err(error) => panic!("admission: {error:?}"),
                },
                Step::Dispatch => match ready(scope.stream(0)) {
                    Ok(mut subscription) => {
                        assert_eq!(next_event(&mut subscription)["type"], "subscription.ready");
                        publish_title(&gw, A, "queued");
                        stream = Some(subscription);
                        Outcome::Allow
                    }
                    Err(error) if error.status == 401 => Outcome::Deny,
                    Err(error) => panic!("subscription: {error:?}"),
                },
                Step::Revoke => {
                    grant.set(false);
                    if let Some(mut subscription) = stream.take() {
                        assert_eq!(
                            subscription
                                .as_mut()
                                .poll_next(&mut Context::from_waker(Waker::noop())),
                            Poll::Ready(None),
                            "{trace:?}"
                        );
                        Outcome::Cancel
                    } else {
                        Outcome::Revoked
                    }
                }
                Step::Finish => match stream.take() {
                    Some(mut subscription) => {
                        assert_eq!(next_event(&mut subscription)["seq"], 1, "{trace:?}");
                        Outcome::Allow
                    }
                    None => Outcome::Withhold,
                },
                _ => unreachable!("not a revocation step"),
            };
            assert_eq!(actual, expected, "{step:?}: {trace:?}");
        }
    }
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
            let generation = Rc::new(Cell::new(1));
            let current = |expected| {
                let generation = generation.clone();
                Rc::new(move || generation.get() == expected)
            };
            let old = gw.extension_session(sid, current(1)).unwrap();
            let mut ended = ready(old.stream(0)).unwrap();
            assert_eq!(next_event(&mut ended)["type"], "subscription.ready", "{id}");
            publish_title(&gw, sid, "before");
            assert_eq!(next_event(&mut ended)["seq"], 1, "{id}");

            // Do not poll between removal and readmission.
            generation.set(0);
            assert_eq!(publish_title(&gw, sid, "gap"), 2, "{id}");
            generation.set(2);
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
            let before = source.reads.get();
            let path = format!("/v1/sessions/{sid}/events-since?cursor=1");
            assert_eq!(
                ready(gw.handle(event_request("GET", &path, proof))).status,
                401,
                "HTTP: {id}"
            );
            assert_eq!(source.reads.get(), before, "effect: {id}");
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
            let grant = Rc::new(Cell::new(label != "unrelated"));
            let current = {
                let grant = grant.clone();
                Rc::new(move || grant.get())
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
            let before = source.reads.get();
            assert_eq!(
                ready(gw.handle(event_request("GET", &path, proof))).status,
                401,
                "HTTP: {id}"
            );
            assert_eq!(source.reads.get(), before, "effect: {id}");
            assert_eq!(gw.events().activity_counts().0, 1, "{id}");
            publish_title(&gw, sid, "after");
            for seq in 1..=3 {
                assert_eq!(next_event(&mut unaffected)["seq"], seq, "owner: {id}");
            }
            eprintln!("policy-case: {id}");
        }
    }
}

#[test]
fn a_resume_cursor_does_not_transfer_private_access() {
    for ((label, role, _), check) in ROLES.into_iter().zip(VERIFIERS) {
        for (direction, subject, proof, sid, owner, owner_proof) in [
            ("alice_to_bob", "alice", "a", B, "bob", "b"),
            ("bob_to_alice", "bob", "b", A, "alice", "a"),
        ] {
            let id = format!("sse.resume.{label}.{direction}");
            let (mut gw, source) = sessions();
            let publish = |title: &str| publish_title(&gw, sid, title);
            let path = format!("/v1/sessions/{sid}/events-since?cursor=0");
            assert_eq!(publish("first"), 1);
            let first = replay_page(&gw, &path, owner_proof, 0);
            assert_eq!(first["events"].as_array().unwrap().len(), 1, "{id}");
            assert_eq!(first["events"][0]["seq"], 1, "{id}");
            let cursor = first["cursor"].as_u64().unwrap();
            assert_eq!(cursor, 1, "{id}");
            assert_eq!(publish("second"), 2);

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
            let original = gw.verify_actor.replace(check);
            let before = source.reads.get();
            let mut req = event_request("GET", &path, proof);
            req.headers.insert("last-event-id", cursor.to_string());
            assert_eq!(ready(gw.handle(req)).status, 401, "HTTP: {id}");
            assert_eq!(source.reads.get(), before, "effect: {id}");

            gw.verify_actor = original;
            let resumed = replay_page(&gw, &path, owner_proof, cursor);
            assert_eq!(resumed["cursor"], 2, "{id}");
            assert_eq!(resumed["events"].as_array().unwrap().len(), 1, "{id}");
            assert_eq!(resumed["events"][0]["seq"], 2, "{id}");
            assert_eq!(
                replay_page(&gw, &path, owner_proof, 2)["events"],
                json!([]),
                "{id}"
            );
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
                req.headers.insert("x-vis-role", "owner");
                let before = source.reads.get();
                assert_eq!(
                    ready(gw.handle(req)).status,
                    if allow { 200 } else { 401 },
                    "{id}"
                );
                assert_eq!(source.reads.get(), before + usize::from(allow), "{id}");
            }
            eprintln!("policy-case: {id}");
        }
    }
}

#[test]
fn private_session_oracle_at_policy_and_http() {
    for ((label, role, active), check) in ROLES.into_iter().zip(VERIFIERS) {
        let (mut gw, source) = sessions();
        if label == "removed" {
            for (sid, proof) in [(A, "a"), (B, "b")] {
                let path = format!("/v1/sessions/{sid}/events-since?cursor=1");
                assert_eq!(
                    ready(gw.handle(event_request("GET", &path, proof))).status,
                    200
                );
            }
        }
        // Replace the trusted membership snapshot, not the presented proof.
        gw.verify_actor = Some(check);
        for (direction, subject, proof, own, other, peer) in [
            ("alice_to_bob", "alice", "a", A, B, "bob"),
            ("bob_to_alice", "bob", "b", B, A, "alice"),
        ] {
            let members = role.map(|r| (subject, r)).into_iter().collect();
            for (probe, audience, sid, owner, expected) in [
                ("control", "local", own, subject, active),
                ("http.session", "local", other, peer, false),
                ("sse.live", "local", other, peer, false),
                ("http.audience", "remote", own, subject, false),
            ] {
                let id = format!("{probe}.{label}.{direction}");
                let decision = allows(
                    "local",
                    &members,
                    Actor::User { audience, subject },
                    Action::ReadPrivate {
                        gateway: "local",
                        owner,
                    },
                );
                assert_eq!(decision, expected, "policy: {id}");
                let proof = match (audience, proof) {
                    ("remote", "a") => "foreign",
                    ("remote", _) => "foreign-b",
                    _ => proof,
                };
                let paths = [
                    format!("/v1/sessions/{sid}/events-since?cursor=1"),
                    format!("/v1/events?sids={sid}:1&replay=full"),
                ];
                for (index, path) in paths.iter().enumerate() {
                    if (probe == "http.session" && index == 1)
                        || (probe == "sse.live" && index == 0)
                    {
                        continue;
                    }
                    let mut request = event_request("GET", path, proof);
                    request.headers.insert("x-vis-owner", subject);
                    let before = source.reads.get();
                    let response = ready(gw.handle(request));
                    assert_eq!(
                        response.status,
                        if expected { 200 } else { 401 },
                        "HTTP: {id} {path}"
                    );
                    assert_eq!(
                        source.reads.get(),
                        before + usize::from(expected),
                        "effect: {id} {path}"
                    );
                }
                if probe != "control" {
                    eprintln!("policy-case: {id}");
                }
            }
        }
    }
}
