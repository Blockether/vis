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

fn replay_page(gw: &Gateway, path: &str, proof: &str, after: u64) -> Value {
    let mut req = event_request("GET", path, proof);
    req.headers.insert("last-event-id", &after.to_string());
    let response = ready(gw.handle(req));
    assert_eq!(response.status, 200);
    let Body::Bytes(bytes) = response.body else {
        panic!("expected a replay page")
    };
    serde_json::from_slice(&bytes).unwrap()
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
            let publish = |title: &str| {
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
            };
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
            req.headers.insert("last-event-id", &cursor.to_string());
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
            }
        }
    }
}
