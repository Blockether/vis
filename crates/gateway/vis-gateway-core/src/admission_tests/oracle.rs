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

#[test]
fn private_session_oracle_at_policy_and_http() {
    let verifiers: [Verifier; 6] = [
        verifier::<0>,
        verifier::<1>,
        verifier::<2>,
        verifier::<3>,
        verifier::<4>,
        verifier::<5>,
    ];
    for ((label, role, active), check) in ROLES.into_iter().zip(verifiers) {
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
