//! Trusted rows for private backend tests, not credential or membership issuance.
//! Downstream services receive presence and generation, not a role override.
use vis_gateway_core::membership::Role;

#[derive(Clone, Copy)]
pub(crate) struct Case {
    pub label: &'static str,
    pub direction: &'static str,
    pub caller: &'static str,
    pub peer: &'static str,
    pub role: Option<Role>,
    pub active: bool,
}

pub(crate) fn cases() -> impl Iterator<Item = Case> {
    use Role::{Admin, Guest, Member, Owner};
    [
        ("owner", Some(Owner), true),
        ("admin", Some(Admin), true),
        ("member", Some(Member), true),
        ("guest", Some(Guest), true),
        ("removed", None, false),
        ("unrelated", None, false),
    ]
    .into_iter()
    .flat_map(|(label, role, active)| {
        [
            ("alice_to_bob", "alice", "bob"),
            ("bob_to_alice", "bob", "alice"),
        ]
        .into_iter()
        .map(move |(direction, caller, peer)| Case {
            label,
            direction,
            caller,
            peer,
            role,
            active,
        })
    })
}
