use super::{Action::*, Actor, Role::*, *};

const ROLES: [Role; 4] = [Owner, Admin, Member, Guest];
const ALICE: Actor<'_> = Actor::User {
    audience: "home",
    subject: "alice",
};
const PRIVATE: Action<'_> = ReadPrivate {
    gateway: "home",
    owner: "alice",
};

#[test]
fn no_membership_from_transport_or_foreign_authority() {
    let mut members = BTreeMap::from([("alice", Owner), ("bob", Guest)]);
    for actor in [
        Actor::Unidentified,
        Actor::MachineOperator,
        Actor::User {
            audience: "peer",
            subject: "alice",
        },
        Actor::User {
            audience: "home",
            subject: "stranger",
        },
    ] {
        for action in [
            PRIVATE,
            Invite {
                subject: "carol",
                role: Guest,
            },
            ChangeRole {
                subject: "bob",
                role: Member,
            },
            Remove { subject: "bob" },
        ] {
            assert!(
                !allows("home", &members, actor, action),
                "{actor:?} {action:?}"
            );
        }
    }
    assert!(allows("home", &members, ALICE, PRIVATE));
    let remove = Remove { subject: "bob" };
    assert!(allows("home", &members, ALICE, remove));
    members.insert("alice", Member);
    assert!(!allows("home", &members, ALICE, remove));
    members.remove("alice");
    assert!(!allows("home", &members, ALICE, PRIVATE));
    assert!(!allows("home", &members, ALICE, remove));
}

#[test]
fn gateway_roles_never_own_another_users_private_session() {
    for role in ROLES {
        let members = BTreeMap::from([("alice", role), ("bob", Member)]);
        assert!(allows("home", &members, ALICE, PRIVATE));
        for (gateway, owner) in [
            ("home", "bob"),
            ("peer", "alice"),
            ("home", ""),
            ("home", "local"),
        ] {
            assert!(
                !allows("home", &members, ALICE, ReadPrivate { gateway, owner }),
                "{role:?}"
            );
        }
    }
}

#[test]
fn no_self_changes_or_ownership_transfer() {
    for role in ROLES {
        let members = BTreeMap::from([("alice", role)]);
        assert!(!allows(
            "home",
            &members,
            ALICE,
            Remove { subject: "alice" }
        ));
        for next in ROLES {
            for subject in ["alice", "", " alice"] {
                for action in [
                    ChangeRole {
                        subject,
                        role: next,
                    },
                    Invite {
                        subject,
                        role: next,
                    },
                ] {
                    assert!(
                        !allows("home", &members, ALICE, action),
                        "{role:?} {action:?}"
                    );
                }
            }
        }
    }
}

#[test]
fn current_and_requested_roles_must_both_be_in_scope() {
    // Rows: acting role. Columns: target role. Order follows ROLES.
    let matrix = [
        [false, true, true, true],
        [false, false, true, true],
        [false; 4],
        [false; 4],
    ];
    for (actor, row) in ROLES.into_iter().zip(matrix) {
        for (old, can_remove) in ROLES.into_iter().zip(row) {
            let members = BTreeMap::from([("alice", actor), ("bob", old)]);
            let allowed = |action| allows("home", &members, ALICE, action);
            assert_eq!(allowed(Remove { subject: "bob" }), can_remove);
            assert!(!allowed(Remove { subject: "carol" }));
            for (role, can_invite) in ROLES.into_iter().zip(row) {
                assert_eq!(
                    allowed(Invite {
                        subject: "carol",
                        role
                    }),
                    can_invite
                );
                assert!(!allowed(Invite {
                    subject: "bob",
                    role
                }));
                assert!(!allowed(ChangeRole {
                    subject: "carol",
                    role
                }));
                assert_eq!(
                    allowed(ChangeRole {
                        subject: "bob",
                        role
                    }),
                    can_remove && can_invite && old != role,
                    "{actor:?}: {old:?} -> {role:?}"
                );
            }
        }
    }
}
