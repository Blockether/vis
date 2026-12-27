use super::*;
use crate::client_proof::session::steering::{Current, Desk, Origin, Right, Scope, Send};
use std::cell::Cell;
use vis_codec::id::SharedSpaceId;

pub(super) fn exercise<'a>(
    sessions: &'a Sessions<'a, Host>,
    [owner, user, phone]: [Client<'_, Host>; 3],
    [id, other]: [&str; 2],
    policy: &'a dyn Fn(Scope<'_>) -> Option<Current>,
    generation: &Cell<u64>,
    publish: &Cell<Option<[u8; 32]>>,
) -> Desk<'a, Host> {
    let direct = Origin::Direct;
    let space =
        Origin::Space(SharedSpaceId::parse("space:0123456789abcdef0123456789abcdef").unwrap());
    let person = user.target.human;
    let mut desk = Desk::open(sessions, &owner, id, None, policy).unwrap();
    assert!(Desk::open(sessions, &user, id, None, policy).is_err());

    let request = Send {
        session: id,
        origin: &direct,
        operation: [1; 32],
        text: "review",
    };
    assert!(desk.accept(&user, request).is_err());
    assert!(
        desk.grant(&user, person, direct.clone(), &[Right::Send])
            .is_err()
    );
    for right in [
        Right::Send,
        Right::Read,
        Right::Observe,
        Right::Interrupt,
        Right::Approve,
    ] {
        desk.grant(&owner, person, direct.clone(), &[right])
            .unwrap();
        for action in [
            Right::Send,
            Right::Read,
            Right::Observe,
            Right::Interrupt,
            Right::Approve,
        ] {
            assert_eq!(
                desk.check(&user, id, &direct, action).is_ok(),
                action == right
            );
        }
    }
    desk.grant(&owner, person, direct.clone(), &Right::SHARED)
        .unwrap();
    assert!(
        desk.accept(
            &user,
            Send {
                session: other,
                ..request
            }
        )
        .is_err()
    );
    let mention = Send {
        origin: &space,
        operation: [2; 32],
        ..request
    };
    assert!(desk.accept(&user, mention).is_err());
    desk.accept(&user, request).unwrap();
    desk.revoke(&owner, person, &direct).unwrap();
    assert!(desk.start(&phone, request).is_err());
    desk.grant(&owner, person, direct.clone(), &Right::SHARED)
        .unwrap();
    assert!(desk.start(&user, request).is_err());
    assert!(desk.accept(&user, request).is_err());
    assert!(
        desk.grant(&owner, person, space.clone(), &Right::SHARED)
            .is_err()
    );
    desk.grant(&owner, person, space.clone(), &[Right::Send])
        .unwrap();
    desk.accept(&user, mention).unwrap();
    desk.accept(&phone, mention).unwrap();
    assert!(
        desk.accept(
            &phone,
            Send {
                text: "different",
                ..mention
            }
        )
        .is_err()
    );
    assert!(
        desk.start(
            &phone,
            Send {
                origin: &direct,
                ..mention
            }
        )
        .is_err()
    );
    desk.start(&phone, mention).unwrap();
    assert!(desk.start(&user, mention).is_err());
    assert!(desk.release(&user, mention, "approved").is_err());
    publish.set(Some([6; 32]));
    assert!(desk.release(&user, mention, "approved").is_err());
    publish.set(Some(mention.operation));
    assert!(desk.release(&user, mention, "changed").is_err());
    assert_eq!(
        desk.release(&user, mention, "approved").unwrap(),
        (space.clone(), "approved")
    );
    assert!(desk.release(&phone, mention, "approved").is_err());
    let cancelled = Send {
        operation: [4; 32],
        ..request
    };
    desk.accept(&user, cancelled).unwrap();
    desk.withdraw(&phone, cancelled).unwrap();
    assert!(desk.start(&user, cancelled).is_err());
    let wrong =
        Origin::Space(SharedSpaceId::parse("space:1123456789abcdef0123456789abcdef").unwrap());
    assert!(
        desk.accept(
            &user,
            Send {
                origin: &wrong,
                ..mention
            }
        )
        .is_err()
    );
    let last = Send {
        operation: [3; 32],
        ..request
    };
    let done = Send {
        operation: [5; 32],
        ..request
    };
    desk.accept(&user, done).unwrap();
    desk.start(&phone, done).unwrap();
    assert!(desk.withdraw(&user, done).is_err());
    assert_eq!(
        desk.release(&user, done, "private").unwrap(),
        (direct.clone(), "private")
    );
    desk.accept(&user, last).unwrap();
    generation.set(2);
    assert!(desk.start(&user, last).is_err());
    desk
}
