use super::*;
use crate::client_proof::session::steering::Admission;
use crate::client_proof::session::steering::Publication;
use crate::client_proof::session::steering::scope_key;
use crate::client_proof::session::steering::{Current, Desk, Origin, Right, Scope, Send};
use std::cell::{Cell, RefCell};
use vis_codec::id::SharedSpaceId;
use vis_store_sqlite::steering::Phase;
use vis_store_sqlite::steering::{Ledger, empty_seal};

pub(super) fn exercise<'a>(
    sessions: &'a Sessions<'a, Host>,
    [owner, user, phone]: [Client<'_, Host>; 3],
    [id, other]: [&str; 2],
    dir: &std::path::Path,
    policy: &'a dyn Fn(Scope<'_>) -> Option<Current>,
    generation: &Cell<u64>,
    publish: &RefCell<Option<Publication>>,
) -> Desk<'a, Host> {
    let direct = Origin::Direct;
    let space =
        Origin::Space(SharedSpaceId::parse("space:0123456789abcdef0123456789abcdef").unwrap());
    let person = user.target.human;
    let key = scope_key(owner.target, id, None);
    let slot = dir.join("steering-slot");
    std::fs::write(&slot, empty_seal(key)).unwrap();
    let ledger = || Ledger::open(dir, key, Slot(slot.clone())).unwrap();
    let first = std::num::NonZeroU64::MIN;
    let executor = Cell::new(first);
    let open = |epoch| Desk::open(sessions, &owner, id, None, policy, ledger(), epoch);
    let reopen = || open(executor.get()).unwrap();
    let mut desk = reopen();
    assert!(Desk::open(sessions, &user, id, None, policy, ledger(), first).is_err());
    assert!(Desk::open(sessions, &owner, other, None, policy, ledger(), first).is_err());
    assert_ne!(
        key,
        scope_key(
            owner.target,
            id,
            Some(vis_store_sqlite::ownership::session::PersonalPin {
                project: "test",
                root: "/test"
            })
        )
    );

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
    // A pre-retention snapshot at both old limits must still accept new work.
    let mut existing = ledger();
    existing
        .update(
            || true,
            |state| {
                let revision = state
                    .grants
                    .iter()
                    .find(|g| g.space.is_none())
                    .unwrap()
                    .revision;
                for n in 1..=4096u64 {
                    let mut operation = [0; 32];
                    operation[24..].copy_from_slice(&n.to_be_bytes());

                    state.receipts.insert(
                        operation,
                        vis_store_sqlite::steering::Receipt {
                            person: *person.as_bytes(),
                            revision,
                            digest: [3; 32],
                            phase: Phase::Released,
                        },
                    );
                }
                Some(())
            },
        )
        .unwrap();
    drop(existing);
    let request = Send {
        operation: desk.operation(&user, &direct, [1; 16]).unwrap(),
        ..request
    };
    desk.accept(&user, request).unwrap();
    let mut other_connection = reopen();
    desk.revoke(&owner, person, &direct).unwrap();
    assert!(other_connection.start(&user, request).is_err());
    drop(other_connection);
    drop(desk);
    desk = reopen();
    assert!(desk.check(&phone, id, &direct, Right::Read).is_err());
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
    let mention = Send {
        operation: desk.operation(&user, &space, [2; 16]).unwrap(),
        ..mention
    };
    assert_eq!(desk.accept(&user, mention).unwrap(), Admission::New);
    assert_eq!(
        desk.accept(&phone, mention).unwrap(),
        Admission::Retry(Phase::Pending)
    );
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
    drop(desk);
    desk = reopen();
    assert!(
        desk.approve_publication(&owner, person, mention, "approved")
            .is_err()
    );
    desk.start(&phone, mention).unwrap();
    drop(desk);
    desk = reopen();
    assert_eq!(
        desk.accept(&user, mention).unwrap(),
        Admission::Retry(Phase::Started)
    );
    assert!(desk.start(&user, mention).is_err());
    assert!(desk.release(&user, mention, "approved").is_err());
    assert!(
        desk.approve_publication(&user, person, mention, "approved")
            .is_err()
    );
    assert!(
        desk.approve_publication(
            &owner,
            person,
            Send {
                operation: [6; 32],
                ..mention
            },
            "approved"
        )
        .is_err()
    );
    assert!(
        desk.approve_publication(
            &owner,
            person,
            Send {
                text: "other",
                ..mention
            },
            "approved"
        )
        .is_err()
    );
    let approval = desk
        .approve_publication(&owner, person, mention, "approved")
        .unwrap();
    publish.replace(Some(approval.clone()));
    // Independent ledgers can issue the same ID. A cached publication for
    // this mention must not authorize the same text in another audience.
    {
        use std::os::unix::fs::DirBuilderExt;
        let second_id = sessions
            .create(
                owner.credential,
                owner.target,
                owner.parties,
                &NewSession {
                    root: "/private".into(),
                    ..Default::default()
                },
            )
            .unwrap();
        let second_dir = dir.join("second-ledger");
        std::fs::DirBuilder::new()
            .mode(0o700)
            .create(&second_dir)
            .unwrap();
        let scope = scope_key(owner.target, &second_id, None);
        let slot = second_dir.join("slot");
        std::fs::write(&slot, empty_seal(scope)).unwrap();
        // Match even the grant revision so only the session scope differs.
        let revision = ledger()
            .update(
                || true,
                |state| {
                    state
                        .receipts
                        .get(&mention.operation)
                        .map(|row| row.revision)
                },
            )
            .unwrap();
        let ledger = Ledger::open(&second_dir, scope, Slot(slot)).unwrap();
        let second_policy = |_: Scope<'_>| {
            Some(Current {
                epoch: first,
                publish: publish.borrow().clone(),
            })
        };
        let mut second = Desk::open(
            sessions,
            &owner,
            &second_id,
            None,
            &second_policy,
            ledger,
            first,
        )
        .unwrap();
        let origin = space.clone();
        for _ in 0..revision {
            second
                .grant(&owner, person, origin.clone(), &[Right::Send])
                .unwrap();
        }
        let copy = Send {
            session: &second_id,
            origin: &origin,
            ..mention
        };
        assert_eq!(
            second.operation(&user, &origin, [2; 16]).unwrap(),
            copy.operation
        );
        second.accept(&user, copy).unwrap();
        second.start(&user, copy).unwrap();
        assert!(second.release(&user, copy, "approved").is_err());
        publish.replace(Some(
            second
                .approve_publication(&owner, person, copy, "approved")
                .unwrap(),
        ));
        assert!(desk.release(&user, mention, "approved").is_err());
        second.release(&user, copy, "approved").unwrap();
        publish.replace(None);
        assert!(desk.release(&user, mention, "approved").is_err());
        publish.replace(Some(approval));
    }

    assert!(desk.release(&user, mention, "changed").is_err());
    assert_eq!(
        desk.release(&user, mention, "approved").unwrap(),
        (space.clone(), "approved")
    );
    drop(desk);
    desk = reopen();
    assert_eq!(
        desk.accept(&phone, mention).unwrap(),
        Admission::Retry(Phase::Released)
    );
    assert!(desk.start(&phone, mention).is_err());
    assert!(desk.release(&phone, mention, "approved").is_err());
    let cancelled = Send {
        operation: desk.operation(&user, &direct, [4; 16]).unwrap(),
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
        operation: desk.operation(&user, &direct, [3; 16]).unwrap(),
        ..request
    };
    let done = Send {
        operation: desk.operation(&user, &direct, [5; 16]).unwrap(),
        ..request
    };
    desk.accept(&user, done).unwrap();
    desk.start(&phone, done).unwrap();
    assert!(desk.withdraw(&user, done).is_err());
    assert!(
        desk.approve_publication(&owner, person, done, "private")
            .is_err()
    );
    assert_eq!(
        desk.release(&user, done, "private").unwrap(),
        (direct.clone(), "private")
    );
    // A restart is not a reconnect. Only direct pending work may survive.
    let orphan = Send {
        operation: desk.operation(&user, &space, [31; 16]).unwrap(),
        ..mention
    };
    let waiting = Send {
        operation: desk.operation(&user, &space, [32; 16]).unwrap(),
        ..mention
    };
    let unused = Send {
        operation: desk.operation(&user, &space, [33; 16]).unwrap(),
        ..mention
    };
    let queued = Send {
        operation: desk.operation(&user, &direct, [34; 16]).unwrap(),
        ..request
    };
    desk.accept(&user, orphan).unwrap();
    desk.start(&user, orphan).unwrap();
    desk.accept(&user, waiting).unwrap();
    desk.accept(&user, queued).unwrap();
    assert!(desk.release(&user, orphan, "approved").is_err());
    publish.replace(Some(
        desk.approve_publication(&owner, person, orphan, "approved")
            .unwrap(),
    ));
    let mut stale = desk;
    executor.set(std::num::NonZeroU64::new(2).unwrap());
    let mut desk = reopen();
    assert!(open(first).is_err());
    assert!(stale.check(&user, id, &direct, Right::Read).is_err());
    assert_eq!(
        desk.accept(&phone, orphan).unwrap(),
        Admission::Retry(Phase::OutcomeUnknown)
    );
    assert!(desk.accept(&phone, waiting).is_err());
    drop(desk);
    let mut desk = reopen();
    assert!(stale.release(&user, orphan, "approved").is_err());
    assert!(desk.start(&phone, waiting).is_err());
    assert!(desk.accept(&phone, unused).is_err());
    assert!(desk.release(&user, orphan, "approved").is_err());
    assert!(desk.start(&user, orphan).is_err());
    desk.withdraw(&phone, queued).unwrap();
    // A single sender cannot consume the whole session's pending budget.
    let ids: Vec<_> = (10..=27)
        .map(|n| desk.operation(&user, &direct, [n; 16]).unwrap())
        .collect();
    let pending = |n: usize| Send {
        operation: ids[n - 10],
        ..request
    };
    for n in 10..26 {
        desk.accept(&user, pending(n)).unwrap();
    }
    drop(desk);
    desk = reopen();
    assert!(desk.accept(&phone, pending(26)).is_err());
    desk.accept(&phone, pending(10)).unwrap();
    desk.withdraw(&phone, pending(10)).unwrap();
    desk.accept(&user, pending(26)).unwrap();
    desk.withdraw(&phone, pending(11)).unwrap();
    assert!(desk.accept(&user, last).is_err());
    let last = Send {
        operation: desk.operation(&user, &direct, [35; 16]).unwrap(),
        ..request
    };
    desk.accept(&user, last).unwrap();
    desk.revoke(&owner, person, &direct).unwrap();
    drop(desk);
    desk = reopen();
    desk.grant(&owner, person, direct.clone(), &Right::SHARED)
        .unwrap();
    assert!(desk.accept(&user, last).is_err());
    let last = pending(27);
    assert_eq!(desk.accept(&user, last).unwrap(), Admission::New);
    generation.set(2);
    assert!(desk.start(&user, last).is_err());
    desk
}
