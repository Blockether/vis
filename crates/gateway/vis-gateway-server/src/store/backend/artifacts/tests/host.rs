use super::super::{
    host::{Assigned, Ownership, Policy, Roster, identity as key, policy::Review},
    message::Session,
};
use super::*;
use vis_crypto::{
    Algorithm, IdentityId, Material, SecretSeed,
    genesis::{Genesis, Kind, Participant, body},
    jws::{Context, Purpose, SigningPair},
};
use vis_store::NewCouncilEntry;
use vis_store_sqlite::{
    SqliteStore,
    spaces::{
        Spaces,
        membership::{Address, Change, Role},
    },
};

use crate::{
    client_proof::session::{self, Members},
    identity_files::bootstrap::SessionPins,
};

fn create(
    pins: &SessionPins<impl Fn(IdentityId) -> bool>,
    store: &SqliteStore,
    gateway: IdentityId,
    human: IdentityId,
) -> String {
    pins.provision(store, human).unwrap();
    let binding = vis_store_sqlite::ownership::session::Binding {
        row: pins.owner(gateway, human).unwrap(),
        subject: session::label(gateway, human),
    };
    binding
        .create(
            store,
            &vis_store::NewSession {
                root: "/private".into(),
                ..Default::default()
            },
        )
        .unwrap()
}

fn pair(seed: u8) -> SigningPair {
    SigningPair {
        ml: SecretSeed::import(Algorithm::MlDsa65, Material::Seed, vec![seed; 32]).unwrap(),
        ed: SecretSeed::import(Algorithm::Ed25519, Material::Seed, vec![!seed; 32]).unwrap(),
    }
}

fn identity(kind: Kind, seed: u8) -> Genesis {
    let keys = pair(seed);
    let backup = pair(seed + 1);
    let doc = body(
        kind,
        &keys.public_keys().unwrap(),
        &backup.public_keys().unwrap(),
    )
    .unwrap();
    let signer = IdentityId::from_genesis(&doc).unwrap();
    let context = |purpose| Context {
        signer,
        epoch: 0,
        purpose,
    };
    Genesis::verify(
        kind,
        signer,
        &doc,
        &keys.sign(context(Purpose::Genesis), &doc).unwrap(),
        &backup
            .sign(context(Purpose::GenesisRecovery), &doc)
            .unwrap(),
    )
    .unwrap()
}

#[test]
fn host_requires_current_person_and_session_in_the_same_space() {
    crate::client_proof::tests::enrollment::credentials::council::with_clients(|clients| {
        check_clients(clients, Revocation::Logout)
    });
}

#[test]
fn cached_message_cannot_restore_access_after_session_rejoin() {
    crate::client_proof::tests::enrollment::credentials::council::with_clients(|clients| {
        check_clients(clients, Revocation::Session)
    });
}

enum Revocation {
    Logout,
    Session,
}

fn check_clients(
    clients: crate::client_proof::tests::enrollment::credentials::council::Clients<'_>,
    revocation: Revocation,
) {
    archive(|dir, unused| {
        drop(unused);
        let host = identity(Kind::Gateway, 1);
        let gateway = key(host.id());
        let owner = identity(Kind::Human, 3).human_id().unwrap();
        let reader = identity(Kind::Human, 7).human_id().unwrap();
        let author = key(owner.id());
        let recipient = key(reader.id());
        let mut spaces = Spaces::open(dir, &gateway).unwrap();
        let space = spaces.create_owned(owner).unwrap();
        let scope = space.as_str();
        let mut db = Archive::open(dir, &gateway).unwrap();
        let council = SqliteStore::memory().unwrap();
        let store = SqliteStore::memory().unwrap();
        let active = std::cell::Cell::new(true);
        let pins =
            SessionPins::open(dir, host.id(), |id| id == owner.id() || active.get()).unwrap();
        let from = create(&pins, &store, host.id(), owner.id());
        let to = create(&pins, &store, host.id(), reader.id());
        let sending = host.session(&from).unwrap();
        let receiving = host.session(&to).unwrap();
        let address = |session| Address::verified(Participant::Session(session), &host).unwrap();
        let change = |spaces: &mut Spaces, change| {
            let admin = spaces
                .membership(&space, &Address::person(owner))
                .unwrap()
                .unwrap();
            spaces.change(&admin, change).unwrap();
        };
        let person = Address::person(reader);
        let sender = address(sending);
        let target = address(receiving);
        change(&mut spaces, Change::Join(&person, Role::Member));
        change(&mut spaces, Change::Join(&sender, Role::Member));
        change(&mut spaces, Change::Join(&target, Role::Member));
        let n = |value| NonZeroU64::new(value).unwrap();
        let assigned = |id: &str| {
            Some(Assigned {
                owner: if id == from {
                    owner
                } else if id == to {
                    reader
                } else {
                    return None;
                },
                members: &pins,
                store: &store,
                expires_at: u64::MAX,
            })
        };
        let roster = Roster::load(&host, &spaces).unwrap();
        assert!(roster.resolve(&host, &spaces, |_| None).is_err());
        let mut rows = roster.resolve(&host, &spaces, assigned).unwrap();
        rows.sort_by_key(|row| row.incarnation);
        assert_eq!(rows.len(), 2);
        let access = |subject, membership, allowed| Access {
            actor: Actor::User {
                audience: &gateway,
                subject,
            },
            scope,
            membership: Some(n(membership)),
            allowed,
            expires_at: u64::MAX,
        };
        let publish = access(&author, 1, Publish);
        let snapshot =
            Snapshot::first(&gateway, publish.actor, "notes", "text/plain", b"shared").unwrap();
        let d = snapshot.descriptor();
        let review = |author, reader| Review {
            author,
            reader,
            snapshot: &snapshot,
            source_read_until: u64::MAX,
            publish_until: u64::MAX,
            fetch_until: u64::MAX,
        };
        let mut policy = Policy::default();
        policy.replace(&host, [review(&rows[0], &rows[1])]).unwrap();
        let grants = || Ok(&policy);
        let receiver = |db: &Archive| Session {
            current: &|| true,
            id: to.as_str(),
            request: db.admit(access(&recipient, 2, Fetch)).unwrap(),
        };
        // Both humans are members, but the author does not own the receiving session.
        let wrong = [
            rows[0],
            Ownership {
                owner,
                membership: n(1),
                ..rows[1]
            },
        ];
        assert!(
            db.with_sessions(&host, &mut spaces, &wrong, grants, |_| Ok(()))
                .is_err()
        );
        let send = |db: &mut Archive, spaces: &mut Spaces, policy: &Policy, client| {
            db.dispatch(
                clients.client(client),
                &host,
                spaces,
                assigned,
                || Ok(policy),
                |db, proof| {
                    db.attach(
                        &council,
                        proof,
                        (from.as_str(), access(&author, 1, Publish)),
                        (to.as_str(), access(&recipient, 2, Fetch)),
                        NewCouncilEntry {
                            group_id: Some(scope.into()),
                            author_session_id: from.clone(),
                            activation_id: "active".into(),
                            source: "host".into(),
                            idempotency_key: "once".into(),
                            title: Some("Review".into()),
                            content: "review".into(),
                            ..Default::default()
                        },
                        &snapshot,
                    )
                },
            )
        };
        let mut stale = Policy::default();
        let previous = Ownership {
            incarnation: n(1),
            ..rows[1]
        };
        stale.replace(&host, [review(&rows[0], &previous)]).unwrap();
        assert!(send(&mut db, &mut spaces, &stale, 0).is_err());
        // Neither reviewed pair matches both current incarnations.
        let old_sender = Ownership {
            incarnation: n(1),
            ..rows[0]
        };
        let mut crossed = Policy::default();
        crossed
            .replace(
                &host,
                [review(&rows[0], &previous), review(&old_sender, &rows[1])],
            )
            .unwrap();
        assert!(send(&mut db, &mut spaces, &crossed, 0).is_err());
        for (source_read_until, publish_until, fetch_until) in [
            (0, u64::MAX, u64::MAX),
            (u64::MAX, 0, u64::MAX),
            (u64::MAX, u64::MAX, 0),
        ] {
            let mut partial = Policy::default();
            partial
                .replace(
                    &host,
                    [Review {
                        source_read_until,
                        publish_until,
                        fetch_until,
                        ..review(&rows[0], &rows[1])
                    }],
                )
                .unwrap();
            assert!(send(&mut db, &mut spaces, &partial, 0).is_err());
        }
        assert!(send(&mut db, &mut spaces, &policy, 1).is_err());
        assert!(!db.db.contains(revision(scope, d)).unwrap());
        let id = send(&mut db, &mut spaces, &policy, 0).unwrap();
        assert_eq!(send(&mut db, &mut spaces, &policy, 0).unwrap(), id);
        assert!(
            db.read_attachment(&council, receiver(&db), id, |_| panic!("retained access"))
                .is_err()
        );
        let mut read = |client, sid: &str, policy: &Policy, out: &mut Option<Vec<u8>>| {
            db.dispatch(
                clients.client(client),
                &host,
                &mut spaces,
                assigned,
                || Ok(policy),
                |db, proof| {
                    db.read_attachment(
                        &council,
                        proof,
                        (sid, access(&recipient, 2, Fetch)),
                        id,
                        |bytes| *out = Some(bytes),
                    )
                },
            )
        };
        let mut out = None;
        assert!(read(1, &to, &crossed, &mut out).is_err());
        assert!(read(1, &from, &policy, &mut out).is_err());
        assert!(read(0, &to, &policy, &mut out).is_err());
        assert!(out.is_none());
        read(1, &to, &policy, &mut out).unwrap();
        assert_eq!(out.take().as_deref(), Some(snapshot.bytes()));
        let mut restricted = Policy::default();
        restricted
            .replace(
                &host,
                [Review {
                    source_read_until: 0,
                    publish_until: 0,
                    ..review(&rows[0], &rows[1])
                }],
            )
            .unwrap();
        read(1, &to, &restricted, &mut out).unwrap();
        assert_eq!(out.take().as_deref(), Some(snapshot.bytes()));
        assert!(
            restricted
                .replace(
                    &host,
                    [review(&rows[0], &rows[1]), review(&rows[1], &rows[0])]
                )
                .is_err()
        );
        assert!(read(1, &to, &restricted, &mut out).is_err());
        assert!(out.is_none());
        if matches!(revocation, Revocation::Session) {
            // A separate roster writer changes membership while the client stays logged in.
            let mut writer = Spaces::open(dir, &gateway).unwrap();
            change(&mut writer, Change::Remove(&target));
            assert!(read(1, &to, &policy, &mut out).is_err());
            assert!(out.is_none());
            change(&mut writer, Change::Join(&target, Role::Member));
            assert!(read(1, &to, &policy, &mut out).is_err());
            assert!(out.is_none());
            // Even a new approval for the same bytes cannot retarget the old message.
            let current = Roster::load(&host, &writer).unwrap();
            let owners = current.resolve(&host, &writer, assigned).unwrap();
            let rejoined = owners.iter().find(|row| row.session == receiving).unwrap();
            assert_ne!(rejoined.incarnation, rows[1].incarnation);
            let mut renewed = Policy::default();
            renewed
                .replace(&host, [review(&rows[0], rejoined)])
                .unwrap();
            assert!(read(1, &to, &renewed, &mut out).is_err());
            assert!(out.is_none());
            return;
        }
        clients.logout(1);
        assert!(read(1, &to, &policy, &mut out).is_err());
        assert!(out.is_none());
        assert!(
            db.with_sessions(
                &host,
                &mut spaces,
                &rows,
                || Err(denied()),
                |_| -> Result<()> { panic!("unavailable grants") }
            )
            .is_err()
        );
        let reject = |db: &mut Archive, spaces: &mut Spaces, rows: &[Ownership<'_>]| {
            assert!(
                db.with_sessions(&host, spaces, rows, grants, |_| -> Result<()> {
                    panic!("stale roster")
                })
                .is_err()
            );
        };
        active.set(false);
        reject(&mut db, &mut spaces, &rows);
        active.set(true);
        change(&mut spaces, Change::Remove(&target));
        reject(&mut db, &mut spaces, &rows);
        change(&mut spaces, Change::Join(&target, Role::Member));
        reject(&mut db, &mut spaces, &rows);
        // Dispatch resolves the new incarnation, but cannot renew the old decision.
        assert!(send(&mut db, &mut spaces, &policy, 0).is_err());
        rows[1].incarnation = n(6);
        change(&mut spaces, Change::SetRole(&person, Role::Guest));
        rows[1].membership = n(7);
        reject(&mut db, &mut spaces, &rows);
        change(&mut spaces, Change::Remove(&person));
        reject(&mut db, &mut spaces, &rows);
    });
}

#[test]
fn one_hosted_session_has_one_owner_across_spaces() {
    archive(|dir, unused| {
        drop(unused);
        let host = identity(Kind::Gateway, 1);
        let gateway = key(host.id());
        let alice = identity(Kind::Human, 2).human_id().unwrap();
        let bob = identity(Kind::Human, 3).human_id().unwrap();
        let store = SqliteStore::memory().unwrap();
        let pins = SessionPins::open(dir, host.id(), |_| true).unwrap();
        let shared = create(&pins, &store, host.id(), alice.id());
        pins.provision(&store, bob.id()).unwrap();
        let session = host.session(&shared).unwrap();
        let address = Address::verified(Participant::Session(session), &host).unwrap();
        let mut spaces = Spaces::open(dir, &gateway).unwrap();
        let mut db = Archive::open(dir, &gateway).unwrap();
        let first = spaces.create_owned(alice).unwrap();
        let second = spaces.create_owned(bob).unwrap();
        let admin = |spaces: &Spaces, space, owner| {
            spaces
                .membership(space, &Address::person(owner))
                .unwrap()
                .unwrap()
        };
        for (space, owner) in [(&first, alice), (&second, bob)] {
            spaces
                .change(
                    &admin(&spaces, space, owner),
                    Change::Join(&address, Role::Member),
                )
                .unwrap();
        }
        spaces
            .change(
                &admin(&spaces, &second, bob),
                Change::Join(&Address::person(alice), Role::Member),
            )
            .unwrap();
        let assignment = |space, owner, generation| Ownership {
            space,
            owner,
            members: &pins,
            store: &store,
            session,
            membership: NonZeroU64::new(generation).unwrap(),
            incarnation: NonZeroU64::new(2).unwrap(),
            expires_at: u64::MAX,
        };
        let policy = Policy::default();
        let rows = [assignment(&first, alice, 1), assignment(&second, bob, 1)];
        assert!(
            db.with_sessions(
                &host,
                &mut spaces,
                &rows,
                || Ok(&policy),
                |_| -> Result<()> { panic!("conflicting owners admitted") }
            )
            .is_err()
        );
        let roster = Roster::load(&host, &spaces).unwrap();
        let rows = roster
            .resolve(&host, &spaces, |id| {
                (id == shared).then_some(Assigned {
                    owner: alice,
                    members: &pins,
                    store: &store,
                    expires_at: u64::MAX,
                })
            })
            .unwrap();
        assert_eq!(rows.len(), 2);
        assert!(
            rows.iter()
                .any(|row| row.space == &second && row.membership.get() == 3)
        );
        db.with_sessions(&host, &mut spaces, &rows, || Ok(&policy), |_| Ok(()))
            .unwrap();
        // Missing the second space must not retire its live assignment.
        assert!(
            db.with_sessions(&host, &mut spaces, &rows[..1], || Ok(&policy), |_| Ok(()))
                .is_err()
        );
        db.with_sessions(&host, &mut spaces, &rows, || Ok(&policy), |_| Ok(()))
            .unwrap();
    });
}
