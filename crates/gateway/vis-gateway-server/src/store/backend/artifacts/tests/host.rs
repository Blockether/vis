use super::super::{
    host::{Ownership, identity as key},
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

fn pair(seed: u8) -> SigningPair {
    SigningPair {
        ml: SecretSeed::import(Algorithm::MlDsa65, Material::Seed, vec![seed; 32]).unwrap(),
        ed: SecretSeed::import(Algorithm::Ed25519, Material::Seed, vec![!seed; 32]).unwrap(),
    }
}

fn identity(kind: Kind, seed: u8) -> Genesis {
    let keys = pair(seed);
    let backup = pair(99);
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
    archive(|dir, unused| {
        drop(unused);
        let host = identity(Kind::Gateway, 1);
        let gateway = key(host.id());
        let owner = identity(Kind::Human, 2).human_id().unwrap();
        let reader = identity(Kind::Human, 3).human_id().unwrap();
        let author = key(owner.id());
        let recipient = key(reader.id());
        let mut spaces = Spaces::open(dir, &gateway).unwrap();
        let space = spaces.create_owned(owner).unwrap();
        let scope = space.as_str();
        let mut db = Archive::open(dir, &gateway).unwrap();
        let council = SqliteStore::memory().unwrap();
        let sending = host.session("sending").unwrap();
        let receiving = host.session("receiving").unwrap();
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
        let mut rows = [
            Ownership {
                space: &space,
                owner,
                session: sending,
                membership: n(1),
                incarnation: n(3),
                expires_at: u64::MAX,
            },
            Ownership {
                space: &space,
                owner: reader,
                session: receiving,
                membership: n(2),
                incarnation: n(4),
                expires_at: u64::MAX,
            },
        ];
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
        let grants = || {
            vec![
                Grant {
                    scope: scope.into(),
                    ..grant(&author, Publish, d)
                },
                Grant {
                    scope: scope.into(),
                    membership: n(2),
                    ..grant(&recipient, Fetch, d)
                },
            ]
        };
        db.replace(grants());
        db.publish(db.admit(publish).unwrap(), &snapshot).unwrap();
        let receiver = |db: &Archive| Session {
            id: "receiving",
            request: db.admit(access(&recipient, 2, Fetch)).unwrap(),
        };
        let id = db
            .with_sessions(&host, &mut spaces, &rows, grants(), |db| {
                db.attach(
                    &council,
                    ("sending", access(&author, 1, Publish)),
                    ("receiving", access(&recipient, 2, Fetch)),
                    NewCouncilEntry {
                        group_id: Some(scope.into()),
                        author_session_id: "sending".into(),
                        activation_id: "active".into(),
                        source: "host".into(),
                        idempotency_key: "once".into(),
                        title: Some("Review".into()),
                        content: "review".into(),
                        ..Default::default()
                    },
                    d,
                )
            })
            .unwrap();
        assert!(
            db.read_attachment(&council, receiver(&db), id, |_| panic!("retained access"))
                .is_err()
        );
        assert!(
            db.with_sessions(&host, &mut spaces, &rows, grants(), |attachments| {
                attachments.read_attachment(
                    &council,
                    ("sending", access(&recipient, 2, Fetch)),
                    id,
                    |_| panic!("wrong session"),
                )
            })
            .is_err()
        );
        let mut out = None;
        db.with_sessions(&host, &mut spaces, &rows, grants(), |db| {
            db.read_attachment(
                &council,
                ("receiving", access(&recipient, 2, Fetch)),
                id,
                |bytes| out = Some(bytes),
            )
        })
        .unwrap();
        assert_eq!(out.as_deref(), Some(snapshot.bytes()));
        let reject = |db: &mut Archive, spaces: &mut Spaces, rows: &[Ownership<'_>]| {
            assert!(
                db.with_sessions(&host, spaces, rows, grants(), |_| -> Result<()> {
                    panic!("stale roster")
                })
                .is_err()
            );
        };
        change(&mut spaces, Change::Remove(&target));
        reject(&mut db, &mut spaces, &rows);
        change(&mut spaces, Change::Join(&target, Role::Member));
        reject(&mut db, &mut spaces, &rows);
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
        let session = host.session("shared").unwrap();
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
            session,
            membership: NonZeroU64::new(generation).unwrap(),
            incarnation: NonZeroU64::new(2).unwrap(),
            expires_at: u64::MAX,
        };
        let mut rows = [assignment(&first, alice, 1), assignment(&second, bob, 1)];
        assert!(
            db.with_sessions(&host, &mut spaces, &rows, vec![], |_| -> Result<()> {
                panic!("conflicting owners admitted")
            })
            .is_err()
        );
        rows[1] = assignment(&second, alice, 3);
        db.with_sessions(&host, &mut spaces, &rows, vec![], |_| Ok(()))
            .unwrap();
    });
}
