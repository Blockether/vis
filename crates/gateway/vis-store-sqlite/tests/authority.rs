#[path = "authority/profiles.rs"]
mod profiles;
#[path = "authority/spaces.rs"]
mod spaces;

use std::{
    cell::{Cell, RefCell},
    collections::HashMap,
    fs,
    path::Path,
};
use vis_crypto::{
    Algorithm, IdentityId, Material, SecretSeed,
    delegation::{Chain, ChainPolicy, Checked, Grant, Right, Status},
    genesis::{Genesis, Kind, body},
    jws::{Context, Purpose, SigningPair},
};
use vis_store_sqlite::authority::{Authority, Checkpoint, Reply, empty_checkpoint};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Epoch {
    Live(u64),
    Frozen,
}

#[derive(Debug)]
struct Anchor {
    digest: Cell<Option<[u8; 32]>>,
    epochs: RefCell<HashMap<IdentityId, Epoch>>,
}
impl Checkpoint for Anchor {
    fn reserve(&self) -> Option<([u8; 32], [u8; 32])> {
        use ring::rand::{SecureRandom, SystemRandom};
        let prior = self.digest.take()?;
        let mut fence = [0; 32];
        SystemRandom::new().fill(&mut fence).ok()?;
        self.digest.set(Some(fence));
        Some((prior, fence))
    }

    fn compare_exchange(&self, expected: [u8; 32], next: [u8; 32]) -> bool {
        if self.digest.get() != Some(expected) {
            return false;
        }
        self.digest.set(Some(next));
        true
    }

    fn all_live_at_epoch_zero(&self, parties: &[IdentityId]) -> bool {
        let epochs = self.epochs.borrow();
        parties
            .iter()
            .all(|id| epochs.get(id) == Some(&Epoch::Live(0)))
    }
}

fn party(n: u8, kind: Kind) -> (Genesis, SigningPair) {
    let pair = |seed| SigningPair {
        ml: SecretSeed::import(Algorithm::MlDsa65, Material::Seed, vec![seed; 32]).unwrap(),
        ed: SecretSeed::import(Algorithm::Ed25519, Material::Seed, vec![seed + 1; 32]).unwrap(),
    };
    let keys = pair(n);
    let backup = pair(n + 2);
    let doc = body(
        kind,
        &keys.public_keys().unwrap(),
        &backup.public_keys().unwrap(),
    )
    .unwrap();
    let signer = IdentityId::from_genesis(&doc).unwrap();
    let proof = |keys: &SigningPair, purpose| {
        keys.sign(
            Context {
                signer,
                epoch: 0,
                purpose,
            },
            &doc,
        )
        .unwrap()
    };
    let genesis = Genesis::verify(
        kind,
        signer,
        &doc,
        &proof(&keys, Purpose::Genesis),
        &proof(&backup, Purpose::GenesisRecovery),
    )
    .unwrap();
    (genesis, keys)
}

const READ: Right<'static> = Right {
    resource: [4; 32],
    action: "read",
    delegable: false,
};
fn fixture(name: &str, run: impl FnOnce(&Path, &Anchor, &Chain<'_>, &SigningPair, &SigningPair)) {
    let dir = std::env::temp_dir().join(format!("vis-authority-{name}-{}", std::process::id()));
    fs::create_dir(&dir).unwrap();
    let (a, ka) = party(1, Kind::Human);
    let (b, kb) = party(5, Kind::Device);
    let (c, _) = party(9, Kind::Client);
    let (g, kg) = party(13, Kind::Gateway);
    let root = Grant {
        issuer: &a,
        subject: &b,
        audience: &g,
        nonce: [1; 32],
        issued_at: 10,
        expires_at: 20000,
        depth: 1,
        rights: &[Right {
            delegable: true,
            ..READ
        }],
    };
    let w = root.issue(&ka, 10, None).unwrap();
    let parent = root.verify(&w, 10, None).unwrap();
    let child = Grant {
        issuer: &b,
        subject: &c,
        nonce: [2; 32],
        depth: 0,
        expires_at: 10000,
        rights: &[READ],
        ..root
    };
    let u = child.issue(&kb, 10, Some(&parent)).unwrap();
    let chain = ChainPolicy {
        root: &a,
        gateway: &g,
        max_depth: 1,
    }
    .verify(&c, 10, &[(root, &w), (child, &u)])
    .unwrap();
    let anchor = Anchor {
        digest: Cell::new(Some(empty_checkpoint())),
        epochs: RefCell::new(HashMap::from([
            (a.id(), Epoch::Live(0)),
            (b.id(), Epoch::Live(0)),
            (c.id(), Epoch::Live(0)),
            (g.id(), Epoch::Live(0)),
        ])),
    };
    run(&dir.join("state.db"), &anchor, &chain, &ka, &kg);
    fs::remove_dir_all(dir).unwrap();
}
fn live(link: &Checked<'_>, keys: &SigningPair, challenge: [u8; 32], observed_at: u64) -> Reply {
    // Raw network fixture: fast clocks and replay without the signer-side gate.
    let (ctx, doc) = link.live_document(challenge, observed_at).unwrap();
    let proof = keys.sign(ctx, &doc).unwrap();
    Reply::Live { observed_at, proof }
}
#[test]
fn fresh_gateway_proof_per_ancestor_not_an_online_phone() {
    fixture("live", |path, anchor, chain, issuer, gateway| {
        let mut db = Authority::open(path, anchor).unwrap();
        let root = &chain.links()[0];
        let mut answers = Vec::new();
        assert!(db.admits_remote(
            chain,
            READ,
            &[READ],
            || Some(20),
            |link, c| {
                answers.push(live(link, gateway, c, 20));
                Some(live(link, gateway, c, 20))
            }
        ));
        assert_eq!(answers.len(), 2);
        let Reply::Live { proof, .. } = live(root, issuer, [1; 32], 20) else {
            panic!()
        };
        assert!(
            root.verify_status(
                Status::Live {
                    challenge: [1; 32],
                    observed_at: 20
                },
                &proof
            )
            .is_err()
        );
        assert!(root.sign_revocation(gateway).is_err());
        assert!(!db.admits_remote(
            chain,
            READ,
            &[READ],
            || Some(20),
            |_, _| Some(answers.remove(0))
        ));
        for missing in chain.links() {
            assert!(!db.admits_remote(
                chain,
                READ,
                &[READ],
                || Some(20),
                |link, c| (link.id() != missing.id()).then(|| live(link, gateway, c, 20))
            ));
        }
        assert!(!db.admits_remote(
            chain,
            READ,
            &[READ],
            || Some(20),
            |_, c| Some(live(root, gateway, c, 20))
        ));
        assert!(!db.admits_remote(chain, READ, &[], || Some(20), |_, _| panic!()));
        assert!(!db.admits_remote(chain, READ, &[READ], || None, |_, _| panic!()));
        for time in [19, 21] {
            assert!(!db.admits_remote(
                chain,
                READ,
                &[READ],
                || Some(20),
                |link, c| Some(live(link, gateway, c, time))
            ));
        }
    });
}

#[test]
fn challenge_expires_on_logical_time() {
    fixture("logical-window", |path, anchor, chain, _, gateway| {
        let mut db = Authority::open(path, anchor).unwrap();
        let mut clock = [20, 5021].into_iter();
        assert!(
            !db.admits_remote(
                chain,
                READ,
                &[READ],
                || clock.next(),
                |link, c| Some(live(link, gateway, c, 20))
            ),
            "expired logical challenge accepted"
        );
        assert_eq!(clock.len(), 0);
    });
}

#[test]
fn challenge_expires_even_if_logical_time_stalls() {
    fixture("elapsed-window", |path, anchor, chain, _, gateway| {
        let mut db = Authority::open(path, anchor).unwrap();
        let mut samples = 0;
        let admitted = db.admits_remote(
            chain,
            READ,
            &[READ],
            || {
                samples += 1;
                if samples == 2 {
                    std::thread::sleep(std::time::Duration::from_millis(5001));
                }
                Some(20)
            },
            |link, c| Some(live(link, gateway, c, 20)),
        );
        assert_eq!(samples, 2);
        assert!(!admitted, "expired monotonic challenge accepted");
    });
}

#[test]
fn rollback_cannot_revive_expired_grant() {
    fixture("time", |path, anchor, chain, _, gateway| {
        let mut db = Authority::open(path, anchor).unwrap();
        let mut clock = [9999, 10000].into_iter();
        assert!(!db.admits_remote(
            chain,
            READ,
            &[READ],
            || clock.next(),
            |link, c| Some(live(link, gateway, c, 9999))
        ));
        drop(db);
        let mut db = Authority::open(path, anchor).unwrap();
        assert!(!db.admits_remote(chain, READ, &[READ], || Some(9999), |_, _| panic!()));
    });
}
#[test]
fn denial_survives_restart_and_old_backup_needs_resync() {
    fixture("restore", |path, anchor, chain, issuer, gateway| {
        let root = &chain.links()[0];
        let denial = root.sign_revocation(issuer).unwrap();
        let backup = path.with_extension("backup");
        let mut db = Authority::open(path, anchor).unwrap();
        assert!(db.admits_remote(
            chain,
            READ,
            &[READ],
            || Some(20),
            |l, c| Some(live(l, gateway, c, 20))
        ));
        drop(db);
        fs::copy(path, &backup).unwrap();
        let mut db = Authority::open(path, anchor).unwrap();
        assert!(!db.revoke(&chain.links()[1], &denial));
        for i in 0..2 {
            let mut broken: serde_json::Value = serde_json::from_slice(&denial).unwrap();
            broken["signatures"].as_array_mut().unwrap().remove(i);
            assert!(!db.revoke(root, &serde_json::to_vec(&broken).unwrap()));
        }
        let mut writer = Authority::open(path, anchor).unwrap();
        assert!(!db.admits_remote(
            chain,
            READ,
            &[READ],
            || Some(20),
            |l, c| {
                if l.id() != root.id() {
                    assert!(writer.revoke(root, &denial));
                }
                Some(live(l, gateway, c, 20))
            }
        ));
        assert!(writer.revoke(root, &denial));
        drop(writer);
        drop(db);
        let mut db = Authority::open(path, anchor).unwrap();
        assert!(!db.admits_remote(chain, READ, &[READ], || Some(21), |_, _| panic!()));
        // The stale snapshot may not even request a live proof. Replace it
        // with the synchronized snapshot and verify its denial after resync.
        let mut restored = Authority::open(&backup, anchor).unwrap();
        assert!(!restored.admits_remote(chain, READ, &[READ], || Some(21), |_, _| panic!()));
        drop(restored);
        fs::copy(path, &backup).unwrap();
        assert!(!Authority::open(&backup, anchor).unwrap().admits_remote(
            chain,
            READ,
            &[READ],
            || Some(21),
            |_, _| panic!()
        ));
    });
}

#[test]
fn signed_time_survives_incomplete_refresh() {
    fixture("incomplete", |path, anchor, chain, _, gateway| {
        let mut db = Authority::open(path, anchor).unwrap();
        assert!(!db.admits_remote(
            chain,
            READ,
            &[READ],
            || Some(9999),
            |l, c| { (l.id() == chain.links()[0].id()).then(|| live(l, gateway, c, 10000)) }
        ));
        drop(db);
        assert!(!Authority::open(path, anchor).unwrap().admits_remote(
            chain,
            READ,
            &[READ],
            || Some(9999),
            |l, c| Some(live(l, gateway, c, 9999))
        ));
    });
}

#[test]
fn stale_signer_cannot_refresh_an_ancestor() {
    fixture("signer", |path, anchor, chain, issuer, gateway| {
        let backup = path.with_extension("backup");
        let root = &chain.links()[0];
        let denial = root.sign_revocation(issuer).unwrap();
        let mut current = Authority::open(path, anchor).unwrap();
        assert!(
            current
                .answer(chain, gateway, root.id(), [3; 32], || Some(20))
                .is_some()
        );
        drop(current);
        fs::copy(path, &backup).unwrap();
        assert!(Authority::open(path, anchor).unwrap().revoke(root, &denial));
        let mut stale = Authority::open(&backup, anchor).unwrap();
        assert!(
            stale
                .answer(chain, gateway, root.id(), [4; 32], || Some(20))
                .is_none()
        );
        assert!(!stale.admits_remote(
            chain,
            READ,
            &[READ],
            || Some(20),
            |l, c| Some(live(l, gateway, c, 20))
        ));
    });
}

#[test]
fn missing_checkpoint_blocks_even_unchanged_state() {
    fixture("missing", |path, anchor, chain, issuer, gateway| {
        let mut db = Authority::open(path, anchor).unwrap();
        let root = &chain.links()[0];
        assert!(
            db.answer(chain, gateway, root.id(), [1; 32], || Some(20))
                .is_some()
        );
        anchor.digest.set(None);
        assert!(
            db.answer(chain, gateway, root.id(), [2; 32], || Some(20))
                .is_none()
        );
        assert!(!db.admits_remote(chain, READ, &[READ], || Some(20), |_, _| panic!()));
        assert!(!db.revoke(root, &root.sign_revocation(issuer).unwrap()));
    });
}

#[test]
fn failed_commit_after_checkpoint_requires_resync() {
    fixture("commit", |path, anchor, chain, issuer, gateway| {
        let mut db = Authority::open(path, anchor).unwrap();
        let root = &chain.links()[0];
        let raw = rusqlite::Connection::open(path).unwrap();
        raw.execute_batch(
            "CREATE TABLE parent(id INTEGER PRIMARY KEY);
            CREATE TABLE child(id INTEGER REFERENCES parent(id) DEFERRABLE INITIALLY DEFERRED);
            CREATE TRIGGER delayed AFTER INSERT ON revoked BEGIN INSERT INTO child VALUES(1); END;",
        )
        .unwrap();
        assert!(!db.revoke(root, &root.sign_revocation(issuer).unwrap()));
        drop(db);
        assert_ne!(anchor.digest.get(), Some(empty_checkpoint()));
        assert_eq!(
            raw.query_row("SELECT count(*) FROM revoked", [], |r| r.get::<_, usize>(0))
                .unwrap(),
            0
        );
        let mut reopened = Authority::open(path, anchor).unwrap();
        assert!(
            reopened
                .answer(chain, gateway, root.id(), [3; 32], || Some(20))
                .is_none()
        );
    });
}

#[test]
fn failed_updates_block_refresh_and_signing_after_restart() {
    for (name, trigger) in [
        ("lostdenial", "AFTER INSERT ON revoked"),
        (
            "losttime",
            "AFTER UPDATE ON watermark WHEN NEW.observed_at=10000",
        ),
    ] {
        fixture(name, |path, anchor, chain, issuer, gateway| {
            let mut db = Authority::open(path, anchor).unwrap();
            let raw = rusqlite::Connection::open(path).unwrap();
            raw.execute_batch(&format!(
                "CREATE TRIGGER broken {trigger} BEGIN SELECT RAISE(FAIL,'blocked'); END;"
            ))
            .unwrap();
            let mut received = false;
            assert!(!db.admits_remote(
                chain,
                READ,
                &[READ],
                || Some(20),
                |link, c| {
                    received = true;
                    Some(if name == "lostdenial" {
                        Reply::Revoked(link.sign_revocation(issuer).unwrap())
                    } else {
                        live(link, gateway, c, 10000)
                    })
                }
            ));
            assert!(received);
            drop(db);
            raw.execute_batch("DROP TRIGGER broken").unwrap();
            let mut db = Authority::open(path, anchor).unwrap();
            assert!(
                !db.admits_remote(
                    chain,
                    READ,
                    &[READ],
                    || Some(20),
                    |link, c| Some(live(link, gateway, c, 20))
                ),
                "{name}"
            );
            assert!(
                db.answer(chain, gateway, chain.links()[0].id(), [1; 32], || Some(20))
                    .is_none()
            );
        });
    }
}

#[test]
fn busy_writer_before_denial_requires_resync() {
    fixture("busy", |path, anchor, chain, issuer, gateway| {
        let mut db = Authority::open(path, anchor).unwrap();
        let root = &chain.links()[0];
        let proof = root.sign_revocation(issuer).unwrap();
        let raw = rusqlite::Connection::open(path).unwrap();
        raw.execute_batch("BEGIN IMMEDIATE").unwrap();
        assert!(!db.revoke(root, &proof));
        drop(db);
        raw.execute_batch("ROLLBACK").unwrap();
        let mut reopened = Authority::open(path, anchor).unwrap();
        assert!(
            reopened
                .answer(chain, gateway, root.id(), [7; 32], || Some(20))
                .is_none()
        );
        assert!(!reopened.admits_remote(chain, READ, &[READ], || Some(20), |_, _| panic!()));
    });
}

#[test]
fn first_denial_write_failure_requires_resync() {
    fixture("firstwrite", |path, anchor, chain, issuer, gateway| {
        let mut db = Authority::open(path, anchor).unwrap();
        let root = &chain.links()[0];
        let raw = rusqlite::Connection::open(path).unwrap();
        raw.execute_batch("CREATE TRIGGER broken BEFORE INSERT ON revoking BEGIN SELECT RAISE(FAIL,'blocked'); END;").unwrap();
        assert!(!db.revoke(root, &root.sign_revocation(issuer).unwrap()));
        drop(db);
        raw.execute_batch("DROP TRIGGER broken").unwrap();
        let mut reopened = Authority::open(path, anchor).unwrap();
        assert!(
            reopened
                .answer(chain, gateway, root.id(), [7; 32], || Some(20))
                .is_none()
        );
        assert!(!reopened.admits_remote(
            chain,
            READ,
            &[READ],
            || Some(20),
            |link, c| Some(live(link, gateway, c, 20))
        ));
    });
}

#[test]
fn signer_checks_the_entire_path_at_response_time() {
    fixture("expiredchild", |path, anchor, chain, _, gateway| {
        let mut db = Authority::open(path, anchor).unwrap();
        let root = chain.links()[0].id();
        assert!(
            db.answer(chain, gateway, root, [1; 32], || Some(9999))
                .is_some()
        );
        assert!(
            db.answer(chain, gateway, root, [2; 32], || Some(10000))
                .is_none()
        );
    });
}

#[test]
fn failed_write_is_not_acknowledged() {
    fixture("write", |path, anchor, chain, issuer, _| {
        let mut db = Authority::open(path, anchor).unwrap();
        let root = &chain.links()[0];
        let proof = root.sign_revocation(issuer).unwrap();
        let raw = rusqlite::Connection::open(path).unwrap();
        raw.execute_batch("CREATE TRIGGER broken AFTER INSERT ON revoked BEGIN SELECT RAISE(FAIL,'blocked'); END;").unwrap();
        assert!(!db.revoke(root, &proof));
        assert_eq!(
            raw.query_row("SELECT count(*) FROM revoked", [], |r| r.get::<_, usize>(0))
                .unwrap(),
            0
        );
        raw.execute_batch("DROP TRIGGER broken").unwrap();
        assert!(db.revoke(root, &proof));
    });
}

#[test]
fn unknown_frozen_or_rotated_party_blocks_both_paths() {
    fixture("inactive-party", |path, anchor, chain, _, gateway| {
        let mut db = Authority::open(path, anchor).unwrap();
        let root = chain.links()[0].id();
        let parties: Vec<_> = anchor.epochs.borrow().keys().copied().collect();
        for id in parties {
            for state in [None, Some(Epoch::Frozen), Some(Epoch::Live(1))] {
                if let Some(state) = state {
                    anchor.epochs.borrow_mut().insert(id, state);
                } else {
                    anchor.epochs.borrow_mut().remove(&id);
                }
                assert!(
                    db.answer(chain, gateway, root, [1; 32], || panic!("sampled time"))
                        .is_none(),
                    "{id:?} at {state:?}"
                );
                assert!(!db.admits_remote(
                    chain,
                    READ,
                    &[READ],
                    || panic!("sampled time"),
                    |_, _| panic!("refreshed status")
                ));
                anchor.epochs.borrow_mut().insert(id, Epoch::Live(0));
            }
        }
        assert!(
            db.answer(chain, gateway, root, [2; 32], || Some(20))
                .is_some()
        );
    });
}

#[test]
fn epoch_change_while_answering_discards_live_proof() {
    fixture("rotate-signer", |path, anchor, chain, _, gateway| {
        let mut db = Authority::open(path, anchor).unwrap();
        let root = &chain.links()[0];
        let (context, _) = root.live_document([1; 32], 20).unwrap();
        let sampled = Cell::new(false);
        assert!(
            db.answer(chain, gateway, root.id(), [1; 32], || {
                sampled.set(true);
                anchor
                    .epochs
                    .borrow_mut()
                    .insert(context.signer, Epoch::Live(1));
                Some(20)
            })
            .is_none()
        );
        assert!(sampled.get());
    });
}

#[test]
fn epoch_change_during_last_refresh_blocks_admission() {
    fixture(
        "freeze-admission",
        |path, anchor, chain, issuer, gateway| {
            let mut db = Authority::open(path, anchor).unwrap();
            let root = &chain.links()[0];
            let id = root.parties()[0];
            let mut refreshed = 0;
            assert!(!db.admits_remote(
                chain,
                READ,
                &[READ],
                || Some(20),
                |link, challenge| {
                    let reply = live(link, gateway, challenge, 20);
                    refreshed += 1;
                    if link.id() != root.id() {
                        anchor.epochs.borrow_mut().insert(id, Epoch::Frozen);
                    }
                    Some(reply)
                }
            ));
            assert_eq!(refreshed, chain.links().len());
            assert!(db.revoke(root, &root.sign_revocation(issuer).unwrap()));
        },
    );
}
