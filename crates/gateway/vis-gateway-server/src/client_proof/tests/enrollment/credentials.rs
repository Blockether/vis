use super::*;
use crate::client_proof::credentials::{Approved, Credential, Exchange, client};
use vis_store_sqlite::credentials::{Anchor, Credentials, empty_seal};

// Serial workers simulate a separate host slot. Never use a sibling file
// as the trusted anchor in a deployment.
struct Slot(std::path::PathBuf);

impl Anchor for Slot {
    fn current(&self, expected: Head) -> bool {
        std::fs::read(&self.0).is_ok_and(|bytes| bytes == expected)
    }
    fn advance(&mut self, expected: Head, next: Head) -> bool {
        self.current(expected) && std::fs::write(&self.0, next).is_ok()
    }
}

fn ledger(dir: &std::path::Path) -> vis_store_sqlite::Result<Credentials> {
    Credentials::open(dir, Slot(dir.join("host-slot")))
}

impl Approved for Host {
    fn approved(&self, id: IdentityId) -> Result<Target, Invalid> {
        self.rows
            .iter()
            .find(|r| r.target.client == id)
            .map(|r| r.target)
            .ok_or(Invalid)
    }
}

fn enroll(db: &mut Credentials, registry: &mut Host, parties: &Parties<'_>, seed: u8) -> Target {
    let t = approve(registry, parties, seed);
    db.provision(client(t).unwrap()).unwrap();
    t
}

fn approve(registry: &mut Host, parties: &Parties<'_>, seed: u8) -> Target {
    let t = target(parties, Surface::Native);
    let e = Enrollment::issue(t, [seed; 32], parties, registry).unwrap();
    let human = sign(&e, t.human, 3, Purpose::ClientEnrollment);
    let proof = sign(&e, t.client, seed, Purpose::ClientProof);
    e.finish(t, parties, registry, &human, &proof).unwrap();
    t
}

fn finish(
    exchange: Exchange,
    db: &mut Credentials,
    p: &Parties<'_>,
    registry: &Host,
    seed: u8,
) -> Result<Credential, Invalid> {
    let t = target(p, Surface::Native);
    let proof = pair(seed).sign(
        Context {
            signer: t.client,
            epoch: p.client.active(registry).unwrap().0,
            purpose: Purpose::ClientProof,
        },
        exchange.document()?,
    )?;
    exchange.finish(db, t, p, registry, &proof)
}

#[test]
fn refresh_logout_rotation_and_revocation_survive_reopen_per_client() {
    let (_, dir) = crate::host::runtime::scratch::create("vis-auth-").unwrap();
    std::fs::write(dir.join("host-slot"), empty_seal()).unwrap();
    let open = || ledger(&dir).unwrap();
    let mut db = open();
    let gateway = history(Kind::Gateway, 1, 2);
    let human = history(Kind::Human, 3, 4);
    let mut first = history(Kind::Client, 5, 6);
    let other = history(Kind::Client, 7, 8);
    let mut registry = host(&gateway);
    let a = Parties {
        gateway: &gateway,
        human: &human,
        client: &first,
    };
    let b = Parties {
        gateway: &gateway,
        human: &human,
        client: &other,
    };
    let t = enroll(&mut db, &mut registry, &a, 5);
    let u = enroll(&mut db, &mut registry, &b, 7);
    let login = |db: &mut Credentials, p: &Parties<'_>, host: &Host, seed| {
        let pending = Exchange::issue(db, target(p, Surface::Native), p, host, None).unwrap();
        finish(pending, db, p, host, seed).unwrap()
    };
    let unrelated = login(&mut db, &b, &registry, 7);
    let original = login(&mut db, &a, &registry, 5);
    assert_eq!(format!("{original:?}"), "Credential(..)");
    assert!(original.validate(&db, u, &b, &registry).is_err());
    assert!(Exchange::issue(&db, u, &b, &registry, Some(&original)).is_err());
    drop(db);
    let mut db = open();
    original.validate(&db, t, &a, &registry).unwrap();
    let c = client(t).unwrap();
    let generation = db.generation(c, None).unwrap();
    assert!(db.replace(c, generation, None, || false).is_err());
    original.validate(&db, t, &a, &registry).unwrap();
    registry.offline = true;
    assert!(original.validate(&db, t, &a, &registry).is_err());
    registry.offline = false;
    let renew = || Exchange::issue(&db, t, &a, &registry, Some(&original)).unwrap();
    let (one, two) = (renew(), renew());
    let fresh = finish(one, &mut db, &a, &registry, 5).unwrap();
    assert!(finish(two, &mut db, &a, &registry, 5).is_err());
    assert!(original.logout(&mut db).is_err());
    assert!(original.validate(&db, t, &a, &registry).is_err());
    let pending = Exchange::issue(&db, t, &a, &registry, Some(&fresh)).unwrap();
    fresh.logout(&mut db).unwrap();
    assert!(finish(pending, &mut db, &a, &registry, 5).is_err());
    drop(db);
    let mut db = open();
    assert!(fresh.validate(&db, t, &a, &registry).is_err());
    assert!(Exchange::issue(&db, t, &a, &registry, Some(&fresh)).is_err());
    unrelated.validate(&db, u, &b, &registry).unwrap();
    let prior = login(&mut db, &a, &registry, 5);
    let rotation = first.sign(&registry, &pair(5), &pair(9), None).unwrap();
    first.apply(&mut registry, &rotation).unwrap();
    let a = Parties {
        gateway: &gateway,
        human: &human,
        client: &first,
    };
    for key in first.key_fingerprints() {
        registry.rows[0].components.insert(key, t.client);
    }
    drop(db);
    let mut db = open();
    assert!(prior.validate(&db, t, &a, &registry).is_err());
    assert!(Exchange::issue(&db, t, &a, &registry, Some(&prior)).is_err());
    let rotated = login(&mut db, &a, &registry, 9);
    rotated.validate(&db, t, &a, &registry).unwrap();
    let pending = Exchange::issue(&db, t, &a, &registry, None).unwrap();
    let file = dir.join("client-credentials.sqlite");
    let backup = std::fs::read(&file).unwrap();
    db.revoke(client(t).unwrap()).unwrap();
    assert!(finish(pending, &mut db, &a, &registry, 9).is_err());
    drop(db);
    let mut db = open();
    assert!(db.provision(client(t).unwrap()).is_err());
    assert!(rotated.validate(&db, t, &a, &registry).is_err());
    assert!(Exchange::issue(&db, t, &a, &registry, None).is_err());
    unrelated.validate(&db, u, &b, &registry).unwrap();
    drop(db);
    let slot = dir.join("host-slot");
    let current = std::fs::read(&slot).unwrap();
    let mut db = open();
    std::fs::remove_file(&slot).unwrap();
    assert!(unrelated.validate(&db, u, &b, &registry).is_err());
    assert!(db.revoke(client(u).unwrap()).is_err());
    drop(db);
    assert!(ledger(&dir).is_err());
    std::fs::write(slot, current).unwrap();
    unrelated.validate(&open(), u, &b, &registry).unwrap();
    std::fs::write(file, backup).unwrap();
    assert!(ledger(&dir).is_err());
    std::fs::remove_dir_all(dir).unwrap();
}

// Public test data only. Bind the stored approval to the pinned genesis keys.
// This fixture has no rollback protection and is not a host authority.
fn snapshot(row: &Registration) -> Vec<u8> {
    let t = row.target;
    let keys: Vec<_> = row
        .components
        .iter()
        .map(|(key, owner)| (key, owner.as_bytes()))
        .collect();
    serde_json::to_vec(&(
        t.gateway.as_bytes(),
        t.human.as_bytes(),
        t.client.as_bytes(),
        t.surface,
        row.gateway_epoch,
        row.human_epoch,
        row.client_epoch,
        keys,
    ))
    .unwrap()
}

fn restore_approval(bytes: &[u8], p: &Parties<'_>, registry: &mut Host) -> Result<Target, Invalid> {
    let target = target(p, Surface::Native);
    let mut components = std::collections::BTreeMap::new();
    for id in [p.gateway, p.human, p.client] {
        for key in id.key_fingerprints() {
            if components.insert(key, id.id()).is_some() {
                return Err(Invalid);
            }
        }
    }
    let row = Registration {
        target,
        gateway_epoch: 0,
        human_epoch: 0,
        client_epoch: 0,
        components,
    };
    if snapshot(&row) != bytes {
        return Err(Invalid);
    }
    registry.insert(&row)?;
    Ok(target)
}

fn rotation_record(bytes: &[u8]) -> Record {
    let (parents, epoch, approval, possession) = serde_json::from_slice(bytes).unwrap();
    Record {
        change: vis_crypto::genesis::history::Change {
            parents,
            epoch,
            identity: pair(9).public_keys().unwrap(),
            recovery: None,
        },
        approval,
        possession,
        recovery_possession: None,
    }
}

fn worker_ledger(dir: &std::path::Path, gateway: IdentityId) -> Credentials {
    #[cfg(any(target_os = "macos", target_os = "linux"))]
    {
        let slot =
            crate::identity_files::bootstrap::CredentialAnchor::open(&dir.join("anchor"), gateway)
                .unwrap();
        Credentials::open(&dir.join("ledger"), slot).unwrap()
    }
    #[cfg(not(any(target_os = "macos", target_os = "linux")))]
    {
        let _ = gateway;
        ledger(dir).unwrap()
    }
}

fn worker(phase: &str, dir: &std::path::Path) {
    let gateway = history(Kind::Gateway, 1, 2);
    let mut db = worker_ledger(dir, gateway.id());
    let human = history(Kind::Human, 3, 4);
    let mut first = history(Kind::Client, 5, 6);
    let mut registry = host(&gateway);
    let a = Parties {
        gateway: &gateway,
        human: &human,
        client: &first,
    };
    let saved = std::fs::read(dir.join("approval")).unwrap();
    assert!(restore_approval(&saved[..saved.len() - 1], &a, &mut registry).is_err());
    assert!(Exchange::issue(&db, target(&a, Surface::Native), &a, &registry, None).is_err());
    let t = restore_approval(&saved, &a, &mut registry).unwrap();
    let c = client(t).unwrap();
    let issue = || Exchange::issue(&db, t, &a, &registry, None);
    match phase {
        "refresh" => {
            assert_eq!(db.generation(c, None).unwrap(), 1);
            let login = finish(issue().unwrap(), &mut db, &a, &registry, 5).unwrap();
            let renew = Exchange::issue(&db, t, &a, &registry, Some(&login)).unwrap();
            let fresh = finish(renew, &mut db, &a, &registry, 5).unwrap();
            assert!(login.validate(&db, t, &a, &registry).is_err());
            fresh.validate(&db, t, &a, &registry).unwrap();
        }
        "logout" => {
            assert_eq!(db.generation(c, None).unwrap(), 3);
            let login = finish(issue().unwrap(), &mut db, &a, &registry, 5).unwrap();
            login.logout(&mut db).unwrap();
        }
        "rotate" | "revoke" | "denied" => {
            let path = dir.join("rotation");
            if phase == "rotate" {
                let r = first.sign(&registry, &pair(5), &pair(9), None).unwrap();
                let bytes = serde_json::to_vec(&(
                    r.change.parents,
                    r.change.epoch,
                    r.approval,
                    r.possession,
                ))
                .unwrap();
                std::fs::write(&path, bytes).unwrap();
            }
            let saved = std::fs::read(path).unwrap();
            let mut bad = rotation_record(&saved);
            bad.approval[0] ^= 1;
            assert!(first.apply(&mut registry, &bad).is_err());
            first
                .apply(&mut registry, &rotation_record(&saved))
                .unwrap();
            for key in first.key_fingerprints() {
                registry.rows[0].components.insert(key, t.client);
            }
            let a = Parties {
                gateway: &gateway,
                human: &human,
                client: &first,
            };
            let pending = Exchange::issue(&db, t, &a, &registry, None);
            if phase == "denied" {
                assert!(pending.is_err());
                assert!(db.provision(c).is_err());
                return;
            }
            assert!(finish(pending.unwrap(), &mut db, &a, &registry, 5).is_err());
            let expected = if phase == "rotate" { 5 } else { 6 };
            assert_eq!(db.generation(c, None).unwrap(), expected);
            let next = Exchange::issue(&db, t, &a, &registry, None).unwrap();
            let active = finish(next, &mut db, &a, &registry, 9).unwrap();
            active.validate(&db, t, &a, &registry).unwrap();
            if phase == "revoke" {
                db.revoke(c).unwrap();
                assert!(active.validate(&db, t, &a, &registry).is_err());
            }
        }
        _ => panic!("unknown worker phase"),
    }
}

#[test]
fn credential_ledger_across_processes() {
    use std::{env, process::Command};
    const PHASE: &str = "VIS_TEST_CREDENTIAL_PHASE";
    if let Ok(phase) = env::var(PHASE) {
        let dir = env::current_dir().unwrap();
        assert_eq!(env::var_os("VIS_HOME").unwrap(), dir);
        assert_eq!(
            std::fs::read_to_string(dir.join("worker-phase")).unwrap(),
            phase
        );
        worker(&phase, &dir);
        return;
    }
    let (_, dir) = crate::host::runtime::scratch::create("vis-auth-").unwrap();
    let dir = dir.canonicalize().unwrap();
    let gateway = history(Kind::Gateway, 1, 2);
    let human = history(Kind::Human, 3, 4);
    let first = history(Kind::Client, 5, 6);
    let other = history(Kind::Client, 7, 8);
    let mut registry = host(&gateway);
    let a = Parties {
        gateway: &gateway,
        human: &human,
        client: &first,
    };
    let b = Parties {
        gateway: &gateway,
        human: &human,
        client: &other,
    };
    #[cfg(any(target_os = "macos", target_os = "linux"))]
    {
        use std::os::unix::fs::DirBuilderExt;
        for name in ["anchor", "ledger"] {
            std::fs::DirBuilder::new()
                .mode(0o700)
                .create(dir.join(name))
                .unwrap();
        }
        crate::identity_files::bootstrap::CredentialAnchor::provision(
            &dir.join("anchor"),
            gateway.id(),
        )
        .unwrap();
    }
    #[cfg(not(any(target_os = "macos", target_os = "linux")))]
    std::fs::write(dir.join("host-slot"), empty_seal()).unwrap();
    let mut db = worker_ledger(&dir, gateway.id());
    let t = enroll(&mut db, &mut registry, &a, 5);
    let u = enroll(&mut db, &mut registry, &b, 7);
    let saved = snapshot(&registry.rows[0]);
    assert!(restore_approval(&saved, &b, &mut host(&gateway)).is_err());
    std::fs::write(dir.join("approval"), saved).unwrap();
    let login = Exchange::issue(&db, u, &b, &registry, None).unwrap();
    let unrelated = finish(login, &mut db, &b, &registry, 7).unwrap();
    drop(db);
    for (phase, expected) in [
        ("refresh", Some(3)),
        ("logout", Some(5)),
        ("rotate", Some(6)),
        ("revoke", None),
        ("denied", None),
    ] {
        #[cfg(any(target_os = "macos", target_os = "linux"))]
        if phase == "revoke" {
            std::fs::copy(
                dir.join("ledger/client-credentials.sqlite"),
                dir.join("backup"),
            )
            .unwrap();
        }
        std::fs::write(dir.join("worker-phase"), phase).unwrap();
        let output = Command::new(env::current_exe().unwrap())
            .args([
                "--exact",
                "client_proof::tests::enrollment::credentials::credential_ledger_across_processes",
            ])
            .env_clear()
            .current_dir(&dir)
            .env("HOME", &dir)
            .env("VIS_HOME", &dir)
            .env("TMPDIR", &dir)
            .env(PHASE, phase)
            .output()
            .unwrap();
        assert!(
            output.status.success() && String::from_utf8_lossy(&output.stdout).contains("1 passed"),
            "{phase}: {output:?}"
        );
        let db = worker_ledger(&dir, gateway.id());
        assert_eq!(db.generation(client(t).unwrap(), None).ok(), expected);
        unrelated.validate(&db, u, &b, &registry).unwrap();
    }
    #[cfg(any(target_os = "macos", target_os = "linux"))]
    {
        std::fs::copy(
            dir.join("backup"),
            dir.join("ledger/client-credentials.sqlite"),
        )
        .unwrap();
        let slot = crate::identity_files::bootstrap::CredentialAnchor::open(
            &dir.join("anchor"),
            gateway.id(),
        )
        .unwrap();
        assert!(Credentials::open(&dir.join("ledger"), slot).is_err());
    }
    std::fs::remove_dir_all(dir).unwrap();
}
