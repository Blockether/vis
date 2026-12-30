#[cfg(any(target_os = "macos", target_os = "linux"))]
pub(crate) mod personal;
mod picker;
#[cfg(any(target_os = "macos", target_os = "linux"))]
mod private_project;
mod purpose;
#[cfg(any(target_os = "macos", target_os = "linux"))]
mod removal;
#[cfg(any(target_os = "macos", target_os = "linux"))]
mod restart;
#[cfg(any(target_os = "macos", target_os = "linux"))]
mod session;
mod sse;
#[cfg(any(target_arch = "aarch64", target_arch = "x86_64"))]
mod worker;
use super::*;
use crate::client_proof::credentials::{
    Approved, Credential, Exchange, client, provision, restore_approval,
};
use std::sync::atomic::Ordering;
use vis_store_sqlite::credentials::{Anchor, Credentials, empty_seal};

#[cfg(any(target_os = "macos", target_os = "linux"))]
pub(crate) mod council {
    use super::*;
    use crate::client_proof::authority::{Authority, Client};
    use crate::client_proof::tests::verified_genesis;

    pub(crate) struct Clients<'a, const N: usize = 2> {
        auth: Authority<Host>,
        clients: [(Credential, Parties<'a>); N],
    }

    impl<const N: usize> Clients<'_, N> {
        pub(crate) fn client(&self, index: usize) -> Client<'_, impl Approved> {
            let (credential, parties) = &self.clients[index];
            Client {
                authority: &self.auth,
                credential,
                target: target(parties, Surface::Native),
                parties,
            }
        }
        pub(crate) fn login_again(&mut self, index: usize, seed: u8) {
            self.logout(index);
            let (credential, parties) = &mut self.clients[index];
            *credential = restart::login(&self.auth, parties, seed, 0, None);
        }

        pub(crate) fn logout(&self, index: usize) {
            self.auth.logout(&self.clients[index].0).unwrap();
        }
    }

    pub(crate) fn with_people(test: impl FnOnce(Clients<'_>, [vis_crypto::genesis::HumanId; 2])) {
        with_clients(|clients| {
            let people = [3, 7].map(|seed| {
                verified_genesis(Kind::Human, pair(seed), pair(seed + 1))
                    .human_id()
                    .unwrap()
            });
            for (index, person) in people.iter().enumerate() {
                assert_eq!(person.id(), clients.client(index).target.human);
            }
            test(clients, people);
        });
    }

    pub(crate) fn with_clients(test: impl FnOnce(Clients<'_>)) {
        enrolled([5, 9], test);
    }

    pub(crate) fn enrolled<const N: usize>(keys: [u8; N], test: impl FnOnce(Clients<'_, N>)) {
        let (_, dir) = crate::host::runtime::scratch::create("vis-council-").unwrap();
        std::fs::write(dir.join("host-slot"), empty_seal()).unwrap();
        let mut db = ledger(&dir).unwrap();
        let gateway = history(Kind::Gateway, 1, 2);
        let mut registry = host(&gateway);
        let humans = keys.map(|key| history(Kind::Human, key - 2, key - 1));
        let devices = keys.map(|key| history(Kind::Client, key, key + 1));
        let parties: [_; N] = std::array::from_fn(|i| {
            (
                keys[i],
                Parties {
                    gateway: &gateway,
                    human: &humans[i],
                    client: &devices[i],
                },
            )
        });
        for &(key, ref p) in &parties {
            let t = target(p, Surface::Native);
            let e = Enrollment::issue(t, [key; 32], p, &registry).unwrap();
            let human = sign(&e, t.human, key - 2, Purpose::ClientEnrollment);
            let proof = sign(&e, t.client, key, Purpose::ClientProof);
            e.finish(t, p, &mut registry, &human, &proof).unwrap();
            provision(&mut db, registry.rows.last().unwrap()).unwrap();
        }
        let auth = Authority::new(db, registry);
        let clients =
            parties.map(|(key, party)| (restart::login(&auth, &party, key, 0, None), party));
        test(Clients { auth, clients });
        std::fs::remove_dir_all(dir).unwrap();
    }
}

// Serial workers simulate a separate host slot. Never use a sibling file
// as the trusted anchor in a deployment.
struct Slot(std::path::PathBuf);

impl Anchor for Slot {
    fn current(&self, expected: Head) -> bool {
        std::fs::read(&self.0).is_ok_and(|bytes| bytes == expected)
    }
    fn advance(&mut self, expected: Head, next: Head) -> bool {
        !self.0.with_file_name("fail-advance").exists()
            && self.current(expected)
            && std::fs::write(&self.0, next).is_ok()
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
    provision(db, registry.rows.last().unwrap()).unwrap();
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
fn journal_ahead_of_ledger_blocks_both_client_histories() {
    use crate::client_proof::authority::Authority;
    let (_, dir) = crate::host::runtime::scratch::create("vis-auth-").unwrap();
    std::fs::write(dir.join("host-slot"), empty_seal()).unwrap();
    let mut db = ledger(&dir).unwrap();
    let gateway = history(Kind::Gateway, 1, 2);
    let human = history(Kind::Human, 3, 4);
    let old = history(Kind::Client, 5, 6);
    let mut live = history(Kind::Client, 5, 6);
    let mut registry = host(&gateway);
    let a = Parties {
        gateway: &gateway,
        human: &human,
        client: &old,
    };
    let t = enroll(&mut db, &mut registry, &a, 5);
    let rotation = live.sign(&registry, &pair(5), &pair(9), None).unwrap();
    let start = Exchange::issue(&db, t, &a, &registry, None).unwrap();
    let token = finish(start, &mut db, &a, &registry, 5).unwrap();
    let authority = Authority::new(db, registry);
    let fail = dir.join("fail-advance");
    std::fs::write(&fail, []).unwrap();
    assert!(authority.rotate(t, &mut live, &rotation).is_err());
    std::fs::remove_file(fail).unwrap();
    assert_ne!(old.heads(), live.heads());
    let b = Parties {
        gateway: &gateway,
        human: &human,
        client: &live,
    };
    for p in [&a, &b] {
        assert!(authority.issue(t, p, None).is_err());
        assert!(authority.dispatch(&token, t, p, || Ok(|| Ok(()))).is_err());
    }
    drop(authority);
    assert_eq!(
        ledger(&dir)
            .unwrap()
            .client_head(client(t).unwrap())
            .unwrap(),
        old.heads()[0]
    );
    std::fs::remove_dir_all(dir).unwrap();
}

#[cfg(any(target_os = "macos", target_os = "linux"))]
#[test]
fn reconcile_only_one_approved_rotation_after_restart() {
    for gap in [false, true] {
        reconcile_after_restart(gap);
    }
}

#[cfg(any(target_os = "macos", target_os = "linux"))]
fn reconcile_after_restart(gap: bool) {
    use crate::{client_proof::authority::Authority, identity_files::bootstrap::ClientLog};
    use std::{fs, os::unix::fs::DirBuilderExt};
    let (_, dir) = crate::host::runtime::scratch::create("vis-auth-").unwrap();
    let root = dir.join("log");
    fs::DirBuilder::new().mode(0o700).create(&root).unwrap();
    fs::write(dir.join("host-slot"), empty_seal()).unwrap();
    let mut db = ledger(&dir).unwrap();
    let gateway = history(Kind::Gateway, 1, 2);
    let human = history(Kind::Human, 3, 4);
    let old = history(Kind::Client, 5, 6);
    let other = history(Kind::Client, 7, 8);
    let mut registry = host(&gateway);
    let a = Parties {
        gateway: &gateway,
        human: &human,
        client: &old,
    };
    let b = Parties {
        client: &other,
        ..a
    };
    let t = enroll(&mut db, &mut registry, &a, 5);
    let u = enroll(&mut db, &mut registry, &b, 7);
    let c = client(t).unwrap();
    let mut login = |target, parties: &Parties<'_>, seed| {
        let pending = Exchange::issue(&db, target, parties, &registry, None).unwrap();
        finish(pending, &mut db, parties, &registry, seed).unwrap()
    };
    let original = login(t, &a, 5);
    let unrelated = login(u, &b, 7);
    let generation = db.generation(c, None).unwrap();
    drop(db);
    let open = || {
        ClientLog::open(
            &root,
            t.gateway,
            super::super::verified_genesis(Kind::Client, pair(5), pair(6)),
        )
        .unwrap()
    };
    ClientLog::provision(&root, t.gateway, t.client).unwrap();
    let mut log = open();
    let mut live = history(Kind::Client, 5, 6);
    let r = live.sign(&registry, &pair(5), &pair(9), None).unwrap();
    log.rotate(|| &r).unwrap();
    drop(log);
    let log = open();
    let stale = Authority::new(ledger(&dir).unwrap(), registry);
    assert!(stale.reconcile(t, &log).is_err());
    drop(stale);
    let restore = || {
        let db = ledger(&dir).unwrap();
        let mut registry = host(&gateway);
        for (target, parties) in [(t, &a), (u, &b)] {
            let row = restore_approval(&db, target, parties, &registry).unwrap();
            registry.insert(&row).unwrap();
        }
        (db, registry)
    };
    let (db, mut missing) = restore();
    let mut unreserved = history(Kind::Client, 5, 6);
    unreserved.apply(&mut missing, &r).unwrap();
    let key = *r.change.identity.ed.fingerprint().as_bytes();
    assert_eq!(missing.rows[0].components.remove(&key), Some(t.client));
    assert!(log.history().unwrap().active(&missing).is_some());
    assert_eq!(missing.key_owner(key), Ok(None));
    let incomplete = Authority::new(db, missing);
    assert!(incomplete.reconcile(t, &log).is_err());
    drop(incomplete);
    let (db, mut registry) = restore();
    live.apply(&mut registry, &r).unwrap();
    let authority = Authority::new(db, registry);
    let current = Parties {
        client: log.history().unwrap(),
        ..a
    };
    assert!(authority.reconcile(u, &log).is_err());
    let fail = dir.join("fail-advance");
    fs::write(&fail, []).unwrap();
    assert!(authority.reconcile(t, &log).is_err());
    assert!(authority.issue(t, &current, None).is_err());
    fs::remove_file(fail).unwrap();
    authority.reconcile(t, &log).unwrap();
    authority.reconcile(t, &log).unwrap();
    assert!(authority.issue(t, &a, None).is_err());
    assert!(authority.issue(t, &current, Some(&original)).is_err());
    authority.issue(t, &current, None).unwrap();
    authority
        .dispatch(&unrelated, u, &b, || Ok(|| Ok(())))
        .unwrap();
    drop(authority);
    let (db, mut registry) = restore();
    assert_eq!(db.generation(c, None).unwrap(), generation + 1);
    assert_eq!(db.rotations(c).unwrap().len(), 1);
    let mut replay = history(Kind::Client, 5, 6);
    replay.apply(&mut registry, &r).unwrap();
    let mut log = log;
    if gap {
        for seed in [9, 10] {
            let next = replay
                .sign(&registry, &pair(seed), &pair(seed + 1), None)
                .unwrap();
            log.rotate(|| &next).unwrap();
            replay.apply(&mut registry, &next).unwrap();
        }
    }
    let authority = Authority::new(db, registry);
    if gap {
        assert!(authority.reconcile(t, &log).is_err());
    } else {
        authority.reconcile(t, &log).unwrap();
    }
    authority.revoke(t).unwrap();
    assert!(authority.reconcile(t, &log).is_err());
    authority
        .dispatch(&unrelated, u, &b, || Ok(|| Ok(())))
        .unwrap();
    drop(authority);
    drop(log);
    fs::remove_dir_all(dir).unwrap();
}

#[test]
fn dispatch_excludes_rotation_logout_and_revocation() {
    use crate::client_proof::authority::Authority;
    let (_, dir) = crate::host::runtime::scratch::create("vis-auth-").unwrap();
    std::fs::write(dir.join("host-slot"), empty_seal()).unwrap();
    let mut db = ledger(&dir).unwrap();
    let gateway = history(Kind::Gateway, 1, 2);
    let human = history(Kind::Human, 3, 4);
    let old = history(Kind::Client, 5, 6);
    let mut live = history(Kind::Client, 5, 6);
    let mut registry = host(&gateway);
    let a = Parties {
        gateway: &gateway,
        human: &human,
        client: &old,
    };
    let t = enroll(&mut db, &mut registry, &a, 5);
    let rotation = live.sign(&registry, &pair(5), &pair(9), None).unwrap();
    let authority = Authority::new(db, registry);
    let sign = |e: &Exchange, seed, epoch| {
        pair(seed)
            .sign(
                Context {
                    signer: t.client,
                    epoch,
                    purpose: Purpose::ClientProof,
                },
                e.document().unwrap(),
            )
            .unwrap()
    };
    let start = authority.issue(t, &a, None).unwrap();
    let proof = sign(&start, 5, 0);
    let token = authority.finish(start, t, &a, &proof).unwrap();
    for monotonic in [true, false] {
        let prepared = std::sync::atomic::AtomicBool::new(false);
        let result = authority.dispatch_with_clock(
            &token,
            t,
            &a,
            || {
                prepared.store(true, Ordering::SeqCst);
                Ok(|| -> Result<(), Invalid> { panic!("expired commit") })
            },
            || {
                assert!(prepared.load(Ordering::SeqCst));
                let late = Duration::from_secs(360);
                let now = crate::client_proof::credentials::ticks()?;
                if monotonic {
                    Ok((SystemTime::now(), now + 360_000))
                } else {
                    Ok((SystemTime::now() + late, now))
                }
            },
        );
        assert!(prepared.load(Ordering::SeqCst));
        assert!(result.is_err());
    }
    // Wall expiry is sticky for this ticket. Refresh before testing exclusion
    // so the rotation below is what invalidates the pending exchange.
    assert!(authority.dispatch(&token, t, &a, || Ok(|| Ok(()))).is_err());
    let refresh = authority.issue(t, &a, Some(&token)).unwrap();
    let proof = sign(&refresh, 5, 0);
    let token = authority.finish(refresh, t, &a, &proof).unwrap();
    let pending = authority.issue(t, &a, Some(&token)).unwrap();
    let pending_proof = sign(&pending, 5, 0);
    let result = authority.dispatch(&token, t, &a, || {
        assert!(authority.logout(&token).is_err());
        std::thread::scope(|scope| {
            scope
                .spawn(|| {
                    assert!(authority.rotate(t, &mut live, &rotation).is_err());
                    assert!(authority.revoke(t).is_err());
                })
                .join()
                .unwrap();
        });
        Ok(|| {
            assert!(authority.revoke(t).is_err());
            Ok(42)
        })
    });
    assert_eq!(result, Ok(42));
    authority.rotate(t, &mut live, &rotation).unwrap();
    assert!(authority.finish(pending, t, &a, &pending_proof).is_err());
    assert!(
        authority
            .dispatch(&token, t, &a, || Ok(|| -> Result<(), Invalid> {
                panic!("stale dispatch")
            }))
            .is_err()
    );
    let b = Parties {
        gateway: &gateway,
        human: &human,
        client: &live,
    };
    let login = authority.issue(t, &b, None).unwrap();
    let proof = sign(&login, 9, 1);
    let active = authority.finish(login, t, &b, &proof).unwrap();
    authority
        .dispatch(&active, t, &b, || Ok(|| Ok(())))
        .unwrap();
    let delayed = authority.issue(t, &b, Some(&active)).unwrap();
    let delayed_proof = sign(&delayed, 9, 1);
    assert!(
        authority
            .dispatch_with_clock(
                &active,
                t,
                &b,
                || Ok(|| Ok(())),
                || Ok((
                    SystemTime::now() + Duration::from_secs(86_401),
                    crate::client_proof::credentials::ticks()?,
                ))
            )
            .is_err()
    );
    assert!(authority.finish(delayed, t, &b, &delayed_proof).is_err());
    let login = authority.issue(t, &b, None).unwrap();
    let proof = sign(&login, 9, 1);
    let active = authority.finish(login, t, &b, &proof).unwrap();
    authority.logout(&active).unwrap();
    assert!(
        authority
            .dispatch(&active, t, &b, || Ok(|| Ok(())))
            .is_err()
    );
    authority.revoke(t).unwrap();
    assert!(authority.issue(t, &b, None).is_err());
    drop(authority);
    std::fs::remove_dir_all(dir).unwrap();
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
    db.rotate(c, &first, &rotation).unwrap();
    let a = Parties {
        gateway: &gateway,
        human: &human,
        client: &first,
    };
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
    assert!(provision(&mut db, &registry.rows[0]).is_err());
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
    let t = target(&a, Surface::Native);
    assert!(Exchange::issue(&db, t, &a, &registry, None).is_err());
    assert!(restore_approval(&db, target(&a, Surface::Browser), &a, &registry).is_err());
    let changed = Target {
        client_purpose: ClientPurpose::Service,
        ..t
    };
    assert!(restore_approval(&db, changed, &a, &registry).is_err());
    let row = restore_approval(&db, t, &a, &registry).unwrap();
    registry.insert(&row).unwrap();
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
            if phase == "rotate" {
                let mut r = first.sign(&registry, &pair(5), &pair(9), None).unwrap();
                assert!(db.rotate(c, &first, &r).is_err());
                first.apply(&mut registry, &r).unwrap();
                r.approval[0] ^= 1;
                assert!(db.rotate(c, &first, &r).is_err());
                r.approval[0] ^= 1;
                db.rotate(c, &first, &r).unwrap();
                assert!(db.rotate(c, &first, &r).is_err());
                let next = first.sign(&registry, &pair(9), &pair(10), None).unwrap();
                first.apply(&mut registry, &next).unwrap();
                db.rotate(c, &first, &next).unwrap();
            } else {
                assert!(issue().is_err());
                let mut rotations = db.rotations(c).unwrap();
                assert_eq!(rotations.len(), 2);
                let next = rotations.pop().unwrap();
                assert!(first.apply(&mut registry, &next).is_err());
                let mut r = rotations.pop().unwrap();
                r.approval[0] ^= 1;
                assert!(first.apply(&mut registry, &r).is_err());
                r.approval[0] ^= 1;
                first.apply(&mut registry, &r).unwrap();
                let partial = Parties {
                    gateway: &gateway,
                    human: &human,
                    client: &first,
                };
                assert!(Exchange::issue(&db, t, &partial, &registry, None).is_err());
                first.apply(&mut registry, &next).unwrap();
            }
            let a = Parties {
                gateway: &gateway,
                human: &human,
                client: &first,
            };
            let pending = Exchange::issue(&db, t, &a, &registry, None);
            if phase == "denied" {
                assert!(pending.is_err());
                assert!(provision(&mut db, &row).is_err());
                return;
            }
            assert!(finish(pending.unwrap(), &mut db, &a, &registry, 5).is_err());
            let expected = if phase == "rotate" { 7 } else { 8 };
            assert_eq!(db.generation(c, None).unwrap(), expected);
            let next = Exchange::issue(&db, t, &a, &registry, None).unwrap();
            let active = finish(next, &mut db, &a, &registry, 10).unwrap();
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
    assert!(restore_approval(&db, t, &b, &host(&gateway)).is_err());
    let login = Exchange::issue(&db, u, &b, &registry, None).unwrap();
    let unrelated = finish(login, &mut db, &b, &registry, 7).unwrap();
    drop(db);
    for (phase, expected) in [
        ("refresh", Some(3)),
        ("logout", Some(5)),
        ("rotate", Some(8)),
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
