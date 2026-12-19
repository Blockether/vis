use super::*;
use crate::client_proof::credentials::{Approved, Credential, Exchange, client};
use vis_store_sqlite::credentials::Credentials;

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
    let t = target(parties, Surface::Native);
    let e = Enrollment::issue(t, [seed; 32], parties, registry).unwrap();
    let human = sign(&e, t.human, 3, Purpose::ClientEnrollment);
    let proof = sign(&e, t.client, seed, Purpose::ClientProof);
    e.finish(t, parties, registry, &human, &proof).unwrap();
    db.provision(client(t).unwrap()).unwrap();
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
    let open = || Credentials::open(&dir).unwrap();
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
    db.revoke(client(t).unwrap()).unwrap();
    assert!(finish(pending, &mut db, &a, &registry, 9).is_err());
    drop(db);
    let mut db = open();
    assert!(db.provision(client(t).unwrap()).is_err());
    assert!(rotated.validate(&db, t, &a, &registry).is_err());
    assert!(Exchange::issue(&db, t, &a, &registry, None).is_err());
    unrelated.validate(&db, u, &b, &registry).unwrap();
    drop(db);
    std::fs::remove_dir_all(dir).unwrap();
}
