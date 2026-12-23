use super::{Home, Startup, disk, fs, with_host};
use vis_crypto::{
    Algorithm, IdentityId, Material, SecretSeed,
    genesis::{
        Genesis, Kind, body,
        history::{Head, History, Journal, Record},
    },
    jws::{Context, Purpose, SigningPair},
};
use vis_gateway_core::ports::identity::StoreError;

struct Seal(IdentityId);
impl Journal for Seal {
    fn current(&self, id: IdentityId, seal: Head) -> bool {
        self.0 == id && seal == *id.as_bytes()
    }
    fn append(&mut self, _: IdentityId, _: Head, _: Head, _: &Record) -> bool {
        false
    }
}

struct Client {
    history: History,
    proof: Vec<u8>,
}
impl Client {
    fn new(seed: u8, kind: Kind, gateway: IdentityId, secret: &[u8; 32]) -> Self {
        let pair = |a, b| SigningPair {
            ml: SecretSeed::import(Algorithm::MlDsa65, Material::Seed, vec![a; 32]).unwrap(),
            ed: SecretSeed::import(Algorithm::Ed25519, Material::Seed, vec![b; 32]).unwrap(),
        };
        let keys = pair(seed, 2);
        let backup = pair(3, 4);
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
        let genesis = Genesis::verify(
            kind,
            signer,
            &doc,
            &keys.sign(context(Purpose::Genesis), &doc).unwrap(),
            &backup
                .sign(context(Purpose::GenesisRecovery), &doc)
                .unwrap(),
        )
        .unwrap();
        let history = History::restore(genesis, [], &Seal(signer)).unwrap();
        let challenge = Startup::owner_challenge(gateway, secret).unwrap();
        let proof = keys
            .sign(context(Purpose::InstallationOwner), &challenge)
            .unwrap();
        Self { history, proof }
    }
    fn claim(&self, g: &Home, secret: &[u8; 32]) -> Result<(), StoreError> {
        with_host(g, None, false, |host| {
            host.claim_owner(
                &g.0,
                secret,
                &self.history,
                &Seal(self.history.id()),
                &self.proof,
            )
        })
    }
}

#[test]
fn only_verified_local_pins_assign_the_local_owner() {
    let g = Home::new("local-owner-g");
    let h = Home::new("local-owner-h");
    let owner = || with_host(&g, Some(&h), true, |host| host.installation_owner(&g.0));
    assert!(owner().is_err());
    let installed = disk(&g, Some(&h), true).unwrap();
    assert_eq!(owner().unwrap(), installed.owner.map(|id| *id.as_bytes()));
    assert!(with_host(&g, Some(&h), true, |host| host.invite_owner(&g.0)).is_err());
    assert!(with_host(&g, None, true, |host| host.invite_owner(&g.0)).is_err());
    fs::remove_file(h.0.join("identity.sealed")).unwrap();
    assert!(owner().is_err());
}

#[test]
fn the_public_gateway_identity_opens_only_from_its_installation() {
    let g = Home::new("gateway-genesis");
    let read = || with_host(&g, None, true, |host| host.gateway_genesis(&g.0));
    // First-use permission never creates an identity here.
    assert!(read().is_err());
    let id = disk(&g, None, true).unwrap().gateway;
    let genesis = read().unwrap();
    assert_eq!((genesis.id(), genesis.kind()), (id, Kind::Gateway));
    let elsewhere = with_host(&g, None, false, |host| {
        host.gateway_genesis(&g.0.join("other"))
    });
    assert!(elsewhere.is_err());
    fs::remove_file(g.0.join("identity.sealed")).unwrap();
    assert!(read().is_err());
}

#[test]
fn remote_upgrade_keeps_serving_but_cannot_assign_an_owner() {
    let g = Home::new("legacy-remote");
    let installation = disk(&g, None, true).unwrap();
    // STORE-08: remote tag zero, provider pin and gateway ID, no owner record.
    let mut legacy = vec![0];
    legacy.extend_from_slice(&installation.protection.gateway);
    legacy.extend_from_slice(installation.gateway.as_bytes());
    let pins = g.0.join("installation.pins");
    fs::write(&pins, &legacy).unwrap();
    let owner = g.0.join("installation.owner");
    fs::remove_file(&owner).unwrap();
    for first in [false, true] {
        assert_eq!(disk(&g, None, first).unwrap(), installation);
        assert!(with_host(&g, None, first, |host| host.installation_owner(&g.0)).is_err());
        assert!(with_host(&g, None, first, |host| host.invite_owner(&g.0)).is_err());
    }
    assert!(!owner.exists());
    assert_eq!(fs::read(pins).unwrap(), legacy);
}

#[test]
fn simultaneous_remote_claims_commit_exactly_one_human() {
    let g = Home::new("claim-race");
    let gateway = disk(&g, None, true).unwrap().gateway;
    let owner = || with_host(&g, None, false, |host| host.installation_owner(&g.0));
    let invite = || with_host(&g, None, true, |host| host.invite_owner(&g.0));
    assert_eq!(owner().unwrap(), None);
    let ticket = invite().unwrap();
    assert_eq!(format!("{ticket:?}"), "Invitation(..)");
    let secret = ticket.expose();
    assert!(invite().is_err());
    assert_eq!(owner().unwrap(), None);
    let a = Client::new(1, Kind::Human, gateway, secret);
    let b = Client::new(5, Kind::Human, gateway, secret);
    let barrier = std::sync::Barrier::new(2);
    let race = |c: &Client| {
        barrier.wait();
        c.claim(&g, secret).is_ok()
    };
    let winner = std::thread::scope(|s| {
        let other = s.spawn(|| race(&a));
        let won = race(&b);
        assert_ne!(other.join().unwrap(), won);
        if won { &b } else { &a }
    });
    assert!(invite().is_err());
    assert!(a.claim(&g, secret).is_err());
    assert!(b.claim(&g, secret).is_err());
    assert_eq!(disk(&g, None, true).unwrap().owner, None);
    assert_eq!(owner().unwrap(), Some(*winner.history.id().as_bytes()));
    let path = g.0.join("installation.owner");
    let saved = fs::read(&path).unwrap();
    fs::write(&path, [0; 65]).unwrap();
    assert!(owner().is_err());
    assert!(invite().is_err());
    fs::remove_file(path).unwrap();
    assert!(invite().is_err());
    assert!(winner.claim(&g, secret).is_err());
    assert!(disk(&g, None, true).is_err());
    assert_eq!(saved.len(), 65);
}

#[test]
fn neither_login_bearer_nor_invitation_alone_assigns_ownership() {
    let g = Home::new("remote-deny");
    let other = Home::new("remote-other");
    let invite = || with_host(&g, None, true, |host| host.invite_owner(&g.0));
    assert!(invite().is_err());
    let gateway = disk(&g, None, true).unwrap().gateway;
    let second = disk(&other, None, true).unwrap().gateway;
    let ticket = invite().unwrap();
    let secret = ticket.expose();
    let path = g.0.join("installation.owner");
    let pending = fs::read(&path).unwrap();
    assert!(!pending.windows(32).any(|w| w == secret));
    let a = Client::new(1, Kind::Human, gateway, secret);
    let bearer = [7; 32];
    assert!(a.claim(&g, &bearer).is_err());
    assert!(
        Client::new(1, Kind::Human, gateway, &bearer)
            .claim(&g, &bearer)
            .is_err()
    );
    assert!(
        Client::new(1, Kind::Human, second, secret)
            .claim(&g, secret)
            .is_err()
    );
    assert!(
        Client::new(1, Kind::Device, gateway, secret)
            .claim(&g, secret)
            .is_err()
    );
    with_host(&g, None, false, |host| {
        for invalid in [b"".as_slice(), b"Bearer legacy", br#"{"owner":true}"#] {
            assert!(
                host.claim_owner(&g.0, secret, &a.history, &Seal(a.history.id()), invalid)
                    .is_err()
            );
        }
        assert!(
            host.claim_owner(&g.0, secret, &a.history, &Seal(second), &a.proof)
                .is_err()
        );
        assert_eq!(host.installation_owner(&g.0)?, None);
        Ok(())
    })
    .unwrap();
    assert_eq!(fs::read(&path).unwrap(), pending);
    let next = g.0.join("installation.owner.next");
    fs::copy(&path, &next).unwrap();
    assert!(a.claim(&g, secret).is_err());
    fs::remove_file(next).unwrap();
    a.claim(&g, secret).unwrap();
}
