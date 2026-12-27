use super::*;
use vis_crypto::{
    Algorithm, Material, SecretSeed,
    genesis::{
        Genesis, body,
        history::{Head, Record},
    },
    jws::{Context, Purpose, SigningPair},
};

struct Seal {
    id: IdentityId,
    head: Head,
}

impl Journal for Seal {
    fn current(&self, id: IdentityId, seal: Head) -> bool {
        id == self.id && seal == self.head
    }

    fn append(&mut self, id: IdentityId, prior: Head, next: Head, _: &Record) -> bool {
        if !self.current(id, prior) {
            return false;
        }
        self.head = next;
        true
    }
}

fn keys(seed: u8) -> SigningPair {
    SigningPair {
        ed: SecretSeed::import(Algorithm::Ed25519, Material::Seed, vec![seed; 32]).unwrap(),
        ml: SecretSeed::import(Algorithm::MlDsa65, Material::Seed, vec![seed; 32]).unwrap(),
    }
}

fn genesis(kind: Kind, root: &SigningPair, kit: &SigningPair) -> Genesis {
    let doc = body(
        kind,
        &root.public_keys().unwrap(),
        &kit.public_keys().unwrap(),
    )
    .unwrap();
    let id = IdentityId::from_genesis(&doc).unwrap();
    let ctx = Context {
        signer: id,
        epoch: 0,
        purpose: Purpose::Genesis,
    };
    let approval = root.sign(ctx, &doc).unwrap();
    let recovery = kit
        .sign(
            Context {
                purpose: Purpose::GenesisRecovery,
                ..ctx
            },
            &doc,
        )
        .unwrap();
    Genesis::verify(kind, id, &doc, &approval, &recovery).unwrap()
}

fn start(genesis: Genesis) -> (History, Seal) {
    let id = genesis.id();
    let seal = Seal {
        id,
        head: *id.as_bytes(),
    };
    (History::restore(genesis, [], &seal).unwrap(), seal)
}

#[test]
fn endpoint_move_keeps_the_pin_even_when_another_gateway_uses_the_same_address() {
    let root = keys(1);
    let (pinned, seal) = start(genesis(Kind::Gateway, &root, &keys(2)));
    let (other, other_seal) = start(genesis(Kind::Gateway, &keys(3), &keys(4)));
    let moved_address = "second.example:8443";
    let other_route = PeerRoute::new(other.id(), moved_address).unwrap();
    let mut route = PeerRoute::new(pinned.id(), "first.example:443").unwrap();
    route.replace_endpoint(moved_address).unwrap();
    let plan = route.resolve(&pinned, &seal).unwrap();
    let other_plan = other_route.resolve(&other, &other_seal).unwrap();
    assert_eq!(plan.endpoint, other_plan.endpoint);
    assert_eq!(plan.peer, pinned.id());
    assert_ne!(plan.peer, other_plan.peer);
    assert_eq!(
        plan.keys.ed.fingerprint(),
        root.public_keys().unwrap().ed.fingerprint()
    );
    assert!(matches!(
        route.resolve(&other, &other_seal),
        Err(RouteError::UnavailableAuthority)
    ));
}

#[test]
fn peer_must_be_a_gateway_with_current_unambiguous_authority() {
    let root = keys(1);
    let kit = keys(2);
    let (human, human_seal) = start(genesis(Kind::Human, &root, &kit));
    let not_a_gateway = PeerRoute::new(human.id(), "peer.example:443").unwrap();
    assert!(not_a_gateway.resolve(&human, &human_seal).is_err());

    let (mut current, mut seal) = start(genesis(Kind::Gateway, &root, &kit));
    let stale = History::restore(genesis(Kind::Gateway, &root, &kit), [], &seal).unwrap();
    let mut route = PeerRoute::new(current.id(), "first.example:443").unwrap();
    let next = keys(3);
    let first = current.sign(&seal, &root, &next, None).unwrap();
    let fork = current.sign(&seal, &root, &keys(4), None).unwrap();
    current.apply(&mut seal, &first).unwrap();
    route.replace_endpoint("second.example:443").unwrap();
    assert!(route.resolve(&stale, &seal).is_err());
    assert!(route.resolve(&current, &human_seal).is_err());
    let plan = route.resolve(&current, &seal).unwrap();
    assert_eq!(plan.peer, current.id());
    assert_eq!(plan.epoch, 1);
    let rotated = next.public_keys().unwrap();
    assert_eq!(plan.keys.ed.fingerprint(), rotated.ed.fingerprint());
    assert_eq!(plan.keys.ml.fingerprint(), rotated.ml.fingerprint());
    current.apply(&mut seal, &fork).unwrap();
    assert!(route.resolve(&current, &seal).is_err());
}

#[test]
fn addresses_do_not_accept_profile_fields_or_credential_carriers() {
    let (peer, seal) = start(genesis(Kind::Gateway, &keys(1), &keys(2)));
    let mut route = PeerRoute::new(peer.id(), "peer.example:443").unwrap();
    let original = Endpoint::parse("peer.example:443").unwrap();
    for input in [
        r#"{"host":"peer.example:443","name":"private","alias":"local","email":"private@example.invalid"}"#,
        "private@peer.example:443",
        "private%40peer.example:443",
        "peer.example:443/private",
        "peer.example:443?profile=private",
        "peer.example:443#private",
        "peer.example:443\\private",
        "https://peer.example:443",
        "peer.example:443\n",
        " peer.example:443",
    ] {
        assert_eq!(
            route.replace_endpoint(input),
            Err(RouteError::InvalidEndpoint)
        );
        assert!(PeerRoute::new(peer.id(), input).is_err());
        let plan = route.resolve(&peer, &seal).unwrap();
        assert_eq!(plan.endpoint, &original);
        assert_eq!(plan.peer, peer.id());
    }
}

#[test]
fn addresses_are_typed_and_have_no_fallback() {
    for address in ["192.0.2.1:443", "[2001:db8::1]:443"] {
        assert_eq!(
            Endpoint::parse(address),
            Some(Endpoint::Ip(address.parse().unwrap()))
        );
    }
    let expected = Endpoint::Dns {
        absolute_name: "peer.example.".to_owned(),
        port: 443,
    };
    assert_eq!(Endpoint::parse("Peer.Example.:443"), Some(expected));
    assert_eq!(
        Endpoint::parse("peer.example:443"),
        Endpoint::parse("Peer.Example.:443")
    );
    for input in [
        "",
        "peer.example",
        "peer.example:",
        "peer.example:0",
        "peer.example:+443",
        "peer.example:65536",
        ":443",
        "peer..example:443",
        "-peer.example:443",
        "peer-.example:443",
        "é.example:443",
        "127.000.0.1:443",
        "127.1:443",
        "2130706433:443",
        "0x7f000001:443",
        "2001:db8::1:443",
        "[fe80::1%25eth0]:443",
    ] {
        assert!(Endpoint::parse(input).is_none(), "{input:?}");
    }
    assert!(Endpoint::parse(&format!("{}.example:443", "a".repeat(64))).is_none());
}
