use super::{READ, grant, party};
use base64ct::{Base64UrlUnpadded as Url, Encoding};
use vis_crypto::{
    delegation::{ChainPolicy, Grant},
    genesis::{Genesis, Kind},
};

fn child<'a>(issuer: &'a Genesis, subject: &'a Genesis, gateway: &'a Genesis) -> Grant<'a> {
    Grant {
        nonce: [2; 32],
        depth: 1,
        rights: &[READ],
        ..grant(issuer, subject, gateway)
    }
}

#[test]
fn verify_every_hop_and_pin_both_ends() {
    let (a, ka) = party(1, Kind::Human);
    let (b, kb) = party(5, Kind::Device);
    let (c, kc) = party(9, Kind::Client);
    let (d, _) = party(13, Kind::Client);
    let (g, _) = party(17, Kind::Gateway);
    let policy = ChainPolicy {
        root: &a,
        gateway: &g,
        max_depth: 2,
    };
    let first = grant(&a, &b, &g);
    let w1 = first.issue(&ka, 10, None).unwrap();
    let p1 = first.verify(&w1, 10, None).unwrap();
    let second = child(&b, &c, &g);
    let w2 = second.issue(&kb, 10, Some(&p1)).unwrap();
    let p2 = second.verify(&w2, 10, Some(&p1)).unwrap();
    let last = Grant {
        depth: 0,
        rights: &[super::Right {
            delegable: false,
            ..READ
        }],
        nonce: [3; 32],
        ..grant(&c, &d, &g)
    };
    let w3 = last.issue(&kc, 10, Some(&p2)).unwrap();
    let path = [
        (first, w1.as_slice()),
        (second, w2.as_slice()),
        (last, w3.as_slice()),
    ];
    let chain = policy.verify(&d, 49, &path).unwrap();
    let local = [READ, super::WRITE];
    assert!(chain.covers(
        49,
        super::Right {
            delegable: false,
            ..READ
        },
        &local
    ));
    assert!(!chain.covers(49, READ, &local));
    assert!(!chain.covers(49, super::WRITE, &local));
    let ids: Vec<_> = chain.links().iter().map(|link| link.id()).collect();
    let p3 = last.verify(&w3, 49, Some(&p2)).unwrap();
    assert_eq!(ids, [p1.id(), p2.id(), p3.id()]);
    assert!(policy.verify(&d, 50, &path).is_err());
    assert!(policy.verify(&d, 9, &path).is_err());
    assert!(policy.verify(&d, 10, &[]).is_err());
    assert!(policy.verify(&c, 10, &path).is_err());
    assert!(policy.verify(&d, 10, &path[..2]).is_err());
    assert!(policy.verify(&d, 10, &[path[0], path[2]]).is_err());
    let other = ChainPolicy { root: &b, ..policy };
    assert!(other.verify(&d, 10, &path).is_err());
    assert!(other.verify(&d, 10, &path[1..]).is_err());
    let shallow = ChainPolicy {
        max_depth: 1,
        ..policy
    };
    assert!(shallow.verify(&d, 10, &path).is_err());
    assert!(shallow.verify(&b, 10, &path[..1]).is_err());
    let alternate = Grant {
        nonce: [4; 32],
        ..first
    };
    let alt = alternate.issue(&ka, 10, None).unwrap();
    assert!(
        policy
            .verify(&d, 10, &[(alternate, &alt), path[1], path[2]])
            .is_err()
    );
    for hop in 0..3 {
        for signature in 0..2 {
            let mut env: serde_json::Value = serde_json::from_slice(path[hop].1).unwrap();
            let original = env["signatures"][signature]["signature"].as_str().unwrap();
            let mut bytes = Url::decode_vec(original).unwrap();
            bytes[0] ^= 1;
            for invalid in [Url::encode_string(&bytes), "AA".into()] {
                env["signatures"][signature]["signature"] = invalid.into();
                let bad = serde_json::to_vec(&env).unwrap();
                let mut changed = path;
                changed[hop].1 = &bad;
                assert!(policy.verify(&d, 10, &changed).is_err());
            }
        }
    }
    // All signatures, depths and parent digests are valid, but a principal repeats.
    for repeated in [&a, &b] {
        let cycle = Grant {
            subject: repeated,
            ..last
        };
        let wire = cycle.issue(&kc, 10, Some(&p2)).unwrap();
        cycle.verify(&wire, 10, Some(&p2)).unwrap();
        assert!(
            policy
                .verify(repeated, 10, &[path[0], path[1], (cycle, &wire)])
                .is_err()
        );
    }
}

#[test]
fn one_person_can_delegate_independently_on_two_gateways() {
    let (a, ka) = party(1, Kind::Human);
    let (b, _) = party(5, Kind::Client);
    let (x, _) = party(9, Kind::Gateway);
    let (y, _) = party(13, Kind::Gateway);
    for (local, foreign) in [(&x, &y), (&y, &x)] {
        let direct = Grant {
            depth: 0,
            rights: &[super::WRITE],
            ..grant(&a, &b, local)
        };
        let wire = direct.issue(&ka, 10, None).unwrap();
        let path = [(direct, wire.as_slice())];
        let policy = ChainPolicy {
            root: &a,
            gateway: local,
            max_depth: 0,
        };
        policy.verify(&b, 10, &path).unwrap();
        let other = ChainPolicy {
            gateway: foreign,
            ..policy
        };
        assert!(other.verify(&b, 10, &path).is_err());
    }
}
