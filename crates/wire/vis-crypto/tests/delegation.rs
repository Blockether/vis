//! PRODUCTION CODE. These tests run the current grants, chains and status checks of
//! `vis-crypto`. One module is different: `delegation/histories.rs` is a model of the
//! future federation that signs its grants with the production code.
//! Do not remove these tests as dead code. Federation will rely on these rules.
#[path = "delegation/attenuation.rs"]
mod attenuation;
#[path = "delegation/chain.rs"]
mod chain;
#[path = "delegation/compromise.rs"]
mod compromise;
#[path = "delegation/histories.rs"]
mod histories;

use serde_json::Value;
use vis_crypto::{
    Algorithm, IdentityId, Material, SecretSeed,
    delegation::{Grant, Right},
    genesis::{Genesis, Kind, body},
    jws::{Context, Purpose, SigningPair},
};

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
    resource: [1; 32],
    action: "read",
    delegable: true,
};
const WRITE: Right<'static> = Right {
    action: "write",
    delegable: false,
    ..READ
};
fn grant<'a>(issuer: &'a Genesis, subject: &'a Genesis, audience: &'a Genesis) -> Grant<'a> {
    Grant {
        issuer,
        subject,
        audience,
        nonce: [1; 32],
        issued_at: 10,
        expires_at: 50,
        depth: 2,
        rights: &[READ, WRITE],
    }
}

#[test]
fn every_term_and_both_signatures_are_required() {
    let (a, keys) = party(1, Kind::Human);
    let (b, wrong) = party(5, Kind::Device);
    let (g, _) = party(9, Kind::Gateway);
    let (other, _) = party(13, Kind::Gateway);
    let root = grant(&a, &b, &g);
    let wire = root.issue(&keys, 10, None).unwrap();
    root.verify(&wire, 49, None).unwrap();
    assert!(root.issue(&wrong, 10, None).is_err());
    for altered in [
        Grant {
            issuer: &other,
            ..root
        },
        Grant {
            subject: &other,
            ..root
        },
        Grant {
            audience: &other,
            ..root
        },
        Grant {
            nonce: [2; 32],
            ..root
        },
        Grant {
            issued_at: 11,
            ..root
        },
        Grant {
            expires_at: 49,
            ..root
        },
        Grant { depth: 1, ..root },
        Grant {
            rights: &[READ],
            ..root
        },
        Grant {
            rights: &[
                READ,
                Right {
                    delegable: true,
                    ..WRITE
                },
            ],
            ..root
        },
        Grant {
            rights: &[
                READ,
                Right {
                    resource: [2; 32],
                    ..WRITE
                },
            ],
            ..root
        },
        Grant {
            rights: &[
                Right {
                    action: "list",
                    ..READ
                },
                WRITE,
            ],
            ..root
        },
    ] {
        assert!(altered.verify(&wire, 20, None).is_err());
    }
    for index in 0..2 {
        let mut env: Value = serde_json::from_slice(&wire).unwrap();
        env["signatures"].as_array_mut().unwrap().remove(index);
        assert!(
            root.verify(&serde_json::to_vec(&env).unwrap(), 20, None)
                .is_err()
        );
    }
}

#[test]
fn child_requires_the_exact_parent_and_only_delegable_pairs() {
    let (a, keys) = party(1, Kind::Human);
    let (b, delegate) = party(5, Kind::Device);
    let (g, _) = party(9, Kind::Gateway);
    let (c, _) = party(13, Kind::Client);
    let (other, _) = party(17, Kind::Gateway);
    let root = grant(&a, &b, &g);
    fn checked<'a>(r: Grant<'a>, keys: &SigningPair) -> vis_crypto::delegation::Checked<'a> {
        r.verify(&r.issue(keys, 10, None).unwrap(), 10, None)
            .unwrap()
    }
    let parent = checked(root, &keys);
    let different = checked(
        Grant {
            nonce: [2; 32],
            ..root
        },
        &keys,
    );
    assert_ne!(parent.id(), different.id());
    let child = Grant {
        depth: 1,
        issued_at: 15,
        expires_at: 45,
        rights: &[READ],
        ..grant(&b, &c, &g)
    };
    let wire = child.issue(&delegate, 20, Some(&parent)).unwrap();
    child.verify(&wire, 20, Some(&parent)).unwrap();
    for bad in [None, Some(&different)] {
        assert!(child.verify(&wire, 20, bad).is_err());
    }
    for wider in [
        Grant {
            audience: &other,
            ..child
        },
        Grant { depth: 2, ..child },
        Grant {
            issued_at: 9,
            ..child
        },
        Grant {
            expires_at: 51,
            ..child
        },
        Grant {
            rights: &[Right {
                resource: [2; 32],
                ..READ
            }],
            ..child
        },
        Grant {
            depth: 0,
            rights: &[WRITE],
            ..child
        },
    ] {
        assert!(wider.issue(&delegate, 20, Some(&parent)).is_err());
    }
    assert!(
        Grant {
            issuer: &a,
            ..child
        }
        .issue(&keys, 20, Some(&parent))
        .is_err()
    );
    let leaf = Grant {
        depth: 0,
        rights: &[Right {
            delegable: false,
            ..READ
        }],
        ..child
    };
    leaf.issue(&delegate, 20, Some(&parent)).unwrap();
}

#[test]
fn reject_ambiguous_scopes_and_invalid_times() {
    let (a, keys) = party(1, Kind::Human);
    let (b, _) = party(5, Kind::Client);
    let (g, _) = party(9, Kind::Gateway);
    let root = grant(&a, &b, &g);
    let wire = root.issue(&keys, 10, None).unwrap();
    for now in [9, 50] {
        assert!(root.verify(&wire, now, None).is_err());
    }
    for invalid in [
        Grant {
            subject: &a,
            ..root
        },
        Grant {
            audience: &b,
            ..root
        },
        Grant {
            expires_at: u64::MAX,
            ..root
        },
        Grant { depth: 0, ..root },
        Grant {
            rights: &[WRITE],
            ..root
        },
        Grant {
            rights: &[],
            ..root
        },
        Grant {
            rights: &[WRITE, READ],
            ..root
        },
        Grant {
            rights: &[
                READ,
                Right {
                    delegable: false,
                    ..READ
                },
            ],
            ..root
        },
        Grant {
            rights: &[Right {
                action: "*",
                ..READ
            }],
            ..root
        },
    ] {
        assert!(invalid.issue(&keys, 20, None).is_err());
    }
}
