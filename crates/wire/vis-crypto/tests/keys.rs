use vis_crypto::{
    Algorithm, Ed25519, ImportError, Material, MlDsa65, MlKem768, PublicKey, Scheme, SecretSeed,
};

fn check<A: Scheme>(algorithm: Algorithm, public: usize, seed: usize) {
    let key = PublicKey::<A>::import(algorithm, Material::Public, vec![7; public]).unwrap();
    assert_eq!(key.fingerprint().as_bytes().len(), 32);
    let secret = SecretSeed::<A>::import(algorithm, Material::Seed, vec![7; seed]).unwrap();
    assert_eq!(format!("{secret:?}"), "SecretSeed([REDACTED])");
    assert_eq!(format!("{secret:#?}"), "SecretSeed([REDACTED])");
    for tag in [Algorithm::Ed25519, Algorithm::MlDsa65, Algorithm::MlKem768] {
        if tag != algorithm {
            assert_eq!(
                SecretSeed::<A>::import(tag, Material::Seed, vec![7; seed]).unwrap_err(),
                ImportError::Algorithm
            );
            assert_eq!(
                PublicKey::<A>::import(tag, Material::Public, vec![7; public]).unwrap_err(),
                ImportError::Algorithm
            );
        }
    }
    for n in [0, seed - 1, seed + 1] {
        assert_eq!(
            SecretSeed::<A>::import(algorithm, Material::Seed, vec![7; n]).unwrap_err(),
            ImportError::Length
        );
    }
    for n in [0, public - 1, public + 1] {
        assert_eq!(
            PublicKey::<A>::import(algorithm, Material::Public, vec![7; n]).unwrap_err(),
            ImportError::Length
        );
    }
    assert_eq!(
        PublicKey::<A>::import(algorithm, Material::Seed, vec![7; public]).unwrap_err(),
        ImportError::Material
    );
    assert_eq!(
        SecretSeed::<A>::import(algorithm, Material::Public, vec![7; seed]).unwrap_err(),
        ImportError::Material
    );
}

#[test]
fn reject_wrong_tag_role_and_size_even_for_equal_widths() {
    check::<Ed25519>(Algorithm::Ed25519, 32, 32);
    check::<MlDsa65>(Algorithm::MlDsa65, 1952, 32);
    check::<MlKem768>(Algorithm::MlKem768, 1184, 64);
}

#[test]
fn fingerprint_binds_domain_algorithm_and_bytes() {
    let key = PublicKey::<Ed25519>::import(Algorithm::Ed25519, Material::Public, (0..32).collect())
        .unwrap();
    let digest: String = key
        .fingerprint()
        .as_bytes()
        .iter()
        .map(|b| format!("{b:02x}"))
        .collect();
    assert_eq!(
        digest,
        "02a77a9e0de8e16e9e2a51bf284ab490e291be6f36885d84e52bf673af199745"
    );
}
