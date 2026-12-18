use super::{
    Algorithm, Context, Genesis, IdentityId, Kind, Material, Purpose, SecretSeed, body, pair,
    proofs,
};
use base64ct::{Base64UrlUnpadded as Url, Encoding};
use std::process::Command;
use vis_crypto::{Ed25519, MlKem768};

// Synthetic markers only. Never print captured data, including on failure.
fn contains_marker(data: &[u8]) -> bool {
    (b'K'..=b'P').any(|byte| {
        let marker = [byte; 16];
        let encoded = Url::encode_string(&[byte; 18]);
        let hex = format!("{byte:02x}").repeat(16);
        let decimal = format!("{byte},").repeat(12);
        let compact: Vec<_> = data
            .iter()
            .copied()
            .filter(|b| !b.is_ascii_whitespace())
            .collect();
        [
            marker.as_slice(),
            encoded.as_bytes(),
            hex.as_bytes(),
            hex.to_uppercase().as_bytes(),
            decimal.as_bytes(),
        ]
        .iter()
        .any(|needle| compact.windows(needle.len()).any(|w| w == *needle))
    })
}

#[test]
fn private_keys_stay_out_of_process_output() {
    let output = Command::new(std::env::current_exe().unwrap())
        .args([
            "--ignored",
            "--exact",
            "private_material::synthetic_diagnostics",
            "--nocapture",
        ])
        .output()
        .unwrap();
    assert!(output.status.success());
    assert!(
        output.stderr.ends_with(b"probe complete\n")
            || output.stderr.ends_with(b"probe complete\r\n")
    );
    assert!(!contains_marker(&output.stdout));
    assert!(!contains_marker(&output.stderr));
}

#[test]
#[ignore = "subprocess fixture for private_keys_stay_out_of_process_output"]
fn synthetic_diagnostics() {
    let root = pair(b'K', b'L');
    let backup = pair(b'M', b'N');
    let kem = SecretSeed::<MlKem768>::import(Algorithm::MlKem768, Material::Seed, vec![b'O'; 64])
        .unwrap();
    let bad = SecretSeed::<Ed25519>::import(Algorithm::Ed25519, Material::Seed, vec![b'P'; 31])
        .unwrap_err();
    let doc = body(
        Kind::Human,
        &root.public_keys().unwrap(),
        &backup.public_keys().unwrap(),
    )
    .unwrap();
    let id = IdentityId::from_genesis(&doc).unwrap();
    let (a, b) = proofs(&doc, &root, &backup);
    let verified = Genesis::verify(Kind::Human, id, &doc, &a, &b).unwrap();
    let invalid = root
        .sign(
            Context {
                signer: id,
                epoch: 0,
                purpose: Purpose::Genesis,
            },
            b"{}",
        )
        .unwrap_err();
    for record in [&doc, &a, &b] {
        assert!(!contains_marker(record));
    }
    println!("{root:?} {backup:#?} {kem:?} {bad:?} {invalid:?} {verified:#?}");
    eprintln!("probe complete");
}

#[test]
fn detect_literal_and_encoded_leaks() {
    let sample = vec![b'K'; 32];
    for bytes in [
        sample.clone(),
        Url::encode_string(&sample).into_bytes(),
        format!("{sample:#?}").into_bytes(),
        "4b".repeat(32).into_bytes(),
    ] {
        assert!(contains_marker(&bytes));
    }
}

#[test]
fn signing_backends_keep_zeroize_enabled() {
    fn protected<T: zeroize::ZeroizeOnDrop>() {}
    protected::<ml_dsa::SigningKey<ml_dsa::MlDsa65>>();
    protected::<ed25519_dalek::SigningKey>();
}
