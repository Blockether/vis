//! Test-only probe compiled by crypto_interop.mjs. Only public test material.
use ml_kem::{DecapsulationKey768, kem::Decapsulate};
use vis_crypto::{
    Algorithm, IdentityId, Material, SecretSeed, canonicalize,
    jws::{Context, Purpose, SigningPair},
};

// Only the NIST expanded-key fixture needs this legacy import format.
#[expect(deprecated, reason = "ACVP supplies an expanded ML-KEM-768 test key")]
fn decapsulate(input: &[u8]) -> Vec<u8> {
    let (key, ciphertext) = input.split_at(2400);
    let Ok(bytes) = ciphertext.try_into() else {
        return vec![];
    };
    let key = DecapsulationKey768::from_expanded(key.try_into().unwrap()).unwrap();
    key.decapsulate(bytes).to_vec()
}

fn probe(op: u32, input: &[u8]) -> Vec<u8> {
    if op == 3 {
        return decapsulate(input);
    }
    if op == 4 {
        let (key, coins) = input.split_at(1184);
        let key = ml_kem::EncapsulationKey768::new(key.try_into().unwrap()).unwrap();
        let (ct, secret) = key.encapsulate_deterministic(coins.try_into().unwrap());
        return [ct.as_slice(), secret.as_slice()].concat();
    }
    let keys = SigningPair {
        ml: SecretSeed::import(Algorithm::MlDsa65, Material::Seed, vec![1; 32]).unwrap(),
        ed: SecretSeed::import(Algorithm::Ed25519, Material::Seed, vec![2; 32]).unwrap(),
    };
    let doc = canonicalize(br#"{ "z": 2, "a": [true, "vis"] }"#).unwrap();
    let signer = IdentityId::from_genesis(&doc).unwrap();
    let context = Context {
        signer,
        epoch: 1,
        purpose: Purpose::Delegation,
    };
    let public = keys.public_keys().unwrap();
    match op {
        0 => [
            signer.as_bytes().as_slice(),
            public.ml.fingerprint().as_bytes(),
            public.ed.fingerprint().as_bytes(),
            &doc,
        ]
        .concat(),
        1 => keys.sign(context, &doc).unwrap(),
        2 => vec![u8::from(public.verify(context, &doc, input).is_ok())],
        _ => panic!("unknown probe"),
    }
}

#[cfg(not(target_arch = "wasm32"))]
fn main() {
    use std::io::{Read, Write};
    let op = std::env::args().nth(1).unwrap().parse().unwrap();
    let mut input = Vec::new();
    std::io::stdin()
        .take(65536)
        .read_to_end(&mut input)
        .unwrap();
    std::io::stdout().write_all(&probe(op, &input)).unwrap();
}

#[cfg(target_arch = "wasm32")]
#[unsafe(no_mangle)]
pub extern "C" fn run(op: u32, len: usize) {
    #[link(wasm_import_module = "probe")]
    unsafe extern "C" {
        fn read(ptr: *mut u8, len: usize);
        fn write(ptr: *const u8, len: usize);
    }
    assert!(len <= 65536);
    let mut input = vec![0; len];
    // SAFETY: the test host synchronously copies exactly len bytes, retaining no pointer.
    unsafe { read(input.as_mut_ptr(), len) };
    let output = probe(op, &input);
    // SAFETY: the test host copies the live slice before returning.
    unsafe { write(output.as_ptr(), output.len()) };
}
