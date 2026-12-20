//! Cost probe only. Fixed public fixtures; no caller-supplied keys or messages.
use std::hint::black_box;
use vis_crypto::{
    Algorithm, IdentityId, Material, SecretSeed,
    jws::{Context, Purpose, SigningPair},
};

const DOC: &[u8] = br#"{"browser":true}"#;
const BATCH: usize = 32;

#[cfg(target_arch = "wasm32")]
fn now() -> f64 {
    #[link(wasm_import_module = "clock")]
    unsafe extern "C" {
        fn milliseconds() -> f64;
    }
    // SAFETY: the probe supplies a synchronous monotonic clock with no arguments.
    unsafe { milliseconds() }
}

#[cfg(not(target_arch = "wasm32"))]
fn now() -> f64 {
    use std::{sync::OnceLock, time::Instant};
    static START: OnceLock<Instant> = OnceLock::new();
    START.get_or_init(Instant::now).elapsed().as_secs_f64() * 1000.0
}

fn batch(mut operation: impl FnMut()) -> f64 {
    let start = now();
    for _ in 0..BATCH {
        operation();
    }
    (now() - start) / BATCH as f64
}

#[cfg_attr(target_arch = "wasm32", unsafe(no_mangle))]
pub extern "C" fn measure(mode: u32) -> f64 {
    let pair = SigningPair {
        ml: SecretSeed::import(Algorithm::MlDsa65, Material::Seed, vec![1; 32]).unwrap(),
        ed: SecretSeed::import(Algorithm::Ed25519, Material::Seed, vec![2; 32]).unwrap(),
    };
    let ctx = Context {
        signer: IdentityId::from_genesis(DOC).unwrap(),
        epoch: 0,
        purpose: Purpose::Delegation,
    };
    let sign = || pair.sign(ctx, black_box(DOC)).unwrap();
    if mode == 1 {
        return batch(|| {
            black_box(sign());
        });
    }
    let public = pair.public_keys().unwrap();
    let wire = sign();
    let verify = || public.verify(ctx, DOC, black_box(&wire)).unwrap();
    if mode == 2 {
        return batch(verify);
    }
    verify();
    assert!(public.verify(ctx, b"{}", &wire).is_err());
    wire.len() as f64
}

#[cfg(target_arch = "wasm32")]
fn main() {}

#[cfg(not(target_arch = "wasm32"))]
fn main() {
    if std::env::args_os().nth(1).as_deref() != Some(std::ffi::OsStr::new("run")) {
        return;
    }
    println!("{}", measure(0));
    for _ in 0..12 {
        println!("{} {}", measure(1), measure(2));
    }
}
