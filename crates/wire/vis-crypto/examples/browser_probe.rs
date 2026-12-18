//! Test-only WASM entry points. Run with Companion's browser-crypto.mjs.
fn main() {}

#[cfg(all(target_arch = "wasm32", not(test)))]
#[path = "../tests/conformance.rs"]
mod conformance;

#[cfg(all(target_arch = "wasm32", not(test)))]
mod browser {
    use super::conformance;
    use vis_crypto::{
        Algorithm, IdentityId, Material, SecretSeed,
        jws::{Context, Invalid, Purpose, SigningPair},
    };
    use zeroize::Zeroizing;

    #[link(wasm_import_module = "browser")]
    unsafe extern "C" {
        fn random(ptr: *mut u8, len: usize) -> i32;
    }

    #[unsafe(no_mangle)]
    pub extern "C" fn vectors() {
        conformance::replay_shared_wire_bytes();
        conformance::deterministic_signing_matches_both_epochs();
        conformance::shared_limits_are_inclusive();
    }

    fn round_trip() -> Result<(), Invalid> {
        let mut seeds = Zeroizing::new([0u8; 64]);
        // SAFETY: the trusted synchronous host fills this exclusive slice and retains no pointer.
        if unsafe { random(seeds.as_mut_ptr(), seeds.len()) } != 1 {
            return Err(Invalid);
        }
        let (ml, ed) = seeds.split_at(32);
        let keys = SigningPair {
            ml: SecretSeed::import(Algorithm::MlDsa65, Material::Seed, ml.to_vec())
                .map_err(|_| Invalid)?,
            ed: SecretSeed::import(Algorithm::Ed25519, Material::Seed, ed.to_vec())
                .map_err(|_| Invalid)?,
        };
        let doc = br#"{"browser":true}"#;
        let ctx = Context {
            signer: IdentityId::from_genesis(doc)?,
            epoch: 0,
            purpose: Purpose::Delegation,
        };
        let wire = keys.sign(ctx, doc)?;
        let public = keys.public_keys()?;
        public.verify(ctx, doc, &wire)?;
        if public.verify(ctx, b"{}", &wire).is_ok() {
            return Err(Invalid);
        }
        Ok(())
    }

    #[unsafe(no_mangle)]
    pub extern "C" fn sign_local() -> bool {
        round_trip().is_ok()
    }
}
