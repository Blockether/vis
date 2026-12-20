//! Test-only WASM entry points. Run with Companion's browser-crypto.mjs.
fn main() {}

#[cfg(all(target_arch = "wasm32", not(test)))]
#[path = "../tests/conformance.rs"]
mod conformance;

#[cfg(all(target_arch = "wasm32", not(test)))]
mod browser {
    use super::conformance;
    mod keys;
    use keys::{pair, random};
    use vis_crypto::{
        IdentityId,
        genesis::Kind,
        jws::{Context, Invalid, Purpose},
    };
    use zeroize::Zeroizing;

    #[unsafe(no_mangle)]
    pub extern "C" fn vectors() {
        conformance::replay_shared_wire_bytes();
        conformance::deterministic_signing_matches_both_epochs();
        conformance::shared_limits_are_inclusive();
    }

    #[unsafe(no_mangle)]
    pub extern "C" fn client_proof(create: bool, len: usize) -> bool {
        keys::identity(Kind::Client, create, len).is_ok()
    }

    fn round_trip() -> Result<(), Invalid> {
        let mut seeds = Zeroizing::new([0u8; 64]);
        // SAFETY: the trusted synchronous host fills this exclusive slice and retains no pointer.
        if unsafe { random(seeds.as_mut_ptr(), seeds.len()) } != 1 {
            return Err(Invalid);
        }
        let keys = pair(&seeds)?;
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
