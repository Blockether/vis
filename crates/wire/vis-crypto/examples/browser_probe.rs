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
        fn read_client(seeds: *mut u8, size: usize, data: *mut u8, len: usize) -> i32;
        fn write_client(data: *const u8, len: usize);
    }

    #[unsafe(no_mangle)]
    pub extern "C" fn vectors() {
        conformance::replay_shared_wire_bytes();
        conformance::deterministic_signing_matches_both_epochs();
        conformance::shared_limits_are_inclusive();
    }

    fn pair(seeds: &[u8; 64]) -> Result<SigningPair, Invalid> {
        let (ml, ed) = seeds.split_at(32);
        Ok(SigningPair {
            ml: SecretSeed::import(Algorithm::MlDsa65, Material::Seed, ml.to_vec())
                .map_err(|_| Invalid)?,
            ed: SecretSeed::import(Algorithm::Ed25519, Material::Seed, ed.to_vec())
                .map_err(|_| Invalid)?,
        })
    }

    fn client(create: bool, len: usize) -> Result<(), Invalid> {
        use vis_crypto::genesis::{Genesis, Kind, body};
        if len > 65536 {
            return Err(Invalid);
        }
        let mut seeds = Zeroizing::new([0u8; 64]);
        let mut data = vec![0u8; len];
        // SAFETY: the synchronous test host copies only into the supplied slices.
        if unsafe { read_client(seeds.as_mut_ptr(), seeds.len(), data.as_mut_ptr(), len) } != 1 {
            return Err(Invalid);
        }
        let keys = pair(&seeds)?;
        let public = keys.public_keys()?;
        if create {
            // No recovery kit: discard this independent proof key after setup.
            let mut backup = Zeroizing::new([0u8; 64]);
            // SAFETY: same entropy contract as round_trip.
            if unsafe { random(backup.as_mut_ptr(), backup.len()) } != 1 {
                return Err(Invalid);
            }
            let recovery = pair(&backup)?;
            let doc = body(Kind::Client, &public, &recovery.public_keys()?)?;
            let signer = IdentityId::from_genesis(&doc)?;
            let proof = |pair: &SigningPair, purpose| {
                pair.sign(
                    Context {
                        signer,
                        epoch: 0,
                        purpose,
                    },
                    &doc,
                )
            };
            let texts = [
                doc.clone(),
                proof(&keys, Purpose::Genesis)?,
                proof(&recovery, Purpose::GenesisRecovery)?,
            ]
            .map(String::from_utf8);
            let texts = texts
                .into_iter()
                .collect::<Result<Vec<_>, _>>()
                .map_err(|_| Invalid)?;
            data = serde_json::to_vec(&texts).map_err(|_| Invalid)?;
        }
        let [doc, identity, recovery]: [String; 3] =
            serde_json::from_slice(&data).map_err(|_| Invalid)?;
        let doc = doc.as_bytes();
        let signer = IdentityId::from_genesis(doc)?;
        let genesis = Genesis::verify(
            Kind::Client,
            signer,
            doc,
            identity.as_bytes(),
            recovery.as_bytes(),
        )?;
        if body(Kind::Client, &public, genesis.recovery())? != doc {
            return Err(Invalid);
        }
        if create {
            // SAFETY: the synchronous test host copies the public bytes before returning.
            unsafe {
                write_client(data.as_ptr(), data.len());
            }
        }
        Ok(())
    }

    #[unsafe(no_mangle)]
    pub extern "C" fn client_proof(create: bool, len: usize) -> bool {
        client(create, len).is_ok()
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
