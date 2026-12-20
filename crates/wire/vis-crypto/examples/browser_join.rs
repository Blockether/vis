//! Private Companion WASM. The trusted local adapter validates the exact
//! invitation before passing bytes. Never instantiate with peer imports.
fn main() {}

#[cfg(target_arch = "wasm32")]
mod browser {
    mod keys;
    use vis_crypto::{
        genesis::Kind,
        jws::{Context, Invalid, Purpose},
    };
    #[link(wasm_import_module = "browser")]
    unsafe extern "C" {
        fn read_document(ptr: *mut u8, len: usize) -> i32;
        fn write_proof(ptr: *const u8, len: usize);
    }
    fn apply(human: bool, len: usize, size: usize) -> Result<(), Invalid> {
        if size > 4096 || (len == 0 && size != 0) {
            return Err(Invalid);
        }
        let (kind, purpose) = if human {
            (Kind::Human, Purpose::ClientEnrollment)
        } else {
            (Kind::Client, Purpose::ClientProof)
        };
        let (signer, pair) = keys::identity(kind, len == 0, len)?;
        if size != 0 {
            let mut document = vec![0; size];
            // SAFETY: the synchronous adapter writes only to this mutable slice.
            if unsafe { read_document(document.as_mut_ptr(), size) } != 1 {
                return Err(Invalid);
            }
            let context = Context {
                signer,
                epoch: 0,
                purpose,
            };
            let proof = pair.sign(context, &document)?;
            pair.public_keys()?.verify(context, &document, &proof)?;
            // SAFETY: the adapter copies only the public proof before returning.
            unsafe {
                write_proof(proof.as_ptr(), proof.len());
            }
        }
        Ok(())
    }
    #[unsafe(no_mangle)]
    pub extern "C" fn enrollment(human: bool, len: usize, size: usize) -> bool {
        apply(human, len, size).is_ok()
    }
}
