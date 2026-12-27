//! Private Companion WASM. The trusted local adapter validates the exact
//! invitation before passing bytes. Never instantiate with peer imports.
fn main() {}

#[cfg(target_arch = "wasm32")]
mod browser {
    mod keys;
    use vis_crypto::{
        IdentityId,
        genesis::{
            Kind,
            history::{Head, History, Journal, Record},
            profile::View,
        },
        jws::{Context, Invalid, Purpose},
    };
    #[link(wasm_import_module = "browser")]
    unsafe extern "C" {
        fn read_document(ptr: *mut u8, len: usize) -> i32;
        fn write_proof(ptr: *const u8, len: usize);
    }
    // This adapter only opens fresh, epoch-zero browser identities. The
    // recipient still checks its own journal before displaying a name.
    struct Fresh(IdentityId);
    impl Journal for Fresh {
        fn current(&self, id: IdentityId, seal: Head) -> bool {
            self.0 == id && id.as_bytes() == &seal
        }
        fn append(&mut self, _: IdentityId, _: Head, _: Head, _: &Record) -> bool {
            false
        }
    }

    fn sign_view(len: usize, size: usize) -> Result<(), Invalid> {
        if len == 0 || !(32..=288).contains(&size) {
            return Err(Invalid);
        }
        let (genesis, pair) = keys::identity(Kind::Human, false, len)?;
        let journal = Fresh(genesis.id());
        let human = History::restore(genesis, [], &journal)?;
        let mut bytes = vec![0; size];
        // SAFETY: the synchronous adapter writes only to this mutable slice.
        if unsafe { read_document(bytes.as_mut_ptr(), size) } != 1 {
            return Err(Invalid);
        }
        let (request, label) = bytes.split_at(32);
        let name = std::str::from_utf8(label).map_err(|_| Invalid)?;
        // Each exact application gets a separate, single-revision view.
        let view = View {
            id: request.try_into().map_err(|_| Invalid)?,
            revision: 1,
            name: (!name.is_empty()).then_some(name),
        };
        let proof = view.sign(&human, &journal, &pair)?;
        // SAFETY: only the public proof is copied synchronously.
        unsafe {
            write_proof(proof.as_ptr(), proof.len());
        }
        Ok(())
    }

    #[unsafe(no_mangle)]
    pub extern "C" fn application_profile(len: usize, size: usize) -> bool {
        sign_view(len, size).is_ok()
    }

    /// Exactly the bytes of `Startup::owner_challenge`, so this purpose cannot
    /// sign any other text.
    fn owner_challenge(document: &[u8]) -> Result<(), Invalid> {
        let text = std::str::from_utf8(document).map_err(|_| Invalid)?;
        let (challenge, gateway) = text
            .strip_prefix("{\"challenge\":[")
            .and_then(|rest| rest.strip_suffix("]}"))
            .and_then(|rest| rest.split_once("],\"gateway\":["))
            .ok_or(Invalid)?;
        for list in [challenge, gateway] {
            let bytes = list
                .split(',')
                .map(|n| n.parse::<u8>().ok().filter(|b| b.to_string() == n))
                .collect::<Option<Vec<_>>>()
                .ok_or(Invalid)?;
            if bytes.len() != 32 {
                return Err(Invalid);
            }
        }
        Ok(())
    }

    /// Exactly the text that the gateway shows for the removal of one device.
    fn device_removal(document: &[u8]) -> Result<(), Invalid> {
        let text = std::str::from_utf8(document).map_err(|_| Invalid)?;
        let (client, gateway) = text
            .strip_prefix("{\"action\":\"remove-device\",\"client\":\"")
            .and_then(|rest| rest.strip_suffix("\"}"))
            .and_then(|rest| rest.split_once("\",\"gateway\":\""))
            .ok_or(Invalid)?;
        let is_id =
            |id: &str| id.len() == 64 && id.bytes().all(|b| matches!(b, b'0'..=b'9' | b'a'..=b'f'));
        if is_id(client) && is_id(gateway) {
            Ok(())
        } else {
            Err(Invalid)
        }
    }

    /// `check` admits only the text that belongs to `purpose`.
    fn sign_text(
        len: usize,
        size: usize,
        purpose: Purpose,
        check: fn(&[u8]) -> Result<(), Invalid>,
    ) -> Result<(), Invalid> {
        if len == 0 || size > 512 {
            return Err(Invalid);
        }
        let (genesis, pair) = keys::identity(Kind::Human, false, len)?;
        let mut document = vec![0; size];
        // SAFETY: the synchronous adapter writes only to this mutable slice.
        if unsafe { read_document(document.as_mut_ptr(), size) } != 1 {
            return Err(Invalid);
        }
        check(&document)?;
        let context = Context {
            signer: genesis.id(),
            epoch: 0,
            purpose,
        };
        let proof = pair.sign(context, &document)?;
        // SAFETY: only the public proof is copied synchronously.
        unsafe {
            write_proof(proof.as_ptr(), proof.len());
        }
        Ok(())
    }

    #[unsafe(no_mangle)]
    pub extern "C" fn installation_owner(len: usize, size: usize) -> bool {
        sign_text(len, size, Purpose::InstallationOwner, owner_challenge).is_ok()
    }

    #[unsafe(no_mangle)]
    pub extern "C" fn remove_device(len: usize, size: usize) -> bool {
        sign_text(len, size, Purpose::Revocation, device_removal).is_ok()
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
        let (genesis, pair) = keys::identity(kind, len == 0, len)?;
        if size != 0 {
            let mut document = vec![0; size];
            // SAFETY: the synchronous adapter writes only to this mutable slice.
            if unsafe { read_document(document.as_mut_ptr(), size) } != 1 {
                return Err(Invalid);
            }
            let context = Context {
                signer: genesis.id(),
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
