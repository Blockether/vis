//! Select only a reviewed target for an old runtime pin.

use super::*;
#[cfg(windows)]
use crate::compat::{fs::OpenOptionsExt, libc};
#[cfg(unix)]
use std::os::unix::fs::OpenOptionsExt;
use std::{fs::OpenOptions, io::Read, sync::OnceLock};
use vis_codec::etag::Sha256Hex;

pub(super) struct Pin {
    pub old: String,
    pub new: String,
}

pub(super) fn unavailable(id: &str, digest: &str) -> ApiError {
    let message = format!("Install runtime {id} with digest {digest} to use this session.");
    ApiError::new(409, "runtime-package-unavailable", &message)
        .public(message)
        .extra("runtime_id", id)
}

pub(super) fn failed(id: &str) -> ApiError {
    let message = "Vis could not migrate the saved session state. The saved data was retained.";
    ApiError::new(409, "runtime-state-migration", message)
        .public(message)
        .extra("runtime_id", id)
}

#[expect(
    clippy::expect_used,
    reason = "the build embeds this file and the tests read it"
)]
pub(super) fn distribution() -> &'static Value {
    static CONFIG: OnceLock<Value> = OnceLock::new();
    CONFIG.get_or_init(|| {
        serde_json::from_slice(include_bytes!(
            "../../../../../../contract/engine/resources/META-INF/vis/distribution.json"
        ))
        .expect("Vendored distribution configuration")
    })
}

pub(super) fn configured(id: &str, pin: &str) -> Option<String> {
    distribution()["runtime_migrations"]
        .get(id)
        .and_then(|pins| pins.get(pin))
        .and_then(Value::as_str)
        .map(str::to_owned)
}

pub(super) fn accepts(package: &Package, pin: &str) -> bool {
    can_run(package)
        && package
            .descriptor()
            .session
            .as_ref()
            .is_some_and(|session| {
                matches!(&session.state, package::State::Stored { migrates_from: Some(digests), .. }
            if digests.iter().any(|digest| digest.as_str() == pin))
            })
}

pub(super) async fn verify_archive(home: &Path, id: &str, pin: &str) -> Result<(), ApiError> {
    let error = || unavailable(id, pin);
    let digest = runtime::Sha256::try_from(pin.to_owned()).map_err(|_| error())?;
    if !id.as_bytes().first().is_some_and(u8::is_ascii_lowercase)
        || !id
            .bytes()
            .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || b == b'-')
    {
        return Err(error());
    }
    let home = home.to_owned();
    let name = format!("{id}.{pin}");
    crate::host::spawn_blocking(move || {
        let directory = home.canonicalize()?.join("runtime-artifacts").join(name);
        archive(&directory, digest.as_str())
    })
    .await
    .map_err(|_| error())?
    .map_err(|_| error())
}

fn archive(dir: &Path, digest: &str) -> io::Result<()> {
    let absent = |error: &io::Error| error.kind() == io::ErrorKind::NotFound;
    // Do not execute or unpack the old archive. If retained, its exact bytes must match.
    let mut file = match fs::symlink_metadata(dir.join("package.tar.gz")) {
        Err(error) if absent(&error) => return Ok(()),
        value => {
            if !value?.is_file() || dir.canonicalize()? != dir {
                return Err(io::Error::other("Use a regular archived runtime package."));
            }
            let file = OpenOptions::new()
                .read(true)
                .custom_flags(libc::O_NOFOLLOW | libc::O_NONBLOCK)
                .open(dir.join("package.tar.gz"))?;
            if !file.metadata()?.is_file() {
                return Err(io::Error::other("Use a regular archived runtime package."));
            }
            file
        }
    };
    let mut hash = Sha256Hex::default();
    let mut bytes = [0; 65536];
    loop {
        let count = file.read(&mut bytes)?;
        if count == 0 {
            break;
        }
        hash.update(bytes.get(..count).unwrap_or_default());
    }
    if hash.finish() == digest {
        Ok(())
    } else {
        Err(io::Error::other(
            "The archived runtime digest does not match.",
        ))
    }
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;

    #[test]
    fn migration_checks_the_old_archive_if_present() {
        let (_, dir) = super::super::turn_scratch().unwrap();
        let _dir = Remove(dir.clone());
        let digest = vis_codec::etag::sha256_hex(b"released bytes");
        assert!(archive(&dir, &digest).is_ok());
        let file = dir.join("package.tar.gz");
        fs::write(&file, b"released bytes").unwrap();
        assert!(archive(&dir, &digest).is_ok());
        fs::write(&file, b"other bytes").unwrap();
        assert!(archive(&dir, &digest).is_err());
        fs::remove_file(&file).unwrap();
        std::os::unix::fs::symlink(dir.join("missing"), file).unwrap();
        assert!(archive(&dir, &digest).is_err());
    }

    struct Remove(PathBuf);
    impl Drop for Remove {
        fn drop(&mut self) {
            let _ = fs::remove_dir_all(&self.0);
        }
    }
}
