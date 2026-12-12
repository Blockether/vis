//! Sealing the stored secret values with the key of the gateway database.
//!
//! The key is 32 random bytes in `secret.key` next to the database, readable by its
//! owner only. It is created on first use. A store in memory keeps a key that
//! exists only in its process.

use crate::{Error, Result};
use ring::aead::{Aad, CHACHA20_POLY1305, LessSafeKey, NONCE_LEN, Nonce, UnboundKey};
use ring::rand::{SecureRandom, SystemRandom};
use std::fs;
use std::io::Write;
use std::path::Path;

const KEY_LEN: usize = 32;
/// The key file of a store directory.
const KEY_FILE: &str = "secret.key";

/// The key of one store directory. `Debug` never shows it.
pub(crate) struct Cipher {
    key: LessSafeKey,
}

impl std::fmt::Debug for Cipher {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Cipher")
    }
}

impl Cipher {
    /// The cipher of the key file in `dir`, created with random bytes when absent.
    pub(crate) fn in_dir(dir: &Path) -> Result<Self> {
        Self::from_key(&read_or_create(&dir.join(KEY_FILE))?)
    }

    /// A cipher whose key lives only in this process, for a store in memory.
    pub(crate) fn ephemeral() -> Result<Self> {
        let mut key = [0u8; KEY_LEN];
        random(&mut key)?;
        Self::from_key(&key)
    }

    fn from_key(key: &[u8; KEY_LEN]) -> Result<Self> {
        let key = UnboundKey::new(&CHACHA20_POLY1305, key)
            .map_err(|_| Error::Invalid("The gateway secret key is not valid."))?;
        Ok(Self {
            key: LessSafeKey::new(key),
        })
    }

    /// `value` sealed under a random nonce that comes first in the answer.
    pub(crate) fn seal(&self, value: &str) -> Result<Vec<u8>> {
        let mut nonce = [0u8; NONCE_LEN];
        random(&mut nonce)?;
        let mut sealed = value.as_bytes().to_vec();
        self.key
            .seal_in_place_append_tag(
                Nonce::assume_unique_for_key(nonce),
                Aad::empty(),
                &mut sealed,
            )
            .map_err(|_| Error::Invalid("Cannot seal a secret."))?;
        let mut bytes = Vec::with_capacity(NONCE_LEN.saturating_add(sealed.len()));
        bytes.extend_from_slice(&nonce);
        bytes.extend_from_slice(&sealed);
        Ok(bytes)
    }

    /// The value that [`Cipher::seal`] wrote, opened again.
    pub(crate) fn open(&self, bytes: &[u8]) -> Result<String> {
        let (nonce, sealed) = bytes
            .split_at_checked(NONCE_LEN)
            .ok_or(Error::Invalid("A stored secret is too short."))?;
        let nonce: [u8; NONCE_LEN] = nonce
            .try_into()
            .map_err(|_| Error::Invalid("A stored secret has no nonce."))?;
        let mut sealed = sealed.to_vec();
        let value = self
            .key
            .open_in_place(
                Nonce::assume_unique_for_key(nonce),
                Aad::empty(),
                &mut sealed,
            )
            .map_err(|_| Error::Invalid("A stored secret does not open with this key."))?;
        String::from_utf8(value.to_vec())
            .map_err(|_| Error::Invalid("A stored secret is not text."))
    }
}

fn random(bytes: &mut [u8]) -> Result<()> {
    SystemRandom::new()
        .fill(bytes)
        .map_err(|_| Error::Invalid("Cannot read random bytes."))
}

/// The key of `path`, or a new key that this call writes there.
fn read_or_create(path: &Path) -> Result<[u8; KEY_LEN]> {
    if let Some(key) = read_key(path)? {
        return Ok(key);
    }
    let mut key = [0u8; KEY_LEN];
    random(&mut key)?;
    write_key(path, &key)?;
    read_key(path)?.ok_or(Error::Invalid("Cannot read the gateway secret key."))
}

fn read_key(path: &Path) -> Result<Option<[u8; KEY_LEN]>> {
    let bytes = match fs::read(path) {
        Ok(bytes) => bytes,
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(None),
        Err(error) => return Err(error.into()),
    };
    bytes
        .as_slice()
        .try_into()
        .map(Some)
        .map_err(|_| Error::Invalid("The gateway secret key file must hold 32 bytes."))
}

/// Write the key beside its final name, then rename it, so a reader never sees
/// half a key. Another process that wrote first wins: the file is read back.
fn write_key(path: &Path, key: &[u8; KEY_LEN]) -> Result<()> {
    let temp = path.with_extension(format!("key.{}.tmp", std::process::id()));
    // A temp file left by a crash of this process id; most often there is none.
    fs::remove_file(&temp).ok();
    let mut options = fs::OpenOptions::new();
    options.write(true).create_new(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt;
        options.mode(0o600);
    }
    let mut file = options.open(&temp)?;
    file.write_all(key)?;
    file.sync_all()?;
    drop(file);
    fs::rename(&temp, path)?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::{Cipher, KEY_LEN};
    use std::fs;
    use std::path::PathBuf;

    fn temp() -> PathBuf {
        let path = std::env::temp_dir().join(format!(
            "vis-secret-key-{}-{}",
            std::process::id(),
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .map_or(0, |time| time.as_nanos())
        ));
        fs::create_dir(&path).unwrap();
        path
    }

    #[test]
    fn a_sealed_value_opens_only_with_its_key_and_holds_no_text() {
        let dir = temp();
        let cipher = Cipher::in_dir(&dir).unwrap();
        let sealed = cipher.seal("hunter2-long-value").unwrap();
        assert!(!sealed.windows(10).any(|w| w == b"hunter2-lo"));
        assert_eq!(sealed.len(), 12 + "hunter2-long-value".len() + 16);
        assert_eq!(cipher.open(&sealed).unwrap(), "hunter2-long-value");
        assert!(Cipher::ephemeral().unwrap().open(&sealed).is_err());
        fs::remove_dir_all(&dir).unwrap();
    }

    #[test]
    fn the_key_file_is_created_once_with_owner_only_access() {
        let dir = temp();
        let first = Cipher::in_dir(&dir).unwrap();
        let key = fs::read(dir.join("secret.key")).unwrap();
        assert_eq!(key.len(), KEY_LEN);
        let again = Cipher::in_dir(&dir).unwrap();
        let sealed = first.seal("value-123456789").unwrap();
        assert_eq!(again.open(&sealed).unwrap(), "value-123456789");
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mode = fs::metadata(dir.join("secret.key"))
                .unwrap()
                .permissions()
                .mode();
            assert_eq!(mode & 0o777, 0o600);
        }
        fs::remove_dir_all(&dir).unwrap();
    }
}
