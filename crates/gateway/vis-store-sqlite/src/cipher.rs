//! Sealing the stored secret values with the keys of the gateway database.
//!
//! The keys live in `secret.key` next to the database, readable by its owner only:
//! one record per key, `id` (4 bytes), `created_at` in Unix milliseconds (8 bytes)
//! and the key (32 bytes), little endian. New values are sealed with the newest key.
//! [`Cipher::rotate`] adds a key; once every row is sealed again, [`Cipher::retire`]
//! drops the older ones. Each write goes to a temporary file that is then renamed,
//! so a reader never sees half a keyring. A store in memory keeps its keys in its
//! process only.

use crate::{Error, Result};
use ring::aead::{Aad, CHACHA20_POLY1305, LessSafeKey, NONCE_LEN, Nonce, UnboundKey};
use ring::rand::{SecureRandom, SystemRandom};
use std::fs;
use std::io::Write;
use std::path::{Path, PathBuf};
use std::sync::{Mutex, PoisonError};

const KEY_LEN: usize = 32;
pub(crate) const RECORD_LEN: usize = 4 + 8 + KEY_LEN;
/// The key file of a store directory.
const KEY_FILE: &str = "secret.key";

struct Key {
    id: u32,
    created_at: i64,
    bytes: [u8; KEY_LEN],
}

/// The keys of one store directory, oldest first. `Debug` never shows them.
pub(crate) struct Cipher {
    path: Option<PathBuf>,
    keys: Mutex<Vec<Key>>,
}

impl std::fmt::Debug for Cipher {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Cipher")
    }
}

impl Cipher {
    /// The keyring of `dir`. A missing or unreadable file gets a new key: values
    /// sealed under lost keys no longer open, and maintenance drops their rows.
    pub(crate) fn in_dir(dir: &Path, now: i64) -> Result<Self> {
        let path = dir.join(KEY_FILE);
        let keys = if let Some(keys) = read(&path)? {
            keys
        } else {
            let keys = vec![new_key(1, now)?];
            write(&path, &keys)?;
            keys
        };
        Ok(Self {
            path: Some(path),
            keys: Mutex::new(keys),
        })
    }

    /// A bound open never initializes or replaces a keyring.
    #[cfg(all(unix, feature = "authority"))]
    pub(crate) fn existing_in_dir(dir: &Path) -> Result<Self> {
        let path = dir.join(KEY_FILE);
        let keys = read(&path)?.ok_or(Error::Invalid("Missing bound store keyring."))?;
        Ok(Self {
            path: Some(path),
            keys: Mutex::new(keys),
        })
    }

    /// A cipher whose keys live only in this process, for a store in memory.
    pub(crate) fn ephemeral(now: i64) -> Result<Self> {
        Ok(Self {
            path: None,
            keys: Mutex::new(vec![new_key(1, now)?]),
        })
    }

    /// `value` sealed with the newest key: that key's id, and the bytes with a
    /// random nonce first.
    pub(crate) fn seal(&self, value: &str) -> Result<(u32, Vec<u8>)> {
        let keys = self.keys.lock().unwrap_or_else(PoisonError::into_inner);
        let key = keys
            .last()
            .ok_or(Error::Invalid("The gateway has no secret key."))?;
        Ok((key.id, seal_with(key, value)?))
    }

    /// The value that [`Cipher::seal`] wrote with the key `id`, opened again.
    pub(crate) fn open(&self, id: u32, bytes: &[u8]) -> Result<String> {
        let keys = self.keys.lock().unwrap_or_else(PoisonError::into_inner);
        let key = keys
            .iter()
            .find(|key| key.id == id)
            .ok_or(Error::Invalid("A stored secret has a key that is gone."))?;
        open_with(key, bytes)
    }

    /// Whether the newest key is at least `age_ms` old at `now`.
    pub(crate) fn due(&self, now: i64, age_ms: i64) -> bool {
        let keys = self.keys.lock().unwrap_or_else(PoisonError::into_inner);
        keys.last()
            .is_none_or(|key| now.saturating_sub(key.created_at) >= age_ms)
    }

    /// Add a new newest key and save the keyring. Older keys still open old rows.
    pub(crate) fn rotate(&self, now: i64) -> Result<()> {
        let mut keys = self.keys.lock().unwrap_or_else(PoisonError::into_inner);
        let id = keys
            .iter()
            .map(|key| key.id)
            .max()
            .unwrap_or(0)
            .wrapping_add(1);
        keys.push(new_key(id, now)?);
        self.save(&keys)
    }

    /// Keep only the newest key, after every row is sealed with it.
    pub(crate) fn retire(&self) -> Result<()> {
        let mut keys = self.keys.lock().unwrap_or_else(PoisonError::into_inner);
        let keep = keys.len().saturating_sub(1);
        keys.drain(..keep);
        self.save(&keys)
    }

    fn save(&self, keys: &[Key]) -> Result<()> {
        self.path.as_ref().map_or(Ok(()), |path| write(path, keys))
    }
}

fn seal_with(key: &Key, value: &str) -> Result<Vec<u8>> {
    let mut nonce = [0u8; NONCE_LEN];
    random(&mut nonce)?;
    let mut sealed = value.as_bytes().to_vec();
    aead(key)?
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

fn open_with(key: &Key, bytes: &[u8]) -> Result<String> {
    let (nonce, sealed) = bytes
        .split_at_checked(NONCE_LEN)
        .ok_or(Error::Invalid("A stored secret is too short."))?;
    let nonce: [u8; NONCE_LEN] = nonce
        .try_into()
        .map_err(|_| Error::Invalid("A stored secret has no nonce."))?;
    let mut sealed = sealed.to_vec();
    let value = aead(key)?
        .open_in_place(
            Nonce::assume_unique_for_key(nonce),
            Aad::empty(),
            &mut sealed,
        )
        .map_err(|_| Error::Invalid("A stored secret does not open with its key."))?;
    String::from_utf8(value.to_vec()).map_err(|_| Error::Invalid("A stored secret is not text."))
}

fn aead(key: &Key) -> Result<LessSafeKey> {
    UnboundKey::new(&CHACHA20_POLY1305, &key.bytes)
        .map(LessSafeKey::new)
        .map_err(|_| Error::Invalid("The gateway secret key is not valid."))
}

fn new_key(id: u32, created_at: i64) -> Result<Key> {
    let mut bytes = [0u8; KEY_LEN];
    random(&mut bytes)?;
    Ok(Key {
        id,
        created_at,
        bytes,
    })
}

fn random(bytes: &mut [u8]) -> Result<()> {
    SystemRandom::new()
        .fill(bytes)
        .map_err(|_| Error::Invalid("Cannot read random bytes."))
}

/// The keys of `path`; `None` when the file is missing, empty or not a keyring.
fn read(path: &Path) -> Result<Option<Vec<Key>>> {
    let bytes = match fs::read(path) {
        Ok(bytes) => bytes,
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(None),
        Err(error) => return Err(error.into()),
    };
    if bytes.is_empty() || bytes.len() % RECORD_LEN != 0 {
        return Ok(None);
    }
    let keys = bytes
        .as_chunks::<RECORD_LEN>()
        .0
        .iter()
        .filter_map(|record| {
            let (id, rest) = record.split_first_chunk::<4>()?;
            let (created_at, key) = rest.split_first_chunk::<8>()?;
            Some(Key {
                id: u32::from_le_bytes(*id),
                created_at: i64::from_le_bytes(*created_at),
                bytes: key.try_into().ok()?,
            })
        })
        .collect();
    Ok(Some(keys))
}

/// Write the keyring beside its final name, then rename it.
fn write(path: &Path, keys: &[Key]) -> Result<()> {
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
    for key in keys {
        file.write_all(&key.id.to_le_bytes())?;
        file.write_all(&key.created_at.to_le_bytes())?;
        file.write_all(&key.bytes)?;
    }
    file.sync_all()?;
    drop(file);
    fs::rename(&temp, path)?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::{Cipher, RECORD_LEN};
    use std::fs;
    use std::path::PathBuf;

    fn temp() -> PathBuf {
        static NEXT: std::sync::atomic::AtomicU32 = std::sync::atomic::AtomicU32::new(0);
        let n = NEXT.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        let path = std::env::temp_dir().join(format!(
            "vis-secret-key-{}-{n}-{}",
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
        let cipher = Cipher::in_dir(&dir, 1).unwrap();
        let (id, sealed) = cipher.seal("hunter2-long-value").unwrap();
        assert!(!sealed.windows(10).any(|w| w == b"hunter2-lo"));
        assert_eq!(sealed.len(), 12 + "hunter2-long-value".len() + 16);
        assert_eq!(cipher.open(id, &sealed).unwrap(), "hunter2-long-value");
        assert!(Cipher::ephemeral(1).unwrap().open(id, &sealed).is_err());
        fs::remove_dir_all(&dir).unwrap();
    }

    #[test]
    fn the_key_file_is_created_once_with_owner_only_access() {
        let dir = temp();
        let first = Cipher::in_dir(&dir, 1).unwrap();
        assert_eq!(fs::read(dir.join("secret.key")).unwrap().len(), RECORD_LEN);
        let again = Cipher::in_dir(&dir, 2).unwrap();
        let (id, sealed) = first.seal("value-123456789").unwrap();
        assert_eq!(again.open(id, &sealed).unwrap(), "value-123456789");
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

    #[test]
    fn rotation_keeps_old_values_open_until_the_old_key_retires() {
        let dir = temp();
        let cipher = Cipher::in_dir(&dir, 0).unwrap();
        let (old, sealed) = cipher.seal("old-value-123456").unwrap();
        assert!(!cipher.due(10, 100));
        assert!(cipher.due(100, 100));
        cipher.rotate(100).unwrap();
        assert!(!cipher.due(150, 100));
        assert_eq!(
            fs::read(dir.join("secret.key")).unwrap().len(),
            2 * RECORD_LEN
        );
        let (new, _) = cipher.seal("new-value-123456").unwrap();
        assert_ne!(old, new);
        assert_eq!(cipher.open(old, &sealed).unwrap(), "old-value-123456");
        cipher.retire().unwrap();
        assert!(cipher.open(old, &sealed).is_err());
        let reopened = Cipher::in_dir(&dir, 200).unwrap();
        assert!(!reopened.due(150, 100));
        assert_eq!(fs::read(dir.join("secret.key")).unwrap().len(), RECORD_LEN);
        fs::remove_dir_all(&dir).unwrap();
    }

    #[test]
    fn a_broken_key_file_is_replaced() {
        let dir = temp();
        fs::write(dir.join("secret.key"), b"short").unwrap();
        let cipher = Cipher::in_dir(&dir, 1).unwrap();
        let (id, sealed) = cipher.seal("value-123456789").unwrap();
        assert_eq!(cipher.open(id, &sealed).unwrap(), "value-123456789");
        assert_eq!(fs::read(dir.join("secret.key")).unwrap().len(), RECORD_LEN);
        fs::remove_dir_all(&dir).unwrap();
    }
}
