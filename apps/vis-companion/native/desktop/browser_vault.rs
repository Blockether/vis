//! Local Vis logins only. The Mac Keychain holds a random encryption key per profile.
use super::ProfileId;
use ring::{
    aead,
    rand::{SecureRandom, SystemRandom},
};
use security_framework::passwords;
use std::{
    collections::BTreeMap,
    fs,
    io::{Read, Write},
    path::Path,
    sync::Mutex,
};
use tauri::Url;
use zeroize::{Zeroize, Zeroizing};

const LIMIT: u64 = 16 * 1024 * 1024;
const SERVICE: &str = "com.blockether.vis.browser.vault";
const LOCKED: &str = "Could not unlock this profile. Allow Vis access to its key in Keychain.";
const STORAGE: &str = "Could not save this Space’s logins.";
const FORMAT: &str =
    "Choose a Safari or Chrome passwords CSV with URL, username and password columns.";
const INPUT: &str = "Choose a regular CSV file up to 16 MB.";
const EMPTY: &str = "No imported login for this HTTPS site in this Space.";
static LOCK: Mutex<()> = Mutex::new(());

#[derive(serde::Serialize)]
pub struct Summary {
    imported: usize,
    skipped: usize,
}

#[derive(serde::Serialize, serde::Deserialize)]
pub(super) struct Login {
    pub username: String,
    pub password: String,
}

impl Drop for Login {
    fn drop(&mut self) {
        self.username.zeroize();
        self.password.zeroize();
    }
}

type Logins = BTreeMap<String, Vec<Login>>;
type Result<T> = std::result::Result<T, &'static str>;

pub(super) fn origin(url: &Url) -> Option<String> {
    (url.scheme() == "https"
        && url.has_host()
        && url.username().is_empty()
        && url.password().is_none())
    .then(|| url.origin().ascii_serialization())
}

fn merge(data: &[u8], logins: &mut Logins) -> Result<Summary> {
    let mut csv = csv::ReaderBuilder::new().flexible(true).from_reader(data);
    let headers = csv.headers().map_err(|_| FORMAT)?.clone();
    let column = |name| {
        let mut found = headers
            .iter()
            .enumerate()
            .filter(|(_, header)| header.trim().eq_ignore_ascii_case(name));
        let index = found.next().ok_or(FORMAT)?.0;
        found.next().is_none().then_some(index).ok_or(FORMAT)
    };
    let (site, user, secret) = (column("url")?, column("username")?, column("password")?);
    let mut summary = Summary {
        imported: 0,
        skipped: 0,
    };
    for row in csv.records() {
        let row = row.map_err(|_| FORMAT)?;
        summary.skipped += 1;
        if row.len() != headers.len() {
            continue;
        }
        let Some(host) = Url::parse(&row[site]).ok().as_ref().and_then(origin) else {
            continue;
        };
        let (username, password) = (&row[user], &row[secret]);
        if username.trim().is_empty()
            || username.len() > 512
            || username.chars().any(char::is_control)
            || password.is_empty()
            || password.len() > 4096
            || password.contains(['\0', '\n', '\r'])
        {
            continue;
        }
        let accounts = logins.entry(host).or_default();
        if accounts.iter().any(|entry| entry.username == username) {
            continue;
        }
        accounts.push(Login {
            username: username.into(),
            password: password.into(),
        });
        summary.skipped -= 1;
        summary.imported += 1;
    }
    Ok(summary)
}

fn read(path: &Path) -> Result<Zeroizing<Vec<u8>>> {
    if !path
        .symlink_metadata()
        .is_ok_and(|m| m.is_file() && m.len() <= LIMIT)
    {
        return Err(INPUT);
    }
    let file = fs::File::open(path).map_err(|_| INPUT)?;
    let mut data = Zeroizing::new(Vec::new());
    file.take(LIMIT + 1)
        .read_to_end(&mut data)
        .map_err(|_| INPUT)?;
    if data.len() as u64 > LIMIT {
        return Err(INPUT);
    }
    Ok(data)
}

fn key(account: &str, create: bool) -> Result<aead::LessSafeKey> {
    let bytes = match passwords::get_generic_password(SERVICE, account) {
        Ok(stored) => Zeroizing::new(stored),
        Err(e) if create && e.code() == -25300 => {
            let mut fresh = Zeroizing::new(vec![0; aead::AES_256_GCM.key_len()]);
            SystemRandom::new().fill(&mut fresh).map_err(|_| STORAGE)?;
            passwords::set_generic_password(SERVICE, account, &fresh).map_err(|_| LOCKED)?;
            fresh
        }
        Err(_) => return Err(LOCKED),
    };
    aead::UnboundKey::new(&aead::AES_256_GCM, &bytes)
        .map(aead::LessSafeKey::new)
        .map_err(|_| LOCKED)
}

fn load(path: &Path, profile: ProfileId, key: &aead::LessSafeKey) -> Result<Logins> {
    let mut content = read(path).map_err(|_| LOCKED)?;
    let (nonce, data) = content
        .split_at_mut_checked(aead::NONCE_LEN)
        .ok_or(LOCKED)?;
    let nonce = aead::Nonce::try_assume_unique_for_key(nonce).map_err(|_| LOCKED)?;
    let plain = key
        .open_in_place(nonce, aead::Aad::from(profile.0), data)
        .map_err(|_| LOCKED)?;
    serde_json::from_slice(plain).map_err(|_| LOCKED)
}

fn save(path: &Path, profile: ProfileId, key: &aead::LessSafeKey, logins: &Logins) -> Result<()> {
    let mut nonce = [0; aead::NONCE_LEN];
    SystemRandom::new().fill(&mut nonce).map_err(|_| STORAGE)?;
    let mut data = Zeroizing::new(serde_json::to_vec(logins).map_err(|_| STORAGE)?);
    let tag = key
        .seal_in_place_separate_tag(
            aead::Nonce::assume_unique_for_key(nonce),
            aead::Aad::from(profile.0),
            &mut data,
        )
        .map_err(|_| STORAGE)?;
    if (nonce.len() + data.len() + tag.as_ref().len()) as u64 > LIMIT {
        return Err(STORAGE);
    }
    let folder = path.parent().ok_or(STORAGE)?;
    fs::create_dir_all(folder).map_err(|_| STORAGE)?;
    let mut file = tempfile::NamedTempFile::new_in(folder).map_err(|_| STORAGE)?;
    file.write_all(&nonce)
        .and_then(|_| file.write_all(&data))
        .and_then(|_| file.write_all(tag.as_ref()))
        .and_then(|_| file.as_file().sync_all())
        .map_err(|_| STORAGE)?;
    file.persist(path).map_err(|_| STORAGE)?;
    Ok(())
}

fn account(profile: ProfileId) -> String {
    format!("{:032x}", u128::from_be_bytes(profile.0))
}

pub(super) fn import(root: &Path, profile: ProfileId, path: &Path) -> Result<Summary> {
    let data = read(path)?;
    let _guard = LOCK.lock().map_err(|_| LOCKED)?;
    let account = account(profile);
    let file = root.join(&account);
    let existing = file
        .try_exists()
        .map_err(|_| LOCKED)?
        .then(|| key(&account, false))
        .transpose()?;
    let mut entries = match &existing {
        Some(key) => load(&file, profile, key)?,
        None => Logins::new(),
    };
    let summary = merge(&data, &mut entries)?;
    if summary.imported > 0 {
        let key = match existing {
            Some(key) => key,
            None => key(&account, true)?,
        };
        save(&file, profile, &key, &entries)?;
    }
    Ok(summary)
}

pub(super) fn matches(root: &Path, profile: ProfileId, origin: &str) -> Result<Vec<Login>> {
    let _guard = LOCK.lock().map_err(|_| LOCKED)?;
    let account = account(profile);
    let file = root.join(&account);
    if !file.try_exists().map_err(|_| LOCKED)? {
        return Err(EMPTY);
    }
    load(&file, profile, &key(&account, false)?)?
        .remove(origin)
        .ok_or(EMPTY)
}

pub(super) fn clear(root: &Path, profile: ProfileId) -> Result<()> {
    let _guard = LOCK.lock().map_err(|_| LOCKED)?;
    let account = account(profile);
    match fs::remove_file(root.join(&account)) {
        Err(e) if e.kind() != std::io::ErrorKind::NotFound => return Err(STORAGE),
        _ => {}
    }
    match passwords::delete_generic_password(SERVICE, &account) {
        Ok(()) => Ok(()),
        Err(e) if e.code() == -25300 => Ok(()),
        Err(_) => Err(LOCKED),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    const CHROME: &[u8] = b"name,url,username,password,note\r\ndemo,https://demo.invalid/account,person,\"demo,one\",\"a\nb\"\r\n";
    const SAFARI: &[u8] = b"\xef\xbb\xbfTitle,URL,Username,Password,Notes,OTPAuth\nDemo,https://DEMO.invalid:443/,person,duplicate,,\nDemo,https://demo.invalid,other,test,,\n";

    #[test]
    fn imports_official_columns_without_overwriting_or_returning_logins() {
        let mut data = Logins::new();
        assert_eq!(merge(CHROME, &mut data).unwrap().imported, 1);
        let counts = merge(SAFARI, &mut data).unwrap();
        assert_eq!(
            serde_json::to_string(&counts).unwrap(),
            r#"{"imported":1,"skipped":1}"#
        );
        let accounts = data.get("https://demo.invalid").unwrap();
        assert_eq!(accounts.len(), 2);
        assert!(accounts[0].password == "demo,one");
        assert_eq!(merge(SAFARI, &mut data).unwrap().imported, 0);
    }

    #[test]
    fn requires_exact_https_origin_and_well_formed_columns() {
        let mut data = Logins::new();
        assert!(merge(b"url,username,username,password\n", &mut data).is_err());
        assert!(merge(b"name,password,note\n", &mut data).is_err());
        let summary = merge(b"password,url,username\nx,http://demo.invalid,a\nx,https://a@demo.invalid,a\nx,file:///dev/null,b\n,https://demo.invalid,a\nx,https://demo.invalid:123,b\nx,https://demo.invalid:443\n", &mut data).unwrap();
        assert_eq!(summary.skipped, 5);
        assert_eq!(summary.imported, 1);
        assert!(data.contains_key("https://demo.invalid:123"));
        assert!(!data.contains_key("https://demo.invalid"));
    }

    #[test]
    fn encrypted_store_round_trips_only_for_its_profile() {
        let dir = tempfile::tempdir().unwrap();
        let file = dir.path().join("test");
        let profile = ProfileId([1; 16]);
        let key =
            aead::LessSafeKey::new(aead::UnboundKey::new(&aead::AES_256_GCM, &[9; 32]).unwrap());
        let mut data = Logins::new();
        merge(CHROME, &mut data).unwrap();
        save(&file, profile, &key, &data).unwrap();
        drop(data);
        let mut encrypted = fs::read(&file).unwrap();
        assert!(!encrypted.windows(8).any(|s| s == b"demo,one"));
        let restored = load(&file, profile, &key).unwrap();
        assert!(restored.get("https://demo.invalid").unwrap()[0].password == "demo,one");
        assert!(load(&file, ProfileId([2; 16]), &key).is_err());
        *encrypted.last_mut().unwrap() ^= 1;
        fs::write(&file, encrypted).unwrap();
        assert!(load(&file, profile, &key).is_err());
    }

    #[test]
    fn ignores_directories_links_and_large_exports() {
        let dir = tempfile::tempdir().unwrap();
        assert!(read(dir.path()).is_err());
        let file = dir.path().join("file");
        let link = dir.path().join("link");
        fs::write(&file, CHROME).unwrap();
        std::os::unix::fs::symlink(&file, &link).unwrap();
        assert!(read(&link).is_err());
        fs::File::create(&file).unwrap().set_len(LIMIT + 1).unwrap();
        assert!(read(&file).is_err());
    }
}
