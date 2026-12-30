//! Local Vis logins only. The OS stores one random encryption key per Space.
use super::ProfileId;
use ring::{
    aead,
    rand::{SecureRandom, SystemRandom},
};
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
#[cfg(target_os = "macos")]
const LOCKED: &str = "Could not unlock this profile. Allow Vis access to its key in Keychain.";
#[cfg(target_os = "windows")]
const LOCKED: &str = "Could not unlock this profile. Check Windows Credential Manager.";
#[cfg(target_os = "linux")]
const LOCKED: &str =
    "Could not unlock this profile. Enable Secret Service and unlock your keyring.";
const STORAGE: &str = "Could not save this Space’s logins.";
const FORMAT: &str = "Choose a password export with URL, username and password columns. If the headings are translated, export in English.";
const INPUT: &str = "Choose a regular CSV or ZIP file up to 16 MB.";
const EMPTY: &str = "No imported login for this HTTPS site in this Space.";
static LOCK: Mutex<()> = Mutex::new(());

#[derive(serde::Serialize)]
pub struct Summary {
    imported: usize,
    skipped: usize,
}

#[cfg(target_os = "macos")]
#[derive(serde::Deserialize)]
#[serde(deny_unknown_fields)]
pub(super) struct Incoming {
    pub url: String,
    pub username: String,
    pub password: String,
}

#[cfg(target_os = "macos")]
impl Drop for Incoming {
    fn drop(&mut self) {
        self.url.zeroize();
        self.username.zeroize();
        self.password.zeroize();
    }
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
        if row.len() != headers.len() {
            summary.skipped += 1;
            continue;
        }
        summary.add(logins, &row[site], &row[user], &row[secret]);
    }
    Ok(summary)
}

impl Summary {
    // Both import paths keep existing accounts and match only the exact HTTPS origin.
    fn add(&mut self, logins: &mut Logins, site: &str, username: &str, password: &str) {
        self.skipped += 1;
        let Some(host) = Url::parse(site).ok().as_ref().and_then(origin) else {
            return;
        };
        if username.trim().is_empty()
            || username.len() > 512
            || username.chars().any(char::is_control)
            || password.is_empty()
            || password.len() > 4096
            || password.contains(['\0', '\n', '\r'])
        {
            return;
        }
        let accounts = logins.entry(host).or_default();
        if accounts.iter().any(|entry| entry.username == username) {
            return;
        }
        accounts.push(Login {
            username: username.into(),
            password: password.into(),
        });
        self.skipped -= 1;
        self.imported += 1;
    }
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

#[cfg(target_os = "macos")]
mod keys {
    use super::{LOCKED, Result, SERVICE};
    use security_framework::passwords;

    const ITEM_NOT_FOUND: i32 = -25300;

    pub(super) fn get(account: &str) -> Result<Option<Vec<u8>>> {
        match passwords::get_generic_password(SERVICE, account) {
            Ok(bytes) => Ok(Some(bytes)),
            Err(error) if error.code() == ITEM_NOT_FOUND => Ok(None),
            Err(_) => Err(LOCKED),
        }
    }

    pub(super) fn set(account: &str, bytes: &[u8]) -> Result<()> {
        passwords::set_generic_password(SERVICE, account, bytes).map_err(|_| LOCKED)
    }

    pub(super) fn remove(account: &str) -> Result<()> {
        match passwords::delete_generic_password(SERVICE, account) {
            Ok(()) => Ok(()),
            Err(error) if error.code() == ITEM_NOT_FOUND => Ok(()),
            Err(_) => Err(LOCKED),
        }
    }
}

#[cfg(any(target_os = "windows", target_os = "linux"))]
mod keys {
    use super::{LOCKED, Result, SERVICE};
    #[cfg(target_os = "linux")]
    use keyring::secret_service::SsCredential as Credential;
    #[cfg(target_os = "windows")]
    use keyring::windows::WinCredential as Credential;
    use keyring::{Error, credential::CredentialApi};

    // Choose the persistent OS backend explicitly. Missing features must fail the build.
    fn item(account: &str) -> Result<Credential> {
        Credential::new_with_target(None, SERVICE, account).map_err(|_| LOCKED)
    }

    pub(super) fn get(account: &str) -> Result<Option<Vec<u8>>> {
        match item(account)?.get_secret() {
            Ok(bytes) => Ok(Some(bytes)),
            Err(Error::NoEntry) => Ok(None),
            Err(_) => Err(LOCKED),
        }
    }

    pub(super) fn set(account: &str, bytes: &[u8]) -> Result<()> {
        item(account)?.set_secret(bytes).map_err(|_| LOCKED)
    }

    pub(super) fn remove(account: &str) -> Result<()> {
        match item(account)?.delete_credential() {
            Ok(()) | Err(Error::NoEntry) => Ok(()),
            Err(_) => Err(LOCKED),
        }
    }
}

fn key(account: &str, create: bool) -> Result<aead::LessSafeKey> {
    let bytes = match keys::get(account)? {
        Some(stored) => Zeroizing::new(stored),
        None if create => {
            let mut fresh = Zeroizing::new(vec![0; aead::AES_256_GCM.key_len()]);
            SystemRandom::new().fill(&mut fresh).map_err(|_| STORAGE)?;
            keys::set(account, &fresh)?;
            fresh
        }
        None => return Err(LOCKED),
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

#[derive(Clone, Copy, serde::Deserialize)]
#[serde(rename_all = "lowercase")]
pub enum Source {
    Chrome,
    Safari,
}

fn table(path: &Path, source: Source) -> Result<Zeroizing<Vec<u8>>> {
    let data = read(path)?;
    if data.starts_with(b"PK\x03\x04") {
        return match source {
            Source::Safari => super::archive::passwords(&data),
            Source::Chrome => Err("Choose a CSV exported by Google Password Manager."),
        };
    }
    Ok(data)
}

pub(super) fn import(
    root: &Path,
    profile: ProfileId,
    path: &Path,
    source: Source,
) -> Result<Summary> {
    let data = table(path, source)?;
    update(root, profile, |entries| merge(&data, entries))
}

#[cfg(target_os = "macos")]
fn merge_exchange(logins: Vec<Incoming>, skipped: usize, entries: &mut Logins) -> Result<Summary> {
    skipped.checked_add(logins.len()).ok_or(FORMAT)?;
    let mut summary = Summary {
        imported: 0,
        skipped,
    };
    for login in logins {
        summary.add(entries, &login.url, &login.username, &login.password);
    }
    Ok(summary)
}

#[cfg(target_os = "macos")]
pub(super) fn exchange(
    root: &Path,
    profile: ProfileId,
    logins: Vec<Incoming>,
    skipped: usize,
) -> Result<Summary> {
    update(root, profile, |entries| {
        merge_exchange(logins, skipped, entries)
    })
}

fn update(
    root: &Path,
    profile: ProfileId,
    merge: impl FnOnce(&mut Logins) -> Result<Summary>,
) -> Result<Summary> {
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
    let summary = merge(&mut entries)?;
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
    keys::remove(&account)
}

#[cfg(test)]
mod tests {
    use super::*;
    const CHROME: &[u8] = b"name,url,username,password,note\r\ndemo,https://demo.invalid/account,person,\"demo,one\",\"a\nb\"\r\n";
    const SAFARI: &[u8] = b"\xef\xbb\xbfTitle,URL,Username,Password,Notes,OTPAuth\nDemo,https://DEMO.invalid:443/,person,duplicate,,\nDemo,https://demo.invalid,other,test,,\n";

    #[test]
    fn import_errors_explain_accepted_files_and_localized_exports() {
        let dir = tempfile::tempdir().unwrap();
        let err = read(dir.path()).unwrap_err();
        assert!(err.contains("CSV or ZIP"));
        let result = merge("adres,login,hasło\n".as_bytes(), &mut Logins::new());
        assert!(result.err().unwrap().contains("English"));
    }

    #[test]
    fn archive_selection_depends_on_content_not_file_name() {
        use zip::{ZipWriter, write::SimpleFileOptions};
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("export.csv");
        let mut archive = ZipWriter::new(fs::File::create(&path).unwrap());
        archive
            .start_file("Hasła.csv", SimpleFileOptions::default())
            .unwrap();
        archive.write_all(SAFARI).unwrap();
        drop(archive.finish().unwrap());
        assert!(table(&path, Source::Chrome).is_err());
        assert_eq!(table(&path, Source::Safari).unwrap().as_slice(), SAFARI);
        fs::write(&path, b"PK\x03\x04broken").unwrap();
        assert!(table(&path, Source::Safari).is_err());
        let path = dir.path().join("export.zip");
        fs::write(&path, CHROME).unwrap();
        assert_eq!(table(&path, Source::Chrome).unwrap().as_slice(), CHROME);
    }

    #[cfg(target_os = "macos")]
    #[test]
    fn consent_exchange_shares_csv_origin_checks_and_preserves_existing_accounts() {
        let mut entries = Logins::new();
        merge(CHROME, &mut entries).unwrap();
        let batch = serde_json::from_str::<Vec<Incoming>>(
            r#"[
            {"url":"https://DEMO.invalid:443/path","username":"person","password":"duplicate"},
            {"url":"https://demo.invalid:8080","username":"person","password":"separate"},
            {"url":"https://demo.invalid","username":"日本語","password":"sample"},
            {"url":"https://demo.invalid","username":"日本語","password":"duplicate"},
            {"url":"http://demo.invalid","username":"test","password":"sample"},
            {"url":"https://user@demo.invalid","username":"test","password":"sample"},
            {"url":"https://demo.invalid","username":" ","password":"sample"},
            {"url":"https://demo.invalid","username":"test","password":"bad\nline"}
        ]"#,
        )
        .unwrap();
        let counts = merge_exchange(batch, 3, &mut entries).unwrap();
        assert_eq!((counts.imported, counts.skipped), (2, 9));
        assert_eq!(entries.len(), 2);
        assert_eq!(entries.get("https://demo.invalid:8080").unwrap().len(), 1);
        let accounts = entries.get("https://demo.invalid").unwrap();
        assert_eq!(accounts.len(), 2);
        assert!(accounts[0].password == "demo,one");
        assert!(accounts[1].password == "sample");
    }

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
        fs::write(&file, CHROME).unwrap();
        #[cfg(unix)]
        {
            let link = dir.path().join("link");
            std::os::unix::fs::symlink(&file, &link).unwrap();
            assert!(read(&link).is_err());
        }
        fs::File::create(&file).unwrap().set_len(LIMIT + 1).unwrap();
        assert!(read(&file).is_err());
    }
}
