use crate::native::accounts::{self, Account};
use crate::native::host::{
    ConfiguredProvider, CopilotKeychain, NativeTime, OAuthClient, ProviderConfig, configured,
};
use crate::{Configured, CredentialError, Credentials, Resolved, json_request};
use serde_json::Value;
use std::{
    cell::RefCell,
    collections::{BTreeMap, HashSet},
    fs::{self, File, OpenOptions},
    io::{self, Read, Write},
    path::{Path, PathBuf},
    process::Stdio,
    rc::Rc,
    sync::{LazyLock, Mutex},
    time::Duration,
};
use vis_llm_providers::{
    alibaba_console::{
        AccessKey, Site,
        oauth::{self, Session},
    },
    auth::{self, AuthError, ClientCredentials, CopilotLease, CopilotOAuth, OAuth, OAuthToken},
    codec::cloud_code,
    ports::{ClockPort, HttpPort, LocalFuture},
    presets::{ApiStyle, AuthKind, PRESETS, preset},
};

const MAX_FILE: u64 = 1 << 20;
const MAX_COMMAND: u64 = 65_536;
static LOCKS: LazyLock<Mutex<HashSet<PathBuf>>> = LazyLock::new(|| Mutex::new(HashSet::new()));
type Result<T> = std::result::Result<T, CredentialError>;

pub(crate) fn adapter(id: &str) -> Option<OAuth> {
    Some(match id {
        "anthropic-coding-plan" => OAuth::Anthropic,
        "openai-codex" => OAuth::Codex,
        "github-copilot" => OAuth::Copilot,
        "antigravity" => OAuth::Antigravity,
        _ => return None,
    })
}

fn unavailable(_: impl std::fmt::Debug) -> CredentialError {
    CredentialError::Unavailable
}
pub(crate) fn read(path: &Path) -> io::Result<Option<Vec<u8>>> {
    let input = match File::open(path) {
        Ok(input) => input,
        Err(e) if e.kind() == io::ErrorKind::NotFound => return Ok(None),
        Err(e) => return Err(e),
    };
    if !input.metadata()?.is_file() {
        return Err(io::Error::other("credential is not a file"));
    }
    let mut bytes = Vec::new();
    input.take(MAX_FILE + 1).read_to_end(&mut bytes)?;
    if bytes.len() as u64 > MAX_FILE {
        return Err(io::Error::other("credential is too large"));
    }
    Ok(Some(bytes))
}

fn mkdir(path: &Path) -> io::Result<()> {
    let mut maker = fs::DirBuilder::new();
    maker.recursive(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::DirBuilderExt;
        maker.mode(0o700);
    }
    maker.create(path)
}
fn private_create(path: &Path, unique: bool) -> io::Result<File> {
    let mut opts = OpenOptions::new();
    if unique {
        opts.create_new(true);
    } else {
        opts.create(true);
    }
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt;
        opts.mode(0o600);
    }
    opts.read(true).write(true).open(path)
}
fn write(path: &Path, bytes: &[u8]) -> io::Result<()> {
    let path = if path.is_symlink() {
        path.canonicalize()?
    } else {
        path.to_owned()
    };
    write_at(&path, bytes)
}

pub(crate) fn write_at(path: &Path, bytes: &[u8]) -> io::Result<()> {
    let dir = path
        .parent()
        .ok_or_else(|| io::Error::other("state file has no parent"))?;
    mkdir(dir)?;
    let tag = random_tag().map_err(|_| io::Error::other("random source failed"))?;
    let tmp = dir.join(format!(
        ".{}.tmp-{tag}",
        path.file_name().unwrap_or_default().to_string_lossy()
    ));
    let mut file = private_create(&tmp, true)?;
    let result = (|| {
        file.write_all(bytes)?;
        file.sync_all()?;
        drop(file);
        fs::rename(&tmp, path)
    })();
    if result.is_err() {
        let _ = fs::remove_file(tmp);
    }
    result
}
fn remove(path: &Path) -> io::Result<bool> {
    match fs::remove_file(path) {
        Ok(()) => Ok(true),
        Err(e) if e.kind() == io::ErrorKind::NotFound => Ok(false),
        Err(e) => Err(e),
    }
}

pub(crate) fn random_tag() -> Result<String> {
    let mut bytes = [0u8; 16];
    getrandom::fill(&mut bytes).map_err(unavailable)?;
    bytes[6] = (bytes[6] & 15) | 64;
    bytes[8] = (bytes[8] & 63) | 128;
    let [a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p] = bytes;
    Ok(format!(
        "{a:02x}{b:02x}{c:02x}{d:02x}-{e:02x}{f:02x}-{g:02x}{h:02x}-{i:02x}{j:02x}-{k:02x}{l:02x}{m:02x}{n:02x}{o:02x}{p:02x}"
    ))
}

struct ProcessLock(PathBuf);
impl Drop for ProcessLock {
    fn drop(&mut self) {
        if let Ok(mut locks) = LOCKS.lock() {
            locks.remove(&self.0);
        }
    }
}
struct Lock {
    _file: File,
    _process: ProcessLock,
}
async fn lock(path: PathBuf) -> Result<Lock> {
    const WAIT: Duration = Duration::from_millis(50);
    let work = async move {
        let parent = path.parent().ok_or(CredentialError::Unavailable)?;
        mkdir(parent).map_err(unavailable)?;
        let basename = path.file_name().ok_or(CredentialError::Unavailable)?;
        let path = parent.canonicalize().map_err(unavailable)?.join(basename);
        let path = if path.is_symlink() {
            path.canonicalize().map_err(unavailable)?
        } else {
            path
        };
        loop {
            if LOCKS.lock().map_err(unavailable)?.insert(path.clone()) {
                break;
            }
            tokio::time::sleep(WAIT).await;
        }
        let process = ProcessLock(path.clone());
        let file = private_create(&path, false).map_err(unavailable)?;
        loop {
            #[cfg(unix)]
            {
                use rustix::{
                    fs::{FlockOperation, fcntl_lock},
                    io::Errno,
                };
                match fcntl_lock(&file, FlockOperation::NonBlockingLockExclusive) {
                    Ok(()) => break,
                    Err(Errno::ACCESS | Errno::AGAIN | Errno::INTR) => {}
                    Err(_) => return Err(CredentialError::Unavailable),
                }
            }
            #[cfg(not(unix))]
            {
                use std::fs::TryLockError;
                match file.try_lock() {
                    Ok(()) => break,
                    Err(TryLockError::WouldBlock) => {}
                    Err(TryLockError::Error(_)) => return Err(CredentialError::Unavailable),
                }
            }
            tokio::time::sleep(WAIT).await;
        }
        Ok(Lock {
            _file: file,
            _process: process,
        })
    };
    tokio::time::timeout(Duration::from_secs(20), work)
        .await
        .map_err(unavailable)?
}

fn clean(s: &str) -> Option<&str> {
    let s = s.trim();
    (!s.is_empty()).then_some(s)
}
fn env_key(id: &str) -> Option<String> {
    preset(id)?.env.iter().find_map(|k| {
        std::env::var(k)
            .ok()
            .and_then(|s| clean(&s).map(str::to_owned))
    })
}
/// A static key, as in Vis `key_store/detect-key`: the environment wins over the saved file.
fn static_key(
    env: Option<String>,
    saved: impl FnOnce() -> Result<Option<String>>,
) -> Result<String> {
    match env {
        Some(key) => Ok(key),
        None => saved()?.ok_or(CredentialError::Missing),
    }
}
fn trust_builtin(entry: &ConfiguredProvider) -> bool {
    preset(&entry.id).is_some_and(|p| {
        entry
            .base_url
            .as_deref()
            .is_none_or(|url| url.trim_end_matches('/') == p.base_url.trim_end_matches('/'))
    })
}

fn custom_loopback(entry: &ConfiguredProvider) -> bool {
    if preset(&entry.id).is_some() {
        return false;
    }
    let Some(uri) = entry
        .base_url
        .as_deref()
        .and_then(|url| url.parse::<http::Uri>().ok())
    else {
        return false;
    };
    matches!(uri.scheme_str(), Some("http" | "https"))
        && uri.authority().is_some_and(|authority| {
            !authority.as_str().contains('@')
                && authority
                    .host()
                    .trim_matches(['[', ']'])
                    .parse::<std::net::IpAddr>()
                    .is_ok_and(|ip| ip.is_loopback())
        })
}

struct CommandResult {
    argv: Vec<String>,
    token: Option<String>,
    until: u64,
}
async fn command(argv: &[String]) -> Option<String> {
    let (binary, args) = argv.split_first()?;
    if argv.iter().any(|arg| arg.trim().is_empty()) {
        return None;
    }
    let mut child = tokio::process::Command::new(binary)
        .args(args)
        .stdin(Stdio::null())
        .stderr(Stdio::null())
        .stdout(Stdio::piped())
        .kill_on_drop(true)
        .spawn()
        .ok()?;
    let mut stdout = child.stdout.take()?;
    use tokio::io::AsyncReadExt;
    let mut bytes = Vec::new();
    let work = async {
        (&mut stdout)
            .take(MAX_COMMAND)
            .read_to_end(&mut bytes)
            .await
            .ok()?;
        tokio::io::copy(&mut stdout, &mut tokio::io::sink())
            .await
            .ok()?;
        child.wait().await.ok()?.success().then_some(())
    };
    tokio::time::timeout(Duration::from_secs(15), work)
        .await
        .ok()
        .flatten()?;
    clean(&String::from_utf8_lossy(&bytes)).map(str::to_owned)
}

#[cfg(target_os = "macos")]
pub fn macos_copilot_keychain(path: PathBuf) -> Option<CopilotKeychain> {
    if !path.is_absolute() {
        return None;
    }
    let argv: Vec<_> = [
        "/usr/bin/security",
        "find-generic-password",
        "-s",
        "copilot-cli",
        "-a",
        "github.com",
        "-w",
        path.to_str()?,
    ]
    .into_iter()
    .map(str::to_owned)
    .collect();
    Some(Rc::new(move || {
        let argv = argv.clone();
        Box::pin(async move {
            tokio::time::timeout(Duration::from_secs(5), command(&argv))
                .await
                .ok()
                .flatten()
        })
    }))
}

type Gate = Rc<tokio::sync::Mutex<()>>;
/// A provider kind and, for a shared key book, its plan.
type Target = (&'static str, Option<&'static str>);
/// The new file of a migration and, for a shared key book, the plan it takes.
type Move<'a> = (PathBuf, Option<&'a str>);

pub(crate) struct NativeCredentials {
    home: PathBuf,
    clients: BTreeMap<String, OAuthClient>,
    pub(crate) config: RefCell<ProviderConfig>,
    http: Rc<dyn HttpPort>,
    time: Rc<NativeTime>,
    command_cache: RefCell<BTreeMap<String, CommandResult>>,
    /// One gate per purpose and account (or provider, for key commands).
    /// A refresh of one account never waits for another.
    gates: RefCell<BTreeMap<(&'static str, String), Gate>>,
    pub(crate) copilot_domain: Option<String>,
    copilot_keychain: Option<CopilotKeychain>,
    keychain_cache: RefCell<Option<(u64, Option<String>)>>,
    /// Copilot leases by account UUID, with the OAuth hash that minted each.
    copilot: RefCell<BTreeMap<String, (String, CopilotLease)>>,
    /// Cloud Code projects by account UUID, with the token that found each.
    project: RefCell<BTreeMap<String, (String, String)>>,
}

/// The Copilot auth file from before accounts. Enterprise domains had their own.
fn copilot_legacy_file(domain: Option<&str>) -> String {
    domain.map_or_else(
        || OAuth::Copilot.file().into(),
        |domain| {
            let hash = auth::copilot_cache_account(domain);
            let tag = hash.split_once(':').map_or(hash.as_str(), |(_, tag)| tag);
            format!("github-copilot-auth-{tag}.json")
        },
    )
}

/// The directory of a kind's account files. An enterprise Copilot realm keeps
/// its own subdirectory, so it never uses a public GitHub sign-in.
fn auth_dir(home: &Path, provider: &str, copilot_domain: Option<&str>) -> PathBuf {
    let dir = accounts::dir(home, provider);
    match copilot_domain {
        Some(domain) if provider == "github-copilot" => {
            let hash = auth::copilot_cache_account(domain);
            let tag = hash.split_once(':').map_or(hash.as_str(), |(_, tag)| tag);
            dir.join(tag)
        }
        _ => dir,
    }
}

/// The Alibaba plans that read their quota through an Alibaba Cloud console sign-in.
pub(crate) const CONSOLE_PLANS: [&str; 2] = ["alibaba-coding-plan", "alibaba-token-plan"];

/// The name of a console site in auth file paths.
fn site_name(site: Site) -> &'static str {
    if site.international { "intl" } else { "cn" }
}

/// The Alibaba Cloud sign-in to one console site: `auth/alibaba-cloud/<intl|cn>.json`.
/// Both plans share it: a refresh turns its refresh token, so a copy per plan
/// would sign the other plan out.
pub(crate) fn console_file(home: &Path, site: Site) -> PathBuf {
    accounts::dir(home, "alibaba-cloud").join(format!("{}.json", site_name(site)))
}

/// The provider kind that an OAuth adapter signs in to.
fn oauth_kind(a: OAuth) -> &'static str {
    match a {
        OAuth::Anthropic => "anthropic-coding-plan",
        OAuth::Codex => "openai-codex",
        OAuth::Copilot => "github-copilot",
        OAuth::Antigravity => "antigravity",
    }
}

fn lock_path(path: &Path) -> PathBuf {
    let mut name = path.as_os_str().to_owned();
    name.push(".lock");
    PathBuf::from(name)
}

/// The id that the provider reports for the account in `bytes`.
fn provider_account(provider: &str, bytes: &[u8]) -> Option<String> {
    let a = adapter(provider)?;
    if a == OAuth::Copilot {
        return CopilotOAuth::read_file(bytes)
            .ok()
            .map(|t| auth::copilot_cache_account(&t.oauth_token));
    }
    OAuthToken::read_file(a, bytes).ok()?.account
}

/// Whether `provider_account` names one person. Only then may a sign-in
/// update another entry. A workspace or organization id never merges.
fn per_person(provider: &str) -> bool {
    matches!(provider, "antigravity" | "github-copilot")
}

/// Old auth files and the accounts they move to: `(file, [(kind, plan)])`.
fn legacy_files(copilot_file: String) -> Vec<(String, Vec<Target>)> {
    let mut table: Vec<(String, Vec<_>)> = [OAuth::Codex, OAuth::Anthropic, OAuth::Antigravity]
        .into_iter()
        .map(|a| (a.file().to_owned(), vec![(oauth_kind(a), None)]))
        .collect();
    table.push((copilot_file, vec![("github-copilot", None)]));
    for kind in [
        "zai",
        "zai-coding-plan",
        "alibaba-coding-plan",
        "alibaba-token-plan",
        "openrouter",
        "opencode-go",
    ] {
        let Some(book) = auth::key_book(kind) else {
            continue;
        };
        match table.iter_mut().find(|(file, _)| file == book.file) {
            Some((_, targets)) => targets.push((kind, book.plan)),
            None => table.push((book.file.to_owned(), vec![(kind, book.plan)])),
        }
    }
    table
}

/// Move auth files from before accounts to `auth/<kind>/<uuid>.json`.
///
/// Each step holds the old file's lock, writes the new file, reads it back,
/// then deletes the old one. A refresh by another process waits for the lock.
/// When both exist, the one written last wins. A file that fails stays for the
/// next start and does not stop the others. Returns how many old files moved.
pub async fn migrate_auth(home: &Path, copilot_domain: Option<&str>) -> Result<usize> {
    let domain = copilot_domain.map(|d| d.trim().to_ascii_lowercase());
    let mut moved = 0_usize;
    let mut failed = None;
    let mut table: Vec<(String, Vec<Move<'_>>)> =
        legacy_files(copilot_legacy_file(domain.as_deref()))
            .into_iter()
            .map(|(file, targets)| {
                let targets = targets
                    .into_iter()
                    .map(|(kind, plan)| {
                        let dir = auth_dir(home, kind, domain.as_deref());
                        (
                            dir.join(format!("{}.json", accounts::legacy_id(kind))),
                            plan,
                        )
                    })
                    .collect();
                (file, targets)
            })
            .collect();
    // The console sign-in of a site goes to one file that both plans share.
    // Copies per plan (`auth/<plan>/console/<site>/<uuid>.json`) join it too.
    for international in [true, false] {
        let site = Site {
            region: "",
            international,
        };
        let target = || vec![(console_file(home, site), None)];
        table.push((oauth::file(site).to_owned(), target()));
        for plan in CONSOLE_PLANS {
            let dir = Path::new("auth")
                .join(plan)
                .join("console")
                .join(site_name(site));
            for id in accounts::saved_in(&home.join(&dir)) {
                let copy = dir.join(format!("{id}.json"));
                table.push((copy.to_string_lossy().into_owned(), target()));
            }
        }
    }
    for (file, targets) in table {
        match migrate_file(home, &file, targets).await {
            Ok(true) => moved = moved.saturating_add(1),
            Ok(false) => {}
            Err(e) => {
                failed.get_or_insert(e);
            }
        }
    }
    failed.map_or(Ok(moved), Err)
}

/// Whether a Copilot API host belongs to GitHub, or to the Enterprise `domain`.
fn copilot_host(domain: Option<&str>, host: &str) -> bool {
    if let Some(domain) = domain {
        return host.strip_prefix("copilot-api.") == Some(domain);
    }
    matches!(
        host,
        "api.githubcopilot.com"
            | "api.individual.githubcopilot.com"
            | "api.business.githubcopilot.com"
    )
}

/// Whether `a` was written after `b`.
fn written_after(a: &Path, b: &Path) -> bool {
    let time = |p: &Path| fs::metadata(p).and_then(|m| m.modified()).ok();
    matches!((time(a), time(b)), (Some(a), Some(b)) if a > b)
}

/// Move one old file. Returns whether it existed and moved.
async fn migrate_file(home: &Path, file: &str, targets: Vec<Move<'_>>) -> Result<bool> {
    let old = home.join(file);
    let _old = lock(lock_path(&old)).await?;
    let Some(bytes) = read(&old).map_err(unavailable)? else {
        return Ok(false);
    };
    for (new, plan) in targets {
        let _new = lock(lock_path(&new)).await?;
        if new.is_file() && !written_after(&old, &new) {
            continue;
        }
        let part = match plan {
            None => bytes.clone(),
            Some(plan) => {
                let value: Value = serde_json::from_slice(&bytes).map_err(unavailable)?;
                match value.get(plan).filter(|v| v.is_object()) {
                    Some(slice) => serde_json::to_vec_pretty(slice).map_err(unavailable)?,
                    None => continue,
                }
            }
        };
        write_at(&new, &part).map_err(unavailable)?;
        if read(&new).map_err(unavailable)?.as_deref() != Some(&part[..]) {
            return Err(CredentialError::Unavailable);
        }
        // The new file keeps the old one's time, so when several old files
        // move to one file, the one written last wins whatever the order.
        let written = fs::metadata(&old)
            .and_then(|m| m.modified())
            .map_err(unavailable)?;
        File::options()
            .write(true)
            .open(&new)
            .and_then(|f| f.set_modified(written))
            .map_err(unavailable)?;
    }
    remove(&old).map_err(unavailable)?;
    Ok(true)
}

impl NativeCredentials {
    pub(crate) fn home(&self) -> &Path {
        &self.home
    }

    pub(crate) fn new(
        home: PathBuf,
        clients: BTreeMap<String, OAuthClient>,
        copilot_domain: Option<String>,
        copilot_keychain: Option<CopilotKeychain>,
        http: Rc<dyn HttpPort>,
        time: Rc<NativeTime>,
    ) -> Self {
        let copilot_domain = copilot_domain.map(|domain| domain.trim().to_ascii_lowercase());
        Self {
            home,
            clients,
            copilot_domain,
            copilot_keychain,
            keychain_cache: RefCell::default(),
            config: RefCell::default(),
            http,
            time,
            command_cache: RefCell::default(),
            gates: RefCell::default(),
            copilot: RefCell::default(),
            project: RefCell::default(),
        }
    }
    pub(crate) fn client(&self, id: &str) -> Option<ClientCredentials<'_>> {
        let client = self.clients.get(id)?;
        Some(ClientCredentials {
            id: &client.id,
            secret: client.secret.as_deref(),
        })
    }
    pub(crate) fn configure(&self, config: ProviderConfig) {
        self.config.replace(config);
    }
    pub(crate) fn fleet(&self) -> Configured {
        let config = self.config.borrow();
        let mut fleet = configured(&config);
        for p in PRESETS {
            if fleet.providers.iter().any(|d| d.id == p.id)
                || config.suppressed.iter().any(|id| id == p.id)
            {
                continue;
            }
            let saved = (adapter(p.id).is_some() || auth::key_book(p.id).is_some())
                && !self.saved_ids(p.id).is_empty();
            let external = if p.id == "github-copilot" {
                self.copilot_domain.is_none()
                    && (self.copilot_keychain.is_some() || env_key(p.id).is_some())
            } else {
                env_key(p.id).is_some()
            };
            if saved || external {
                fleet.providers.push(
                    ConfiguredProvider {
                        id: p.id.into(),
                        ..ConfiguredProvider::default()
                    }
                    .definition(),
                );
            }
        }
        fleet
    }
    fn entry(&self, id: &str) -> ConfiguredProvider {
        self.config
            .borrow()
            .providers
            .iter()
            .find(|p| p.id == id)
            .cloned()
            .unwrap_or_else(|| ConfiguredProvider {
                id: id.into(),
                ..ConfiguredProvider::default()
            })
    }
    fn saved_ids(&self, provider: &str) -> Vec<String> {
        if accounts::valid_provider(provider) {
            accounts::saved_in(&self.dir(provider))
        } else {
            Vec::new()
        }
    }
    pub(crate) fn gate(&self, purpose: &'static str, key: &str) -> Rc<tokio::sync::Mutex<()>> {
        self.gates
            .borrow_mut()
            .entry((purpose, key.to_owned()))
            .or_default()
            .clone()
    }
    fn dir(&self, provider: &str) -> PathBuf {
        auth_dir(&self.home, provider, self.copilot_domain.as_deref())
    }
    fn path(&self, provider: &str, account: &str) -> PathBuf {
        self.dir(provider).join(format!("{account}.json"))
    }
    /// Where a sign-in to `account` (`None`: the primary) is saved. Another
    /// entry with the same per-person id gets the update instead.
    fn target(
        &self,
        provider: &str,
        account: Option<&str>,
        person: Option<&str>,
    ) -> Result<String> {
        let accounts = self.ordered_accounts(provider);
        if per_person(provider)
            && let Some(person) = person
            && let Some(same) = accounts
                .iter()
                .find(|a| a.provider_account.as_deref() == Some(person))
        {
            return Ok(same.id.clone());
        }
        match account {
            None => accounts.into_iter().next().map(|a| a.id),
            Some(id) if accounts::valid_id(id) => Some(id.to_owned()),
            Some(_) => None,
        }
        .ok_or(CredentialError::Missing)
    }
    /// Another account with the same workspace or organization id as `token`.
    /// Such an id does not name one person, so the person decides.
    pub(crate) fn shared_match(
        &self,
        a: OAuth,
        account: Option<&str>,
        token: &OAuthToken,
    ) -> Option<Account> {
        let kind = oauth_kind(a);
        let shared = token.account.as_deref().filter(|_| !per_person(kind))?;
        let target = self.target(kind, account, None).ok()?;
        let accounts = self.ordered_accounts(kind);
        let holds = |a: &Account| a.provider_account.as_deref() == Some(shared);
        // The person answered before when the target already holds the id.
        if accounts.iter().any(|a| a.id == target && holds(a)) {
            return None;
        }
        accounts.into_iter().find(|a| a.id != target && holds(a))
    }
    /// Save an OAuth sign-in. Returns the account UUID that holds it.
    pub(crate) async fn save_oauth(
        &self,
        a: OAuth,
        account: Option<&str>,
        token: &OAuthToken,
    ) -> Result<String> {
        let kind = oauth_kind(a);
        let id = self.target(kind, account, token.account.as_deref())?;
        let path = self.path(kind, &id);
        let _lock = lock(lock_path(&path)).await?;
        write(
            &path,
            &token
                .file_bytes(a, self.time.wall_ms())
                .map_err(unavailable)?,
        )
        .map_err(unavailable)?;
        self.project.borrow_mut().remove(&id);
        Ok(id)
    }
    /// Save a Copilot sign-in. Returns the account UUID that holds it.
    pub(crate) async fn save_copilot(
        &self,
        account: Option<&str>,
        token: &CopilotOAuth,
    ) -> Result<String> {
        let person = auth::copilot_cache_account(&token.oauth_token);
        let id = self.target("github-copilot", account, Some(&person))?;
        let path = self.path("github-copilot", &id);
        let _lock = lock(lock_path(&path)).await?;
        self.copilot.borrow_mut().remove(&id);
        write(&path, &token.file_bytes()).map_err(unavailable)?;
        Ok(id)
    }
    /// Save or clear the key of a fallback account in its own file.
    /// Returns whether a file was written or removed.
    pub(crate) async fn save_key(
        &self,
        provider: &str,
        account: &str,
        key: Option<&str>,
    ) -> Result<bool> {
        let Some(book) = auth::key_book(provider) else {
            return Err(CredentialError::Missing);
        };
        if !accounts::valid_id(account) {
            return Err(CredentialError::Missing);
        }
        let path = self.path(provider, account);
        let _lock = lock(lock_path(&path)).await?;
        let existing = read(&path).map_err(unavailable)?;
        let book = auth::KeyBook { plan: None, ..book };
        book.update(
            existing.as_deref().unwrap_or_default(),
            key,
            self.time.wall_ms(),
        )
        .map_or_else(
            || remove(&path).map_err(unavailable),
            |bytes| write(&path, &bytes).map(|()| true).map_err(unavailable),
        )
    }
    /// Remove the sign-in of one account (`None`: the primary).
    pub(crate) async fn logout(&self, provider: &str, account: Option<&str>) -> Result<bool> {
        if adapter(provider).is_none() {
            return Ok(false);
        }
        let id = self.account_id(provider, account)?;
        let path = self.path(provider, &id);
        let _lock = lock(lock_path(&path)).await?;
        self.copilot.borrow_mut().remove(&id);
        self.project.borrow_mut().remove(&id);
        if self
            .ordered_accounts(provider)
            .first()
            .is_some_and(|a| a.id == id)
        {
            self.keychain_cache.take();
        }
        remove(&path).map_err(unavailable)
    }
    async fn command_key(
        &self,
        id: &str,
        argv: &[String],
        rejected: Option<&str>,
    ) -> Result<String> {
        let gate = self.gate("command", id);
        let _gate = gate.lock().await;
        let now = self.time.monotonic_ms();
        if let Some(cached) = self.command_cache.borrow().get(id)
            && cached.argv == argv
            && cached.until > now
            && (rejected.is_none() || cached.token.as_deref() != rejected)
        {
            return cached.token.clone().ok_or(CredentialError::Missing);
        }
        let token = command(argv).await;
        self.command_cache.borrow_mut().insert(
            id.into(),
            CommandResult {
                argv: argv.to_vec(),
                until: self.time.monotonic_ms().saturating_add(if token.is_some() {
                    300_000
                } else {
                    10_000
                }),
                token: token.clone(),
            },
        );
        token.ok_or(CredentialError::Missing)
    }
    fn read_oauth(a: OAuth, path: &Path) -> Result<OAuthToken> {
        let bytes = read(path)
            .map_err(unavailable)?
            .ok_or(CredentialError::Missing)?;
        OAuthToken::read_file(a, &bytes).map_err(|error| match error {
            AuthError::Reauthentication => CredentialError::ReauthenticationRequired,
            AuthError::MissingField => CredentialError::Missing,
            _ => CredentialError::Unavailable,
        })
    }
    async fn oauth(
        &self,
        id: &str,
        a: OAuth,
        path: &Path,
        rejected: Option<&str>,
    ) -> Result<OAuthToken> {
        let usable = |token: &OAuthToken| {
            token.usable_at(self.time.wall_ms()) && rejected != Some(&token.access_token)
        };
        let previous = Self::read_oauth(a, path)?;
        if usable(&previous) {
            return Ok(previous);
        }
        let _lock = lock(lock_path(path)).await?;
        let previous = Self::read_oauth(a, path)?;
        if usable(&previous) {
            return Ok(previous);
        }
        let client = self.client(id).ok_or(CredentialError::Unavailable)?;
        let request =
            auth::refresh_request(a, &client, &previous.refresh_token).map_err(unavailable)?;
        let (status, value) = json_request(self.http.as_ref(), self.time.as_ref(), 15_000, request)
            .await
            .map_err(unavailable)?;
        if matches!(status, 400 | 401) && value["error"] == "invalid_grant" {
            let current = Self::read_oauth(a, path)?;
            if current.refresh_token == previous.refresh_token {
                let bytes = read(path)
                    .map_err(unavailable)?
                    .ok_or(CredentialError::Missing)?;
                let mut raw = serde_json::from_slice::<Value>(&bytes).map_err(unavailable)?;
                raw["reauth_required"] = Value::Bool(true);
                write(path, &serde_json::to_vec_pretty(&raw).map_err(unavailable)?)
                    .map_err(unavailable)?;
                return Err(CredentialError::ReauthenticationRequired);
            }
            return Ok(current);
        }
        let fresh = OAuthToken::parse(
            a,
            status,
            &value,
            Some(&previous),
            None,
            self.time.wall_ms(),
        )
        .map_err(unavailable)?;
        write(
            path,
            &fresh
                .file_bytes(a, self.time.wall_ms())
                .map_err(unavailable)?,
        )
        .map_err(unavailable)?;
        Ok(fresh)
    }
    async fn keychain_token(&self) -> Option<String> {
        let read = self.copilot_keychain.as_ref()?;
        let now = self.time.monotonic_ms();
        if let Some((_, token)) = self
            .keychain_cache
            .borrow()
            .as_ref()
            .filter(|(until, _)| now < *until)
        {
            return token.clone();
        }
        let token = read().await.and_then(|s| clean(&s).map(str::to_owned));
        self.keychain_cache
            .replace(Some((now.saturating_add(60_000), token.clone())));
        token
    }
    async fn copilot(&self, id: &str, primary: bool, rejected: Option<&str>) -> Result<Resolved> {
        let gate = self.gate("copilot", id);
        let _gate = gate.lock().await;
        let saved = read(&self.path("github-copilot", id))
            .map_err(unavailable)?
            .and_then(|b| CopilotOAuth::read_file(&b).ok());
        let account = saved.as_ref().map(|t| t.account_type).unwrap_or_default();
        let domain = self.copilot_domain.as_deref();
        let oauth = match (saved, domain) {
            (Some(saved), _) => Some(saved.oauth_token),
            (None, None) if !primary => None,
            (None, None) => match env_key("github-copilot") {
                Some(key) => Some(key),
                None => self.keychain_token().await,
            },
            (None, Some(_)) => None,
        }
        .ok_or(CredentialError::Missing)?;
        let key = auth::copilot_cache_account(&oauth);
        let cached = self
            .copilot
            .borrow()
            .get(id)
            .filter(|(k, lease)| {
                &key == k
                    && self.time.wall_ms() < lease.refresh_at_ms
                    && rejected != Some(&lease.token)
            })
            .map(|(_, lease)| lease.clone());
        let lease = if let Some(lease) = cached {
            lease
        } else {
            let request = auth::copilot_exchange(&oauth, domain).map_err(unavailable)?;
            let (status, v) = json_request(self.http.as_ref(), self.time.as_ref(), 15_000, request)
                .await
                .map_err(unavailable)?;
            let lease =
                CopilotLease::parse(status, &v, account, domain, self.time.wall_ms(), |host| {
                    copilot_host(domain, host)
                })
                .map_err(unavailable)?;
            self.copilot
                .borrow_mut()
                .insert(id.into(), (key.clone(), lease.clone()));
            lease
        };
        Ok(Resolved {
            credential: Some(lease.token),
            account: Some(key),
            token_base: Some(lease.api_base),
            // The public GitHub quota reader must not get an Enterprise Server token.
            copilot_oauth: domain.is_none().then_some(oauth),
            ..Resolved::default()
        })
    }
    /// The Alibaba AccessKey pair of `id`, when both halves are saved.
    pub(crate) fn access_key(&self, id: &str) -> Option<AccessKey> {
        let entry = self.entry(id);
        let field = |key: &str| {
            entry
                .options
                .get(key)
                .and_then(Value::as_str)
                .and_then(clean)
                .map(str::to_owned)
        };
        Some(AccessKey {
            id: field("access_key_id")?,
            secret: field("access_key_secret")?,
            security_token: None,
        })
    }
    /// The Alibaba Cloud sign-in to the console `site`, when one is saved.
    /// The primary accounts of both plans read it.
    pub(crate) fn console_session(&self, site: Site) -> Option<Session> {
        read(&console_file(&self.home, site))
            .ok()
            .flatten()
            .and_then(|bytes| Session::from_file(&bytes))
    }
    /// Save or remove the Alibaba Cloud sign-in to the console `site`.
    pub(crate) async fn save_console(&self, site: Site, session: Option<&Session>) -> Result<()> {
        let path = console_file(&self.home, site);
        let _lock = lock(lock_path(&path)).await?;
        session
            .map_or_else(
                || remove(&path).map(|_| ()),
                |session| write(&path, &session.file_bytes()),
            )
            .map_err(unavailable)
    }
    async fn cloud_project(
        &self,
        entry: &ConfiguredProvider,
        account: &str,
        resolved: &Resolved,
    ) -> Result<String> {
        if let Some(project) = entry
            .options
            .get("cloud_project")
            .and_then(Value::as_str)
            .and_then(clean)
        {
            return Ok(project.into());
        }
        let token = resolved
            .credential
            .as_deref()
            .ok_or(CredentialError::Missing)?;
        let gate = self.gate("project", account);
        let _gate = gate.lock().await;
        if let Some((_, project)) = self
            .project
            .borrow()
            .get(account)
            .filter(|(key, _)| key == token)
        {
            return Ok(project.clone());
        }
        let facts = entry.definition().facts(ApiStyle::CloudCode, resolved);
        let (status, v) = json_request(
            self.http.as_ref(),
            self.time.as_ref(),
            cloud_code::TIMEOUT_MS,
            cloud_code::load_project(&facts),
        )
        .await
        .map_err(unavailable)?;
        if !(200..300).contains(&status) {
            return Err(CredentialError::Unavailable);
        }
        let project = match cloud_code::parse_project(&v) {
            cloud_code::Project::Ready(project) => project,
            cloud_code::Project::Onboard(tier) => {
                let mut project = None;
                for attempt in 0..cloud_code::ONBOARD_ATTEMPTS {
                    if attempt != 0 {
                        tokio::time::sleep(Duration::from_millis(cloud_code::ONBOARD_DELAY_MS))
                            .await;
                    }
                    let (status, v) = json_request(
                        self.http.as_ref(),
                        self.time.as_ref(),
                        cloud_code::TIMEOUT_MS,
                        cloud_code::onboard(&facts, &tier),
                    )
                    .await
                    .map_err(unavailable)?;
                    if !(200..300).contains(&status) {
                        return Err(CredentialError::Unavailable);
                    }
                    if let Some(value) = cloud_code::parse_onboard(&v) {
                        project = Some(value.to_owned());
                        break;
                    }
                }
                project.ok_or(CredentialError::Unavailable)?
            }
        };
        self.project
            .borrow_mut()
            .insert(account.into(), (token.into(), project.clone()));
        Ok(project)
    }

    /// Settings, key commands and the environment belong to the primary
    /// account. Other accounts have only their own file.
    async fn resolve_entry(
        &self,
        id: &str,
        account: &str,
        primary: bool,
        rejected: Option<&str>,
    ) -> Result<Resolved> {
        let entry = self.entry(id);
        let def = entry.definition();
        if def.preset_or_custom().auth == AuthKind::Local {
            return Ok(Resolved::default());
        }
        let mut resolved = if !primary {
            if !trust_builtin(&entry) {
                return Err(CredentialError::Missing);
            }
            self.saved(id, account, false, rejected).await?
        } else if let Some(argv) = entry.api_key_command.as_deref() {
            Resolved {
                credential: Some(self.command_key(id, argv, rejected).await?),
                ..Resolved::default()
            }
        } else if let Some(key) = entry.api_key.as_deref().and_then(clean) {
            Resolved {
                credential: Some(key.into()),
                ..Resolved::default()
            }
        } else if custom_loopback(&entry)
            && def.style.unwrap_or(def.preset_or_custom().style) != ApiStyle::CloudCode
        {
            // A custom API on a loopback address can run without a key. The
            // caller must give an explicit URL; never borrow a preset credential.
            return Ok(Resolved::default());
        } else if !trust_builtin(&entry) {
            return Err(CredentialError::Missing);
        } else {
            self.saved(id, account, true, rejected).await?
        };
        if def.style.unwrap_or(def.preset_or_custom().style) == ApiStyle::CloudCode {
            resolved.cloud_project = Some(self.cloud_project(&entry, account, &resolved).await?);
        }
        Ok(resolved)
    }
    /// A built-in provider's sign-in or key from the account file.
    async fn saved(
        &self,
        id: &str,
        account: &str,
        primary: bool,
        rejected: Option<&str>,
    ) -> Result<Resolved> {
        if let Some(a) = adapter(id) {
            if a == OAuth::Copilot {
                return self.copilot(account, primary, rejected).await;
            }
            let t = self.oauth(id, a, &self.path(id, account), rejected).await?;
            return Ok(Resolved {
                credential: Some(t.access_token),
                account: t.account,
                ..Resolved::default()
            });
        }
        let env = primary.then(|| env_key(id)).flatten();
        let credential = static_key(env, || self.saved_key(id, account))?;
        Ok(Resolved {
            credential: Some(credential),
            ..Resolved::default()
        })
    }
}
impl NativeCredentials {
    /// The accounts of `provider`, primary first.
    pub(crate) fn ordered_accounts(&self, provider: &str) -> Vec<Account> {
        let rows = self
            .config
            .borrow()
            .accounts
            .get(provider)
            .cloned()
            .unwrap_or_default();
        let mut list = accounts::ordered(provider, &rows, &self.saved_ids(provider));
        for account in &mut list {
            account.provider_account = read(&self.path(provider, &account.id))
                .ok()
                .flatten()
                .and_then(|bytes| provider_account(provider, &bytes));
        }
        list
    }
    /// The account UUID that `account` names; `None` names the primary.
    pub(crate) fn account_id(&self, provider: &str, account: Option<&str>) -> Result<String> {
        let accounts = self.ordered_accounts(provider);
        match account {
            None => accounts.into_iter().next().map(|a| a.id),
            Some(id) => accounts.into_iter().find(|a| a.id == id).map(|a| a.id),
        }
        .ok_or(CredentialError::Missing)
    }
    /// Credentials of one account of `provider`; `None` is the primary.
    pub(crate) async fn resolve_account_of(
        &self,
        provider: &str,
        account: Option<&str>,
        rejected: Option<&str>,
    ) -> Result<Resolved> {
        let id = self.account_id(provider, account)?;
        let primary = self
            .ordered_accounts(provider)
            .first()
            .is_some_and(|a| a.id == id);
        self.resolve_entry(provider, &id, primary, rejected).await
    }
    /// The key in the auth file of `id`, if the provider keeps one there.
    fn saved_key(&self, id: &str, account: &str) -> Result<Option<String>> {
        let Some(book) = auth::key_book(id) else {
            return Ok(None);
        };
        // Each account file holds one plan, so read it without the plan slice.
        let book = auth::KeyBook { plan: None, ..book };
        Ok(read(&self.path(id, account))
            .map_err(unavailable)?
            .and_then(|bytes| book.read(&bytes)))
    }
}
impl Credentials for NativeCredentials {
    fn permits_private_provider(&self, provider: &crate::Definition) -> bool {
        let config = self.config.borrow();
        let mut matches = config.providers.iter().filter(|p| p.id == provider.id);
        !config.suppressed.contains(&provider.id)
            && matches.next().is_some_and(|p| &p.definition() == provider)
            && matches.next().is_none()
    }

    fn resolve<'a>(
        &'a self,
        id: &'a str,
        rejected: Option<&'a str>,
    ) -> LocalFuture<'a, Result<Resolved>> {
        Box::pin(self.resolve_account_of(id, None, rejected))
    }
    fn accounts(&self, provider: &str) -> Vec<Account> {
        self.ordered_accounts(provider)
    }
    fn resolve_account<'a>(
        &'a self,
        provider: &'a str,
        account: Option<&'a str>,
        rejected: Option<&'a str>,
    ) -> LocalFuture<'a, Result<Resolved>> {
        Box::pin(self.resolve_account_of(provider, account, rejected))
    }
}

#[cfg(all(test, unix))]
mod accounts_tests;
#[cfg(all(test, unix))]
mod tests;
