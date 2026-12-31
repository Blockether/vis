//! The variables that a project and the configuration give to the processes of a session.
//!
//! `bash`, the shells of extensions, the approved names of an extension and the masking of
//! secrets read them here, so a name has the same value everywhere. `environment:` decides
//! first, then `.env`, then `.env.local`, then the environment of the gateway.
//!
//! With the jail on, a file of the project or a call of the model must not reach outside of
//! it: only `~/.vis/config.yml` can run a command there or read the keychain. See [`Jail`].
//!
//! The types here hold secrets, so they have no `Debug`. An error never has a value.

use std::{
    borrow::Cow,
    collections::BTreeMap,
    env,
    io::Read,
    path::{Path, PathBuf},
    sync::{Arc, LazyLock},
    time::{Duration, Instant},
};

use serde::Deserialize;
use serde_json::Value;
use vis_codec::lock::Lock;
use vis_config::{Config, ConfigError, ConfigFiles, ConfigPaths, ConfigSources, Sandboxes, Tier};
use vis_contract::{
    env::Var,
    foreign,
    open::Object,
    services::shell::{EnvSource, EnvValue},
};
use vis_tools::jail::files::resolve_rule;
use vis_tools::worker::host::{blocked_env, requestable_worker_env};

use crate::{
    config::{NativeConfigFiles, open_root},
    host::extensions::open_regular,
};

/// The project files, the winner last.
const DOTENV: [&str; 2] = [".env.local", ".env"];
const MAX_DOTENV_BYTES: u64 = 256 * 1024;
/// How long a value of the keychain or of a command stays in memory.
const KEPT: Duration = Duration::from_secs(300);
/// How long a source without a value is not asked again.
const FAILURE_KEPT: Duration = Duration::from_secs(60);

/// The files that name the variables of one session. Each launch reads them again, so an edit
/// counts at once.
#[derive(Clone)]
pub(crate) struct Origin {
    pub(crate) files: Arc<dyn ConfigFiles>,
    pub(crate) paths: ConfigPaths,
    pub(crate) sources: ConfigSources,
}

impl Origin {
    /// The files of a session in `root`.
    pub(crate) fn new(
        configuration: &super::Configuration,
        root: Option<String>,
        sources: ConfigSources,
    ) -> Self {
        let home = configuration.paths.home.clone();
        Self {
            files: configuration.files.clone(),
            paths: ConfigPaths { home, root },
            sources,
        }
    }

    /// The variables now. `is_jailed` is true for a process that runs in a jail also when the
    /// configuration does not ask for one.
    pub(crate) async fn read(self, is_jailed: bool) -> Result<Variables, ConfigError> {
        let root = open_root(self.paths.root.clone()).map(PathBuf::from);
        let config = Config::read(self.files, self.paths, self.sources).await?;
        Variables::read(&config, root, is_jailed).await
    }
}

/// The values of the variables `names` that a person approved for an extension. A name without
/// a value is absent.
pub(crate) async fn approved(
    home: &Path,
    root: Option<&Path>,
    sources: ConfigSources,
    names: impl Iterator<Item = &String>,
) -> BTreeMap<String, String> {
    let mut names = names.peekable();
    let mut values = BTreeMap::new();
    if names.peek().is_none() {
        return values;
    }
    vis_contract::env::login::ready().await;
    let origin = Origin {
        files: Arc::new(NativeConfigFiles::default()),
        paths: ConfigPaths {
            home: home.to_string_lossy().into_owned(),
            root: root.map(|root| root.to_string_lossy().into_owned()),
        },
        sources,
    };
    let Ok(variables) = origin.read(false).await else {
        return values;
    };
    for name in names {
        if let Some(value) = variables.value(name).await {
            values.insert(name.clone(), value);
        }
    }
    values
}

/// [`Origin`] for the thread of a shell, which has no async runtime of its own.
#[derive(Clone)]
pub(crate) struct Reader {
    origin: Origin,
    runtime: tokio::runtime::Handle,
}

impl Reader {
    /// Call it in the runtime of the gateway.
    pub(crate) fn new(origin: Origin) -> Self {
        let runtime = tokio::runtime::Handle::current();
        Self { origin, runtime }
    }

    /// Put the variables of the session over `env`, see [`Variables::apply`].
    pub(crate) fn apply(
        &self,
        is_jailed: bool,
        env: &mut BTreeMap<String, String>,
    ) -> Result<(), String> {
        self.runtime.block_on(async {
            let variables = self.read(is_jailed).await?;
            variables.apply(env).await;
            Ok(())
        })
    }

    /// The value that a call names, see [`Variables::source`].
    pub(crate) fn source(
        &self,
        is_jailed: bool,
        name: &str,
        source: &EnvSource,
    ) -> Result<String, String> {
        self.runtime.block_on(async {
            let variables = self.read(is_jailed).await?;
            variables.source(name, source).await
        })
    }

    async fn read(&self, is_jailed: bool) -> Result<Variables, String> {
        let read = self.origin.clone().read(is_jailed).await;
        read.map_err(|error| error.to_string())
    }
}

/// What the jail of a session lets a project file or a call read.
struct Jail {
    /// `jail.keychain`: the processes in the jail reach the keychain on their own.
    keychain: bool,
    /// No `jail.filesystem.deny_read` covers a project file.
    dotenv: bool,
}

impl Jail {
    /// The jail that `sandboxes` ask for. A project can close more than the person did, but it
    /// cannot open what the person closed: a session can write `vis.yml`.
    fn of(sandboxes: &Sandboxes, root: Option<&Path>, is_jailed: bool) -> Option<Self> {
        let (host, session) = (&sandboxes.host.jail, &sandboxes.session.jail);
        let keychain = session.keychain && (host.keychain || !host.enabled) && session.enabled;
        let denied = host.filesystem.deny_read.iter();
        let mut denied = denied.chain(&session.filesystem.deny_read);
        let is_closed = |rule: &String| {
            let (Some(root), Some(home)) = (root, crate::shell_profile::home()) else {
                return false;
            };
            let rule = resolve_rule(rule.trim(), root, &home);
            // A rule that does not read closes the files.
            rule.map_or(true, |rule| {
                DOTENV.iter().any(|name| rule.covers(&root.join(name)))
            })
        };
        (is_jailed || host.enabled || session.enabled).then(|| Self {
            keychain,
            dotenv: !denied.any(is_closed),
        })
    }
}

/// Who names a source.
#[derive(Clone, Copy, Eq, PartialEq)]
enum Author {
    /// `~/.vis/config.yml`, which no session can write.
    Person,
    Project,
    /// A call of the model or of an extension.
    Call,
}

/// One entry of `environment:`.
struct Declaration {
    author: Author,
    /// `None` for an entry that names no source. The name has no value then.
    value: Option<EnvValue>,
}

/// One layer of the configuration.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Layer {
    #[serde(deserialize_with = "foreign::object")]
    environment: Object,
}

/// The variables of one session at one moment.
pub(crate) struct Variables {
    declared: BTreeMap<String, Declaration>,
    /// The names with a value in `.env` and `.env.local`.
    dotenv: BTreeMap<String, String>,
    root: Option<PathBuf>,
    jail: Option<Jail>,
}

impl Variables {
    pub(crate) async fn read(
        config: &Config,
        root: Option<PathBuf>,
        is_jailed: bool,
    ) -> Result<Self, ConfigError> {
        let sandboxes = config.sandboxes()?;
        let declared = declared(config);
        let files = move || {
            let root = root.map(|root| root.canonicalize().unwrap_or(root));
            let jail = Jail::of(&sandboxes, root.as_deref(), is_jailed);
            let dotenv = root.as_deref().map(|root| dotenv(root, jail.is_some()));
            Self {
                declared,
                dotenv: dotenv.unwrap_or_default(),
                root,
                jail,
            }
        };
        let read = crate::host::spawn_blocking(files).await;
        read.map_err(|_| ConfigError::Io)
    }

    /// Put the variables over `env`, the environment of a process. A declared name without a
    /// value goes away, so that no other value takes its place.
    pub(crate) async fn apply(&self, env: &mut BTreeMap<String, String>) {
        let is_open = self.jail.as_ref().is_none_or(|jail| jail.dotenv);
        let files = self.dotenv.iter().filter(|(name, _)| {
            // A `.env` for a container often has the paths of the container.
            is_open
                && !blocked_env(name.as_bytes())
                && !matches!(Var::of(name), Some(Var::Home | Var::Path))
        });
        for (name, value) in files {
            env.insert(key(name).into_owned(), value.clone());
        }
        for (name, declaration) in &self.declared {
            if blocked_env(name.as_bytes()) {
                continue;
            }
            match self.declaration(declaration).await {
                Some(value) => env.insert(key(name).into_owned(), value),
                None => env.remove(&*key(name)),
            };
        }
    }

    /// The value of `name` for a process that gets only names that a person approved.
    pub(crate) async fn value(&self, name: &str) -> Option<String> {
        if let Some(declaration) = self.declared.get(name) {
            return self.declaration(declaration).await;
        }
        let file = self.dotenv.get(name).and_then(|value| filled(value));
        file.or_else(|| host_value(name))
    }

    /// The value that a call names for the variable `name`.
    pub(crate) async fn source(&self, name: &str, source: &EnvSource) -> Result<String, String> {
        if !self.lets(Author::Call, source) {
            return Err(refusal(name, source));
        }
        let value = self.fetch(source).await;
        value.ok_or_else(|| format!("the {}: source resolved to no value.", source.name()))
    }

    /// The declared names with a value. The flag says that it comes from the keychain or a
    /// command, so it is a secret. Without a jail nothing is masked, so those stay closed.
    pub(crate) async fn declared_values(&self, limit: usize) -> Vec<(String, String, bool)> {
        let mut values = Vec::new();
        for (name, declaration) in self.declared.iter().take(limit) {
            let Some(EnvValue::From(source)) = &declaration.value else {
                continue;
            };
            let is_fetched = is_outside(source);
            if is_fetched && self.jail.is_none() {
                continue;
            }
            if let Some(value) = self.declaration(declaration).await {
                values.push((name.clone(), value, is_fetched));
            }
        }
        values
    }

    async fn declaration(&self, declaration: &Declaration) -> Option<String> {
        match declaration.value.as_ref()? {
            EnvValue::Text(text) => filled(text),
            EnvValue::From(source) if self.lets(declaration.author, source) => {
                self.fetch(source).await
            }
            EnvValue::Unset | EnvValue::From(_) => None,
        }
    }

    /// Whether `author` can take a value from `source`.
    fn lets(&self, author: Author, source: &EnvSource) -> bool {
        let Some(jail) = self.jail.as_ref().filter(|_| author != Author::Person) else {
            return true;
        };
        match source {
            EnvSource::Keychain { .. } => jail.keychain,
            EnvSource::Command(_) => false,
            EnvSource::Env(name) => {
                author == Author::Project || requestable_worker_env(name.trim())
            }
            EnvSource::Dotenv(_) => jail.dotenv,
        }
    }

    async fn fetch(&self, source: &EnvSource) -> Option<String> {
        match source {
            EnvSource::Env(name) => host_value(name.trim()),
            EnvSource::Dotenv(name) => self.dotenv.get(name.trim()).and_then(|value| filled(value)),
            EnvSource::Keychain { name, account } => {
                printed(None, keychain(name, account.as_deref())?).await
            }
            EnvSource::Command(argv) => printed(self.root.clone(), argv.clone()).await,
        }
    }
}

fn refusal(name: &str, source: &EnvSource) -> String {
    let what = match source {
        EnvSource::Env(_) => "take this variable of the gateway",
        EnvSource::Keychain { .. } => "read the keychain",
        EnvSource::Command(_) => "run a command for a value",
        EnvSource::Dotenv(_) => "read a .env file that jail.filesystem.deny_read closes",
    };
    format!(
        "with the jail on, a call cannot {what}. Ask the person to declare {name} under environment: in ~/.vis/config.yml."
    )
}

/// Whether the value comes from a program outside of the jail.
const fn is_outside(source: &EnvSource) -> bool {
    matches!(source, EnvSource::Keychain { .. } | EnvSource::Command(_))
}

/// The entries of a project file that the jail closes: the layer and the name.
pub(crate) fn closed(config: &Config) -> Vec<(Tier, String)> {
    let sandboxes = config.sandboxes().ok();
    let Some(jail) = sandboxes.and_then(|sandboxes| Jail::of(&sandboxes, None, false)) else {
        return Vec::new();
    };
    let is_closed = |entry: &Value| {
        let source = entry.as_object().cloned().map(EnvValue::named);
        match source {
            Some(Ok(EnvValue::From(EnvSource::Command(_)))) => true,
            Some(Ok(EnvValue::From(EnvSource::Keychain { .. }))) => !jail.keychain,
            _ => false,
        }
    };
    let mut names = Vec::new();
    for tier in [Tier::ProjectYaml, Tier::Overlay] {
        let Layer { environment } = foreign::view(config.layer(tier));
        let entries = environment
            .into_iter()
            .filter(|(_, entry)| is_closed(entry));
        names.extend(entries.map(|(name, _)| (tier, name)));
    }
    names
}

/// The entries of all layers. The entry of a later layer replaces the whole earlier one, and
/// `false` takes it away.
fn declared(config: &Config) -> BTreeMap<String, Declaration> {
    let mut declared = BTreeMap::new();
    for (tier, author) in [
        (Tier::GlobalYaml, Author::Person),
        (Tier::ProjectYaml, Author::Project),
        (Tier::Overlay, Author::Project),
    ] {
        let Layer { environment } = foreign::view(config.layer(tier));
        for (name, entry) in environment {
            let value = match entry {
                Value::Null => continue,
                Value::Bool(false) => {
                    declared.remove(&name);
                    continue;
                }
                Value::Object(source) => EnvValue::named(source).ok(),
                Value::Bool(true) | Value::Number(_) | Value::String(_) | Value::Array(_) => None,
            };
            declared.insert(name, Declaration { author, value });
        }
    }
    declared
}

/// The name of a variable in the map of a process. Windows has no case in names.
fn key(name: &str) -> Cow<'_, str> {
    if cfg!(windows) {
        name.to_ascii_uppercase().into()
    } else {
        name.into()
    }
}

fn filled(value: &str) -> Option<String> {
    let value = value.trim();
    (!value.is_empty() && !value.contains('\0')).then(|| value.to_owned())
}

/// A variable of the gateway process.
fn host_value(name: &str) -> Option<String> {
    let is_name = !name.is_empty() && !name.contains(['\0', '=']);
    let value = is_name.then(|| vis_contract::env::read(name)).flatten()?;
    filled(value.to_str()?)
}

/// The names with a value in the project files. `.env` wins over `.env.local`, and a blank
/// value there hides the value of the other file. In a jail a session could make a link to a
/// file that it cannot read, so there a link does not count.
pub(crate) fn dotenv(root: &Path, is_jailed: bool) -> BTreeMap<String, String> {
    let mut values = BTreeMap::new();
    for file in DOTENV {
        let mut path = root.join(file);
        if !is_jailed && let Ok(real) = path.canonicalize() {
            path = real;
        }
        if let Some(text) = read_dotenv(&path) {
            values.extend(text.lines().filter_map(assignment));
        }
    }
    values.retain(|_, value| filled(value).is_some());
    values
}

fn read_dotenv(path: &Path) -> Option<String> {
    let mut text = String::new();
    open_regular(path)
        .ok()?
        .take(MAX_DOTENV_BYTES + 1)
        .read_to_string(&mut text)
        .ok()?;
    (text.len() as u64 <= MAX_DOTENV_BYTES).then_some(text)
}

fn assignment(line: &str) -> Option<(String, String)> {
    let line = line.trim_start_matches('\u{feff}').trim();
    let line = line
        .strip_prefix("export")
        .filter(|tail| tail.starts_with(char::is_whitespace))
        .map_or(line, str::trim_start);
    let (key, value) = line.split_once('=')?;
    let key = key.trim_end();
    if !(key.starts_with(|c: char| c.is_ascii_alphabetic() || c == '_')
        && key.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'_'))
    {
        return None;
    }
    let value = value.trim();
    let value = if let Some(quote @ ('"' | '\'')) = value.chars().next() {
        value
            .strip_prefix(quote)
            .and_then(|rest| rest.split_once(quote))
            .map_or(value, |(text, _)| text)
    } else {
        value
            .match_indices('#')
            .find_map(|(i, _)| {
                let prefix = value.get(..i)?;
                prefix
                    .ends_with(char::is_whitespace)
                    .then(|| prefix.trim_end())
            })
            .unwrap_or(value)
    };
    Some((key.into(), value.into()))
}

/// The program that prints one item of the credential store of this system.
fn keychain(service: &str, account: Option<&str>) -> Option<Vec<String>> {
    let (program, account_flag): (&[&str], _) = if cfg!(target_os = "macos") {
        let program = &["/usr/bin/security", "find-generic-password", "-w", "-s"];
        (program, "-a")
    } else if cfg!(windows) {
        return None;
    } else {
        (&["secret-tool", "lookup", "service"], "account")
    };
    let mut argv: Vec<String> = program.iter().map(|&word| word.to_owned()).collect();
    argv.push(service.to_owned());
    if let Some(account) = account {
        argv.extend([account_flag.to_owned(), account.to_owned()]);
    }
    Some(argv)
}

/// The folder and the words of a command.
type Run = (Option<PathBuf>, Vec<String>);

struct Printed {
    value: Option<String>,
    until: Instant,
}

/// Commands that run now or have a value in memory. The lock of an entry lets a second reader
/// wait for the first one, so a program that asks the person asks once.
type Slot = Arc<tokio::sync::Mutex<Option<Printed>>>;
static PRINTED: LazyLock<Lock<BTreeMap<Run, Slot>>> = LazyLock::new(Lock::default);

/// What the program `argv` prints, without a shell.
async fn printed(root: Option<PathBuf>, argv: Vec<String>) -> Option<String> {
    vis_gateway_core::host_helpers::require().ok()?;
    let run = (root, argv);
    let slot = PRINTED.lock().entry(run.clone()).or_default().clone();
    let mut slot = slot.lock().await;
    let now = Instant::now();
    if let Some(kept) = slot.as_ref().filter(|kept| now < kept.until) {
        return kept.value.clone();
    }
    vis_contract::env::login::ready().await;
    let (root, argv) = &run;
    let (program, words) = argv.split_first()?;
    let mut command = tokio::process::Command::new(program);
    command.args(words).env_clear().envs(of_user());
    if let Some(root) = root {
        command.current_dir(root);
    }
    let value = vis_llm::native::printed_secret(command).await;
    let kept = if value.is_some() { KEPT } else { FAILURE_KEPT };
    *slot = Some(Printed {
        value: value.clone(),
        until: Instant::now() + kept,
    });
    drop(slot);
    PRINTED.lock().retain(|other, slot| {
        let is_kept = |kept: &Printed| now < kept.until;
        *other == run
            || Arc::strong_count(slot) > 1
            || slot
                .try_lock()
                .is_ok_and(|kept| kept.as_ref().is_some_and(is_kept))
    });
    value
}

/// The values of the keychain and of commands that are in memory now, for an export that must
/// not have them.
pub(crate) fn kept_secrets() -> Vec<String> {
    let slots: Vec<Slot> = PRINTED.lock().values().cloned().collect();
    let value = |slot: Slot| slot.try_lock().ok()?.as_ref()?.value.clone();
    slots.into_iter().filter_map(value).collect()
}

/// The environment of the user, as in a terminal, without the names of Vis.
pub(crate) fn of_user() -> BTreeMap<String, String> {
    let vars = vis_contract::env::texts();
    #[cfg(windows)]
    let vars = vars.map(|(key, value)| (key.to_ascii_uppercase(), value));
    let mut values: BTreeMap<_, _> = vars
        .filter(|(key, _)| !vis_contract::env::is_own(key))
        .collect();
    if let Some(home) = crate::shell_profile::home() {
        crate::shell_profile::extend(&mut values, &home);
        values.insert(Var::Home.into(), home.to_string_lossy().into_owned());
    }
    let dirs = crate::shell_profile::paths();
    if !dirs.is_empty()
        && let Ok(path) = env::join_paths(dirs)
    {
        values.insert(Var::Path.into(), path.to_string_lossy().into_owned());
    }
    values
}

#[cfg(all(test, unix))]
#[tokio::test]
async fn identity_blocks_environment_programs() {
    if !crate::login_env::tests::is_own_process(std::thread::current().name().unwrap()) {
        return;
    }
    vis_gateway_core::host_helpers::disable();
    let argv = vec!["/bin/echo".into(), "printed".into()];
    assert!(printed(None, argv).await.is_none());
    let mut command = tokio::process::Command::new("/bin/echo");
    command.arg("printed");
    assert!(vis_llm::native::printed_secret(command).await.is_none());
}

#[cfg(test)]
mod tests;
