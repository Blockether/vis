//! Native host for the Vis gateway.
#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]
// Windows on other architectures builds without the native session host. Some
// shared items are only used by that host.
#![cfg_attr(
    all(windows, not(any(target_arch = "x86_64", target_arch = "aarch64"))),
    allow(dead_code, unused_imports)
)]

/// Write one gateway log line: the UTC time, `session=<id>` when given, the text.
macro_rules! glog {
    (session = $sid:expr; $($arg:tt)+) => {
        ::vis_tools::log::line(
            Some(::core::convert::AsRef::<str>::as_ref(&$sid)),
            format_args!($($arg)+),
        )
    };
    ($($arg:tt)+) => {
        ::vis_tools::log::line(None, format_args!($($arg)+))
    };
}

/// The JSON text of a type of this crate.
pub(crate) fn json_text(value: &(impl serde::Serialize + ?Sized)) -> String {
    vis_codec::json::to_string(value).unwrap_or_default()
}

mod awake;
mod client;
#[cfg(feature = "identity-bootstrap")]
pub mod client_proof;
#[cfg(windows)]
mod compat;
pub mod config;
mod discovery;
mod disk;
#[cfg(all(unix, feature = "identity-bootstrap"))]
mod endpoint;
mod events;
#[cfg(all(unix, feature = "identity-bootstrap"))]
#[cfg_attr(
    not(test),
    expect(
        dead_code,
        reason = "FED-03 supplies the authenticated transport caller"
    )
)]
mod federation;
mod host;
#[cfg(any(target_os = "macos", target_os = "linux"))]
pub mod identity_files;
mod image_fit;
#[cfg(all(
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
mod local_agent;
#[cfg(all(
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
mod local_operator;
mod log_retention;
#[cfg(unix)]
mod login_env;
#[cfg(any(not(debug_assertions), test))]
mod panic_log;
mod plugin_download;
#[cfg(test)]
#[global_allocator]
static HEAP: vis_testkit::heap::Counting = vis_testkit::heap::Counting;

#[cfg(test)]
mod policy_cases;
#[cfg(any(unix, windows))]
mod policy_settings;
mod prompt_audit;
pub mod push;
mod review;
mod runtime_dir;
mod server;
mod session_logs;
mod shell_profile;
mod site;
mod sound_settings;
mod store;
mod view_store;

use std::{env, io, path::PathBuf};
use vis_cli::{LocalCommand, Name, completion::HostValues};
use vis_contract::env::Var;
use vis_gateway_core::{DEFAULT_HOST, DEFAULT_PORT};

#[derive(Debug)]
struct Options {
    host: String,
    port: u16,
    db: String,
    /// True when neither `--db` nor `VIS_DB_PATH` names the database. `db_spec` can then name it.
    db_default: bool,
    home: PathBuf,
    token_file: PathBuf,
    force_token: bool,
    managed: bool,
    #[cfg_attr(
        not(unix),
        expect(
            dead_code,
            reason = "only Unix has a hangup and a terminal interrupt to ignore"
        )
    )]
    detached: bool,
    owner: Option<vis_store::PendingOwner>,
    pair: bool,
    advertise: Option<String>,
}

fn argument(msg: &str) -> io::Error {
    io::Error::new(io::ErrorKind::InvalidInput, msg)
}

impl Options {
    fn for_start(globals: &vis_cli::Globals, args: &vis_cli::Arguments) -> io::Result<Self> {
        let mut options = Self::new(globals, args)?;
        if options.pair {
            options.use_host_address()?;
        }
        Ok(options)
    }

    fn use_host_address(&mut self) -> io::Result<()> {
        if self.advertise.is_none() {
            self.advertise = client::launch::host_address(&self.home)?;
            if let Some(address) = &self.advertise {
                client::launch::advertised_url(address, self.port)?;
            }
        }
        Ok(())
    }

    fn new(globals: &vis_cli::Globals, args: &vis_cli::Arguments) -> io::Result<Self> {
        let user_home = globals
            .user_home
            .as_ref()
            .map(PathBuf::from)
            .or_else(shell_profile::home);
        let expand = |path: PathBuf| -> io::Result<PathBuf> {
            if let Ok(tail) = path.strip_prefix("~") {
                Ok(user_home
                    .as_ref()
                    .ok_or_else(|| argument("Set HOME to use ~"))?
                    .join(tail))
            } else {
                Ok(path)
            }
        };
        // A linked home, such as one under /tmp on macOS, must resolve here:
        // the extension stores refuse a path that is not canonical.
        let home = host::extensions::package::resolved(&match Var::VisHome.text() {
            Some(path) => expand(path.into())?,
            None => user_home
                .as_ref()
                .ok_or_else(|| argument("Set HOME or VIS_HOME"))?
                .join(".vis"),
        });
        let given = args
            .value(Name::Db)
            .map(str::to_owned)
            .or_else(|| Var::DbPath.text());
        let db_default = given.is_none();
        let db = expand(given.map_or_else(|| home.join("vis.mdb"), PathBuf::from))?
            .to_string_lossy()
            .into_owned();
        let token_file = match args.value(Name::TokenFile) {
            Some(path) => expand(path.into())?,
            None => home.join("gateway.token"),
        };
        let pair = args.flag(Name::Pair);
        let host = args
            .value(Name::Host)
            .unwrap_or(if pair { "0.0.0.0" } else { DEFAULT_HOST });
        let port = args
            .value(Name::Port)
            .map(str::parse)
            .transpose()
            .map_err(|_| argument("Invalid port"))?
            .unwrap_or(DEFAULT_PORT);
        let owner = Var::GatewayOwnerPid
            .text()
            .map(|value| {
                value
                    .parse::<i64>()
                    .ok()
                    .filter(|pid| *pid > 0)
                    .map(|pid| vis_store::PendingOwner {
                        owner_pid: Some(pid),
                        owner_started_at: discovery::pid_started_ms(pid),
                    })
                    .ok_or_else(|| argument("Invalid VIS_GATEWAY_OWNER_PID"))
            })
            .transpose()?;
        // A task can launch an isolated gateway without keeping a client lease.
        let mode = Var::GatewayManaged.text();
        let detached = mode.as_deref() == Some("1");
        let managed = mode.map_or_else(
            || {
                owner.is_none()
                    && !pair
                    && Var::SessionTmpDir.text().is_some_and(|path| {
                        let scratch = host::extensions::package::resolved(&PathBuf::from(path));
                        scratch.parent().is_some() && home.starts_with(scratch)
                    })
            },
            |_| detached,
        );
        let advertise = client::launch::advertise(args);
        if let Some(address) = &advertise {
            client::launch::advertised_url(address, port)?;
        }
        Ok(Self {
            host: host.into(),
            port,
            db,
            db_default,
            home,
            token_file,
            force_token: args.flag(Name::RequireToken) || pair,
            managed,
            detached,
            owner,
            pair,
            advertise,
        })
    }
}

fn release_tag() -> Option<&'static str> {
    option_env!("VIS_VERSION")
        .map(str::trim)
        .filter(|s| !s.is_empty())
}

pub(crate) fn release_version() -> &'static str {
    release_tag().unwrap_or(env!("CARGO_PKG_VERSION"))
}

#[derive(serde::Serialize)]
struct HostBuild {
    version: &'static str,
    revision: Option<&'static str>,
    sdk_version: &'static str,
}

/// The build that a loose extension worker reads from `VIS_HOST_BUILD`, as JSON.
pub(crate) fn host_build() -> String {
    let revision = option_env!("VIS_BUILD_ID")
        .map(str::trim)
        .filter(|s| !s.is_empty());
    let sdk = option_env!("VIS_SDK_VERSION")
        .map(str::trim)
        .filter(|s| !s.is_empty())
        .unwrap_or_else(release_version);
    let build = HostBuild {
        version: release_version(),
        revision,
        sdk_version: sdk,
    };
    json_text(&build)
}

fn build_id() -> Option<String> {
    let value = option_env!("VIS_BUILD_ID")?.trim();
    let (hex, dirty) = value
        .strip_suffix("-dirty")
        .map_or((value, ""), |hex| (hex, "-dirty"));
    if hex.is_empty() || !hex.bytes().all(|b| b.is_ascii_hexdigit()) {
        return None;
    }
    Some(format!("{}{dirty}", hex.get(..12).unwrap_or(hex)))
}

/// Run the Rust REPL driver before either CLI reads configuration or starts threads.
pub fn rust_driver() -> Option<io::Result<()>> {
    (env::args_os().nth(1)? == "--rust-driver")
        .then(|| vis_lang_rust::driver().map_err(io::Error::other))
}

pub fn main() -> io::Result<()> {
    if let Some(result) = rust_driver() {
        return result;
    }
    main_with(env::args().skip(1).collect())
}

#[cfg(all(
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
fn invite_owner(root: &std::path::Path, protected: bool) -> io::Result<()> {
    use identity_files::protection::host;
    let options = Options::new(&vis_cli::Globals::default(), &vis_cli::Arguments::default())?;
    let link = if protected {
        host::password::invite(
            root,
            &options.home,
            host::password::input().map_err(|_| io::Error::other("identity startup failed"))?,
        )
    } else {
        host::invite_owner(root, &options.home)
    }
    .map_err(|_| io::Error::other("Cannot invite an owner"))?;
    println!("{}", link.as_str());
    // The secret is spent, so a wrong address must not hide the link.
    let pages = client_proof::portal::pages::reachable(&options, options.port)
        .map(|known| client_proof::portal::pages::pages(known.iter().map(String::as_str), &link))
        .unwrap_or_default();
    for (address, page) in pages {
        match page {
            Some(page) => println!("{page}"),
            None => println!("{address} needs HTTPS to open this link in a browser"),
        }
    }
    Ok(())
}

/// Run Vis with these arguments. The program name is not one of them.
pub fn main_with(args: Vec<String>) -> io::Result<()> {
    if let Some(root) = option_env!("VIS_BUILD_IDENTITY_ROOT") {
        #[cfg(all(
            feature = "identity-bootstrap",
            any(target_os = "macos", target_os = "linux")
        ))]
        {
            use identity_files::protection::host;
            let root = std::path::Path::new(root);
            let failed = |_| io::Error::other("identity startup failed");
            let protected = args == ["identity", "invite-owner", "--key-store=passphrase"];
            if protected || args == ["identity", "invite-owner"] {
                return invite_owner(root, protected);
            }
            let mut lease = None;
            let result = dispatch(args, |home, mode, store| {
                admit_startup(home, mode, store, &mut |home, mode, store| {
                    if store == KeyStore::Passphrase {
                        if mode != IdentityMode::Remote {
                            return Err(io::Error::other("identity startup failed"));
                        }
                        let input = host::password::input().map_err(failed)?;
                        let site = host::password::site(root, home, input).map_err(failed)?;
                        server::identity::install(site);
                        return Ok(());
                    }
                    lease = host::start(root, home, mode, store).map_err(failed)?;
                    // Disabled mode keeps the installation lock and has no portal.
                    if lease.is_none()
                        && let Some(site) = host::site(root, home).map_err(failed)?
                    {
                        server::identity::install(site);
                    }
                    Ok(())
                })
            });
            drop(lease);
            return result;
        }
        #[cfg(not(all(
            feature = "identity-bootstrap",
            any(target_os = "macos", target_os = "linux")
        )))]
        {
            let _ = root;
            return main_with_startup(args, |_, _, _| {
                Err(io::Error::other("identity startup unavailable"))
            });
        }
    }
    dispatch(args, |_, mode, store| unconfigured(mode, store))
}

fn unconfigured(mode: IdentityMode, store: KeyStore) -> io::Result<()> {
    match (mode, store) {
        (IdentityMode::Auto | IdentityMode::Disabled, KeyStore::Auto) => Ok(()),
        _ => Err(io::Error::other(
            "Identity mode requires a protected host store",
        )),
    }
}

/// A protection requirement, not a credential or permission to enroll.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum KeyStore {
    Auto,
    Platform,
    Hardware,
    Passphrase,
    External,
}

impl KeyStore {
    fn parse(args: &vis_cli::Arguments) -> Result<Self, &'static str> {
        match args.value(Name::KeyStore) {
            None | Some("auto") => Ok(Self::Auto),
            Some("platform") => Ok(Self::Platform),
            Some("hardware") => Ok(Self::Hardware),
            Some("passphrase") => Ok(Self::Passphrase),
            Some("external") => Ok(Self::External),
            _ => Err("Expected --key-store auto, platform, hardware, passphrase or external"),
        }
    }
}

/// A request, never proof of installation ownership.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum IdentityMode {
    Auto,
    Local,
    Remote,
    Disabled,
}

impl IdentityMode {
    fn parse(args: &vis_cli::Arguments) -> Result<Self, &'static str> {
        match args.value(Name::Identity) {
            None | Some("auto") => Ok(Self::Auto),
            Some("local") => Ok(Self::Local),
            Some("remote") => Ok(Self::Remote),
            Some("disabled") => Ok(Self::Disabled),
            _ => Err("Expected --identity auto, local, remote or disabled"),
        }
    }
}

#[test]
fn unconfigured_start_never_grants_explicit_requests_or_echoes_values() {
    use IdentityMode::{Auto, Disabled, Local, Remote};
    for mode in [Auto, Disabled, Local, Remote] {
        assert_eq!(
            unconfigured(mode, KeyStore::Auto).is_ok(),
            matches!(mode, Auto | Disabled)
        );
        for store in [
            KeyStore::Platform,
            KeyStore::Hardware,
            KeyStore::Passphrase,
            KeyStore::External,
        ] {
            assert!(unconfigured(mode, store).is_err());
        }
    }
    assert_eq!(
        KeyStore::parse(&vis_cli::Arguments::default()),
        Ok(KeyStore::Auto)
    );
    let (_, cmd) =
        vis_cli::parse(["gateway", "start", "--key-store=private-value"].map(str::to_owned));
    let vis_cli::Command::Local(_, args) = cmd else {
        panic!("expected gateway start")
    };
    assert!(
        !KeyStore::parse(&args)
            .unwrap_err()
            .contains("private-value")
    );
}

#[test]
fn development_passphrase_remote_reaches_the_trusted_launcher_only() {
    assert!(unconfigured(IdentityMode::Remote, KeyStore::Passphrase).is_err());
    let mut reached = false;
    let mut hook = |_: &std::path::Path, _: IdentityMode, _: KeyStore| {
        reached = true;
        Ok(())
    };
    let result = admit_startup(
        std::path::Path::new("/fixture"),
        IdentityMode::Remote,
        KeyStore::Passphrase,
        &mut hook,
    );
    let enabled = cfg!(all(
        debug_assertions,
        feature = "identity-bootstrap",
        any(target_os = "linux", target_os = "macos")
    ));
    assert_eq!(result.is_ok(), enabled);
    assert_eq!(reached, enabled);
    for (mode, store) in [
        (IdentityMode::Auto, KeyStore::Passphrase),
        (IdentityMode::Remote, KeyStore::Auto),
        (IdentityMode::Local, KeyStore::Passphrase),
    ] {
        assert!(
            admit_startup(
                std::path::Path::new("/fixture"),
                mode,
                store,
                &mut |_, _, _| panic!("wrong launcher")
            )
            .is_err()
        );
    }
}

/// The trusted launcher supplies protected storage for the selected home.
/// Without a backend the legacy entry point never enrolls an identity.
pub fn main_with_startup(
    args: Vec<String>,
    mut startup: impl FnMut(&std::path::Path, IdentityMode, KeyStore) -> io::Result<()>,
) -> io::Result<()> {
    dispatch(args, |home, mode, store| {
        if (mode, store) != (IdentityMode::Disabled, KeyStore::Auto) {
            require_operator_separation()?;
        }
        startup(home, mode, store)
    })
}

#[cfg(any(
    test,
    all(
        feature = "identity-bootstrap",
        any(target_os = "linux", target_os = "macos")
    )
))]
const DEVELOPMENT_IDENTITY: bool = cfg!(all(
    debug_assertions,
    feature = "identity-bootstrap",
    any(target_os = "linux", target_os = "macos")
));

#[cfg(any(
    test,
    all(
        feature = "identity-bootstrap",
        any(target_os = "linux", target_os = "macos")
    )
))]
fn admit_startup(
    home: &std::path::Path,
    mode: IdentityMode,
    store: KeyStore,
    startup: &mut impl FnMut(&std::path::Path, IdentityMode, KeyStore) -> io::Result<()>,
) -> io::Result<()> {
    match (mode, store) {
        (IdentityMode::Disabled, KeyStore::Auto) => (),
        (IdentityMode::Remote, KeyStore::Passphrase) if DEVELOPMENT_IDENTITY => (),
        _ => require_operator_separation()?,
    }
    startup(home, mode, store)
}

// No shipped launcher binds every worker and descendant to a separate OS
// principal. A jail preference, a different HOME or a UID check is not proof.
fn require_operator_separation() -> io::Result<()> {
    Err(io::Error::new(
        io::ErrorKind::PermissionDenied,
        "VIS-FED serving requires a separate worker identity. This launcher cannot provide one.",
    ))
}

fn dispatch(
    args: Vec<String>,
    startup: impl FnMut(&std::path::Path, IdentityMode, KeyStore) -> io::Result<()>,
) -> io::Result<()> {
    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    if args == ["--prune-runtime-store"] {
        let options = Options::new(&vis_cli::Globals::default(), &vis_cli::Arguments::default())?;
        let exe = env::current_exe()?;
        if let Some(bundle) = exe.parent() {
            host::runtime::store_cleanup::selected(&options.home, bundle, true)?;
        }
        return Ok(());
    }
    #[cfg(not(debug_assertions))]
    std::panic::set_hook(Box::new(panic_log::write_or_stop));
    let temp = match runtime_dir::prepare() {
        Ok(temp) => temp,
        Err(err) => {
            eprintln!("{err}");
            std::process::exit(1);
        }
    };
    let code = vis_cli::run(
        args,
        // The installer uses this marker to distinguish an untagged executable.
        release_tag().unwrap_or("dev"),
        &mut client::Client { temp },
        &mut NativeLocal(
            startup,
            option_env!("VIS_BUILD_IDENTITY_ROOT").map(std::path::Path::new),
        ),
    )?;
    if code != 0 {
        std::process::exit(i32::from(code));
    }
    Ok(())
}

mod model_cli;

struct NativeLocal<'a, F>(F, Option<&'a std::path::Path>);

#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
/// Local runtime package operations used by the selected `vis-agent` engine.
pub mod runtime_store {
    pub use crate::host::runtime::managed::{
        ListRow, check_package, current, list, publish, remove, supports_protocol_range,
        tree_sha256, valid_version,
    };
}
#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
/// Native plugin operations used by the selected `vis-agent` engine.
pub mod native_extension {
    pub use crate::client::plugins::install_document;
    pub use crate::host::extensions::package::Change;
    pub use crate::host::extensions::package::native::{
        ArchiveReview, Review, inspect, inspect_directory, is_supported, publish, release_identity,
    };
    pub use crate::plugin_download::{direct_source, read_plugin};
}
pub use vis_cli;

/// The name of this program as the shell knows it, for its completion script.
fn program_name() -> String {
    env::args_os()
        .next()
        .map(PathBuf::from)
        .and_then(|path| path.file_stem().map(|s| s.to_string_lossy().into_owned()))
        .filter(|name| !name.is_empty())
        .unwrap_or_else(|| "vis-agent".to_owned())
}

/// The values that shell completion offers. It reads only local files, opens no
/// network connection, and gives an empty list on each error.
pub fn completion_values(kind: HostValues) -> Vec<(String, String)> {
    match kind {
        HostValues::Providers => vis_llm_providers::presets::PRESETS
            .iter()
            .map(|p| (p.id.to_owned(), p.label.to_owned()))
            .collect(),
        HostValues::Sessions => client::session_ids().unwrap_or_default(),
        HostValues::Runtimes => runtime_ids(),
    }
}

#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
fn runtime_ids() -> Vec<(String, String)> {
    let Ok(options) = Options::new(&vis_cli::Globals::default(), &vis_cli::Arguments::default())
    else {
        return Vec::new();
    };
    let Ok(_store) = host::runtime::store_cleanup::hold(&options.home) else {
        return Vec::new();
    };
    let Ok(exe) = env::current_exe() else {
        return Vec::new();
    };
    let Ok(packages) = host::runtime::store_cleanup::selected_packages(&options.home, exe.parent())
    else {
        return Vec::new();
    };
    packages
        .iter()
        .map(|package| {
            let d = package.descriptor();
            (d.id.clone(), d.display_name.clone())
        })
        .collect()
}

#[cfg(not(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
)))]
fn runtime_ids() -> Vec<(String, String)> {
    Vec::new()
}
impl<F: FnMut(&std::path::Path, IdentityMode, KeyStore) -> io::Result<()>> vis_cli::Local
    for NativeLocal<'_, F>
{
    fn execute(
        &mut self,
        globals: &vis_cli::Globals,
        command: LocalCommand,
        args: vis_cli::Arguments,
    ) -> vis_cli::Output {
        #[cfg(all(
            feature = "identity-bootstrap",
            any(target_os = "macos", target_os = "linux")
        ))]
        {
            use local_operator::Action;
            let action = match command {
                LocalCommand::Activate => Some(Action::Activate),
                LocalCommand::Recover => Some(Action::Recover),
                LocalCommand::Start => Some(Action::Start),
                _ => None,
            };
            if let Some(action) = action
                && let Some(output) = local_operator::run(self.1, action, globals, &args)
            {
                return output;
            }
        }
        match command {
            LocalCommand::Activate | LocalCommand::Recover => {
                vis_cli::Output::user_error(if self.1.is_some() {
                    "LOCAL identity support is unavailable in this build."
                } else {
                    "LOCAL requires a protected launcher and a local passphrase grant."
                })
            }
            LocalCommand::Start => start(globals, &args, &mut self.0),
            LocalCommand::OneShot => client::print_command(globals, &args),
            LocalCommand::Completion => vis_cli::completion_command(&program_name(), &args.raw),
            LocalCommand::Complete => vis_cli::Output::stdout(vis_cli::completion::complete(
                &args.raw,
                &[],
                &mut completion_values,
            )),
            LocalCommand::SetRuntime => client::set_runtime(globals, &args),
            LocalCommand::Doctor => client::doctor_command(globals, &args),
            LocalCommand::SpeechLicenses => model_cli::licenses(&args),
            LocalCommand::DecisionDownload => model_cli::download_decision(globals, &args),
            LocalCommand::Sessions(command) => client::sessions_command(globals, command, &args),
            LocalCommand::Projects(command) => client::projects_command(globals, command, &args),
            LocalCommand::ShellAttach => attach_shell(globals, &args),
            LocalCommand::Plugin(command) => client::plugins::command(globals, command, &args)
                .unwrap_or_else(|| plugin_command(globals, command, &args, None)),
            // The launcher runs them before the engine.
            LocalCommand::Runtime(_) => vis_cli::Output::unimplemented(),
        }
    }
}

/// Attach the terminal to a background shell.
#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
fn attach_shell(globals: &vis_cli::Globals, args: &vis_cli::Arguments) -> vis_cli::Output {
    use vis_tools::native::bridge;
    let (id, socket) = (args.value(Name::Id), args.value(Name::Socket));
    match Options::new(globals, args).and_then(|options| {
        bridge::attach(
            &bridge::directory(&options.home),
            id,
            socket.map(std::path::Path::new),
        )
    }) {
        Ok(true) => vis_cli::Output::default(),
        Ok(false) => vis_cli::Output::user_error(format!(
            "no live background shell socket for {} — is it running? (see `resources` / background shell output)",
            socket.or(id).unwrap_or("?")
        )),
        Err(error) => vis_cli::Output::user_error(error),
    }
}

#[cfg(not(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
)))]
fn attach_shell(_: &vis_cli::Globals, _: &vis_cli::Arguments) -> vis_cli::Output {
    vis_cli::Output::unimplemented()
}

#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
fn plugin_command(
    globals: &vis_cli::Globals,
    command: vis_cli::Plugin,
    args: &vis_cli::Arguments,
    archive: Option<&[u8]>,
) -> vis_cli::Output {
    match Options::new(globals, args)
        .and_then(|options| host::runtime::store_cleanup::hold(&options.home))
    {
        Ok(_store) => host::extensions::command(globals, command, args, archive),
        Err(error) => vis_cli::Output::user_error(error),
    }
}

#[cfg(not(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
)))]
fn plugin_command(
    _: &vis_cli::Globals,
    _: vis_cli::Plugin,
    _: &vis_cli::Arguments,
    _: Option<&[u8]>,
) -> vis_cli::Output {
    vis_cli::Output::unimplemented()
}

/// Run the gateway until it stops.
fn start(
    globals: &vis_cli::Globals,
    args: &vis_cli::Arguments,
    startup: &mut impl FnMut(&std::path::Path, IdentityMode, KeyStore) -> io::Result<()>,
) -> vis_cli::Output {
    let options = match Options::for_start(globals, args) {
        Ok(options) => options,
        Err(err) => return vis_cli::Output::user_error(err),
    };
    let mode = match IdentityMode::parse(args) {
        Ok(mode) => mode,
        Err(message) => return vis_cli::Output::user_error(message),
    };
    let store = match KeyStore::parse(args) {
        Ok(store) => store,
        Err(message) => return vis_cli::Output::user_error(message),
    };
    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "linux", target_os = "macos")
    ))]
    if mode == IdentityMode::Remote
        && store == KeyStore::Passphrase
        && DEVELOPMENT_IDENTITY
        && let Err(message) = server::identity::local::check_development(&options, Some(args))
    {
        return vis_cli::Output::user_error(message);
    }
    match serve(options, store, |home| startup(home, mode, store)) {
        Ok(()) => vis_cli::Output::default(),
        Err(err) => vis_cli::Output {
            code: 1,
            stderr: format!("vis-agent: fatal error - {err}\n"),
            ..vis_cli::Output::default()
        },
    }
}

/// Run the gateway until it stops. The login shell answers beside it.
fn serve(
    options: Options,
    #[cfg_attr(
        not(all(
            feature = "identity-bootstrap",
            any(target_os = "macos", target_os = "linux")
        )),
        expect(
            unused_variables,
            reason = "Only the identity portal uses the selected store"
        )
    )]
    store: KeyStore,
    startup: impl FnOnce(&std::path::Path) -> io::Result<()>,
) -> io::Result<()> {
    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    let _portal = (store == KeyStore::Passphrase).then(|| server::identity::PortalGuard);
    // Auto can unlock an activated local installation too. No shell may
    // compete with the operator for terminal input before the hook returns.
    // Cache the fork-based namespace probe before startup can unlock keys.
    #[cfg(all(feature = "identity-bootstrap", target_os = "linux"))]
    let _ = vis_tools::jail::userns::proxy_available();
    startup(&options.home)?;
    let rt = gateway_runtime()?;
    #[cfg(windows)]
    shell_profile::begin(&rt);
    let result = rt.block_on(server::serve(options));
    // Also after an error: `rt` waits for each thread that waits for the shell.
    vis_contract::env::login::give_up();
    result
}

/// One runtime with a worker thread per processor. A connection, a turn or a background
/// job is a task, and any free thread continues it.
fn gateway_runtime() -> std::io::Result<tokio::runtime::Runtime> {
    // Periodic file scans can keep the extra blocking threads alive.
    runtime(std::time::Duration::from_secs(1))
}

fn runtime(keep_alive: std::time::Duration) -> io::Result<tokio::runtime::Runtime> {
    tokio::runtime::Builder::new_multi_thread()
        .thread_name("vis-gateway")
        // A turn needs as much stack as the main thread of a process has.
        .thread_stack_size(8 * 1024 * 1024)
        .thread_keep_alive(keep_alive)
        .enable_all()
        .build()
}

#[cfg(test)]
#[test]
fn gateway_reclaims_an_idle_blocking_thread() {
    let rt = runtime(std::time::Duration::from_millis(50)).unwrap();
    rt.block_on(async {
        let worker = || std::thread::current().id();
        let first = tokio::task::spawn_blocking(worker).await.unwrap();
        tokio::time::sleep(std::time::Duration::from_millis(500)).await;
        let next = tokio::task::spawn_blocking(worker).await.unwrap();
        assert_ne!(first, next, "The gateway still holds the idle thread.");
    });
}

mod turns;
