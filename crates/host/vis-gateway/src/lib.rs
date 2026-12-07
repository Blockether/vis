//! Native host for the Vis gateway.
// Windows on other architectures builds without the native session host. Some
// shared items are only used by that host.
#![cfg_attr(
    all(windows, not(any(target_arch = "x86_64", target_arch = "aarch64"))),
    allow(dead_code, unused_imports)
)]

mod awake;
mod client;
#[cfg(windows)]
mod compat;
pub mod config;
mod discovery;
mod events;
mod host;
mod log_retention;
#[cfg(any(vis_small_std, test))]
mod panic_log;
#[cfg(any(unix, windows))]
mod policy_settings;
pub mod push;
mod runtime_dir;
mod server;
mod session_logs;
mod site;
mod sound_settings;
mod stdio;
mod store;
mod view_store;

use std::{env, io, path::PathBuf};
use vis_core::{DEFAULT_HOST, DEFAULT_PORT};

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
    #[cfg(feature = "inference")]
    inference: bool,
    pair: bool,
    advertise: Option<String>,
}

fn argument(msg: &str) -> io::Error {
    io::Error::new(io::ErrorKind::InvalidInput, msg)
}

fn nonblank(name: &str) -> Option<String> {
    env::var(name).ok().filter(|s| !s.trim().is_empty())
}

impl Options {
    fn new(globals: &vis_cli::Globals, args: &vis_cli::Arguments) -> io::Result<Self> {
        let user_home = globals.user_home.as_ref().map(PathBuf::from).or_else(|| {
            env::var_os("HOME")
                .filter(|p| !p.is_empty())
                .map(PathBuf::from)
        });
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
        let home = std::path::absolute(match nonblank("VIS_HOME") {
            Some(path) => expand(path.into())?,
            None => user_home
                .as_ref()
                .ok_or_else(|| argument("Set HOME or VIS_HOME"))?
                .join(".vis"),
        })?;
        let given = args
            .value("db")
            .map(str::to_owned)
            .or_else(|| nonblank("VIS_DB_PATH"));
        let db_default = given.is_none();
        let db = given.unwrap_or_else(|| home.join("vis.mdb").to_string_lossy().into_owned());
        let db = expand(db.into())?.to_string_lossy().into_owned();
        let token_file = match args.value("token-file") {
            Some(path) => expand(path.into())?,
            None => home.join("gateway.token"),
        };
        let host = args.value("host").unwrap_or(if args.flag("pair") {
            "0.0.0.0"
        } else {
            DEFAULT_HOST
        });
        let port = args
            .value("port")
            .map(str::parse)
            .transpose()
            .map_err(|_| argument("Invalid port"))?
            .unwrap_or(DEFAULT_PORT);
        let pair = args.flag("pair");
        let advertise = client::launch::advertise(args);
        if let Some(address) = advertise.as_deref() {
            client::launch::advertised_url(address, port)?;
        }
        Ok(Self {
            host: host.into(),
            port,
            db,
            db_default,
            home,
            token_file,
            force_token: args.flag("require-token") || pair,
            #[cfg(feature = "inference")]
            inference: false,
            managed: env::var("VIS_GATEWAY_MANAGED").as_deref() == Ok("1"),
            pair,
            advertise,
        })
    }
}

pub(crate) fn release_version() -> &'static str {
    option_env!("VIS_VERSION")
        .map(str::trim)
        .filter(|s| !s.is_empty())
        .unwrap_or("dev")
}

/// The build that a loose extension worker reads from `VIS_HOST_BUILD`.
pub(crate) fn host_build() -> serde_json::Value {
    let revision = option_env!("VIS_BUILD_ID")
        .map(str::trim)
        .filter(|s| !s.is_empty());
    let sdk = option_env!("VIS_SDK_VERSION")
        .map(str::trim)
        .filter(|s| !s.is_empty())
        .unwrap_or_else(release_version);
    serde_json::json!({"version":release_version(),"revision":revision,"sdk_version":sdk})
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

pub fn main() -> io::Result<()> {
    run(env::args().skip(1).collect(), false)
}

#[cfg(feature = "full")]
pub fn main_full() -> io::Result<()> {
    run(env::args().skip(1).collect(), true)
}

/// Run the `vis-micro` engine with these arguments. The program name is not one of them.
pub fn main_with(args: Vec<String>) -> io::Result<()> {
    run(args, false)
}

/// Run the `vis` engine with these arguments. The program name is not one of them.
#[cfg(feature = "full")]
pub fn main_full_with(args: Vec<String>) -> io::Result<()> {
    run(args, true)
}

fn run(args: Vec<String>, inference: bool) -> io::Result<()> {
    #[cfg(vis_small_std)]
    std::panic::set_hook(Box::new(panic_log::write));
    let temp = match runtime_dir::prepare() {
        Ok(temp) => temp,
        Err(err) => {
            eprintln!("{err}");
            std::process::exit(1);
        }
    };
    let code = vis_cli::run(
        args,
        release_version(),
        &mut client::Client { temp },
        &mut NativeLocal { inference },
    )?;
    if code != 0 {
        std::process::exit(i32::from(code));
    }
    Ok(())
}

#[cfg(feature = "inference")]
mod model_cli;

/// `vis-micro`, or `vis` without its inference libraries, has no local model files.
const NO_LOCAL_MODELS: &str = "Local model files need the vis edition and its inference libraries. This process has no local inference.";

struct NativeLocal {
    inference: bool,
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

/// The values of a dynamic completion kind: `sessions`, `providers` or
/// `runtimes`. It reads only local files, opens no network connection, and
/// gives an empty list on each error.
pub fn completion_values(kind: &str) -> Vec<(String, String)> {
    match kind {
        "providers" => vis_providers::presets::PRESETS
            .iter()
            .map(|p| (p.id.to_owned(), p.label.to_owned()))
            .collect(),
        "sessions" => client::session_ids().unwrap_or_default(),
        "runtimes" => runtime_ids(),
        _ => Vec::new(),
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
    let Ok(output) = host::runtime::cli(&options.home, &["list".to_owned()]) else {
        return Vec::new();
    };
    output
        .stdout
        .lines()
        .filter_map(|line| {
            let mut fields = line.split('\t');
            let id = fields.next()?.trim();
            let name = fields.nth(1).unwrap_or_default().trim();
            (!id.is_empty()).then(|| (id.to_owned(), name.to_owned()))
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
impl vis_cli::Local for NativeLocal {
    fn execute(
        &mut self,
        globals: &vis_cli::Globals,
        command: vis_cli::LocalCommand,
        args: vis_cli::Arguments,
    ) -> vis_cli::Output {
        if let vis_cli::LocalCommand::Domain(["completion"]) = command {
            return vis_cli::completion_command(&program_name(), &args.raw);
        }
        if let vis_cli::LocalCommand::Domain(["__complete"]) = command {
            return vis_cli::Output::stdout(vis_cli::completion::complete(
                &args.raw,
                &[],
                &mut completion_values,
            ));
        }
        #[cfg(feature = "inference")]
        if self.inference
            && let vis_cli::LocalCommand::Domain(path) = command
            && let Some(output) = model_cli::execute(path, globals, &args)
        {
            return output;
        }
        if let vis_cli::LocalCommand::Domain(
            ["speech", "models", "licenses"] | ["decisions", "models", "download"],
        ) = command
        {
            return vis_cli::Output::user_error(NO_LOCAL_MODELS);
        }
        if let vis_cli::LocalCommand::Domain(path) = command
            && let Some(output) = client::history_command(globals, path, &args)
        {
            return output;
        }
        #[cfg(any(
            all(
                any(target_os = "macos", target_os = "linux"),
                any(target_arch = "aarch64", target_arch = "x86_64")
            ),
            all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
        ))]
        if command == vis_cli::LocalCommand::Domain(&["runtime"]) {
            return Options::new(globals, &args)
                .and_then(|options| host::runtime::cli(&options.home, &args.raw))
                .unwrap_or_else(vis_cli::Output::user_error);
        }
        #[cfg(any(
            all(
                any(target_os = "macos", target_os = "linux"),
                any(target_arch = "aarch64", target_arch = "x86_64")
            ),
            all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
        ))]
        if let vis_cli::LocalCommand::Domain([name]) = command
            && crate::host::runtime::cli_alias_available(name)
        {
            match Options::new(globals, &args)
                .and_then(|options| host::runtime::cli_alias(&options.home, name, &args.raw))
            {
                Ok(Some(output)) => return output,
                Ok(None) => (),
                Err(error) => return vis_cli::Output::user_error(error),
            }
        }
        #[cfg(any(
            all(
                any(target_os = "macos", target_os = "linux"),
                any(target_arch = "aarch64", target_arch = "x86_64")
            ),
            all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
        ))]
        if command == vis_cli::LocalCommand::Domain(&["extension", "bash", "attach"]) {
            use vis_tools::native::bridge;
            return match Options::new(globals, &args).and_then(|options| {
                bridge::attach(
                    &bridge::directory(&options.home),
                    args.value("id"),
                    args.value("socket").map(std::path::Path::new),
                )
            }) {
                Ok(true) => vis_cli::Output::default(),
                Ok(false) => vis_cli::Output::user_error(format!(
                    "no live background shell socket for {} — is it running? (see `resources` / background shell output)",
                    args.value("socket")
                        .or_else(|| args.value("id"))
                        .unwrap_or("?")
                )),
                Err(error) => vis_cli::Output::user_error(error),
            };
        }
        #[cfg(any(
            all(
                any(target_os = "macos", target_os = "linux"),
                any(target_arch = "aarch64", target_arch = "x86_64")
            ),
            all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
        ))]
        if let vis_cli::LocalCommand::Domain(["extension", op]) = command {
            return host::extensions::command(globals, op, &args);
        }
        if command == vis_cli::LocalCommand::OneShot {
            return client::print_command(globals, &args);
        }
        if let vis_cli::LocalCommand::Domain(["providers", op]) = command {
            return client::provider_command(globals, op, &args);
        }
        if command == vis_cli::LocalCommand::Domain(&["doctor"]) {
            return client::doctor_command(globals, &args);
        }
        let pipe = command == vis_cli::LocalCommand::Domain(&["stdio"]);
        if pipe && nonblank("VIS_DB_PATH").is_none() {
            return vis_cli::Output::user_error(
                "stdio requires VIS_DB_PATH; use Agent() or Client.stdio() from the Python SDK",
            );
        }
        if !pipe && command != vis_cli::LocalCommand::Start {
            return vis_cli::Output::unimplemented();
        }
        let options = match Options::new(globals, &args) {
            Ok(options) => options,
            Err(err) => return vis_cli::Output::user_error(err),
        };
        #[cfg(feature = "inference")]
        let options = Options {
            inference: self.inference,
            ..options
        };
        #[cfg(not(feature = "inference"))]
        let _ = self.inference;
        match (|| {
            let rt = gateway_runtime()?;
            tokio::task::LocalSet::new().block_on(&rt, async {
                if pipe {
                    stdio::serve(options).await
                } else {
                    server::serve(options).await
                }
            })
        })() {
            Ok(()) => vis_cli::Output::default(),
            Err(err) => vis_cli::Output {
                code: 1,
                stderr: format!("vis-agent: fatal error - {err}\n"),
                ..vis_cli::Output::default()
            },
        }
    }
}

fn gateway_runtime() -> std::io::Result<tokio::runtime::Runtime> {
    // Periodic file scans can keep the extra blocking threads alive.
    runtime(std::time::Duration::from_secs(1))
}

fn runtime(keep_alive: std::time::Duration) -> io::Result<tokio::runtime::Runtime> {
    tokio::runtime::Builder::new_current_thread()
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
