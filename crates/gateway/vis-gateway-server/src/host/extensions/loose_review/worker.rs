//! Keep loose extension authority on the host. A service payload cannot name a grant owner.

mod proxy;
mod shell;
pub(crate) use proxy::Proxy;
pub(crate) use proxy::{Gate, Verdict, gateway_ports};
pub(in crate::host::extensions) use shell::{ShellHost, Shells};

use super::*;
use crate::host::extensions::package::{
    gateway_call::{GatewayCall, shaped},
    manifest::Permissions,
};
use serde::{Deserialize, Serialize};
use std::{
    collections::BTreeMap,
    sync::Arc,
    time::{Duration, Instant},
};
use vis_contract::{env::Var, worker::HostService};
use vis_policy::Policy;
use vis_tools::worker::HostResult;
use vis_tools::worker::HostValue;
use vis_tools::worker::host::{CallbackCancel, HostCalls, HostFailure, HostRequest};

const REQUESTS_PER_SECOND: u8 = 64;

/// The answer to `access-request_service` in `extension-host.json`.
#[derive(Serialize)]
struct Approval {
    is_approved: bool,
}

fn declared_requests<'a>(
    identity: &'a Identity,
    home: &'a Path,
    user: &'a Path,
    declared: &'a Permissions,
) -> impl Iterator<Item = Request> + 'a {
    let env = declared.env.iter().flatten().map(|name| ("env", name));
    let programs = declared.executables.0.keys().map(|name| ("exec", name));
    env.chain(programs)
        .filter_map(|(kind, name)| identity.checked(user, home, kind, name).ok())
}

pub(in crate::host::extensions) struct Access {
    identity: Identity,
    home: PathBuf,
    user: PathBuf,
    declared: BTreeSet<String>,
    grants: BTreeSet<Request>,
    network: vis_policy::Network,
    programs: BTreeMap<String, PathBuf>,
    environment: BTreeMap<String, String>,
    rate: Mutex<(Instant, u8)>,
}

impl Access {
    pub fn start(
        home: PathBuf,
        user: PathBuf,
        identity: Identity,
        declared: &Permissions,
        policy: &Policy,
        runtime: &vis_tools::worker::host::Package,
        mut values: BTreeMap<String, String>,
    ) -> io::Result<Arc<Self>> {
        let mut access = Self {
            grants: BTreeSet::new(),
            network: policy.network.clone(),
            programs: BTreeMap::new(),
            environment: BTreeMap::new(),
            declared: declared.env.iter().flatten().cloned().collect(),
            rate: Mutex::new((Instant::now(), 0)),
            home,
            user,
            identity,
        };
        runtime.verify_admission(
            &access.home.join("runtimes"),
            &access.identity.runtime_digest,
        )?;
        access.grants =
            declared_requests(&access.identity, &access.home, &access.user, declared).collect();
        for path in &policy.read_write {
            if let Some(name) = path.to_str() {
                access.grants.insert(access.identity.checked(
                    &access.user,
                    &access.home,
                    "write",
                    name,
                )?);
            }
        }
        let names = access.grants.iter().filter(|(kind, _)| kind == "exec");
        access.programs = approval::find_programs(names.map(|(_, name)| name.as_str()))?;
        for (kind, name) in &access.grants {
            if kind == "env"
                && let Some(value) = values.remove(name)
            {
                access.environment.insert(name.clone(), value);
            }
        }
        Ok(Arc::new(access))
    }

    fn request(&self, kind: &str, name: &str) -> io::Result<bool> {
        let mut rate = self
            .rate
            .lock()
            .map_err(|_| io::Error::other("The access request counter is not available."))?;
        if rate.0.elapsed() >= Duration::from_secs(1) {
            *rate = (Instant::now(), 0);
        }
        rate.1 = rate.1.saturating_add(1);
        if rate.1 > REQUESTS_PER_SECOND {
            return Err(refuse(
                "The loose extension access request rate limit was reached.",
            ));
        }
        drop(rate);
        if kind == "env" && !self.declared.contains(name) {
            return Err(refuse(
                "Declare the environment name in the loose extension before requesting access.",
            ));
        }
        let request = self.identity.checked(&self.user, &self.home, kind, name)?;
        if kind == "network" {
            let (host, port) = name
                .rsplit_once(':')
                .ok_or_else(|| refuse("Expected host:port."))?;
            return Ok(self
                .network
                .decide(host, None, None, port.parse().ok())
                .is_ok());
        }
        Ok(self.grants.contains(&request))
    }

    fn require(&self, kind: &str, name: &str) -> Result<(), String> {
        if self
            .request(kind, name)
            .map_err(|error| error.to_string())?
        {
            return Ok(());
        }
        Err(format!(
            "{} has no declared {kind} grant for {name}.",
            self.identity.extension
        ))
    }

    pub fn programs(&self) -> Vec<PathBuf> {
        self.programs.values().cloned().collect()
    }

    fn program(&self, name: &str) -> Result<&str, String> {
        self.require("exec", name)?;
        self.programs
            .get(name)
            .and_then(|path| path.to_str())
            .ok_or_else(|| "The reviewed executable is not available.".into())
    }

    pub(in crate::host::extensions) fn approved_programs(&self) -> &BTreeMap<String, PathBuf> {
        &self.programs
    }

    /// The approved values of the declared environment names.
    #[cfg(unix)]
    pub(in crate::host::extensions) fn environment(&self) -> &BTreeMap<String, String> {
        &self.environment
    }
}

/// A `bin` directory in `scratch` with a link to each reviewed program.
fn program_path(programs: &BTreeMap<String, PathBuf>, scratch: &Path) -> io::Result<PathBuf> {
    let bin = scratch.join("bin");
    fs::create_dir(&bin)?;
    for (name, path) in programs {
        #[cfg(unix)]
        std::os::unix::fs::symlink(path, bin.join(name))?;
        // A file symlink needs a privilege on Windows. The copy is reviewed bytes.
        #[cfg(windows)]
        fs::copy(path, bin.join(name)).map(drop)?;
    }
    Ok(bin)
}

/// The launch of one extension worker, loose or installed. Both get the same
/// process environment: `PATH`, the host build, the approved environment names,
/// `VIS_EXTENSION_EXECUTABLES` for the reviewed programs and the proxy variables.
pub(in crate::host::extensions) struct Launch {
    #[cfg(unix)]
    pub jail: vis_tools::jail::Launcher,
    #[cfg(windows)]
    pub jail: vis_tools::native::WorkerLauncher,
    pub access: Option<Arc<Access>>,
    /// The reviewed programs of an installed package. A loose worker uses `access`.
    pub programs: BTreeMap<String, PathBuf>,
    /// The declared variables of an installed package. A loose worker uses `access`.
    pub variables: BTreeMap<String, String>,
    pub proxy: Option<Arc<Proxy>>,
    /// `PATH` of a jailed worker. `None` keeps the `PATH` of the user, for a
    /// worker that runs without the jail.
    pub path: Option<PathBuf>,
    /// `HOME` and `VIS_HOME` of the worker. `None` keeps the scratch directory.
    /// An installed package gets its state directory as `VIS_HOME`, and the user
    /// home as `HOME` when it runs without the jail.
    pub homes: Homes,
}

#[derive(Default)]
pub(in crate::host::extensions) struct Homes {
    pub user: Option<PathBuf>,
    pub state: Option<PathBuf>,
    /// `VIS_USER_HOME`: the user home of an installed package. A jailed worker
    /// has its scratch folder as `HOME`, and finds its `~` grants here.
    pub real: Option<PathBuf>,
}

impl Launch {
    /// Link the reviewed `programs` into a `bin` directory in `scratch` and let the
    /// jailed worker read them. An empty `PATH` when there are none.
    pub(in crate::host::extensions) fn path(
        programs: &BTreeMap<String, PathBuf>,
        scratch: &Path,
        policy: &mut Policy,
    ) -> io::Result<PathBuf> {
        if programs.is_empty() {
            return Ok(PathBuf::new());
        }
        let bin = program_path(programs, scratch)?;
        for path in programs.values().chain([&bin]) {
            policy.read_only.push(path.clone());
            policy
                .deny_write
                .push(vis_policy::Rule::literal(path.clone()).map_err(io::Error::other)?);
        }
        Ok(bin)
    }

    fn environment(
        command: &mut std::process::Command,
        path: Option<&Path>,
        access: Option<&Access>,
        programs: &BTreeMap<String, PathBuf>,
        proxy: Option<&Proxy>,
    ) {
        if let Some(path) = path {
            command.env(Var::Path, path);
        }
        // An extension worker reads the host build.
        command.env(Var::HostBuild, crate::host_build());
        let programs = access.map_or(programs, |access| &access.programs);
        if let Some(access) = access {
            command.envs(&access.environment);
        }
        if access.is_some() || !programs.is_empty() {
            command.env(Var::Executables, crate::json_text(programs));
        }
        if let Some(proxy) = proxy {
            command.envs(proxy.environment());
        }
    }
}

impl vis_tools::worker::host::Launcher for Launch {
    fn spawn(
        &self,
        mut command: std::process::Command,
        purpose: vis_tools::worker::host::LaunchPurpose,
        stdio: vis_tools::worker::host::LaunchStdio,
    ) -> io::Result<Box<dyn vis_tools::worker::host::WorkerProcess>> {
        for (name, value) in &self.variables {
            // The worker keeps its own paths, such as `TMPDIR`.
            if !command.get_envs().any(|(own, _)| own == name.as_str()) {
                command.env(name, value);
            }
        }
        Self::environment(
            &mut command,
            self.path.as_deref(),
            self.access.as_deref(),
            &self.programs,
            self.proxy.as_deref(),
        );
        if let Some(home) = &self.homes.user {
            command.env(Var::Home, home);
        }
        if let Some(state) = &self.homes.state {
            command.env(Var::VisHome, state);
        }
        if let Some(real) = &self.homes.real {
            command.env(Var::UserHome, real);
        }
        self.jail.spawn(command, purpose, stdio)
    }
}

pub(in crate::host::extensions) struct Services {
    pub inner: Arc<dyn HostCalls>,
    pub access: Arc<Access>,
    pub _proxy: Option<Arc<Proxy>>,
    pub shells: Shells,
}

impl HostCalls for Services {
    fn allows_extension_service(&self, service: HostService) -> bool {
        handles_service(service) || self.inner.allows_extension_service(service)
    }

    fn close_extension_signals(&self, call: Option<&vis_contract::worker::CallId>) {
        self.inner.close_extension_signals(call);
    }

    fn close_extension_call(&self, call: Option<&vis_contract::worker::CallId>) {
        self.inner.close_extension_call(call);
    }

    fn close_extension_inputs(&self, call: Option<&vis_contract::worker::CallId>) {
        self.inner.close_extension_inputs(call);
    }

    fn close_extension_lane(&self) {
        self.inner.close_extension_lane();
    }

    fn extension_reply_is_masked(
        &self,
        call: &vis_contract::worker::CallId,
        value: &Value,
    ) -> bool {
        self.inner.extension_reply_is_masked(call, value)
    }

    fn call(
        &self,
        request: HostRequest,
        cancel: CallbackCancel,
    ) -> Result<HostResult, HostFailure> {
        if cancel.is_cancelled() {
            return Err(HostFailure);
        }
        let service = request.service;
        if !handles_service(service) {
            return self.inner.call(request, cancel);
        }
        let payload = &request.payload;
        if self.extension_reply_is_masked(&request.active_block, payload) {
            return Err(HostFailure);
        }
        let result = match service {
            HostService::AccessRequest => {
                let ask: AccessRequest = shaped(payload.clone()).ok_or(HostFailure)?;
                if !matches!(ask.kind.as_str(), "exec" | "network" | "env" | "write") {
                    Err("Invalid loose extension access request.".into())
                } else {
                    self.access
                        .request(&ask.kind, &ask.name)
                        .map(|is_approved| HostValue::new(Approval { is_approved }))
                        .map_err(|error| error.to_string())
                }
            }
            HostService::Env | HostService::HostEnv => {
                let name = payload.as_str().ok_or(HostFailure)?;
                if self.access.declared.contains(name) {
                    self.access
                        .require("env", name)
                        .map(|()| HostValue::new(self.access.environment.get(name).cloned()))
                } else {
                    Ok(HostValue::new(()))
                }
            }
            HostService::ToolCall if is_shell_tool(payload) => {
                Err("Use the shell service to start a shell.".into())
            }
            HostService::GatewayRequest => {
                // SDK requests never use the session's shell authority for a loose worker.
                let call = GatewayCall::read(payload.clone()).ok();
                let Some(call) = call.filter(GatewayCall::is_shell) else {
                    return self.inner.call(request, cancel);
                };
                let answer = self.shells.route(&self.access, call, &cancel);
                answer.map(HostValue::new)
            }
            _ => {
                let Some(door) = shell::Door::of(service) else {
                    return self.inner.call(request, cancel);
                };
                let payload = payload.clone();
                let answer = self.shells.service(&self.access, door, payload, &cancel);
                answer.map(HostValue::new)
            }
        };
        Ok(match result {
            Ok(value) => HostResult::Value { value },
            Err(error) => HostResult::Error {
                error,
                error_data: None,
            },
        })
    }
}

pub(in crate::host::extensions) fn handles_service(service: HostService) -> bool {
    matches!(
        service,
        HostService::AccessRequest
            | HostService::Env
            | HostService::HostEnv
            | HostService::ToolCall
            | HostService::GatewayRequest
    ) || shell::Door::of(service).is_some()
}

/// The payload of `access-request_service` in `extension-host.json`.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct AccessRequest {
    /// The worker names itself here. The host knows which worker asks.
    #[serde(rename = "extension")]
    _extension: Option<String>,
    kind: String,
    name: String,
}

/// A `tool-call` is the name, the arguments and the options of a tool.
fn is_shell_tool(payload: &Value) -> bool {
    let name = payload.as_array().and_then(|call| call.first());
    name.is_some_and(|name| name == "bash")
}

#[cfg(test)]
mod build_tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn loose_workers_read_the_host_build() {
        let mut command = std::process::Command::new("worker");
        Launch::environment(
            &mut command,
            Some(Path::new("/bin")),
            None,
            &BTreeMap::new(),
            None,
        );
        let build = command
            .get_envs()
            .find(|(key, _)| *key == "VIS_HOST_BUILD")
            .and_then(|(_, value)| value)
            .expect("VIS_HOST_BUILD");
        let build: Value = serde_json::from_str(build.to_str().unwrap()).unwrap();
        assert!(build["version"].as_str().is_some_and(|v| !v.is_empty()));
        assert!(build["sdk_version"].as_str().is_some_and(|v| !v.is_empty()));
        assert!(build.as_object().unwrap().contains_key("revision"));
    }

    #[test]
    fn an_installed_package_without_the_jail_finds_its_approved_programs() {
        // User report: clj_format said that java is not on PATH.
        let mut command = std::process::Command::new("worker");
        let programs = BTreeMap::from([("java".to_owned(), PathBuf::from("/opt/jdk/bin/java"))]);
        Launch::environment(&mut command, None, None, &programs, None);
        let env = |name: &str| {
            command
                .get_envs()
                .find(|(key, _)| *key == name)
                .and_then(|(_, value)| value)
                .map(|value| value.to_string_lossy().into_owned())
        };
        // Without the jail the worker keeps the PATH of the user.
        assert_eq!(env("PATH"), None);
        let approved: Value =
            serde_json::from_str(&env("VIS_EXTENSION_EXECUTABLES").unwrap()).unwrap();
        assert_eq!(approved, json!({"java": "/opt/jdk/bin/java"}));
        let mut jailed = std::process::Command::new("worker");
        Launch::environment(
            &mut jailed,
            Some(Path::new("/run/bin")),
            None,
            &BTreeMap::new(),
            None,
        );
        assert!(
            jailed
                .get_envs()
                .all(|(key, _)| key != "VIS_EXTENSION_EXECUTABLES")
        );
    }
}
