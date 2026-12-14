//! Keep loose extension authority on the host. A service payload cannot name a grant owner.

pub(crate) mod environment;
mod proxy;
pub(in crate::host::extensions) use environment::Environment;
mod shell;
pub(crate) use proxy::Proxy;
#[cfg(unix)]
pub(crate) use proxy::{Gate, Verdict, gateway_ports};
pub(in crate::host::extensions) use shell::{ShellHost, Shells};

use super::*;
use std::{
    collections::BTreeMap,
    sync::Arc,
    time::{Duration, Instant},
};
use vis_guest::HostResult;
use vis_guest::native::{CallbackCancel, HostCalls, HostFailure, HostRequest};
use vis_policy::Policy;

const REQUESTS_PER_SECOND: u8 = 64;

fn declared_env(declaration: &Value) -> impl Iterator<Item = &str> + Clone {
    declaration
        .pointer("/permissions/env")
        .unwrap_or(&Value::Null)
        .as_array()
        .into_iter()
        .flatten()
        .filter_map(Value::as_str)
}

fn declared_requests<'a>(
    identity: &'a Identity,
    home: &'a Path,
    user: &'a Path,
    declaration: &'a Value,
) -> impl Iterator<Item = Request> + 'a {
    declared_env(declaration)
        .map(|name| ("env", name))
        .chain(
            declaration
                .pointer("/permissions/executables")
                .unwrap_or(&Value::Null)
                .as_object()
                .into_iter()
                .flatten()
                .map(|(name, _)| ("exec", name.as_str())),
        )
        .chain(
            declaration
                .pointer("/permissions/files")
                .unwrap_or(&Value::Null)
                .as_array()
                .into_iter()
                .flatten()
                .filter(|row| row["mode"] == "read_write")
                .filter_map(|row| row["path"].as_str().map(|name| ("write", name))),
        )
        .filter_map(|(kind, name)| identity.checked(user, home, kind, name).ok())
}

pub(in crate::host::extensions) fn seed_review(
    identity: &Identity,
    home: &Path,
    user: &Path,
    declaration: &Value,
) -> io::Result<()> {
    let seeds: BTreeSet<_> = declared_requests(identity, home, user, declaration).collect();
    if !identity
        .receipt(home)
        .is_some_and(|row| seeds.is_subset(&row.requests))
    {
        identity.record(home, seeds)?;
    }
    Ok(())
}

pub(in crate::host::extensions) struct Access {
    identity: Identity,
    home: PathBuf,
    user: PathBuf,
    declared: BTreeSet<String>,
    grants: BTreeSet<Request>,
    programs: BTreeMap<String, PathBuf>,
    environment: BTreeMap<String, String>,
    rate: Mutex<(Instant, u8)>,
    pub direct: bool,
    pub approval_id: Option<String>,
}

impl Access {
    pub fn start(
        home: PathBuf,
        user: PathBuf,
        identity: Identity,
        declaration: &Value,
        policy: &mut Policy,
        runtime: &vis_guest::native::Package,
        mut environment: Option<Environment>,
    ) -> io::Result<Arc<Self>> {
        let mut access = Self {
            grants: BTreeSet::new(),
            programs: BTreeMap::new(),
            environment: BTreeMap::new(),
            declared: declared_env(declaration).map(str::to_owned).collect(),
            rate: Mutex::new((Instant::now(), 0)),
            direct: false,
            approval_id: None,
            home,
            user,
            identity,
        };
        // A frozen declaration may finish binding after an edit, but it does not get grants.
        if access.identity.source_current() {
            let row = access.identity.record(
                &access.home,
                declared_requests(&access.identity, &access.home, &access.user, declaration),
            )?;
            if let Some(approval) = &row.approval {
                runtime.verify(
                    &access.home.join("runtimes"),
                    &access.identity.runtime_digest,
                )?;
                access.direct = row.requests.iter().any(|(kind, _)| kind == "network");
                if approval["direct_network"].as_bool() != Some(access.direct) {
                    return Err(refuse("Invalid loose extension network approval."));
                }
                access.programs = super::approval::verify_programs(row.executables()?, approval)?;
                for (kind, name) in &row.requests {
                    access
                        .identity
                        .checked(&access.user, &access.home, kind, name)?;
                    match kind.as_str() {
                        "write" => policy.read_write.push(access.identity.write_path(
                            &access.user,
                            &access.home,
                            name,
                        )?),
                        "env" if access.declared.contains(name) => {
                            if let Some(value) =
                                environment.as_mut().and_then(|env| env.resolve(name))
                            {
                                access.environment.insert(name.clone(), value);
                            }
                        }
                        "env" => {
                            return Err(refuse(
                                "Declare the environment name in the loose extension before requesting access.",
                            ));
                        }
                        _ => (),
                    }
                }
                access.approval_id = Some(row.id);
                access.grants = row.requests;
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
        if self.grants.contains(&request) {
            return Ok(true);
        }
        if !self
            .identity
            .receipt(&self.home)
            .is_some_and(|row| row.requests.contains(&request))
        {
            self.identity.record_from_worker(&self.home, request)?;
        }
        Ok(false)
    }

    fn require(&self, kind: &str, name: &str) -> Result<(), String> {
        if self
            .request(kind, name)
            .map_err(|error| error.to_string())?
        {
            return Ok(());
        }
        Err(format!(
            "Approve {kind} {name} for {}: vis extension requests",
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
    pub jail: vis_guest::jail::Launcher,
    #[cfg(windows)]
    pub jail: vis_tools::native::WorkerLauncher,
    pub access: Option<Arc<Access>>,
    /// The reviewed programs of an installed package. A loose worker uses `access`.
    pub programs: BTreeMap<String, PathBuf>,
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
            command.env("PATH", path);
        }
        // An extension worker reads the host build.
        command.env("VIS_HOST_BUILD", crate::host_build().to_string());
        let programs = access.map_or(programs, |access| &access.programs);
        if let Some(access) = access {
            command.envs(&access.environment);
        }
        if access.is_some() || !programs.is_empty() {
            command.env("VIS_EXTENSION_EXECUTABLES", json!(programs).to_string());
        }
        if let Some(proxy) = proxy {
            command.envs(proxy.environment());
        }
    }
}

impl vis_guest::native::Launcher for Launch {
    fn spawn(
        &self,
        mut command: std::process::Command,
        purpose: vis_guest::native::LaunchPurpose,
        stdio: vis_guest::native::LaunchStdio,
    ) -> io::Result<Box<dyn vis_guest::native::WorkerProcess>> {
        Self::environment(
            &mut command,
            self.path.as_deref(),
            self.access.as_deref(),
            &self.programs,
            self.proxy.as_deref(),
        );
        if let Some(home) = &self.homes.user {
            command.env("HOME", home);
        }
        if let Some(state) = &self.homes.state {
            command.env("VIS_HOME", state);
        }
        if let Some(real) = &self.homes.real {
            command.env("VIS_USER_HOME", real);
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
    fn allows_extension_service(&self, name: &str) -> bool {
        handles_service(name) || self.inner.allows_extension_service(name)
    }

    fn close_extension_signals(&self, call: Option<&vis_guest::CallId>) {
        self.inner.close_extension_signals(call);
    }

    fn close_extension_call(&self, call: Option<&vis_guest::CallId>) {
        self.inner.close_extension_call(call);
    }

    fn close_extension_inputs(&self, call: Option<&vis_guest::CallId>) {
        self.inner.close_extension_inputs(call);
    }

    fn close_extension_lane(&self) {
        self.inner.close_extension_lane();
    }

    fn extension_reply_is_masked(&self, call: &vis_guest::CallId, value: &Value) -> bool {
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
        let tool = request.tool.as_str();
        if !handles_service(tool) {
            return self.inner.call(request, cancel);
        }
        let [payload] = &request.arguments.args[..] else {
            return Err(HostFailure);
        };
        if self.extension_reply_is_masked(&request.active_block, payload) {
            return Err(HostFailure);
        }
        let result = match tool {
            "access-request" => {
                let kind = payload["kind"].as_str().ok_or(HostFailure)?;
                let name = payload["name"].as_str().ok_or(HostFailure)?;
                if !matches!(kind, "exec" | "network" | "env" | "write") {
                    Err("Invalid loose extension access request.".into())
                } else {
                    self.access
                        .request(kind, name)
                        .map(|approved| json!({"is_approved":approved}))
                        .map_err(|error| error.to_string())
                }
            }
            "env" | "host-env" => {
                let name = payload.as_str().ok_or(HostFailure)?;
                if self.access.declared.contains(name) {
                    self.access
                        .require("env", name)
                        .map(|()| json!(self.access.environment.get(name)))
                } else {
                    Ok(Value::Null)
                }
            }
            "tool-call" if shell_tool(payload) => {
                let command = payload[2]
                    .get("command")
                    .or_else(|| payload[1].get(0).and_then(|arg| arg.get("command")))
                    .or_else(|| payload[1].as_array().and_then(|args| args.first()));
                command
                    .map(|value| self.shells.command(&self.access, value))
                    .transpose()
                    .and_then(|_| Err("Use the shell service to start a shell.".into()))
            }
            "gateway-request" if shell_route(payload) => {
                self.shells.route(&self.access, payload, &cancel)
            }
            service if shell_service(service) => {
                self.shells.service(&self.access, service, payload, &cancel)
            }
            _ => return self.inner.call(request, cancel),
        };
        Ok(match result {
            Ok(value) => HostResult::Value { value },
            Err(error) => HostResult::Error {
                error,
                error_data: None,
                cancelled: None,
            },
        })
    }
}

pub(in crate::host::extensions) fn handles_service(name: &str) -> bool {
    matches!(
        name,
        "access-request" | "env" | "host-env" | "tool-call" | "gateway-request"
    ) || shell_service(name)
}

fn shell_service(name: &str) -> bool {
    matches!(
        name,
        "shell"
            | "process"
            | "shell-attach"
            | "shell-wait"
            | "shell-list"
            | "shell-logs"
            | "shell-send"
            | "shell-cancel"
    )
}

fn shell_tool(payload: &Value) -> bool {
    payload[0] == "bash" || payload["tool"] == "bash" || payload["target"] == "bash"
}

fn shell_route(payload: &Value) -> bool {
    // SDK requests never use the session's shell authority for a loose worker.
    let path = payload["route"].as_str().unwrap_or_default();
    path.split('/').any(|part| matches!(part, "shell" | "bash"))
}

#[cfg(test)]
mod build_tests {
    use super::*;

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
        // User report: clj_format_code said that java is not on PATH.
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
