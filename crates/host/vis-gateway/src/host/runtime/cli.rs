//! Run an exact reviewed runtime package in the native jail.

#[cfg(unix)]
use super::{bundle_resources, host_roots, turn_scratch};
use serde_json::Value;
use serde_json::json;
use std::{
    env, fs, io,
    path::Path,
    thread,
    time::{Duration, Instant},
};
#[cfg(unix)]
use std::{
    os::{fd::AsFd, unix::fs::DirBuilderExt},
    path::PathBuf,
};
use vis_cli::Output;
#[cfg(unix)]
use vis_guest::jail::{Jail, Launcher};
#[cfg(windows)]
use vis_guest::jail::{WindowsJail, WindowsStdio};
#[cfg(windows)]
use vis_guest::native::WorkerProcess;
use vis_guest::native::{CommandPaths, Package, StopScope, Target};
#[cfg(unix)]
use vis_guest::native::{LaunchPurpose, LaunchStdio};
#[cfg(windows)]
use vis_guest::runtime::package::CliGrants;
use vis_guest::runtime::package::{CliCwd, CliNetworkGrant};
#[cfg(unix)]
use vis_policy::{Egress, Profile, Rule};

#[cfg(unix)]
struct Scratch(PathBuf);
#[cfg(unix)]
impl Drop for Scratch {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn selects_package(legacy: &Value, args: &[String]) -> bool {
    let includes = |key: &str, word: &str| {
        legacy[key]
            .as_array()
            .is_some_and(|items| items.iter().any(|arg| arg == word))
    };
    let mut args = args.iter();
    while let Some(arg) = args.next() {
        if includes("switches", arg) {
            continue;
        }
        let (flag, inline) = arg
            .split_once('=')
            .map_or((arg.as_str(), false), |(f, _)| (f, true));
        if includes("value_options", flag) {
            if !inline {
                args.next();
            }
            continue;
        }
        return includes("package_selectors", arg);
    }
    false
}

/// Keep other alias arguments on their existing compatibility path.
pub(crate) fn alias(home: &Path, name: &str, args: &[String]) -> io::Result<Option<Output>> {
    let Some(alias) = super::migration::distribution()["runtime_cli_aliases"].get(name) else {
        return Ok(None);
    };
    let Some(id) = alias["id"].as_str() else {
        return Ok(None);
    };
    let mut tokens = alias["prefix"]
        .as_array()
        .into_iter()
        .flatten()
        .filter_map(Value::as_str)
        .map(str::to_owned)
        .collect::<Vec<_>>();
    tokens.extend(args.iter().cloned());
    if !selects_package(&alias["legacy"], &tokens) {
        return Ok(None);
    }
    let Some(target) = Target::host() else {
        return Ok(None);
    };
    let installed = match Package::discover_at(home, target) {
        Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(None),
        other => other?,
    };
    if !installed
        .iter()
        .any(|p| p.descriptor().id == id && p.descriptor().cli.is_some())
    {
        return Ok(None);
    }
    tokens.insert(0, id.into());
    run(home, &tokens).map(Some)
}

pub(crate) fn run(home: &Path, args: &[String]) -> io::Result<Output> {
    let target = Target::host().ok_or_else(|| io::Error::other("Unsupported runtime platform."))?;
    const USAGE: &str =
        "Usage: vis-agent runtime <list | --review ID | --approve ID DIGEST | ID [ARGS...]>\n";
    if args.is_empty() || matches!(args, [flag] if matches!(flag.as_str(), "-h" | "--help")) {
        return Ok(Output::stdout(USAGE));
    }
    let packages = match Package::discover_at(home, target) {
        Err(error) if error.kind() == io::ErrorKind::NotFound => Vec::new(),
        result => result?,
    };
    if matches!(args, [id] if id == "list") {
        use std::fmt::Write as _;
        let mut output = String::new();
        for package in packages {
            let d = package.descriptor();
            let _ = writeln!(output, "{}\t{}\t{}", d.id, d.version, d.display_name);
        }
        return Ok(Output::stdout(output));
    }
    let mut launch = true;
    let mut approve = None;
    let id = match args {
        [flag, id] if flag == "--review" => {
            launch = false;
            id
        }
        [flag, id, digest] if flag == "--approve" => {
            launch = false;
            approve = Some(digest);
            id
        }
        [flag, ..] if flag == "--review" => {
            return Ok(Output::user_error("Use vis-agent runtime --review ID."));
        }
        [flag, ..] if flag == "--approve" => {
            return Ok(Output::user_error(
                "Use vis-agent runtime --approve ID DIGEST.",
            ));
        }
        [id, ..] => id,
        [] => return Ok(Output::stdout(USAGE)),
    };
    let package = packages
        .iter()
        .find(|p| &p.descriptor().id == id)
        .ok_or_else(|| io::Error::other(format!("Install runtime {id} first.")))?;
    let store = home.join("runtimes");
    let request = package
        .descriptor()
        .cli
        .as_ref()
        .and_then(|cli| cli.grants.as_ref());
    if let Some(digest) = approve {
        if request.is_none_or(|grants| grants.is_empty()) {
            return Err(io::Error::other(
                "Install a runtime that requests command-line grants first.",
            ));
        }
        #[cfg(windows)]
        {
            if package.review(&store)? != *digest {
                return Err(io::Error::other(
                    "Review the command-line grants for the installed package again.",
                ));
            }
            if let Some(request) = request {
                check_windows_grants(request)?;
            }
        }
        package.approve_cli_grants(&store, digest)?;
        return Ok(Output::stdout(
            "The CLI grants are approved for this package.\n",
        ));
    }
    let digest = package.review(&store)?;
    let approved = request.is_some_and(|grants| !grants.is_empty())
        && package.cli_grants_approved(&store, &digest)?;
    if !launch {
        let report = json!({
            "id":id, "version":package.descriptor().version, "digest":digest,
            "grants":request.map_or_else(|| json!({}), |grants| json!(grants)), "approved":approved,
        });
        return Ok(Output::stdout(format!("{report}\n")));
    }
    if package.descriptor().cli.is_none() {
        return Err(io::Error::other("This runtime has no command-line tool."));
    }
    let grants = request.filter(|_| approved).cloned().unwrap_or_default();
    #[cfg(windows)]
    return run_windows(
        package,
        target,
        &digest,
        args.get(1..).unwrap_or_default(),
        &grants,
        approved,
    );
    #[cfg(unix)]
    {
        let egress = match grants.network {
            Some(CliNetworkGrant::Direct) => Egress::Open,
            Some(CliNetworkGrant::Proxy) => {
                return Err(io::Error::other(
                    "The runtime command requires a proxy, which is not configured.",
                ));
            }
            None | Some(CliNetworkGrant::None) => Egress::Off,
        };
        let (state, user_home) = host_roots(home)?;
        let (_, scratch) = turn_scratch()?;
        let scratch = Scratch(scratch);
        let binary = env::current_exe()?;
        let bundle = binary
            .parent()
            .ok_or_else(|| io::Error::other("Missing release directory."))?;
        let resources = bundle_resources(bundle)?;
        let jail = Jail::load(&resources, &scratch.0)?;
        let mut profile = Profile {
            read_only: vec![package.root().to_owned()],
            read_write: vec![scratch.0.clone()],
            egress,
            ..Profile::default()
        };
        let mut command = package.cli_command(
            args.get(1..).unwrap_or_default(),
            CommandPaths {
                scratch_dir: Some(&scratch.0),
                package_dir: Some(package.root()),
                control_socket: None,
            },
        )?;
        command
            .current_dir(&scratch.0)
            .env("HOME", &scratch.0)
            .env("VIS_HOME", &scratch.0)
            .env("TMPDIR", &scratch.0);
        if let Some(access @ (CliCwd::Read | CliCwd::ReadWrite)) = grants.cwd {
            let cwd = checked_cwd(&state, &user_home, &env::current_dir()?)?;
            command.current_dir(&cwd);
            if access == CliCwd::Read {
                profile
                    .deny_write
                    .push(Rule::literal(cwd.clone()).map_err(io::Error::other)?);
                profile.read_only.push(cwd);
            } else {
                profile.read_write.push(cwd);
            }
        }
        for name in grants.env.iter().flatten() {
            if vis_guest::native::requestable_cli_env(name)
                && let Some(value) = env::var_os(name)
            {
                command.env(name, value);
            }
        }
        if let Some(names) = grants
            .shared_dirs
            .as_ref()
            .filter(|names| !names.is_empty())
        {
            let root = private_dir(&private_dir(&state, "runtime-cli-data")?, id)?;
            for name in names {
                let path = private_dir(&root, name)?;
                let env_name = format!(
                    "VIS_CLI_SHARED_{}",
                    name.to_ascii_uppercase().replace('-', "_")
                );
                command.env(env_name, &path);
                profile.read_write.push(path);
            }
        }
        let input = if grants.stdin == Some(true) {
            Some(io::stdin().as_fd().try_clone_to_owned()?.into())
        } else {
            None
        };
        let launch = Launcher::new(
            jail,
            |_: &LaunchPurpose| Ok(Profile::default()),
            user_home,
            scratch.0.clone(),
        );
        let mut child = launch.spawn_command(
            command,
            &profile,
            LaunchStdio {
                stdout: Some(io::stdout().as_fd().try_clone_to_owned()?.into()),
                stderr: Some(io::stderr().as_fd().try_clone_to_owned()?.into()),
            },
            input,
        )?;
        let deadline = Instant::now() + Duration::from_secs(120);
        while approved || Instant::now() < deadline {
            if let Some(status) = child.try_wait()? {
                let code = status
                    .code()
                    .and_then(|code| u8::try_from(code).ok())
                    .unwrap_or(1);
                return Ok(Output {
                    code,
                    ..Output::default()
                });
            }
            thread::sleep(Duration::from_millis(10));
        }
        child.signal(StopScope::Tree, true)?;
        Err(io::Error::new(
            io::ErrorKind::TimedOut,
            "The runtime command timed out.",
        ))
    }
}

#[cfg(windows)]
fn check_windows_grants(grants: &CliGrants) -> io::Result<()> {
    if matches!(grants.cwd, Some(CliCwd::Read | CliCwd::ReadWrite))
        || grants
            .shared_dirs
            .as_ref()
            .is_some_and(|dirs| !dirs.is_empty())
        || matches!(
            grants.network,
            Some(CliNetworkGrant::Direct | CliNetworkGrant::Proxy)
        )
    {
        return Err(io::Error::other(
            "Windows does not support host directories or network grants for runtime commands.",
        ));
    }
    Ok(())
}

#[cfg(windows)]
fn run_windows(
    package: &Package,
    target: Target,
    digest: &str,
    args: &[String],
    grants: &CliGrants,
    approved: bool,
) -> io::Result<Output> {
    check_windows_grants(grants)?;
    let executable = env::current_exe()?;
    let bundle = executable
        .parent()
        .ok_or_else(|| io::Error::other("Missing release directory."))?;
    let resources = env::var_os("VIS_GATEWAY_RESOURCES")
        .map(Into::into)
        .unwrap_or_else(|| {
            if bundle.join("vis-jail").is_dir() {
                bundle.to_owned()
            } else {
                bundle.join("resources")
            }
        });
    let confine = |error| io::Error::other(format!("Cannot confine the runtime package: {error}"));
    let mut jail = WindowsJail::load(&resources, &env::temp_dir()).map_err(confine)?;
    let directory = jail.directory().to_owned();
    let command = (|| {
        let staged = jail.stage(package.root(), "runtime").map_err(confine)?;
        let staged = Package::read_at(&staged, target)?;
        if staged.digest()? != digest {
            return Err(io::Error::other(
                "The reviewed runtime package has changed.",
            ));
        }
        let scratch = jail.work_directory();
        let mut command = staged.cli_command(
            args,
            CommandPaths {
                scratch_dir: Some(&scratch),
                package_dir: Some(staged.root()),
                control_socket: None,
            },
        )?;
        command
            .current_dir("")
            .env("HOME", &scratch)
            .env("VIS_HOME", &scratch)
            .env("TMPDIR", &scratch);
        for name in grants.env.iter().flatten() {
            if vis_guest::native::requestable_cli_env(name)
                && let Some(value) = env::var_os(name)
            {
                command.env(name, value);
            }
        }
        Ok(command)
    })();
    let command = match command {
        Ok(command) => command,
        Err(error) => return close_windows(jail, Err(error)),
    };
    // A failed seal drops the jail, and the drop closes it.
    let mut jail = match jail.seal() {
        Ok(jail) => jail,
        Err(error) => {
            let _ = fs::remove_dir_all(&directory);
            return Err(confine(error));
        }
    };
    let result = (|| {
        let mut child = jail.spawn(&command, WindowsStdio::Pipes).map_err(confine)?;
        let mut stdin = child
            .stdin
            .take()
            .ok_or_else(|| io::Error::other("Missing child input."))?;
        let mut stdout = child
            .stdout
            .take()
            .ok_or_else(|| io::Error::other("Missing child output."))?;
        let mut stderr = child
            .stderr
            .take()
            .ok_or_else(|| io::Error::other("Missing child error output."))?;
        let out = thread::Builder::new().spawn(move || io::copy(&mut stdout, &mut io::stdout()))?;
        let err = thread::Builder::new().spawn(move || io::copy(&mut stderr, &mut io::stderr()))?;
        if grants.stdin == Some(true) {
            // A terminal stdin can remain blocked after the tool exits. The
            // local CLI does not wait for this input thread in that case.
            thread::Builder::new().spawn(move || {
                let _ = io::copy(&mut io::stdin(), &mut stdin);
            })?;
        } else {
            drop(stdin);
        }
        let deadline = Instant::now() + Duration::from_secs(120);
        let status = loop {
            if let Some(status) = child.try_wait()? {
                break Ok(status);
            }
            if !approved && Instant::now() >= deadline {
                child.signal(StopScope::Tree, true)?;
                child.wait()?;
                break Err(io::Error::new(
                    io::ErrorKind::TimedOut,
                    "The runtime command timed out.",
                ));
            }
            thread::sleep(Duration::from_millis(10));
        };
        for pump in [out, err] {
            pump.join()
                .map_err(|_| io::Error::other("The runtime output transfer failed."))??;
        }
        let code = status?
            .code()
            .and_then(|code| u8::try_from(code).ok())
            .unwrap_or(1);
        Ok(Output {
            code,
            ..Output::default()
        })
    })();
    close_windows(jail, result)
}

/// Close the jail and remove its tree. The result of the command comes first.
#[cfg(windows)]
fn close_windows<State>(
    mut jail: WindowsJail<State>,
    result: io::Result<Output>,
) -> io::Result<Output> {
    let cleanup = jail
        .close()
        .and_then(|_| fs::remove_dir_all(jail.directory()));
    let output = result?;
    cleanup?;
    Ok(output)
}

#[cfg(unix)]
fn checked_cwd(state: &Path, home: &Path, cwd: &Path) -> io::Result<PathBuf> {
    let path = cwd.canonicalize()?;
    if !path.is_dir()
        || path.parent().is_none()
        || path.starts_with(state)
        || state.starts_with(&path)
        || home.starts_with(&path)
    {
        return Err(io::Error::new(
            io::ErrorKind::PermissionDenied,
            "Run the command from a directory outside the Vis home directory and its parents.",
        ));
    }
    Ok(path)
}

#[cfg(unix)]
fn private_dir(parent: &Path, name: &str) -> io::Result<PathBuf> {
    use std::os::unix::fs::PermissionsExt;
    let path = parent.join(name);
    match fs::DirBuilder::new().mode(0o700).create(&path) {
        Ok(()) => (),
        Err(error) if error.kind() == io::ErrorKind::AlreadyExists => (),
        Err(error) => return Err(error),
    }
    let metadata = path.symlink_metadata()?;
    if !metadata.is_dir()
        || path.canonicalize()? != path
        || metadata.permissions().mode() & 0o077 != 0
    {
        return Err(io::Error::new(
            io::ErrorKind::PermissionDenied,
            "Keep shared CLI directories in the runtime's private store, without links.",
        ));
    }
    Ok(path)
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;

    #[test]
    fn alias_uses_only_the_first_operand_after_legacy_options() {
        let legacy = json!({
            "switches": ["--shared"], "value_options": ["--env"],
            "package_selectors": ["-V", "--version"],
        });
        let routes = |args: &[&str]| {
            selects_package(
                &legacy,
                &args.iter().map(|x| (*x).into()).collect::<Vec<_>>(),
            )
        };
        for (args, expected) in [
            (&["--shared", "--env", "A=b", "--version"][..], true),
            (&["--env=A=b", "-V"][..], true),
            (&["--env", "-V"][..], false),
            (&["-m", "--version"][..], false),
            (&["--", "--version"][..], false),
        ] {
            assert_eq!(routes(args), expected, "{args:?}");
        }
    }
}

#[cfg(all(test, windows))]
mod tests {
    use super::*;

    #[test]
    fn windows_cli_rejects_host_directory_and_network_grants() {
        let allowed = CliGrants {
            stdin: Some(true),
            env: Some(vec!["LANG".into()]),
            cwd: Some(CliCwd::None),
            network: Some(CliNetworkGrant::None),
            ..Default::default()
        };
        check_windows_grants(&allowed).unwrap();
        for rejected in [
            CliGrants {
                cwd: Some(CliCwd::Read),
                ..allowed.clone()
            },
            CliGrants {
                cwd: Some(CliCwd::ReadWrite),
                ..allowed.clone()
            },
            CliGrants {
                shared_dirs: Some(vec!["data".into()]),
                ..allowed.clone()
            },
            CliGrants {
                network: Some(CliNetworkGrant::Proxy),
                ..allowed.clone()
            },
            CliGrants {
                network: Some(CliNetworkGrant::Direct),
                ..allowed.clone()
            },
        ] {
            assert_eq!(
                check_windows_grants(&rejected).unwrap_err().to_string(),
                "Windows does not support host directories or network grants for runtime commands."
            );
        }
    }
}
