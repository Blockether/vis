//! Make sure the project's interpreter has the Python tools it runs: ruff,
//! pytest and coverage. unittest ships with Python.
//!
//! A missing tool goes into the interpreter's own environment: the project
//! virtualenv, the uv or Poetry environment, or the user site of a system
//! Python. uv installs when it is on `PATH`, else pip.

use std::{
    cell::RefCell,
    collections::BTreeSet,
    path::{Path, PathBuf},
    time::Duration,
};
use vis_lang::fs::PathExt as _;

use vis_extension::{CallContext, Error};

use crate::{errors, shell};

/// How long one install may take.
pub const INSTALL_TIMEOUT: Duration = Duration::from_secs(600);
/// How long one probe of the interpreter may take.
const PROBE_TIMEOUT: Duration = Duration::from_secs(20);
/// Prints the interpreter, whether it runs in a virtualenv, and whether it has pip.
const FACTS: &str = "import sys, importlib.util as u\nprint(sys.executable)\nprint(sys.prefix != sys.base_prefix)\nprint(u.find_spec('pip') is not None)";
/// Prints the scripts folders of the interpreter and of its user site, one per line.
/// Python knows them on every system: `.venv/bin`, `~/.local/bin`,
/// `~/Library/Python/3.x/bin` or `%APPDATA%\\Python\\Python3xx\\Scripts`.
const SCRIPTS: &str = "import os, sysconfig as s\nprint(s.get_path('scripts'))\nuser = getattr(s, 'get_preferred_scheme', lambda _: os.name + '_user')('user')\nprint(s.get_path('scripts', user))";
/// Creates only the first missing folder of the user base, such as
/// `~/Library/Python` or `~/.local`. The jail lets a command create a granted
/// folder that does not exist yet, but nothing inside it; the next command
/// then gets the whole folder. A jail may hide the parents, so the walk stops
/// at the root and a refused folder is left for pip to report.
const USER_BASE: &str = "import os, site\np = site.getuserbase()\nwhile not os.path.isdir(p):\n    parent = os.path.dirname(p)\n    if parent == p or os.path.isdir(parent):\n        break\n    p = parent\ntry:\n    os.makedirs(p, exist_ok=True)\nexcept OSError:\n    pass";
/// Exits 0 when the module named in argv[1] can be imported.
const HAS: &str = "import sys, importlib.util as u\nsys.exit(u.find_spec(sys.argv[1]) is None)";

/// The environment one interpreter installs into.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Env {
    /// `sys.executable`, the real interpreter behind a launcher.
    pub executable: String,
    /// A virtualenv, so installs stay in the project.
    pub is_venv: bool,
    /// The interpreter has pip.
    pub has_pip: bool,
}

/// Read the facts of `FACTS` output.
#[must_use]
pub fn env_of(output: &str) -> Option<Env> {
    let mut lines = output
        .lines()
        .map(str::trim)
        .filter(|line| !line.is_empty());
    let executable = lines.next()?.to_owned();
    let is_venv = lines.next()? == "True";
    let has_pip = lines.next()? == "True";
    Some(Env {
        executable,
        is_venv,
        has_pip,
    })
}

/// The programs that install `package` into `env`, in order.
///
/// A virtualenv takes uv, else pip, else pip from `ensurepip`. A system Python
/// takes pip into the user site; it may be marked as externally managed.
#[must_use]
pub fn install_steps(env: &Env, uv: Option<&str>, package: &str) -> Vec<Vec<String>> {
    let exe = env.executable.as_str();
    let row = |words: &[&str]| words.iter().map(|word| (*word).to_owned()).collect();
    if env.is_venv {
        if let Some(uv) = uv {
            return vec![row(&[
                uv, "pip", "install", "--quiet", "--python", exe, package,
            ])];
        }
        let pip = row(&[exe, "-m", "pip", "install", "--quiet", package]);
        if env.has_pip {
            return vec![pip];
        }
        return vec![row(&[exe, "-m", "ensurepip", "--upgrade"]), pip];
    }
    let user = &[
        exe,
        "-m",
        "pip",
        "install",
        "--quiet",
        "--user",
        "--break-system-packages",
    ];
    let mut words = user.to_vec();
    words.push(package);
    let base = row(&[exe, "-c", USER_BASE]);
    if env.has_pip {
        vec![base, row(&words)]
    } else {
        vec![base, row(&[exe, "-m", "ensurepip", "--user"]), row(&words)]
    }
}

/// The first program called `name` in `dirs`, with `.exe` on Windows.
#[must_use]
pub fn script_in(dirs: &[PathBuf], name: &str) -> Option<String> {
    let names = [name.to_owned(), format!("{name}.exe")];
    dirs.iter()
        .flat_map(|dir| names.iter().map(move |name| dir.join(name)))
        .find(|path| path.file_exists())
        .map(|path| path.to_string_lossy().into_owned())
}

/// The scripts folders that `python` installs programs into.
///
/// # Errors
/// The host refused the probe.
pub async fn scripts(
    cx: &CallContext,
    root: &Path,
    python: &[String],
) -> Result<Vec<PathBuf>, Error> {
    let argv = python
        .iter()
        .cloned()
        .chain(["-c".to_owned(), SCRIPTS.to_owned()]);
    let done = vis_lang::run(cx, argv)
        .cwd(root)
        .timeout(PROBE_TIMEOUT)
        .await?;
    if !done.is_ok() {
        return Ok(Vec::new());
    }
    Ok(done
        .out
        .lines()
        .map(str::trim)
        .filter(|line| !line.is_empty())
        .map(PathBuf::from)
        .collect())
}

/// `name` on the session `PATH`, else in the scripts folders of the project's
/// interpreter, where pip and uv put it even when `PATH` does not name them.
///
/// # Errors
/// The host refused a probe.
pub async fn find(cx: &CallContext, root: &Path, name: &str) -> Result<Option<String>, Error> {
    if let Some(found) = shell::which(cx, name).await? {
        return Ok(Some(found));
    }
    let Ok(python) = crate::interpreter::command(cx, root).await else {
        return Ok(None);
    };
    Ok(script_in(&scripts(cx, root, &python).await?, name))
}

/// Whether an install failed because the host has no network: DNS or connect errors.
#[must_use]
pub fn offline(output: &str) -> bool {
    [
        "Name or service not known",
        "Temporary failure in name resolution",
        "nodename nor servname provided",
        "Network is unreachable",
        "Failed to establish a new connection",
        "failed to lookup address information",
        "NameResolutionError",
        "getaddrinfo failed",
    ]
    .iter()
    .any(|marker| output.contains(marker))
}

thread_local! {
    // An import that worked once in this worker. A run that contradicts it calls `forget`.
    static PROVEN: RefCell<BTreeSet<(Vec<String>, String)>> = const { RefCell::new(BTreeSet::new()) };
}

/// Ask the interpreter again the next time.
pub fn forget(python: &[String], module: &str) {
    let key = (python.to_vec(), module.to_owned());
    PROVEN.with_borrow_mut(|proven| proven.remove(&key));
}

/// Whether the virtualenv of `python` has the files of `module`. It starts no program.
#[must_use]
pub fn is_installed(python: &[String], module: &str) -> bool {
    let [python] = python else { return false };
    let folder = Path::new(python).parent().and_then(Path::parent);
    let Some(folder) = folder.filter(|folder| folder.join("pyvenv.cfg").file_exists()) else {
        return false;
    };
    let versions = vis_lang::fs::read_dir(folder.join("lib"))
        .into_iter()
        .flatten()
        .filter_map(Result::ok)
        .map(|entry| entry.path().join("site-packages"));
    versions
        .chain([folder.join("Lib/site-packages")])
        .any(|site| site.join(module).join("__init__.py").file_exists())
}

/// Whether `module` imports under `python`.
///
/// # Errors
/// The host refused the probe.
pub async fn has(
    cx: &CallContext,
    root: &Path,
    python: &[String],
    module: &str,
) -> Result<bool, Error> {
    let argv = python
        .iter()
        .cloned()
        .chain(["-c".to_owned(), HAS.to_owned(), module.to_owned()]);
    let done = vis_lang::run(cx, argv)
        .cwd(root)
        .timeout(PROBE_TIMEOUT)
        .await?;
    Ok(done.is_ok())
}

/// Make `module` importable under `python`, installing `package` when it is not.
///
/// # Errors
/// The install failed, or the host refused a step.
pub async fn ensure(
    cx: &CallContext,
    root: &Path,
    python: &[String],
    module: &str,
    package: &str,
) -> Result<(), Error> {
    let key = (python.to_vec(), module.to_owned());
    if is_installed(python, module) || PROVEN.with_borrow(|proven| proven.contains(&key)) {
        return Ok(());
    }
    if has(cx, root, python, module).await? {
        PROVEN.with_borrow_mut(|proven| proven.insert(key));
        return Ok(());
    }
    let argv = python
        .iter()
        .cloned()
        .chain(["-c".to_owned(), FACTS.to_owned()]);
    let done = vis_lang::run(cx, argv)
        .cwd(root)
        .timeout(PROBE_TIMEOUT)
        .await?;
    let env = env_of(&done.out).filter(|_| done.is_ok()).ok_or_else(|| {
        errors::failed(format!(
            "{package} is missing and the interpreter did not answer: {}",
            errors::tail(done.err.trim(), 500)
        ))
    })?;
    let uv = match shell::which(cx, "uv").await? {
        Some(uv) => Some(uv),
        None => script_in(&scripts(cx, root, python).await?, "uv"),
    };
    for step in install_steps(&env, uv.as_deref(), package) {
        let shown = step.join(" ");
        let done = vis_lang::run(cx, step)
            .cwd(root)
            .timeout(INSTALL_TIMEOUT)
            .await?;
        if !done.is_ok() {
            let output = format!("{}{}", done.out, done.err);
            if offline(&output) {
                return Err(errors::missing(format!(
                    "{package} is missing, and this jail has no network to download it (Linux without user namespaces runs jailed tools offline). Install it outside Vis: {shown}"
                )));
            }
            return Err(errors::failed(format!(
                "{package} is missing and could not be installed into {}: {}",
                env.executable,
                errors::tail(output.trim(), 1000)
            )));
        }
    }
    if has(cx, root, python, module).await? {
        Ok(())
    } else {
        Err(errors::failed(format!(
            "{package} was installed into {}, but {module} still does not import.",
            env.executable
        )))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn env(is_venv: bool, has_pip: bool) -> Env {
        Env {
            executable: "/p/.venv/bin/python".into(),
            is_venv,
            has_pip,
        }
    }

    // User report: ruff installed with pip --user was not found, since
    // ~/Library/Python/3.x/bin is not on PATH on macOS.
    #[test]
    fn a_user_script_is_found_outside_path() {
        let base = std::env::temp_dir().join(format!("vis-scripts-{}", std::process::id()));
        let (venv, user) = (base.join("venv"), base.join("user"));
        std::fs::create_dir_all(&venv).unwrap();
        std::fs::create_dir_all(&user).unwrap();
        std::fs::write(user.join("ruff"), "").unwrap();
        std::fs::write(user.join("mypy.exe"), "").unwrap();
        let dirs = [venv, user.clone()];
        let ruff = script_in(&dirs, "ruff");
        let mypy = script_in(&dirs, "mypy");
        let none = script_in(&dirs, "ty");
        let _ = std::fs::remove_dir_all(&base);
        assert_eq!(ruff, Some(user.join("ruff").to_string_lossy().into_owned()));
        assert_eq!(
            mypy,
            Some(user.join("mypy.exe").to_string_lossy().into_owned())
        );
        assert_eq!(none, None);
    }

    // Ubuntu 24.04 report: a jail without network gave pip's retry log, not a next step.
    #[test]
    fn an_offline_install_is_named() {
        assert!(offline(
            "WARNING: Retrying ... NewConnectionError(... [Errno -2] Name or service not known')"
        ));
        assert!(offline("error: failed to lookup address information"));
        // Windows report: the jail resolves no host either.
        assert!(offline(
            "Failed to resolve 'pypi.org' ([Errno 11001] getaddrinfo failed)"
        ));
        assert!(!offline(
            "ERROR: No matching distribution found for ruff==99"
        ));
    }

    // User report: on Windows py.check hung: in the jail no parent of the user
    // base looked like a folder, and the walk never left the drive root.
    #[test]
    fn the_user_base_step_ends_when_no_parent_is_visible() {
        let Some(python) = ["python3", "python"].into_iter().find(|name| {
            std::process::Command::new(name)
                .arg("-V")
                .output()
                .is_ok_and(|out| out.status.success())
        }) else {
            return;
        };
        let hidden = format!(
            "import os, site\nsite.getuserbase = lambda: os.path.abspath(os.path.join(os.sep, 'nowhere', 'base'))\nos.path.isdir = lambda _: False\nos.makedirs = lambda *a, **k: (_ for _ in ()).throw(PermissionError())\n{USER_BASE}"
        );
        let mut child = std::process::Command::new(python)
            .args(["-c", &hidden])
            .stdout(std::process::Stdio::piped())
            .spawn()
            .unwrap();
        // The output closes with the process.
        let mut output = child.stdout.take().unwrap();
        let (closed, end) = std::sync::mpsc::channel();
        std::thread::spawn(move || {
            std::io::copy(&mut output, &mut std::io::sink()).unwrap();
            closed.send(()).unwrap();
        });
        if end
            .recv_timeout(std::time::Duration::from_secs(60))
            .is_err()
        {
            child.kill().unwrap();
            panic!("the user base step did not end");
        }
        assert!(child.wait().unwrap().success());
    }

    #[test]
    fn facts_name_the_interpreter_and_its_kind() {
        let found = env_of("/p/.venv/bin/python\nTrue\nFalse\n").unwrap();
        assert_eq!(found, env(true, false));
        assert_eq!(env_of("/usr/bin/python3\n"), None);
    }

    // User report: py.run_tests said "pytest is not installed" instead of installing it.
    #[test]
    fn a_venv_installs_with_uv_then_pip_then_ensurepip() {
        let uv = install_steps(&env(true, false), Some("/bin/uv"), "pytest");
        assert_eq!(
            uv,
            [[
                "/bin/uv",
                "pip",
                "install",
                "--quiet",
                "--python",
                "/p/.venv/bin/python",
                "pytest"
            ]]
        );
        let pip = install_steps(&env(true, true), None, "ruff");
        assert_eq!(
            pip,
            [[
                "/p/.venv/bin/python",
                "-m",
                "pip",
                "install",
                "--quiet",
                "ruff"
            ]]
        );
        let bare = install_steps(&env(true, false), None, "ruff");
        assert_eq!(
            bare[0],
            ["/p/.venv/bin/python", "-m", "ensurepip", "--upgrade"]
        );
        assert_eq!(bare.len(), 2);
    }

    #[test]
    fn a_system_python_installs_into_the_user_site() {
        // E2E report: in the jail, pip could create ~/Library/Python but not
        // ~/Library/Python/3.14, so the user base is made in its own step first.
        let steps = install_steps(&env(false, true), Some("/bin/uv"), "pytest");
        assert_eq!(steps.len(), 2);
        assert_eq!(steps[0][..2], ["/p/.venv/bin/python", "-c"]);
        assert!(steps[0][2].contains("getuserbase"));
        assert!(steps[1].contains(&"--user".to_owned()));
        assert!(steps[1].contains(&"--break-system-packages".to_owned()));
        assert_eq!(steps[1].last().unwrap(), "pytest");
        assert_eq!(install_steps(&env(false, false), None, "ruff").len(), 3);
    }
}
