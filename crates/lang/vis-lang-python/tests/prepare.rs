//! The tools against a real shell and a fake uv: what a call installs, runs and says.
#![cfg(unix)]

use std::{
    cell::RefCell,
    collections::BTreeMap,
    io::Write as _,
    os::unix::fs::PermissionsExt as _,
    path::{Path, PathBuf},
    process::{Child, Command, Stdio},
    time::Duration,
};

use serde::Deserialize;
use serde_json::{Value, json};
use vis_extension_test::{Host, with_worker};

/// Makes `.venv` with a fake pytest, and logs its calls.
const UV: &str = r#"#!/bin/sh
here=$(dirname "$0")
echo "uv $*" >> "$here/log"
[ -e "$here/broken" ] && { [ "$1" = venv ] && python3 -m venv --without-pip .venv && exit 0; echo "no network" >&2; exit 2; }
[ "$1" = lock ] && { echo upgraded >> uv.lock; exit 0; }
[ -e .venv/bin/python ] || python3 -m venv --without-pip .venv
"$here/pytest" .venv
exit 0
"#;

/// Puts a pytest into a virtualenv that passes one test for each path.
const PYTEST: &str = r#"#!/bin/sh
site=$(echo "$1"/lib/python3.*/site-packages)
mkdir -p "$site/pytest"
touch "$site/pytest/__init__.py"
cat > "$site/pytest/__main__.py" <<'PY'
import os, sys
report = next(a.split("=", 1)[1] for a in sys.argv if a.startswith("--junit-xml="))
paths = []
for arg in sys.argv[1:]:
    if arg.startswith("-"):
        break
    paths.append(arg)
lost = [p for p in paths if not os.path.exists(p.split("::")[0])]
cases = "" if lost else "".join(f'<testcase classname="t" name="{p}" file="{p}"/>' for p in paths or ["all"])
with open(report, "w") as out:
    out.write(f'<testsuites><testsuite tests="{len(paths or [1])}">{cases}</testsuite></testsuites>')
print("in", os.getcwd(), *paths)
sys.exit(4 if lost else 0)
PY
"#;

const RUFF: &str = "#!/bin/sh\necho '[]'\n";

/// The folders of a test, and the REPL that runs in it.
struct Place(PathBuf, RefCell<Option<Child>>);

impl Drop for Place {
    fn drop(&mut self) {
        if let Some(mut child) = self.1.take() {
            drop(child.stdin.take());
            let _ = child.wait();
        }
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

fn program(path: &Path, text: &str) {
    std::fs::create_dir_all(path.parent().unwrap()).unwrap();
    std::fs::write(path, text).unwrap();
    std::fs::set_permissions(path, std::fs::Permissions::from_mode(0o755)).unwrap();
}

impl Place {
    fn new(name: &str) -> Self {
        let path =
            std::env::temp_dir().join(format!("vis-py-prepare-{name}-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&path);
        for folder in ["work", "temp", "state"] {
            std::fs::create_dir_all(path.join(folder)).unwrap();
        }
        let place = Self(path.canonicalize().unwrap(), RefCell::default());
        program(&place.0.join("bin/uv"), UV);
        program(&place.0.join("bin/ruff"), RUFF);
        program(&place.0.join("bin/pytest"), PYTEST);
        place
    }

    fn write(&self, name: &str, text: &str) {
        let path = self.0.join("work").join(name);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, text).unwrap();
    }

    /// Answer a shell request as the gateway does.
    fn gateway(&self, asked: Asked, ran: &mut Vec<String>) -> Value {
        let running = json!({"id": "sh", "status": "running"});
        if asked.route.ends_with("/shell") {
            let start = Shell::deserialize(&asked.body).unwrap();
            ran.push(start.args.join(" "));
            return if start.is_stdin_open {
                *self.1.borrow_mut() = Some(spawn(&self.0, &start));
                running
            } else {
                finish(&self.0, start)
            };
        }
        let mut child = self.1.borrow_mut();
        let child = child.as_mut().unwrap();
        if asked.route.ends_with("/input") {
            let text = Input::deserialize(&asked.body).unwrap().text;
            child
                .stdin
                .as_mut()
                .unwrap()
                .write_all(text.as_bytes())
                .unwrap();
        }
        std::thread::sleep(Duration::from_millis(2));
        assert!(child.try_wait().unwrap().is_none(), "the REPL ended");
        running
    }

    /// What the fake uv was called with since the last look.
    fn installs(&self) -> Vec<String> {
        let log = self.0.join("bin/log");
        let text = std::fs::read_to_string(&log).unwrap_or_default();
        let _ = std::fs::remove_file(log);
        text.lines().map(str::to_owned).collect()
    }
}

#[derive(Deserialize)]
struct HostCall {
    service: String,
    #[serde(default)]
    payload: Value,
}

#[derive(Deserialize)]
struct Asked {
    route: String,
    #[serde(default)]
    body: Value,
}

#[derive(Deserialize)]
struct Input {
    text: String,
}

#[derive(Deserialize)]
struct Shell {
    command: String,
    #[serde(default)]
    args: Vec<String>,
    cwd: Option<String>,
    #[serde(default)]
    env: Option<BTreeMap<String, Option<String>>>,
    stdin: Option<String>,
    #[serde(default)]
    is_stdin_open: bool,
}

fn base64(bytes: &[u8]) -> String {
    const ABC: &[u8] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
    let mut out = String::new();
    for chunk in bytes.chunks(3) {
        let at = |i: usize| u32::from(*chunk.get(i).unwrap_or(&0));
        let n = at(0) << 16 | at(1) << 8 | at(2);
        for i in 0..4 {
            let letter = ABC[(n >> (18 - 6 * i) & 63) as usize];
            out.push(if i <= chunk.len() {
                char::from(letter)
            } else {
                '='
            });
        }
    }
    out
}

fn spawn(place: &Path, start: &Shell) -> Child {
    let path = std::env::var_os("PATH").unwrap();
    let is_without_uv = place.join("bin/without-uv").exists();
    let path = std::env::split_paths(&path)
        .filter(|folder| !(is_without_uv && folder.join("uv").exists()));
    let path = std::env::join_paths(std::iter::once(place.join("bin")).chain(path)).unwrap();
    let mut command = Command::new("bash");
    command
        .args(["-c", &format!(r#"{} "$@""#, start.command), "bash"])
        .args(&start.args)
        .current_dir(start.cwd.as_ref().map_or(place, Path::new))
        .env("PATH", path)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped());
    for (name, value) in start.env.iter().flatten() {
        match value {
            Some(value) => command.env(name, value),
            None => command.env_remove(name),
        };
    }
    command.spawn().unwrap()
}

/// Run a command to its end, and give its state.
fn finish(place: &Path, start: Shell) -> Value {
    let mut child = spawn(place, &start);
    let _ = child
        .stdin
        .take()
        .unwrap()
        .write_all(start.stdin.unwrap_or_default().as_bytes());
    let done = child.wait_with_output().unwrap();
    json!({
        "id": "sh", "status": "exited", "exit": done.status.code(),
        "stdout": String::from_utf8_lossy(&done.stdout),
        "stderr": String::from_utf8_lossy(&done.stderr),
    })
}

/// The answer of one call, or its error, and the commands that it started.
struct Call {
    answer: Value,
    ran: Vec<String>,
}

impl Call {
    fn text(&self) -> &str {
        self.answer["value"]["text"]
            .as_str()
            .unwrap_or_else(|| panic!("no text: {}", self.answer))
    }
}

async fn call(host: &mut Host, place: &Place, tool: &str, given: Value) -> Call {
    let id = host
        .call("one", &format!("py.{tool}"), given)
        .await
        .unwrap();
    let mut ran = Vec::new();
    loop {
        let frame = host.receive_control().await.unwrap();
        if frame.get("op").is_none() {
            assert_eq!(frame["id"], id);
            return Call { answer: frame, ran };
        }
        let asked = HostCall::deserialize(&frame).unwrap();
        let answer = match asked.service.as_str() {
            "session-root" => json!(place.0.join("work")),
            "temp-dir" => json!(place.0.join("temp")),
            "state-dir" => json!(place.0.join("state")),
            "hook-env" => json!({"VIS_SESSION_TMPDIR": place.0.join("temp")}),
            "caller" => json!({"session_id":"s","turn":1,"is_child":false}),
            "setting" => asked.payload["default"].clone(),
            "gateway-request" => {
                let asked = Asked::deserialize(&asked.payload).unwrap();
                let state = place.gateway(asked, &mut ran).to_string();
                json!({"status":200, "headers":{}, "content": base64(state.as_bytes())})
            }
            other => panic!("unexpected {other}"),
        };
        host.answer(&frame, answer).await.unwrap();
    }
}

/// One worker for all calls, as in a session.
async fn session(script: impl AsyncFnOnce(&mut Host)) {
    let extension = vis_lang_python::extension();
    let declaration = vis_lang_python::declaration();
    with_worker(extension, Duration::from_secs(60), async |mut host| {
        host.hello().await.unwrap();
        host.bind(declaration).await.unwrap();
        script(&mut host).await;
        host.stop().await.unwrap();
    })
    .await
    .unwrap();
}

/// Run `script` in a process whose active virtualenv is `system` in the place, with a fake
/// pytest and the packages in `has`. So a test never touches the Python of the person.
fn with_system(name: &str, has: &[&str], script: impl AsyncFnOnce(&Place)) {
    const CHILD: &str = "VIS_TEST_PLACE";
    if let Some(root) = std::env::var_os(CHILD) {
        // The parent removes the folders.
        let place = std::mem::ManuallyDrop::new(Place(root.into(), RefCell::default()));
        let runtime = tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()
            .unwrap();
        return runtime.block_on(script(&place));
    }
    let place = Place::new(name);
    let system = place.0.join("system");
    let run = |command: &mut Command| assert!(command.status().unwrap().success());
    run(Command::new("python3")
        .args(["-m", "venv", "--without-pip"])
        .arg(&system));
    run(Command::new(place.0.join("bin/pytest")).arg(&system));
    let lib = std::fs::read_dir(system.join("lib")).unwrap();
    let site = lib.last().unwrap().unwrap().path().join("site-packages");
    for package in has {
        let (name, version) = package.split_once('=').unwrap();
        let info = site.join(format!("{name}-{version}.dist-info"));
        std::fs::create_dir_all(&info).unwrap();
        let text = format!("Metadata-Version: 2.1\nName: {name}\nVersion: {version}\n");
        std::fs::write(info.join("METADATA"), text).unwrap();
    }
    let test = std::thread::current().name().unwrap().to_owned();
    let done = Command::new(std::env::current_exe().unwrap())
        .args([&test, "--exact", "--nocapture"])
        .env(CHILD, &place.0)
        .env("VIRTUAL_ENV", &system)
        .env("PYENV_ROOT", place.0.join("pyenv"))
        .env("MISE_DATA_DIR", place.0.join("mise"))
        .env("ASDF_DATA_DIR", place.0.join("asdf"))
        .output()
        .unwrap();
    assert!(
        done.status.success(),
        "{}{}",
        String::from_utf8_lossy(&done.stdout),
        String::from_utf8_lossy(&done.stderr)
    );
}

/// `3.14`: the version of the Python that makes the virtualenvs of the tests.
fn version() -> String {
    let done = Command::new("python3")
        .args(["-c", "import sys; print('%d.%d' % sys.version_info[:2])"])
        .output()
        .unwrap();
    String::from_utf8(done.stdout).unwrap().trim().to_owned()
}

/// A Python that says that it is `version`. It makes no virtualenv, so nothing is downloaded.
fn fake_python(path: &Path, version: &str) {
    let text = format!(
        "#!/bin/sh\ncase \"$*\" in *version_info*) echo {version}; echo \"$0\"; exit;; \"-m venv\"*) exit 1;; esac\nexec python3 \"$@\"\n"
    );
    program(path, &text);
}

const PROJECT: &str = "[project]\nname = \"app\"\nversion = \"1\"\n";

#[tokio::test]
async fn a_run_installs_once_and_a_ready_project_starts_only_pytest() {
    let place = Place::new("ready");
    place.write("pyproject.toml", PROJECT);
    place.write("uv.lock", "version = 1\n");
    session(async |host| {
        let first = call(host, &place, "run_tests", json!({})).await;
        assert!(
            first
                .text()
                .starts_with("Dependencies installed with uv in"),
            "{}",
            first.text()
        );
        assert_eq!(place.installs(), ["uv sync --quiet --inexact"]);

        let ready = call(host, &place, "run_tests", json!({})).await;
        assert!(ready.text().starts_with("1 passed"), "{}", ready.text());
        let line = ready.text().lines().next().unwrap();
        let named = format!(" · Python {} from .venv", version());
        assert!(line.ends_with(&named), "{line}");
        assert_eq!(ready.ran.len(), 1, "{:?}", ready.ran);
        assert!(place.installs().is_empty());

        place.write(
            "pyproject.toml",
            &format!("{PROJECT}dependencies = [\"x\"]\n"),
        );
        let changed = call(host, &place, "run_tests", json!({})).await;
        assert!(
            changed.text().contains("pyproject.toml changed"),
            "{}",
            changed.text()
        );
        assert_eq!(place.installs().len(), 1);

        std::fs::write(place.0.join("bin/broken"), "").unwrap();
        place.write("uv.lock", "version = 2\n");
        let stale = call(host, &place, "run_tests", json!({})).await;
        assert!(
            stale.text().starts_with("Dependencies NOT updated")
                && stale.text().contains("no network")
                && stale.text().contains("1 passed"),
            "{}",
            stale.text()
        );
    })
    .await;
}

#[tokio::test]
async fn a_ready_check_starts_only_the_checkers_and_says_when_types_were_not_checked() {
    let place = Place::new("check");
    place.write("pyproject.toml", PROJECT);
    place.write("uv.lock", "version = 1\n");
    place.write("a.py", "x = 1\n");
    session(async |host| {
        call(host, &place, "check", json!({})).await;
        let plain = call(host, &place, "check", json!({})).await;
        assert!(
            plain.text().starts_with("Types NOT checked: "),
            "{}",
            plain.text()
        );
        let result = &plain.answer["value"];
        assert!(
            result["chosen_by"]
                .as_str()
                .unwrap()
                .contains("types NOT checked"),
            "{result}"
        );
        assert_eq!(plain.ran.len(), 1, "{:?}", plain.ran);

        program(&place.0.join("work/.venv/bin/mypy"), "#!/bin/sh\nexit 0\n");
        let typed = call(host, &place, "check", json!({})).await;
        assert!(
            typed.text().starts_with(&format!(
                "Checked by ruff + mypy · Python {} from .venv\n",
                version()
            )),
            "{}",
            typed.text()
        );
        assert_eq!(typed.ran.len(), 2, "{:?}", typed.ran);

        let format = call(host, &place, "format", json!({"dry": true})).await;
        assert_eq!(format.ran.len(), 1, "{:?}", format.ran);
    })
    .await;
}

#[test]
fn a_system_python_with_the_packages_gets_no_environment() {
    with_system("system", &["my_lib=2.0", "other=1.0"], async |place| {
        place.write("requirements.txt", "-r base.txt\nMy-Lib>=1  # shared\n");
        place.write("base.txt", "other\n");
        place.write("a.py", "x = 1\n");
        session(async |host| {
            let first = call(host, place, "run_tests", json!({})).await;
            assert!(first.text().starts_with("1 passed"), "{}", first.text());
            let ready = call(host, place, "run_tests", json!({})).await;
            assert_eq!(ready.ran.len(), 1, "{:?}", ready.ran);
            assert!(ready.ran[0].contains("/system/bin/python -m pytest"));
            let line = ready.text().lines().next().unwrap();
            let named = format!(
                "Python {} from the active environment {}: it has all the requirements",
                version(),
                place.0.join("system").display()
            );
            assert!(line.ends_with(&named), "{line}");
            assert!(!place.0.join("work/.venv").exists());
            assert!(place.installs().is_empty());

            place.write("base.txt", "other\nabsent\n");
            let changed = call(host, place, "run_tests", json!({})).await;
            assert!(
                changed.text().starts_with("Dependencies installed with uv"),
                "{}",
                changed.text()
            );
            assert!(place.0.join("work/.venv").exists());
        })
        .await;
    });
}

#[test]
fn a_failed_install_uses_the_system_python_and_says_so() {
    with_system("offline", &[], async |place| {
        place.write("requirements.txt", "absent\n");
        place.write("a.py", "x = 1\n");
        std::fs::write(place.0.join("bin/broken"), "").unwrap();
        session(async |host| {
            // The first try leaves a virtualenv without the packages.
            for _ in 0..2 {
                let run = call(host, place, "run_tests", json!({})).await;
                let text = run.text();
                assert!(
                    text.starts_with("Dependencies NOT installed")
                        && text.contains("no network")
                        && !text.contains("old environment")
                        && text.contains("1 passed"),
                    "{text}"
                );
                let line = text.lines().find(|line| line.starts_with("1 passed"));
                let why = "uv could not install the dependencies, so packages can be missing";
                assert!(line.unwrap().ends_with(why), "{text}");
                assert!(
                    run.ran
                        .last()
                        .unwrap()
                        .contains("/system/bin/python -m pytest")
                );
                assert!(place.0.join("work/.venv/bin/python").exists());
            }
            let lint = call(host, place, "check", json!({})).await;
            assert!(
                lint.text().contains("no network") && lint.text().contains("0 errors, 0 warnings"),
                "{}",
                lint.text()
            );
        })
        .await;
        // A later worker with a network finishes the environment.
        std::fs::remove_file(place.0.join("bin/broken")).unwrap();
        std::thread::sleep(Duration::from_millis(10));
        place.write("requirements.txt", "absent>0\n");
        session(async |host| {
            let run = call(host, place, "run_tests", json!({})).await;
            assert!(
                run.text().starts_with("Dependencies installed with uv"),
                "{}",
                run.text()
            );
            assert!(
                run.ran
                    .last()
                    .unwrap()
                    .contains("/work/.venv/bin/python -m pytest")
            );
        })
        .await;
    });
}

#[tokio::test]
async fn the_first_eval_installs_and_a_live_repl_starts_nothing() {
    let place = Place::new("eval");
    place.write("pyproject.toml", PROJECT);
    place.write("uv.lock", "version = 1\n");
    session(async |host| {
        let first = call(
            host,
            &place,
            "repl_eval",
            json!({"code": "import pytest; 6 * 7"}),
        )
        .await;
        assert!(
            first.text().starts_with("Dependencies installed with uv")
                && first.text().contains("42"),
            "{}",
            first.text()
        );
        let named = format!(" · Python {} from .venv", version());
        assert!(first.text().ends_with(&named), "{}", first.text());
        let live = call(host, &place, "repl_eval", json!({"code": "6 * 7"})).await;
        assert!(!live.text().contains("from .venv"), "{}", live.text());
        assert!(live.text().starts_with("42"), "{}", live.text());
        assert!(live.ran.is_empty(), "{:?}", live.ran);
    })
    .await;
}

#[tokio::test]
async fn a_path_from_the_workspace_runs_in_its_project() {
    let place = Place::new("paths");
    place.write("lib/sdk/pyproject.toml", PROJECT);
    place.write("lib/sdk/uv.lock", "version = 1\n");
    place.write("lib/sdk/tests/test_a.py", "def test_a(): pass\n");
    session(async |host| {
        for given in [
            json!({"paths": "lib/sdk/tests"}),
            json!({"paths": "lib/sdk/tests", "cwd": "lib"}),
            json!({"paths": "lib/sdk/tests", "cwd": "lib/sdk"}),
            json!({"paths": "tests", "cwd": "lib/sdk"}),
            json!({"paths": "test_a.py::test_a", "cwd": "lib/sdk/tests"}),
        ] {
            let run = call(host, &place, "run_tests", given.clone()).await;
            assert!(run.text().contains("1 passed"), "{given}: {}", run.text());
            let command = run.ran.last().unwrap();
            let wanted = "work/lib/sdk/.venv/bin/python -m pytest tests";
            assert!(command.contains(wanted), "{given}: {command}");
        }
        let check = call(host, &place, "check", json!({"paths": "lib/sdk/tests"})).await;
        assert!(check.text().contains("0 errors"), "{}", check.text());
    })
    .await;
}

#[tokio::test]
async fn a_repl_starts_in_a_ready_environment_and_an_upgrade_takes_a_new_lock() {
    let place = Place::new("repl");
    place.write("pyproject.toml", PROJECT);
    place.write("uv.lock", "version = 1\n");
    session(async |host| {
        let first = call(host, &place, "repl_start", json!({"upgrade": true})).await;
        assert!(
            first.text().starts_with("Dependencies upgraded with uv")
                && first.text().contains("python · ready"),
            "{}",
            first.text()
        );
        assert_eq!(
            place.installs(),
            [
                "uv sync --quiet --inexact",
                "uv lock --upgrade",
                "uv sync --quiet --inexact"
            ]
        );
        let eval = json!({"code": "import sys, pytest; sys.prefix"});
        let eval = call(host, &place, "repl_eval", eval).await;
        assert!(eval.text().contains("work/.venv"), "{}", eval.text());
        let live = call(host, &place, "repl_start", json!({})).await;
        assert!(live.ran.is_empty(), "{:?}", live.ran);
        let named = format!("python · ready · Python {} from .venv", version());
        assert_eq!(live.text(), named);
    })
    .await;
}

#[test]
fn the_virtualenv_of_the_project_wins_over_a_system_python_with_all_requirements() {
    with_system("wins", &["other=1.0"], async |place| {
        place.write("requirements.txt", "other\n");
        place.write("a.py", "x = 1\n");
        let own = place.0.join("work/.venv");
        let made = Command::new("python3")
            .args(["-m", "venv", "--without-pip"])
            .arg(&own)
            .status();
        assert!(made.unwrap().success());
        session(async |host| {
            for _ in 0..2 {
                let run = call(host, place, "run_tests", json!({})).await;
                let named = format!("Python {} from .venv", version());
                assert!(run.text().contains(&named), "{}", run.text());
                let command = run.ran.last().unwrap();
                assert!(
                    command.contains("/work/.venv/bin/python -m pytest"),
                    "{command}"
                );
            }
        })
        .await;
    });
}

#[test]
fn a_python_that_does_not_fit_the_project_is_not_taken() {
    with_system("pins", &[], async |place| {
        std::fs::remove_file(place.0.join("bin/uv")).unwrap();
        std::fs::write(place.0.join("bin/without-uv"), "").unwrap();
        for (folder, version) in [
            ("pyenv/versions/3.8.1", "3.8.1"),
            ("pyenv/versions/my-env", "3.8.2"),
            ("mise/installs/python/3.7.5", "3.7.5"),
            ("asdf/installs/python/3.6.4", "3.6.4"),
        ] {
            fake_python(&place.0.join(folder).join("bin/python"), version);
        }
        let project = format!("{PROJECT}dependencies = [\"absent\"]\n");
        let limits = |text: &str| format!("{project}requires-python = \"{text}\"\n");
        for (name, pin, manifest, python) in [
            ("pinned", "3.8", project.clone(), "pyenv/versions/3.8.1"),
            ("named", "my-env", project.clone(), "pyenv/versions/my-env"),
            ("mise", "", limits("==3.7.*"), "mise/installs/python/3.7.5"),
            ("asdf", "", limits("<3.7"), "asdf/installs/python/3.6.4"),
        ] {
            place.write(&format!("{name}/pyproject.toml"), &manifest);
            place.write(&format!("{name}/a.py"), "x = 1\n");
            if !pin.is_empty() {
                place.write(&format!("{name}/.python-version"), pin);
            }
            session(async |host| {
                let run = call(host, place, "check", json!({"paths": name})).await;
                let made = format!("{python}/bin/python -m venv");
                assert!(
                    run.ran.iter().any(|command| command.contains(&made)),
                    "{name}: {:?} {}",
                    run.ran,
                    run.answer
                );
            })
            .await;
        }
        place.write("none/requirements.txt", "other\n");
        place.write("none/.python-version", "3.5\n");
        session(async |host| {
            let run = call(host, place, "run_tests", json!({"cwd": "none"})).await;
            let said = run.answer.to_string();
            assert!(
                said.contains("needs Python 3.5 (.python-version)"),
                "{said}"
            );
        })
        .await;
    });
}

#[tokio::test]
async fn a_virtualenv_with_an_old_python_stays_and_the_note_says_so() {
    let place = Place::new("old");
    place.write(
        "pyproject.toml",
        &format!("{PROJECT}requires-python = \">=3.10\"\n"),
    );
    place.write("uv.lock", "version = 1\n");
    let own = place.0.join("work/.venv");
    let made = Command::new("python3")
        .args(["-m", "venv", "--without-pip"])
        .arg(&own)
        .status();
    assert!(made.unwrap().success());
    let done = Command::new(place.0.join("bin/pytest")).arg(&own).status();
    assert!(done.unwrap().success());
    place.write(".venv/pyvenv.cfg", "home = /usr/bin\nversion = 3.9.6\n");
    session(async |host| {
        let run = call(host, &place, "run_tests", json!({})).await;
        let text = run.text();
        assert!(
            text.contains("has Python 3.9, and the project requires >=3.10")
                && text.contains("· Python 3.9 from .venv"),
            "{text}"
        );
        assert!(place.installs().is_empty());
        assert!(own.join("bin/python").exists());
    })
    .await;
}

#[tokio::test]
async fn a_member_names_the_environment_of_its_workspace() {
    let place = Place::new("member");
    place.write(
        "pyproject.toml",
        "[tool.uv.workspace]\nmembers = [\"app\"]\n",
    );
    place.write("app/pyproject.toml", PROJECT);
    session(async |host| {
        let run = call(host, &place, "run_tests", json!({"cwd": "app"})).await;
        let named = format!(
            "from the uv workspace {}",
            place.0.join("work/.venv").display()
        );
        assert!(run.text().contains(&named), "{}", run.text());
    })
    .await;
}

/// Run it with `cargo test -p vis-lang-python --test prepare real -- --ignored --nocapture`.
#[tokio::test]
#[ignore = "needs the network, uv, Poetry and Pipenv"]
async fn real_managers_install_and_see_a_change() {
    let package =
        "[build-system]\nrequires = [\"hatchling\"]\nbuild-backend = \"hatchling.build\"\n";
    let project = |more: &str| {
        format!(
            "[project]\nname = \"my-app\"\nversion = \"1\"\nrequires-python = \">=3.10\"\ndependencies = [\"iniconfig\"{more}]\n"
        )
    };
    let poetry = "[tool.poetry]\npackages = [{include = \"my_app\", from = \"src\"}]\n";
    let poetry_build = "[build-system]\nrequires = [\"poetry-core\"]\nbuild-backend = \"poetry.core.masonry.api\"\n";
    let row = |name: &'static str, file: &'static str, make: Box<dyn Fn(&str) -> String>, is_uv| {
        (name, file, make, is_uv)
    };
    let rows = [
        // A worker remembers where uv is, so the one without uv is first.
        row(
            "pip",
            "pyproject.toml",
            Box::new(move |more| format!("{}{package}", project(more))),
            false,
        ),
        row(
            "uv",
            "pyproject.toml",
            Box::new(move |more| format!("{}[tool.uv]\n{package}", project(more))),
            true,
        ),
        row(
            "declared",
            "pyproject.toml",
            Box::new(move |more| format!("{}{package}", project(more))),
            true,
        ),
        row(
            "requirements",
            "requirements.txt",
            Box::new(|more| format!("iniconfig\n{}\n", more.replace([',', '"'], ""))),
            true,
        ),
        row(
            "poetry",
            "pyproject.toml",
            Box::new(move |more| format!("{}{poetry}{poetry_build}", project(more))),
            true,
        ),
        row(
            "pipenv",
            "Pipfile",
            Box::new(|more| {
                format!(
                    "[[source]]\nurl = \"https://pypi.org/simple\"\nverify_ssl = true\nname = \"pypi\"\n[packages]\niniconfig = \"*\"\n{}\n",
                    if more.is_empty() { "" } else { "six = \"*\"" }
                )
            }),
            true,
        ),
    ];
    for (name, file, make, is_uv) in rows {
        let place = Place::new(&format!("real-{name}"));
        std::fs::remove_file(place.0.join("bin/uv")).unwrap();
        if !is_uv {
            std::fs::write(place.0.join("bin/without-uv"), "").unwrap();
        }
        let module = if name == "requirements" || name == "pipenv" {
            "sys"
        } else {
            "my_app"
        };
        place.write(file, &make(""));
        place.write("src/my_app/__init__.py", "");
        place.write(
            "tests/test_a.py",
            &format!("import iniconfig, {module}\ndef test_a(): pass\n"),
        );
        session(async |host| {
            for (step, more) in [("fresh", ""), ("ready", ""), ("changed", ", \"six\"")] {
                if step == "changed" {
                    place.write(file, &make(more));
                    place.write(
                        "tests/test_a.py",
                        &format!("import six, {module}\ndef test_a(): pass\n"),
                    );
                }
                let began = std::time::Instant::now();
                let run = call(host, &place, "run_tests", json!({})).await;
                println!(
                    "{name} {step} {:?} {} processes\n{}\n",
                    began.elapsed(),
                    run.ran.len(),
                    run.text()
                );
                assert!(run.text().contains("1 passed"), "{}", run.text());
                assert_eq!(run.ran.len() == 1, step == "ready", "{:?}", run.ran);
            }
        })
        .await;
        let has_lock = place.0.join("work/uv.lock").exists();
        assert_eq!(has_lock, name == "uv", "{name}");
    }
}
