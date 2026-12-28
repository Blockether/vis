//! The tools against a real shell and fake package managers: what a call installs, runs and
//! says. The ignored tests use the real managers and the network.
#![cfg(unix)]

use std::{
    collections::BTreeMap,
    io::Write as _,
    os::unix::fs::PermissionsExt as _,
    path::{Path, PathBuf},
    process::{Command, Stdio},
    time::Duration,
};

use serde::Deserialize;
use serde_json::{Value, json};
use vis_extension_test::{Host, with_worker};

/// Logs its call and installs a Vitest that passes one test.
const NPM: &str = r##"#!/bin/sh
here=$(dirname "$0")
echo "$(basename "$0") $*" >> "$here/log"
[ -e "$here/broken" ] && { echo "no network" >&2; exit 2; }
mkdir -p node_modules/.bin
[ -e package-lock.json ] && touch package-lock.json
cat > node_modules/.bin/vitest <<'SH'
#!/bin/sh
for arg in "$@"; do case "$arg" in --outputFile.json=*) out=${arg#*=};; esac; done
echo '{"numTotalTests":1,"numPassedTests":1,"testResults":[]}' > "$out"
SH
chmod +x node_modules/.bin/vitest
"##;

struct Place(PathBuf);

impl Drop for Place {
    fn drop(&mut self) {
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
            std::env::temp_dir().join(format!("vis-js-prepare-{name}-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&path);
        for folder in ["work/.git", "temp", "state", "bin"] {
            std::fs::create_dir_all(path.join(folder)).unwrap();
        }
        Self(path.canonicalize().unwrap())
    }

    fn with_npm(name: &str) -> Self {
        let place = Self::new(name);
        program(&place.0.join("bin/npm"), NPM);
        place
    }

    fn write(&self, name: &str, text: &str) {
        let path = self.0.join("work").join(name);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, text).unwrap();
    }

    fn read(&self, name: &str) -> String {
        std::fs::read_to_string(self.0.join("work").join(name)).unwrap_or_default()
    }

    /// What the fake manager was called with since the last look.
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
struct Start {
    route: String,
    body: Option<Shell>,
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

/// Run a shell start as the host does, and give its state.
fn shell(place: &Path, start: Shell) -> Value {
    let path = format!(
        "{}:{}",
        place.join("bin").display(),
        std::env::var("PATH").unwrap()
    );
    let mut command = Command::new("bash");
    command
        .args(["-c", &format!(r#"{} "$@""#, start.command), "bash"])
        .args(start.args)
        .env("NVM_DIR", place.join("no-nvm"))
        .current_dir(start.cwd.unwrap_or_else(|| place.display().to_string()))
        .env("PATH", path)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped());
    for (name, value) in start.env.unwrap_or_default() {
        match value {
            Some(value) => command.env(name, value),
            None => command.env_remove(name),
        };
    }
    let mut child = command.spawn().unwrap();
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

async fn call(host: &mut Host, place: &Path, tool: &str, given: Value) -> Call {
    let id = host
        .call("one", &format!("js.{tool}"), given)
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
            "session-root" => json!(place.join("work")),
            "temp-dir" => json!(place.join("temp")),
            "state-dir" => json!(place.join("state")),
            "hook-env" => json!({}),
            "caller" => json!({"session_id":"s","turn":1,"is_child":false}),
            "setting" => json!(!place.join("off").exists()),
            "gateway-request" => {
                let start = Start::deserialize(&asked.payload).unwrap();
                assert!(start.route.ends_with("/shell"), "{}", start.route);
                let start = start.body.unwrap();
                ran.push(start.args.join(" "));
                let state = shell(place, start).to_string();
                json!({"status":200, "headers":{}, "content": base64(state.as_bytes())})
            }
            other => panic!("unexpected {other}"),
        };
        host.answer(&frame, answer).await.unwrap();
    }
}

/// One worker for all calls, as in a session.
async fn session(script: impl AsyncFnOnce(&mut Host)) {
    let extension = vis_lang_javascript::extension();
    let declaration = vis_lang_javascript::declaration();
    with_worker(extension, Duration::from_secs(600), async |mut host| {
        host.hello().await.unwrap();
        host.bind(declaration).await.unwrap();
        script(&mut host).await;
        host.stop().await.unwrap();
    })
    .await
    .unwrap();
}

const VITEST: &str = r#"{"devDependencies":{"vitest":"1"}}"#;
const INSTALLED: &str = "Dependencies installed with npm in";

/// The commands without the version check of Node, which a gateway does once.
fn tools(call: &Call) -> Vec<&String> {
    let is_tool = |line: &&String| !line.ends_with("--version");
    call.ran.iter().filter(is_tool).collect()
}

#[tokio::test]
async fn a_run_installs_once_and_a_ready_project_starts_only_the_runner() {
    let place = Place::with_npm("ready");
    place.write("package.json", VITEST);
    place.write("package-lock.json", "{}");
    session(async |host| {
        let first = call(host, &place.0, "run_tests", json!({})).await;
        assert!(first.text().starts_with(INSTALLED), "{}", first.text());
        // npm wrote the same lock file again.
        assert!(!first.text().contains("It changed"), "{}", first.text());
        assert_eq!(place.installs(), ["npm install --no-audit --no-fund"]);
        // The second call reads the stamp, and the third only compares times.
        for _ in 0..2 {
            let ready = call(host, &place.0, "run_tests", json!({})).await;
            assert!(ready.text().starts_with("1 passed"), "{}", ready.text());
            assert_eq!(ready.ran.len(), 1, "{:?}", ready.ran);
        }
        assert!(place.installs().is_empty());

        place.write("package.json", &VITEST.replace("\"1\"", "\"22\""));
        let changed = call(host, &place.0, "run_tests", json!({})).await;
        assert!(
            changed.text().contains("package.json changed"),
            "{}",
            changed.text()
        );
        assert_eq!(place.installs().len(), 1);

        std::fs::remove_dir_all(place.0.join("work/node_modules")).unwrap();
        let gone = call(host, &place.0, "run_tests", json!({})).await;
        assert!(gone.text().starts_with(INSTALLED), "{}", gone.text());
    })
    .await;
}

#[tokio::test]
async fn a_failed_install_is_told_and_stops_only_what_needs_it() {
    let place = Place::with_npm("broken");
    place.write("package.json", VITEST);
    std::fs::write(place.0.join("bin/broken"), "").unwrap();
    session(async |host| {
        let tests = call(host, &place.0, "run_tests", json!({})).await;
        assert!(
            tests.answer.to_string().contains("no network"),
            "{}",
            tests.answer
        );
        let check = call(host, &place.0, "check", json!({})).await;
        assert!(
            check.text().contains("no network") && check.text().contains("Nothing was checked"),
            "{}",
            check.text()
        );
        // The same files do not start the same failure again.
        assert_eq!(place.installs().len(), 1);
    })
    .await;
}

#[tokio::test]
async fn the_setting_turns_installs_off_and_the_answer_says_so() {
    let place = Place::with_npm("off");
    place.write("package.json", VITEST);
    std::fs::write(place.0.join("off"), "").unwrap();
    session(async |host| {
        let tests = call(host, &place.0, "run_tests", json!({})).await;
        let said = tests.answer.to_string();
        assert!(
            said.contains("sync_javascript_dependencies is off") && said.contains("not installed"),
            "{said}"
        );
        assert!(place.installs().is_empty());
    })
    .await;
}

#[tokio::test]
async fn a_project_without_dependencies_installs_nothing() {
    let place = Place::with_npm("none");
    place.write("package.json", r#"{"scripts":{"lint":"true"}}"#);
    session(async |host| {
        let check = call(host, &place.0, "check", json!({})).await;
        assert!(!check.text().contains("Dependencies"), "{}", check.text());
        assert!(!place.0.join("work/node_modules").exists());
    })
    .await;
}

#[tokio::test]
async fn a_member_of_a_workspace_installs_at_the_root() {
    let place = Place::with_npm("member");
    place.write("package.json", r#"{"workspaces":["packages/*"]}"#);
    place.write("packages/a/package.json", VITEST);
    session(async |host| {
        let first = call(host, &place.0, "run_tests", json!({"cwd":"packages/a"})).await;
        assert!(first.text().contains("1 passed"), "{}", first.text());
        assert!(place.0.join("work/node_modules/.bin/vitest").exists());
        // A new package of the workspace has dependencies of its own.
        call(host, &place.0, "run_tests", json!({"cwd":"packages/a"})).await;
        place.installs();
        place.write("packages/b/package.json", VITEST);
        let grown = call(host, &place.0, "run_tests", json!({"cwd":"packages/a"})).await;
        assert!(
            grown.text().contains("packages/b/package.json changed"),
            "{}",
            grown.text()
        );
    })
    .await;
}

#[tokio::test]
async fn coverage_names_the_lines_that_never_ran() {
    let place = Place::new("coverage");
    place.write("package.json", r#"{"type": "module"}"#);
    place.write(
        "lib.js",
        "export function sign(n) {\n  return n > 0;\n}\nexport function unused() {\n  return 1;\n}\n",
    );
    place.write(
        "lib.test.js",
        "import test from 'node:test';\nimport { sign } from './lib.js';\ntest('a', () => { sign(1); });\n",
    );
    session(async |host| {
        let given = json!({"coverage": true, "runtime": "node"});
        let measured = call(host, &place.0, "run_tests", given).await;
        let coverage = &measured.answer["value"]["coverage"];
        assert_eq!(coverage["files"].as_array().unwrap().len(), 1, "{coverage}");
        assert_eq!(
            (&coverage["covered"], &coverage["total"]),
            (&json!(4), &json!(6))
        );
        let text = measured.text();
        assert!(text.contains("Coverage: 66.7% of lines (4/6)"), "{text}");
        assert!(text.contains("lib.js never ran: 5-6"), "{text}");
        let plain = call(host, &place.0, "run_tests", json!({"runtime": "node"})).await;
        assert!(
            plain.answer["value"]
                .get("coverage")
                .is_none_or(Value::is_null)
        );
        assert!(!plain.text().contains("overage"));
    })
    .await;
}

#[tokio::test]
async fn vitest_without_its_coverage_package_still_runs_the_tests() {
    let place = Place::with_npm("no-coverage");
    place.write("package.json", VITEST);
    session(async |host| {
        let done = call(host, &place.0, "run_tests", json!({"coverage": true})).await;
        let text = done.text();
        assert!(text.contains("1 passed"), "{text}");
        assert!(
            text.contains("No coverage: Vitest needs the package @vitest/coverage-v8"),
            "{text}"
        );
        assert!(!done.ran.iter().any(|argv| argv.contains("--coverage")));
    })
    .await;
}

#[tokio::test]
async fn findings_in_files_that_git_ignores_are_not_findings_of_the_project() {
    let place = Place::new("ignored");
    let work = place.0.join("work");
    let made = Command::new("git")
        .args(["init", "-q"])
        .current_dir(&work)
        .status();
    assert!(made.unwrap().success());
    place.write(".gitignore", "out/\n");
    place.write("package.json", "{}");
    place.write("eslint.config.js", "");
    let row = |file: &str| {
        let file = work.join(file);
        json!({"filePath": file, "messages":[{"ruleId":"no-undef","severity":2,"line":1,"column":1,"message":"m"}]})
    };
    let report = json!([row("out/pk.iife.js"), row("src/a.js")]);
    program(
        &work.join("node_modules/.bin/eslint"),
        &format!("#!/bin/sh\ncat <<'E'\n{report}\nE\nexit 1\n"),
    );
    session(async |host| {
        let check = call(host, &place.0, "check", json!({})).await;
        let found = check.answer["value"]["diagnostics"].as_array().unwrap();
        assert_eq!(found.len(), 1, "{found:?}");
        assert_eq!(found[0]["path"], "src/a.js");
        // The lint script of the project names the files: then its answer stays whole.
        place.write("package.json", r#"{"scripts":{"lint":"eslint out src"}}"#);
        let check = call(host, &place.0, "check", json!({})).await;
        assert_eq!(check.answer["value"]["errors"], 2);
    })
    .await;
}

#[tokio::test]
async fn a_ready_check_starts_each_checker_once_and_no_package_manager() {
    let place = Place::with_npm("check");
    place.write(
        "package.json",
        r#"{"scripts":{"typecheck":"mine --check && tsc --noEmit","lint":"oxlint && mine lint"}}"#,
    );
    place.write("tsconfig.json", "{}");
    let bin = |name: &str| place.0.join("work/node_modules/.bin").join(name);
    program(&bin("mine"), "#!/bin/sh\n");
    program(&bin("tsc"), "#!/bin/sh\necho 'Files: 1'\n");
    program(
        &bin("oxlint"),
        "#!/bin/sh\necho '{\"diagnostics\":[],\"number_of_files\":1}'\n",
    );
    session(async |host| {
        let check = call(host, &place.0, "check", json!({})).await;
        assert_eq!(check.answer["value"]["is_clean"], true, "{}", check.answer);
        assert_eq!(tools(&check).len(), 4, "{:?}", check.ran);
        assert!(check.ran.len() <= 5, "{:?}", check.ran);
        assert!(place.installs().is_empty());
    })
    .await;
}

const NVM: &str = r#"nvm() {
    echo "nvm $*" >> "$NVM_DIR/log"
    [ "$2" = 23.99.0 ] && { echo "no such release" >&2; return 3; }
    mkdir -p "$NVM_DIR/versions/node/v$2/bin"
    printf '#!/bin/sh\nPATH=/usr/bin:/bin:%s exec node "$@"\n' "$REAL_NODE" > "$NVM_DIR/versions/node/v$2/bin/node"
    chmod +x "$NVM_DIR/versions/node/v$2/bin/node"
}
"#;

/// The worker reads `NVM_DIR` of its process, so the test of nvm runs in a process of its own.
#[test]
fn a_pinned_node_that_is_absent_is_installed_with_nvm() {
    let place = Place::new("nvm-home");
    std::fs::write(place.0.join("nvm.sh"), NVM).unwrap();
    program(&place.0.join("bin/npm"), NPM);
    let path = format!(
        "{}/bin:{}",
        place.0.display(),
        std::env::var("PATH").unwrap()
    );
    let node = Command::new("node")
        .args(["-p", "require('path').dirname(process.execPath)"])
        .output();
    let node = String::from_utf8(node.unwrap().stdout).unwrap();
    let done = Command::new(std::env::current_exe().unwrap())
        .args([
            "--ignored",
            "--exact",
            "nvm_in_its_own_process",
            "--nocapture",
        ])
        .env("NVM_DIR", &place.0)
        .env("HOME", &place.0)
        .env("PATH", path)
        .env("REAL_NODE", node.trim())
        .output()
        .unwrap();
    let said = String::from_utf8_lossy(&done.stdout) + String::from_utf8_lossy(&done.stderr);
    assert!(done.status.success(), "{said}");
    let log = std::fs::read_to_string(place.0.join("log")).unwrap();
    assert_eq!(
        log.lines().collect::<Vec<_>>(),
        ["nvm install 25.99.0", "nvm install 23.99.0"]
    );
}

/// `VIS_NODE` names a real release for a copy of the real nvm.
#[tokio::test]
#[ignore = "the test above starts it with an NVM_DIR of its own"]
async fn nvm_in_its_own_process() {
    let home = PathBuf::from(std::env::var("NVM_DIR").unwrap());
    assert!(!home.ends_with(".nvm"), "never the nvm of the person");
    let real = std::env::var("VIS_NODE").ok();
    let release = real.clone().unwrap_or_else(|| "25.99.0".into());
    let place = Place::new("nvm");
    place.write("package.json", VITEST);
    place.write(".nvmrc", &release);
    session(async |host| {
        let first = call(host, &place.0, "run_tests", json!({})).await;
        println!("{}", first.text());
        assert!(
            first
                .text()
                .starts_with(&format!("Node {release} installed with nvm in"))
        );
        assert!(first.text().contains(INSTALLED));
        if real.is_some() {
            return;
        }
        assert!(first.text().contains("1 passed"));
        let ready = call(host, &place.0, "run_tests", json!({})).await;
        assert!(ready.text().starts_with("1 passed"), "{}", ready.text());
        assert_eq!(ready.ran.len(), 1, "{:?}", ready.ran);
        // Native packages of another major number are built again.
        place.write("node_modules/.vis-node", "18");
        let built = call(host, &place.0, "run_tests", json!({})).await;
        assert!(
            built
                .text()
                .contains("Built again for Node 25: it was Node 18."),
            "{}",
            built.text()
        );
        let log = std::fs::read_to_string(home.join("bin/log")).unwrap();
        assert_eq!(log.lines().last(), Some("npm rebuild"));
        // nvm does not know this one, and it is not asked again at once.
        place.write(".nvmrc", "23.99.0");
        for _ in 0..2 {
            let refused = call(host, &place.0, "run_tests", json!({}))
                .await
                .answer
                .to_string();
            assert!(refused.contains("nvm install 23.99.0"), "{refused}");
            assert!(refused.contains("no such release"), "{refused}");
        }
    })
    .await;
}

/// `VIS_PROJECTS=/a:/b` names copies of real projects. The test changes them.
#[tokio::test]
#[ignore = "it needs real projects and the network"]
async fn real_projects() {
    for project in std::env::var("VIS_PROJECTS").unwrap().split(':') {
        let place = Place::new("projects");
        std::fs::remove_dir_all(place.0.join("work")).unwrap();
        std::os::unix::fs::symlink(project, place.0.join("work")).unwrap();
        let manifest = std::fs::read_to_string(Path::new(project).join("package.json")).unwrap();
        let _ = std::fs::remove_dir_all(Path::new(project).join("node_modules"));
        session(async |host| {
            for step in ["fresh", "ready", "known", "changed", "after"] {
                if step == "changed" {
                    let more = manifest.replacen(
                        "\"devDependencies\": {",
                        "\"devDependencies\": {\n    \"ms\": \"2.1.3\",",
                        1,
                    );
                    place.write("package.json", &more);
                }
                let started = std::time::Instant::now();
                let tests = std::env::var("VIS_TESTS").ok();
                let (tool, given) = tests.map_or_else(
                    || ("check", json!({"timeout": 400})),
                    |paths| ("run_tests", json!({"timeout": 100, "paths": paths})),
                );
                let done = call(host, &place.0, tool, given).await;
                let text: String = done.text().chars().take(900).collect();
                println!(
                    "== {project} {step} {:?}\n{text}\nRAN {:#?}\n",
                    started.elapsed(),
                    done.ran
                );
            }
        })
        .await;
        place.write("package.json", &manifest);
    }
}

/// Install with the real manager, use what it installed, then ask for one package more.
async fn real(name: &str, files: &[(&str, &str)], fields: &str) {
    let place = Place::new(&format!("real-{name}"));
    let manifest = |more: &str| {
        format!(
            r#"{{"name":"a","version":"1.0.0"{fields},"devDependencies":{{"prettier":"3.6.2"{more}}}}}"#
        )
    };
    place.write("package.json", &manifest(""));
    for (file, text) in files {
        place.write(file, text);
    }
    place.write("a.js", "a  =  1");
    session(async |host| {
        let format = json!({"paths": "a.js", "dry": true});
        for round in 0..2 {
            let more = if round == 0 { "" } else { r#","ms":"2.1.3""# };
            place.write("package.json", &manifest(more));
            let first = call(host, &place.0, "format", format.clone()).await;
            println!("{name}: {}\n{:?}", first.text(), first.ran);
            assert!(
                first.text().contains("Dependencies installed"),
                "{}",
                first.text()
            );
            let ready = call(host, &place.0, "format", format.clone()).await;
            assert_eq!(tools(&ready).len(), 1, "{:?}", ready.ran);
            let ready = call(host, &place.0, "format", format.clone()).await;
            assert_eq!(ready.ran.len(), 1, "{:?}", ready.ran);
            assert!(
                ready.answer.to_string().contains("a.js"),
                "{}",
                ready.answer
            );
        }
        // An install of the person, which Vis never saw, is current.
        std::fs::remove_file(place.0.join("work/node_modules/.vis-prepared.json")).unwrap();
        let own = call(host, &place.0, "format", format.clone()).await;
        assert_eq!(tools(&own).len(), 1, "{name}: {:?}", own.ran);
        let lock = files
            .iter()
            .map(|(file, _)| *file)
            .find(|file| file.contains("lock"));
        if let Some(lock) = lock {
            assert!(place.read(lock).contains("2.1.3"), "{lock}");
        }
        // A test loads a package in the way that the project installs it.
        place.write(
            "a.test.js",
            "require('node:test')('ms', () => require('ms')('1s'))",
        );
        let tests = call(host, &place.0, "run_tests", json!({"runtime":"node"})).await;
        assert!(
            tests.text().contains("1 passed"),
            "{name}: {}",
            tests.text()
        );
    })
    .await;
}

macro_rules! real {
    ($($test:ident: $files:expr, $fields:expr;)*) => {$(
        #[tokio::test]
        #[ignore = "it needs the network and the package manager"]
        async fn $test() {
            real(stringify!($test), &$files, $fields).await;
        }
    )*};
}

const NODE_MODULES: (&str, &str) = (".yarnrc.yml", "nodeLinker: node-modules\n");
real! {
    npm: [("package-lock.json", r#"{"name":"a","version":"1.0.0","lockfileVersion":3,"packages":{}}"#)], "";
    npm_without_a_lock_file: [], "";
    pnpm: [("pnpm-lock.yaml", "lockfileVersion: '9.0'\n")], "";
    pnpm_pinned: [("pnpm-lock.yaml", "lockfileVersion: '9.0'\n")], r#","packageManager":"pnpm@10.20.0""#;
    yarn_1: [("yarn.lock", "")], "";
    yarn_4: [NODE_MODULES, ("yarn.lock", "")], r#","packageManager":"yarn@4.9.1""#;
    yarn_4_plug_n_play: [("yarn.lock", "")], r#","packageManager":"yarn@4.9.1""#;
    bun: [("bun.lock", "{\"lockfileVersion\":1,\"workspaces\":{\"\":{\"name\":\"a\"}},\"packages\":{}}")], "";
}
