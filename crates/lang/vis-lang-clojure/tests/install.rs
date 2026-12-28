//! The tools against a host that starts real processes. Small scripts stand in for
//! `clojure` and `java` and log each start, so a test counts the processes of a call.
#![cfg(unix)]

use std::{
    collections::BTreeMap,
    fs::{self, File},
    io::Write as _,
    path::{Path, PathBuf},
    process::{Child, Command, Stdio},
    time::Duration,
};

use serde_json::{Value, json};
use vis_extension_test::{Host, with_worker};

const CLOJURE: &str = r#"#!/bin/sh
case "$*" in
  # The library of the tools resolves its own classpath once.
  *-Spath*) echo "$0"; exit ;;
esac
echo "clojure $*" >> "$LOG"
case "$*" in
  *"-P -M"*)
    if [ -f broken ]; then echo "Could not find artifact no.such:lib" >&2; exit 1; fi
    mkdir -p .cpcache ;;
esac
"#;

const JAVA: &str = r#"#!/bin/sh
echo "java" >> "$LOG"
while read -r line; do
  echo "ask $line" >> "$LOG"
  id=${line#*\"id\":\"}
  id=${id%%\"*}
  case "$line" in
    *'"verb":"lint"'*) said='{"files":1,"findings":[]}' ;;
    *'"aliases":["down"]'*) said='{"error":"No runner.","note":"aliases did NOT apply."}' ;;
    *'"aliases":'*) said='{"total":1,"is_pass":true,"note":"aliases did NOT apply."}' ;;
    *'"verb":"test"'*) said='{"total":1,"is_pass":true}' ;;
    *'"op":"start"'*)
      word=started
      [ -f "$LOG.up" ] && word=already-running
      touch "$LOG.up"
      said="{\"result\":\"$word\",\"status\":\"up\",\"pid\":7,\"port\":1}" ;;
    *'"op":"stop"'*) rm -f "$LOG.up"; said='{"result":"stopped","status":"down"}' ;;
    *'"op":"status"'*) said='{"result":"status","status":"up","pid":7,"port":1}' ;;
    *) said='{}' ;;
  esac
  printf '{"id":"%s","ok":true,"result":%s}\n' "$id" "$said"
done
"#;

/// A project with a test runner, and the same after a change.
const DEPS: &str = r#"{:aliases {:test {:main-opts ["-m" "any.main"]}}}"#;
const CHANGED: &str = r#"{:deps {} :aliases {:test {:main-opts ["-m" "any.main"]}}}"#;

/// The two programs, the project and the state of one session.
struct Place {
    base: PathBuf,
    is_on: bool,
    /// Run the programs of this machine, not the scripts.
    is_real: bool,
    shells: Vec<Child>,
}

impl Place {
    fn new(name: &str) -> Self {
        let base = std::env::temp_dir().join(format!("vis-clj-host-{name}-{}", std::process::id()));
        let _ = fs::remove_dir_all(&base);
        for dir in ["project", "bin", "state", "scratch"] {
            fs::create_dir_all(base.join(dir)).unwrap();
        }
        let base = base.canonicalize().unwrap();
        for (name, text) in [("clojure", CLOJURE), ("java", JAVA)] {
            use std::os::unix::fs::PermissionsExt as _;
            let path = base.join("bin").join(name);
            fs::write(&path, text).unwrap();
            fs::set_permissions(path, fs::Permissions::from_mode(0o755)).unwrap();
        }
        Self {
            base,
            is_on: true,
            is_real: false,
            shells: Vec::new(),
        }
    }

    fn write(&self, name: &str, text: &str) {
        let path = self.base.join("project").join(name);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, text).unwrap();
    }

    /// The programs that started since the last look, without the requests to the JVM.
    fn started(&self) -> Vec<String> {
        let log = fs::read_to_string(self.base.join("log")).unwrap_or_default();
        let _ = fs::remove_file(self.base.join("log"));
        let lines = log.lines().filter(|line| !line.starts_with("ask "));
        lines.map(str::to_owned).collect()
    }

    fn file(&self, shell: usize, stream: &str) -> PathBuf {
        self.base.join(format!("{stream}-{shell}"))
    }

    fn start(&mut self, body: &Value) -> Value {
        let shell = self.shells.len();
        let java = self.base.join("bin/java").to_string_lossy().into_owned();
        let own = |word: &str| {
            let is_java = word == "java" || word.ends_with("/bin/java");
            if is_java && !self.is_real {
                java.clone()
            } else {
                word.to_owned()
            }
        };
        let words = body["args"].as_array().unwrap().iter();
        let words = words.map(|word| own(word.as_str().unwrap()));
        let script = format!(r#"{} "$@""#, body["command"].as_str().unwrap());
        let mut command = Command::new("bash");
        command.args(["-c", &script, "bash"]).args(words);
        let cwd = body["cwd"].as_str().map_or(&*self.base, Path::new);
        command.current_dir(cwd).stdin(Stdio::piped());
        command.stdout(File::create(self.file(shell, "stdout")).unwrap());
        command.stderr(File::create(self.file(shell, "stderr")).unwrap());
        if !self.is_real {
            let bin = self.base.join("bin");
            command.env("PATH", format!("{}:/usr/bin:/bin", bin.display()));
        }
        command.env("LOG", self.base.join("log"));
        for (name, value) in body["env"].as_object().into_iter().flatten() {
            match value.as_str() {
                Some(value) => command.env(name, own(value)),
                None => command.env_remove(name),
            };
        }
        let mut child = command.spawn().unwrap();
        if body["is_stdin_open"] != true {
            child.stdin = None;
        }
        self.shells.push(child);
        let mut state = self.state(shell, 0);
        state["id"] = json!(format!("sh-{shell}"));
        state
    }

    fn state(&mut self, shell: usize, wait_ms: u64) -> Value {
        let child = &mut self.shells[shell];
        for _ in 0..wait_ms / 5 {
            if child.try_wait().unwrap().is_some() {
                break;
            }
            std::thread::sleep(Duration::from_millis(5));
            // An answer ends the wait early. The caller reads the text after each one.
            if child.stdin.is_some() {
                break;
            }
        }
        match child.try_wait().unwrap() {
            Some(done) => json!({"status": "exited", "exit": done.code()}),
            None => json!({"status": "running"}),
        }
    }

    /// The shell routes of the gateway.
    fn request(&mut self, payload: &Value) -> Value {
        let route = payload["route"].as_str().unwrap();
        let query: BTreeMap<_, _> = payload["query"]
            .as_str()
            .unwrap_or_default()
            .split('&')
            .filter_map(|pair| pair.split_once('='))
            .collect();
        let Some((_, rest)) = route.split_once("/shell/sh-") else {
            return self.start(&payload["body"]);
        };
        let (shell, action) = rest.split_once('/').unwrap_or((rest, ""));
        let shell: usize = shell.parse().unwrap();
        match action {
            "input" => {
                let text = payload["body"]["text"].as_str().unwrap();
                let stdin = self.shells[shell].stdin.as_mut().unwrap();
                stdin.write_all(text.as_bytes()).unwrap();
                json!({})
            }
            "output" => {
                let text = fs::read_to_string(self.file(shell, query["stream"])).unwrap();
                let offset: usize = query["offset"].parse().unwrap();
                json!({"text": &text[offset..], "next": text.len(), "size": text.len()})
            }
            _ => self.state(shell, query["wait_ms"].parse().unwrap()),
        }
    }

    fn service(&mut self, call: &Value) -> Value {
        let payload = &call["payload"];
        let at = |name: &str| json!(self.base.join(name));
        match call["service"].as_str().unwrap() {
            "project-root" | "session-root" => at("project"),
            "state-dir" => at("state"),
            "temp-dir" => at("scratch"),
            "hook-env" => json!({"VIS_SESSION_TMPDIR": at("scratch")}),
            "caller" => json!({"session_id": "s-1", "turn": 1, "is_child": false}),
            "setting" => {
                let asked = payload.to_string();
                assert!(asked.contains("sync_clojure_dependencies"), "{asked}");
                json!(self.is_on)
            }
            "gateway-request" => {
                let content = self.request(payload).to_string();
                json!({"status": 200, "headers": {}, "content": base64(content.as_bytes())})
            }
            other => panic!("no service {other}: {call}"),
        }
    }

    /// Call one tool. The answer is its text, or what the error says.
    async fn call(&mut self, host: &mut Host, tool: &str, args: Value) -> Result<String, String> {
        let id = host
            .call("one", &format!("clj.{tool}"), args)
            .await
            .unwrap();
        loop {
            let frame = host.receive_control().await.unwrap();
            if frame.get("service").is_some() {
                let value = self.service(&frame);
                host.answer(&frame, value).await.unwrap();
            } else if frame["id"] == id {
                return match frame["value"]["text"].as_str() {
                    Some(text) => Ok(text.to_owned()),
                    None => Err(frame.to_string()),
                };
            }
        }
    }
}

impl Drop for Place {
    fn drop(&mut self) {
        for shell in &mut self.shells {
            shell.stdin = None;
            let _ = shell.kill();
            let _ = shell.wait();
        }
        let _ = fs::remove_dir_all(&self.base);
    }
}

fn base64(bytes: &[u8]) -> String {
    const ABC: &[u8] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
    let mut out = String::new();
    for chunk in bytes.chunks(3) {
        let at = |i: usize| u32::from(chunk.get(i).copied().unwrap_or_default());
        let bits = at(0) << 16 | at(1) << 8 | at(2);
        for i in 0..4 {
            let letter = ABC[(bits >> (18 - 6 * i) & 63) as usize];
            out.push(if i <= chunk.len() { letter.into() } else { '=' });
        }
    }
    out
}

async fn session(mut place: Place, script: impl AsyncFnOnce(&mut Host, &mut Place)) {
    let limit = Duration::from_secs(if place.is_real { 600 } else { 60 });
    let extension = vis_lang_clojure::extension();
    with_worker(extension, limit, async |mut host| {
        host.hello().await.unwrap();
        host.bind(vis_lang_clojure::declaration()).await.unwrap();
        script(&mut host, &mut place).await;
        host.stop().await.unwrap();
    })
    .await
    .unwrap();
}

#[tokio::test]
async fn a_ready_project_starts_no_install() {
    let place = Place::new("ready");
    place.write("deps.edn", DEPS);
    session(place, async |host, place| {
        let first = place.call(host, "run_tests", json!({})).await.unwrap();
        assert!(
            first.starts_with("Dependencies installed with clojure -P"),
            "{first}"
        );
        assert_eq!(place.started(), ["clojure -P -M:test", "java"]);
        let again = place.call(host, "run_tests", json!({})).await.unwrap();
        assert!(again.starts_with("1 passed"), "{again}");
        assert_eq!(place.started(), [""; 0]);
        place.write("deps.edn", CHANGED);
        let changed = place.call(host, "run_tests", json!({})).await.unwrap();
        assert!(changed.contains(": deps.edn changed."), "{changed}");
        assert_eq!(place.started(), ["clojure -P -M:test"]);
    })
    .await;
}

#[tokio::test]
async fn a_live_repl_keeps_its_old_classpath_and_the_answer_says_so() {
    let place = Place::new("repl");
    place.write("deps.edn", DEPS);
    session(place, async |host, place| {
        let old = "The live REPL has the OLD classpath: deps.edn changed";
        let first = place.call(host, "repl_start", json!({})).await.unwrap();
        assert!(!first.contains(old), "{first}");
        place.write("deps.edn", CHANGED);
        place.started();
        let tests = place.call(host, "run_tests", json!({})).await.unwrap();
        assert!(
            tests.contains(old) && tests.contains("did not run in it"),
            "{tests}"
        );
        let log = fs::read_to_string(place.base.join("log")).unwrap();
        assert!(log.contains(r#""clean":true"#), "{log}");
        for tool in ["repl_start", "repl_status"] {
            let said = place.call(host, tool, json!({})).await.unwrap();
            assert!(said.starts_with(old), "{tool}: {said}");
        }
        place.call(host, "repl_stop", json!({})).await.unwrap();
        let fresh = place.call(host, "repl_start", json!({})).await.unwrap();
        assert!(!fresh.contains(old), "{fresh}");
    })
    .await;
}

#[tokio::test]
async fn without_a_test_runner_the_tests_need_no_install_and_run_in_the_live_repl() {
    let place = Place::new("no-runner");
    place.write("deps.edn", "{}");
    session(place, async |host, place| {
        place.call(host, "run_tests", json!({})).await.unwrap();
        assert_eq!(place.started(), ["java"]);
        place.call(host, "repl_start", json!({})).await.unwrap();
        place.write("deps.edn", "{:deps {}}");
        let tests = place.call(host, "run_tests", json!({})).await.unwrap();
        assert!(
            tests.contains("OLD classpath") && tests.contains("These tests ran in it"),
            "{tests}"
        );
        let log = fs::read_to_string(place.base.join("log")).unwrap();
        assert!(!log.contains("clean"), "{log}");
        let args = json!({"aliases": ["down"]});
        let said = place.call(host, "run_tests", args).await.unwrap_err();
        assert!(said.contains("OLD classpath"), "{said}");
    })
    .await;
}

#[tokio::test]
async fn a_missing_program_and_a_failed_install_are_not_a_clean_result() {
    let place = Place::new("missing");
    place.write("project.clj", "(defproject x \"1\")");
    session(place, async |host, place| {
        for tool in ["run_tests", "repl_start"] {
            let said = place.call(host, tool, json!({})).await.unwrap_err();
            assert!(
                said.contains("lein is not installed or not on PATH."),
                "{said}"
            );
        }
        // Without a test alias the library runs `lein test` here.
        place.write("deps.edn", DEPS);
        place.write("broken", "");
        let said = place.call(host, "run_tests", json!({})).await.unwrap_err();
        assert!(
            said.contains("Could not find artifact no.such:lib"),
            "{said}"
        );
        // The linter needs no dependencies, so it still answers.
        let lint = place.call(host, "check", json!({})).await.unwrap();
        assert!(lint.starts_with("Checked by"), "{lint}");
    })
    .await;
}

#[tokio::test]
async fn the_setting_turns_the_install_off() {
    let mut place = Place::new("off");
    place.write("deps.edn", DEPS);
    place.is_on = false;
    session(place, async |host, place| {
        let said = place.call(host, "run_tests", json!({})).await.unwrap();
        assert!(
            said.contains("Dependencies NOT installed")
                && said.contains("the setting sync_clojure_dependencies is off"),
            "{said}"
        );
        assert_eq!(place.started(), ["java"]);
    })
    .await;
}

#[tokio::test]
async fn a_note_of_the_library_is_in_the_text() {
    let place = Place::new("note");
    place.write("deps.edn", DEPS);
    session(place, async |host, place| {
        let args = json!({"aliases": ["bench"]});
        let said = place.call(host, "run_tests", args.clone()).await.unwrap();
        assert!(said.starts_with("Dependencies installed"), "{said}");
        let said = place.call(host, "run_tests", args).await.unwrap();
        assert!(
            said.starts_with("aliases did NOT apply.\n1 passed"),
            "{said}"
        );
        let args = json!({"aliases": ["down"]});
        let said = place.call(host, "run_tests", args).await.unwrap_err();
        assert!(
            said.contains("No runner.") && said.contains("NOT apply."),
            "{said}"
        );
    })
    .await;
}

/// Run it with `cargo test -p vis-lang-clojure --test install -- --ignored --nocapture`.
#[tokio::test]
#[ignore = "Needs the Clojure CLI, a JDK and the network"]
async fn a_real_project_installs_once() {
    let mut place = Place::new("real");
    place.is_real = true;
    let deps = |more: &str| {
        format!(
            r#"{{:paths ["src"] :deps {{org.clojure/clojure {{:mvn/version "1.12.5"}}{more}}}
            :aliases {{:test {{:extra-paths ["test"] :main-opts ["-m" "a-test"]}}}}}}"#
        )
    };
    let test = "(ns a-test (:require [clojure.test :refer [deftest is run-tests]]))
        (deftest one (is true)) (defn -main [] (run-tests 'a-test) (shutdown-agents))";
    place.write("deps.edn", &deps(""));
    place.write("test/a_test.clj", test);
    session(place, async |host, place| {
        let mut shells = 0;
        let mut step = async |place: &mut Place, tool: &str, args: Value| {
            let started = std::time::Instant::now();
            let said = place.call(host, tool, args).await;
            let count = place.shells.len() - shells;
            shells = place.shells.len();
            println!(
                "== {tool}: {:?}, {count} shells\n{said:?}",
                started.elapsed()
            );
            (said, count)
        };
        let first = step(place, "run_tests", json!({})).await.0.unwrap();
        assert!(
            first.contains("clojure -P") && first.contains("1 passed"),
            "{first}"
        );
        let (again, count) = step(place, "run_tests", json!({})).await;
        assert!(again.unwrap().starts_with("1 passed") && count == 0);
        step(place, "repl_start", json!({})).await.0.unwrap();
        let more = r#" org.clojure/data.csv {:mvn/version "1.1.0"}"#;
        place.write("deps.edn", &deps(more));
        let code = json!({"code": "(require 'clojure.data.csv)"});
        let old = step(place, "repl_eval", code.clone()).await.0.unwrap();
        assert!(old.contains("OLD classpath"), "{old}");
        let tests = step(place, "run_tests", json!({})).await.0.unwrap();
        assert!(
            tests.contains("OLD classpath") && tests.contains("1 passed"),
            "{tests}"
        );
        step(place, "repl_stop", json!({})).await.0.unwrap();
        step(place, "repl_start", json!({})).await.0.unwrap();
        let new = step(place, "repl_eval", code).await.0.unwrap();
        assert!(!new.contains("OLD") && !new.contains("Could not"), "{new}");
        place.write("deps.edn", &deps(r#" no.such/lib {:mvn/version "9.9.9"}"#));
        let broken = step(place, "run_tests", json!({})).await.0.unwrap_err();
        assert!(broken.contains("no.such:lib"), "{broken}");
        let (lint, count) = step(place, "check", json!({})).await;
        // The first check starts the JVM of its lane and nothing else.
        assert!(lint.unwrap().starts_with("Checked by") && count <= 1);
    })
    .await;
}
