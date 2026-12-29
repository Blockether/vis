use super::native::{
    Launcher, NativeFiles, NativeProcesses, NativeSearch, Output, ShellChild, spawn_copied,
};
use super::tests::{Ids, args, call, caller};
use super::*;
use std::{
    fs,
    os::unix::{
        fs::{DirBuilderExt, symlink},
        process::CommandExt,
    },
    path::{Component, Path, PathBuf},
    process::{Command, Stdio},
    sync::atomic::{AtomicU64, Ordering},
    time::{Duration, Instant, SystemTime, UNIX_EPOCH},
};
use vis_contract::shell::{ShellResult, ShellStatus};
use vis_gateway_core::ports::BoxFuture;
use vis_testkit::{assert_schema, heap};

struct Scratch(PathBuf);
impl Scratch {
    fn new() -> Self {
        let nonce = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap()
            .as_nanos();
        static SEQUENCE: AtomicU64 = AtomicU64::new(0);
        let n = SEQUENCE.fetch_add(1, Ordering::Relaxed);
        let path =
            std::env::temp_dir().join(format!("vis-tools-{}-{nonce}-{n}", std::process::id()));
        fs::DirBuilder::new().mode(0o700).create(&path).unwrap();
        Self(path.canonicalize().unwrap())
    }
}
impl Drop for Scratch {
    fn drop(&mut self) {
        fs::remove_dir_all(&self.0).unwrap();
    }
}
impl Policy for Scratch {
    fn tool(&self, _: &Caller, _: &str) -> Result<(), Error> {
        Ok(())
    }
    fn path(&self, _: &Caller, _: Access, requested: &str) -> Result<PathGrant, Error> {
        let mut full = self.0.join(requested);
        if requested == "." {
            full = self.0.clone();
        }
        if !full.starts_with(&self.0)
            || full.components().any(|c| matches!(c, Component::ParentDir))
        {
            return Err(Error::tool("Path is outside the test root."));
        }
        Ok(PathGrant {
            path: full.to_str().unwrap().into(),
            display: requested.into(),
        })
    }
}
struct Time(Instant);
impl Clock for Time {
    fn wall_ms(&self) -> u64 {
        SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap()
            .as_millis() as u64
    }
    fn monotonic_ms(&self) -> u64 {
        self.0.elapsed().as_millis() as u64
    }
    fn sleep(&self, ms: u64) -> BoxFuture<'_, ()> {
        Box::pin(async move {
            std::thread::sleep(Duration::from_millis(ms));
        })
    }
}

#[test]
fn native_files_detect_edit_races_and_never_follow_links() {
    let root = Scratch::new();
    let id = Ids::default();
    let io = NativeFiles::new(&root, &id);
    let client = caller("native");
    let file = root.0.join("a");
    fs::write(&file, b"alpha\n").unwrap();
    let grant = root.path(&client, Access::Write, "a").unwrap();
    let edit = io.open_edit(&client, &grant, MAX_TEXT_BYTES).unwrap();
    fs::write(&file, b"beta\n").unwrap();
    assert_eq!(
        edit.commit(&root, &client, &grant, b"new").unwrap_err(),
        Error::changed("a")
    );
    let edit = io.open_edit(&client, &grant, MAX_TEXT_BYTES).unwrap();
    let retained = root.0.join("old");
    fs::rename(&file, &retained).unwrap();
    symlink(&retained, &file).unwrap();
    assert_eq!(
        edit.commit(&root, &client, &grant, b"new").unwrap_err(),
        Error::changed("a")
    );
    assert!(io.read(&client, &grant, MAX_TEXT_BYTES).is_err());
    assert_eq!(fs::read(&retained).unwrap(), b"beta\n");
    fs::remove_file(file).unwrap();
    let mut tools = Tools::new(&io, &root, &id);
    let edit = call(
        &mut tools,
        &client,
        "edit",
        json!(["old", "beta", "result"]),
        Value::Null,
    );
    assert!(edit.get("__vis_print__").is_some());
    assert_eq!(fs::read(retained).unwrap(), b"result\n");
}

#[test]
fn file_tools_shorten_home_headers_without_changing_content_or_paths() {
    let home = Scratch::new();
    let repo = home.0.join("repo");
    let sibling = home.0.join("other");
    for dir in [&repo, &sibling] {
        fs::create_dir(dir).unwrap();
    }
    let file = sibling.join("file.txt");
    let line = format!("needle {}\n", file.display());
    fs::write(&file, &line).unwrap();
    fs::write(repo.join("local.txt"), "needle\n").unwrap();
    let ids = Ids::default();
    let clock = Time(Instant::now());
    let files = NativeFiles::new(&home, &ids);
    let search = NativeSearch::new(repo.clone(), &home, &files, &clock);
    let mut tools = Tools::new(&files, &home, &ids)
        .with_search(&search, &clock)
        .with_display_home(&home.0);
    let client = caller("native");
    let search = call(
        &mut tools,
        &client,
        "grep",
        json!([{"query":["needle"], "paths":[repo, sibling]}]),
        Value::Null,
    );
    let result = search["__vis_page__"]["text"].as_str().unwrap();
    assert!(result.contains("\n~/other/file.txt  (1)"), "{result}");
    assert!(result.contains("\nlocal.txt  (1)"), "{result}");
    assert!(result.contains(line.trim_end()), "{result}");

    let shown = call(&mut tools, &client, "show", json!([file]), Value::Null);
    let shown = shown["__vis_page__"]["text"].as_str().unwrap();
    assert!(shown.starts_with("~/other/file.txt  "), "{shown}");
    assert!(shown.contains(line.trim_end()), "{shown}");

    let args = json!([sibling]);
    let listed = call(&mut tools, &client, "ls", args.clone(), Value::Null);
    assert!(
        listed["__vis_page__"]["text"]
            .as_str()
            .unwrap()
            .starts_with("~/other\n"),
        "{listed}"
    );
    let paths = call(&mut tools, &client, "ls", args, json!({"as_paths":true}));
    assert_eq!(paths, json!([file]));
}

#[test]
fn native_search_uses_local_ignore_rules_and_checked_paths() {
    let root = Scratch::new();
    fs::write(root.0.join("keep.txt"), b"needle\n").unwrap();
    fs::write(root.0.join("skip.txt"), b"needle\n").unwrap();
    fs::write(root.0.join(".gitignore"), b"skip.txt\n").unwrap();
    symlink(root.0.join("keep.txt"), root.0.join("link.txt")).unwrap();
    let id = Ids::default();
    let clock = Time(Instant::now());
    let files = NativeFiles::new(&root, &id);
    let search = NativeSearch::new(root.0.clone(), &root, &files, &clock);
    let mut tools = Tools::new(&files, &root, &id).with_search(&search, &clock);
    let client = caller("native");
    let value = call(
        &mut tools,
        &client,
        "grep",
        json!([{"query":["needle"],"paths":["."]}]),
        Value::Null,
    );
    let text = value["__vis_page__"]["text"].as_str().unwrap();
    assert!(text.contains("keep.txt"), "{value}");
    assert!(
        !text.contains("skip.txt") && !text.contains("link.txt"),
        "{value}"
    );
}

#[test]
fn show_reads_a_large_file_into_one_block() {
    let root = Scratch::new();
    let text = "a line of a large file\n".repeat(100_000);
    fs::write(root.0.join("large.txt"), &text).unwrap();
    let id = Ids::default();
    let files = NativeFiles::new(&root, &id);
    let mut tools = Tools::new(&files, &root, &id);
    let request = args(json!(["large.txt"]), Value::Null);
    let (page, used) = heap::used(|| tools.call(&caller("native"), "show", request));
    let Some(HostResult::Value { value }) = page else {
        panic!("{page:?}");
    };
    let shown = value["__vis_page__"]["text"].as_str().unwrap();
    assert!(shown.starts_with("large.txt  1-250 of 100000\n1│ a line of a large file\n"));
    assert!(used.bytes < text.len() + 128 * 1024, "{used:?}");
}

/// One stream of 60 MB, more than the host can hold as one text.
const LONG_OUTPUT: &str =
    "/usr/bin/head -c 6000000 /dev/zero | /usr/bin/tr '\\0' x; printf '\\nthe end\\n'; exit 3";

struct TestLauncher<'a>(&'a Path);
impl Launcher for TestLauncher<'_> {
    fn launch(
        &self,
        _: &Caller,
        request: &ShellRequest,
        output: Output,
    ) -> Result<ShellChild, Error> {
        assert_eq!(Path::new(&request.cwd.path), self.0);
        assert!(!request.tty);
        // Test literals only. Never use this launcher in the gateway.
        let mut command = if request.mode == crate::ShellMode::Program {
            assert_eq!(request.command, "/bin/cat");
            Command::new("/bin/cat")
        } else {
            assert!(matches!(
                request.command.as_str(),
                "printf 'first\\n'; exit 3"
                    | "while :; do /bin/sleep 1; done"
                    | "printf proof"
                    | "exit 3"
                    | "printf '%s' \"$HOME\""
                    | "printf out1; printf err1 >&2; printf out2"
                    | "/bin/cat; /bin/sleep 0.05"
                    | LONG_OUTPUT
            ));
            let mut command = Command::new("/bin/bash");
            command.arg("-c").arg(&request.command);
            command
        };
        command
            .env_clear()
            .env("HOME", self.0)
            .env("VIS_HOME", self.0)
            .current_dir(self.0)
            .stdin(if request.stdin_open || request.stdin.is_some() {
                Stdio::piped()
            } else {
                Stdio::null()
            })
            .process_group(0);
        spawn_copied(&mut command, output, |command| {
            command
                .spawn()
                .map_err(|e| Error::tool(e.to_string()))
                .and_then(ShellChild::from_group)
        })
    }
}

#[test]
fn package_shell_wait_and_snapshot_require_the_owned_handle() {
    #[derive(Default)]
    struct Events(vis_codec::lock::Lock<Vec<(ShellResult, String)>>);
    impl Activity for Events {
        fn shell(&self, _: &Caller, result: &ShellResult, output: &str) {
            self.0.lock().push((result.clone(), output.into()));
        }
    }
    let events = Events::default();
    let root = Scratch::new();
    let ids = Ids::default();
    let clock = Time(Instant::now());
    let launcher = TestLauncher(&root.0);
    let processes = NativeProcesses::new(&launcher, root.0.clone());
    let files = NativeFiles::new(&root, &ids);
    let mut tools = Tools::new(&files, &root, &ids)
        .with_activity(&events)
        .with_processes(&processes, &clock)
        .with_display_home(&root.0);
    let owner = caller("owner");
    let started = call(
        &mut tools,
        &owner,
        "session.shell",
        json!([]),
        json!({"options":{"command":r#"printf '%s' "$HOME""#}}),
    );
    assert_eq!(started["snapshot"]["shell"], "bash");
    assert_eq!(events.0.lock().len(), 1);
    assert_eq!(events.0.lock()[0].0.status, ShellStatus::Running);
    let handle = json!({"id":started["id"],"token":started["token"]});
    let snapshot = json!({"handle":handle,"operation":"snapshot","options":{}});
    let unowned = tools.call(
        &caller("other"),
        "session.shell_operation",
        args(json!([]), snapshot.clone()),
    );
    assert!(matches!(unowned, Some(HostResult::Error { .. })));
    let mut forged = snapshot.clone();
    forged["handle"]["token"] = json!("not-a-token");
    assert!(matches!(
        tools.call(&owner, "session.shell_operation", args(json!([]), forged)),
        Some(HostResult::Error { .. })
    ));
    let waited = call(
        &mut tools,
        &owner,
        "session.shell_wait",
        json!([]),
        json!({"handles":[handle],"timeout":3}),
    );
    assert_eq!(waited["done"], json!([0]));
    assert_eq!(waited["pending"], json!([]));
    let finished = &waited["finished"][0];
    assert_schema("shell-result", "shell_result", &finished["snapshot"]);
    let home = root.0.to_str().unwrap();
    assert_eq!(finished["snapshot"]["stdout"], home);
    assert_eq!(finished["snapshot"]["cwd"], home);
    let same = call(
        &mut tools,
        &owner,
        "session.shell_operation",
        json!([]),
        snapshot,
    );
    assert_eq!(same, *finished);
    let updates = events.0.lock();
    assert_eq!(updates.len(), 2);
    assert_eq!(updates[0].0.id, updates[1].0.id);
    assert_eq!(updates[1].0.status, ShellStatus::Exited);
    assert_eq!(updates[1].1, home);
}

/// The files that stay after a session ran `command` and closed.
fn kept_files(command: &str) -> Vec<(String, String)> {
    let root = Scratch::new();
    let ids = Ids::default();
    let clock = Time(Instant::now());
    let launcher = TestLauncher(&root.0);
    let logs = root.0.join("logs");
    fs::create_dir(&logs).unwrap();
    let kept = logs.clone();
    let log_file = move |_: &Caller, _: &str, _: u64| {
        let path = kept.join("both.log");
        fs::File::create(&path).map(|file| (path, file))
    };
    let processes = NativeProcesses::new(&launcher, logs.clone()).with_log_files(Some(&log_file));
    let files = NativeFiles::new(&root, &ids);
    let mut tools = Tools::new(&files, &root, &ids).with_processes(&processes, &clock);
    let owner = caller("owner");
    let started = call(
        &mut tools,
        &owner,
        "session.shell",
        json!([]),
        json!({"options":{"command":command}}),
    );
    let handle = json!({"id":started["id"],"token":started["token"]});
    call(
        &mut tools,
        &owner,
        "session.shell_wait",
        json!([]),
        json!({"handles":[handle],"timeout":3}),
    );
    drop(tools);
    drop(processes);
    let mut kept: Vec<_> = fs::read_dir(&logs)
        .unwrap()
        .map(|row| {
            let row = row.unwrap();
            let name = row.file_name().into_string().unwrap();
            (name, fs::read_to_string(row.path()).unwrap())
        })
        .collect();
    kept.sort();
    kept
}

#[test]
fn a_closed_session_keeps_one_log_per_command() {
    let kept = kept_files("printf out1; printf err1 >&2; printf out2");
    let [(exit, _), (log, text)] = kept.as_slice() else {
        panic!("{kept:?}");
    };
    assert_eq!((exit.as_str(), log.as_str()), ("both.exit", "both.log"));
    assert_eq!(text.len(), 12);
}

#[test]
fn a_silent_command_keeps_only_how_it_ended() {
    let kept = kept_files("exit 3");
    let [(name, end)] = kept.as_slice() else {
        panic!("{kept:?}");
    };
    let end: Value = serde_json::from_str(end).unwrap();
    assert_eq!(name, "both.exit");
    assert_eq!(end, json!({"state":"exited","exit":3,"is_silent":true}));
}

#[test]
fn a_finished_shell_keeps_each_stream_apart() {
    let root = Scratch::new();
    let ids = Ids::default();
    let clock = Time(Instant::now());
    let launcher = TestLauncher(&root.0);
    let processes = NativeProcesses::new(&launcher, root.0.clone());
    let files = NativeFiles::new(&root, &ids);
    let mut tools = Tools::new(&files, &root, &ids).with_processes(&processes, &clock);
    let owner = caller("owner");
    let started = call(
        &mut tools,
        &owner,
        "session.shell",
        json!([]),
        json!({"options":{"command":"printf out1; printf err1 >&2; printf out2"}}),
    );
    let handle = json!({"id":started["id"],"token":started["token"]});
    let waited = call(
        &mut tools,
        &owner,
        "session.shell_wait",
        json!([]),
        json!({"handles":[handle],"timeout":3}),
    );
    let result = &waited["finished"][0]["snapshot"];
    assert_schema("shell-result", "shell_result", result);
    assert_eq!(result["stdout"], "out1out2");
    assert_eq!(result["stderr"], "err1");
    for stream in ["stdout", "stderr"] {
        let options = json!({"stream":stream});
        let part = call(
            &mut tools,
            &owner,
            "session.shell_operation",
            json!([]),
            json!({"handle":handle,"operation":"read_text","options":options}),
        );
        assert_eq!(part["text"], result[stream]);
        assert_eq!(part["next"], part["size"]);
    }
}

#[test]
fn a_log_of_any_size_keeps_the_exit_code_and_the_end() {
    let root = Scratch::new();
    let ids = Ids::default();
    let clock = Time(Instant::now());
    let launcher = TestLauncher(&root.0);
    let processes = NativeProcesses::new(&launcher, root.0.clone());
    let files = NativeFiles::new(&root, &ids);
    let mut tools = Tools::new(&files, &root, &ids).with_processes(&processes, &clock);
    let owner = caller("owner");
    let started = call(
        &mut tools,
        &owner,
        "session.shell",
        json!([]),
        json!({"options":{"command":LONG_OUTPUT}}),
    );
    let handle = json!({"id":started["id"],"token":started["token"]});
    let waited = call(
        &mut tools,
        &owner,
        "session.shell_wait",
        json!([]),
        json!({"handles":[handle],"timeout":60}),
    );
    let result = &waited["finished"][0]["snapshot"];
    assert_eq!(result["exit"], 3, "{}", result["note"]);
    assert!(result["stdout"].as_str().unwrap().ends_with("x\nthe end\n"));
    let note = result["note"].as_str().unwrap();
    let (size, path) = note.split_once(" Full log: ").unwrap();
    assert_eq!(size, "Output: 6.0 MB.");
    assert_eq!(fs::metadata(path).unwrap().len(), 6_000_009);
    // The runtime reads the text in parts, from any place.
    let options = json!({"stream":"stdout","offset":6_000_001_u64,"limit":262_144});
    let part = call(
        &mut tools,
        &owner,
        "session.shell_operation",
        json!([]),
        json!({"handle":handle,"operation":"read_text","options":options}),
    );
    assert_eq!(
        part,
        json!({"text":"the end\n","next":6_000_009_u64,"size":6_000_009_u64})
    );
}

#[test]
fn a_shell_without_a_terminal_accepts_input_until_eof() {
    let root = Scratch::new();
    let ids = Ids::default();
    let clock = Time(Instant::now());
    let launcher = TestLauncher(&root.0);
    let processes = NativeProcesses::new(&launcher, root.0.clone());
    let files = NativeFiles::new(&root, &ids);
    let mut tools = Tools::new(&files, &root, &ids).with_processes(&processes, &clock);
    let owner = caller("owner");
    for (initial, writes, expected) in [
        (
            Some("pre"),
            [
                json!({"text":"a","is_enter":false}),
                json!({"text":"b","is_enter":false,"is_last":true}),
            ],
            "preab",
        ),
        (
            None,
            [json!({"text":"a"}), json!({"text":"","is_last":true})],
            "a\n",
        ),
    ] {
        let started = call(
            &mut tools,
            &owner,
            "session.shell",
            json!([]),
            json!({"options":{"command":"/bin/cat; /bin/sleep 0.05","stdin":initial,"is_stdin_open":true}}),
        );
        let handle = json!({"id":started["id"],"token":started["token"]});
        for options in writes {
            call(
                &mut tools,
                &owner,
                "session.shell_operation",
                json!([]),
                json!({"handle":handle,"operation":"send","options":options}),
            );
        }
        let sent = tools.call(
            &owner,
            "session.shell_operation",
            args(
                json!([]),
                json!({"handle":handle,"operation":"send","options":{"text":"c"}}),
            ),
        );
        assert!(format!("{sent:?}").contains("stdin is closed"));
        let waited = call(
            &mut tools,
            &owner,
            "session.shell_wait",
            json!([]),
            json!({"handles":[handle],"timeout":60}),
        );
        let result = &waited["finished"][0]["snapshot"];
        assert_eq!(result["exit"], 0);
        assert_eq!(result["stdout"], expected);
    }
}

#[test]
fn native_shell_reaps_exits_and_enforces_deadlines_without_waiters() {
    let root = Scratch::new();
    let id = Ids::default();
    let clock = Time(Instant::now());
    let launcher = TestLauncher(&root.0);
    let processes = NativeProcesses::new(&launcher, root.0.clone());
    let files = NativeFiles::new(&root, &id);
    let mut tools = Tools::new(&files, &root, &id).with_processes(&processes, &clock);
    let client = caller("native");
    let finished = call(
        &mut tools,
        &client,
        "bash",
        json!(["printf 'first\\n'; exit 3"]),
        json!({"wait":2}),
    );
    let result = &finished["snapshot"];
    assert_schema("shell-result", "shell_result", result);
    assert_eq!(result["status"], "exited");
    assert_eq!(result["exit"], 3);
    assert_eq!(result["stdout"], "first\n");
    let t = call(
        &mut tools,
        &client,
        "bash",
        json!(["while :; do /bin/sleep 1; done"]),
        json!({"timeout":0.05}),
    );
    let c = call(
        &mut tools,
        &client,
        "bash",
        json!(["while :; do /bin/sleep 1; done"]),
        json!({"id":"cancel"}),
    );
    assert_eq!(
        call(&mut tools, &client, "wait", json!([c, 0]), Value::Null)["state"],
        "running"
    );
    assert_eq!(
        call(&mut tools, &client, "cancel", json!([c]), Value::Null),
        true
    );
    assert_eq!(
        call(&mut tools, &client, "cancel", json!([c]), Value::Null),
        false
    );
    let stop = call(&mut tools, &client, "wait", json!([c, 60]), Value::Null);
    assert_eq!(stop["state"], "cancelled");
    assert_eq!(stop["snapshot"]["timed_out"], false);
    let timer = call(&mut tools, &client, "wait", json!([t, 60]), Value::Null);
    assert_eq!(timer["snapshot"]["timed_out"], true);
    assert_eq!(timer["snapshot"]["timeout_ms"], 50);
    tools.close();
}

fn walked(
    search: &NativeSearch<'_>,
    policy: &Scratch,
    root: &Path,
    hidden: bool,
    ignored: bool,
) -> Vec<String> {
    let client = caller("native");
    let grant = policy
        .path(&client, Access::Search, root.to_str().unwrap())
        .unwrap();
    let spec = GrepSpec {
        terms: Vec::new(),
        regex: false,
        files_only: true,
        hidden,
        ignored,
        limit: 100,
        offset: 0,
        before: 0,
        after: 0,
        deadline_ms: u64::MAX,
    };
    let mut found: Vec<_> = search
        .candidates(&client, &[grant], &spec)
        .unwrap()
        .content
        .into_iter()
        .map(|c| c.display)
        .collect();
    found.sort();
    found
}

fn listed(entries: &[Entry], out: &mut Vec<String>, base: &Path) {
    for entry in entries {
        if !entry.directory {
            let path = Path::new(&entry.path);
            out.push(
                path.strip_prefix(base)
                    .unwrap()
                    .to_string_lossy()
                    .into_owned(),
            );
        }
        listed(entry.children.as_deref().unwrap_or_default(), out, base);
    }
}

#[test]
fn native_walks_follow_git_ignore_rules() {
    let root = Scratch::new();
    let fixture = vis_testkit::IgnoreFixture::write(&root.0).unwrap();
    let repo = root.0.join("repo");
    let id = Ids::default();
    let clock = Time(Instant::now());
    let files = NativeFiles::new(&root, &id);
    let search = NativeSearch::new(repo.clone(), &root, &files, &clock)
        .with_global_excludes(Some(fixture.global.clone()));
    let visible: Vec<String> = vis_testkit::IgnoreFixture::VISIBLE
        .iter()
        .map(|s| (*s).into())
        .collect();
    assert_eq!(walked(&search, &root, &repo, false, false), visible);

    // Hidden files show, but never the `.git` folder.
    let hidden = walked(&search, &root, &repo, true, false);
    let mut expected = visible.clone();
    expected.extend([".gitignore".into(), "src/.gitignore".into()]);
    expected.sort();
    assert_eq!(hidden, expected);

    // `is_ignored` includes each ignored file.
    let all = walked(&search, &root, &repo, false, true);
    for name in vis_testkit::IgnoreFixture::IGNORED {
        assert!(all.iter().any(|p| p == name), "{name} in {all:?}");
    }

    // Without the global file, only its rule stops.
    let local = NativeSearch::new(repo.clone(), &root, &files, &clock).with_global_excludes(None);
    assert!(walked(&local, &root, &repo, false, false).contains(&"notes.bak".to_owned()));

    // `ls` uses the same rules.
    let client = caller("native");
    let grant = root
        .path(&client, Access::List, repo.to_str().unwrap())
        .unwrap();
    let options = WalkOptions {
        depth: 10,
        hidden: false,
        ignored: false,
    };
    let listing = search.list(&client, &grant, &options).unwrap();
    let mut names = Vec::new();
    listed(&listing.entries, &mut names, &repo);
    names.sort();
    assert_eq!(names, visible);

    // An explicit ignored folder or file still works.
    let build = repo.join("build");
    let grant = root
        .path(&client, Access::List, build.to_str().unwrap())
        .unwrap();
    let listing = search.list(&client, &grant, &options).unwrap();
    assert_eq!(listing.entries.len(), 1, "{listing:?}");
    assert_eq!(
        walked(&search, &root, &repo.join("app.log"), false, false),
        ["app.log"]
    );

    // The rules of the repository apply when the walk starts in a subfolder.
    assert_eq!(
        walked(&search, &root, &repo.join("src"), false, false),
        ["src/debug.log", "src/main.rs", "src/wanted.tmp"]
    );

    // The grep tool shows only matches in files that Git does not ignore.
    let mut tools = Tools::new(&files, &root, &id).with_search(&search, &clock);
    let value = call(
        &mut tools,
        &client,
        "grep",
        json!([{"query":["needle"],"paths":[repo.to_str().unwrap()]}]),
        Value::Null,
    );
    let text = value["__vis_page__"]["text"].as_str().unwrap();
    for name in vis_testkit::IgnoreFixture::VISIBLE {
        assert!(text.contains(name), "{name}: {text}");
    }
    for name in [
        "app.log",
        "secret.txt",
        "notes.bak",
        "a.tmp",
        "made.rs",
        "out.rs",
        "lib.rs",
    ] {
        assert!(!text.contains(name), "{name}: {text}");
    }
}

#[test]
fn ignore_rules_read_the_exclude_file_of_a_linked_worktree() {
    let root = Scratch::new();
    let common = root.0.join("main/.git");
    fs::create_dir_all(common.join("info")).unwrap();
    fs::create_dir_all(common.join("worktrees/tree")).unwrap();
    fs::write(common.join("info/exclude"), "local.txt\n").unwrap();
    fs::write(common.join("worktrees/tree/commondir"), "../..\n").unwrap();
    let tree = root.0.join("tree");
    fs::create_dir_all(&tree).unwrap();
    fs::write(
        tree.join(".git"),
        format!("gitdir: {}\n", common.join("worktrees/tree").display()),
    )
    .unwrap();
    fs::write(tree.join("local.txt"), "needle\n").unwrap();
    fs::write(tree.join("other.txt"), "needle\n").unwrap();
    let id = Ids::default();
    let clock = Time(Instant::now());
    let files = NativeFiles::new(&root, &id);
    let search = NativeSearch::new(tree.clone(), &root, &files, &clock).with_global_excludes(None);
    assert_eq!(walked(&search, &root, &tree, true, false), ["other.txt"]);
}

fn quiet(settings: native::index::Settings) -> native::index::Settings {
    native::index::Settings {
        global: native::index::Global::Off,
        ..settings
    }
}

#[test]
fn grep_settings_include_ignored_paths_and_always_exclude() {
    let root = Scratch::new();
    let repo = root.0.join("repo");
    fs::create_dir_all(repo.join(".git")).unwrap();
    fs::write(repo.join(".gitignore"), "repositories/\n").unwrap();
    for name in [
        "main.rs",
        "repositories/lib/a.rs",
        "logs/today.txt",
        "node_modules/pkg/index.js",
    ] {
        let path = repo.join(name);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, "needle\n").unwrap();
    }
    let id = Ids::default();
    let clock = Time(Instant::now());
    let files = NativeFiles::new(&root, &id);
    let defaults = quiet(native::index::Settings::from_config(&json!({})));
    let search = NativeSearch::new(repo.clone(), &root, &files, &clock).with_settings(defaults);
    assert_eq!(
        walked(&search, &root, &repo, false, false),
        ["logs/today.txt", "main.rs"]
    );
    let configured = quiet(native::index::Settings::from_config(&json!({"grep":{
        "include_gitignored_paths":["repositories/"],
        "always_exclude":["logs/"]
    }})));
    let search = NativeSearch::new(repo.clone(), &root, &files, &clock).with_settings(configured);
    let expected = [
        "main.rs",
        "node_modules/pkg/index.js",
        "repositories/lib/a.rs",
    ];
    assert_eq!(walked(&search, &root, &repo, false, false), expected);

    // `ls` uses the same settings.
    let client = caller("native");
    let grant = root
        .path(&client, Access::List, repo.to_str().unwrap())
        .unwrap();
    let options = WalkOptions {
        depth: 10,
        hidden: false,
        ignored: false,
    };
    let listing = search.list(&client, &grant, &options).unwrap();
    let mut names = Vec::new();
    listed(&listing.entries, &mut names, &repo);
    names.sort();
    assert_eq!(names, expected);
}

fn grep_text(tools: &mut Tools<'_>, repo: &Path) -> String {
    let value = call(
        tools,
        &caller("native"),
        "grep",
        json!([{"query":["needle"],"paths":[repo.to_str().unwrap()]}]),
        Value::Null,
    );
    value["__vis_page__"]["text"].as_str().unwrap().to_owned()
}

#[test]
fn the_index_follows_new_files_and_tool_writes() {
    let root = Scratch::new();
    let repo = root.0.join("repo");
    fs::create_dir_all(repo.join(".git")).unwrap();
    fs::write(repo.join("main.rs"), "fn main() {}\n").unwrap();
    let id = Ids::default();
    let clock = Time(Instant::now());
    let files = NativeFiles::new(&root, &id);
    let search = NativeSearch::new(repo.clone(), &root, &files, &clock)
        .with_settings(quiet(native::index::Settings::default()));
    let mut tools = Tools::new(&files, &root, &id).with_search(&search, &clock);
    assert!(!grep_text(&mut tools, &repo).contains("main.rs"));

    // A tool write shows in the next search at once.
    call(
        &mut tools,
        &caller("native"),
        "edit",
        json!([
            repo.join("main.rs").to_str().unwrap(),
            "fn main",
            "fn needle"
        ]),
        Value::Null,
    );
    assert!(grep_text(&mut tools, &repo).contains("main.rs"));

    // Bug: a search in the same block as a command missed its files, because the watcher
    // reports them some time later.
    for n in 0..20 {
        let folder = format!("made{n}");
        fs::create_dir(repo.join(&folder)).unwrap();
        fs::write(repo.join(&folder).join("new.rs"), "needle\n").unwrap();
        let text = grep_text(&mut tools, &repo);
        assert!(text.contains(&folder), "{folder} is not in {text}");
    }
}

#[test]
fn opened_files_rank_first_in_the_file_index() {
    let state = Scratch::new();
    native::index::open_frecency(&state.0.join("frecency"));
    let root = Scratch::new();
    let repo = root.0.join("repo");
    fs::create_dir_all(repo.join(".git")).unwrap();
    for name in ["alpha_aa.rs", "alpha_bb.rs", "alpha_cc.rs"] {
        fs::write(repo.join(name), "x\n").unwrap();
    }
    let settings = quiet(native::index::Settings::default());
    let index = native::index::index(&repo, &settings).unwrap();
    assert!(index.ready(Duration::from_secs(20)));
    let first = || {
        index
            .fuzzy("alpha", "", 3)
            .first()
            .unwrap()
            .relative
            .clone()
    };
    let target = if first() == "alpha_bb.rs" {
        "alpha_cc.rs"
    } else {
        "alpha_bb.rs"
    };
    let id = Ids::default();
    let clock = Time(Instant::now());
    let files = NativeFiles::new(&root, &id);
    let search = NativeSearch::new(repo.clone(), &root, &files, &clock).with_settings(settings);
    let mut tools = Tools::new(&files, &root, &id).with_search(&search, &clock);
    for _ in 0..10 {
        call(
            &mut tools,
            &caller("native"),
            "show",
            json!([repo.join(target).to_str().unwrap()]),
            Value::Null,
        );
    }
    let start = Instant::now();
    while first() != target {
        assert!(
            start.elapsed() < Duration::from_secs(20),
            "frecency did not rank {target}"
        );
        std::thread::sleep(Duration::from_millis(50));
    }
}

#[test]
fn owner_ended_reaps_native_shells_and_leaves_the_leader_running() {
    use vis_contract::task::{TaskCancelReason, TaskState};
    use vis_gateway_core::services::WorkCall;
    let root = Scratch::new();
    let ids = Ids::default();
    let clock = Time(Instant::now());
    let launcher = TestLauncher(&root.0);
    let processes = NativeProcesses::new(&launcher, root.0.clone());
    let files = NativeFiles::new(&root, &ids);
    let mut tools = Tools::new(&files, &root, &ids).with_processes(&processes, &clock);
    for session in ["child", "leader"] {
        call(
            &mut tools,
            &caller(session),
            "bash",
            json!(["while :; do /bin/sleep 1; done"]),
            json!({"id":"long"}),
        );
    }
    tools.managed_work("child", WorkCall::OwnerEnded).unwrap();
    let deadline = Instant::now() + std::time::Duration::from_secs(5);
    loop {
        let list = tools.managed_work("child", WorkCall::Tasks).unwrap();
        assert_schema("gateway", "task_list", &json!(list));
        let task = list.into_tasks().remove(0);
        if task.state == TaskState::Cancelled {
            assert_eq!(task.cancel_reason, Some(TaskCancelReason::OwnerEnded));
            assert!(task.ended_at.is_some());
            break;
        }
        assert!(
            Instant::now() < deadline,
            "child shell did not stop: {task:?}"
        );
        std::thread::sleep(std::time::Duration::from_millis(10));
    }
    let leader = tools.managed_work("leader", WorkCall::Tasks).unwrap();
    let task = leader.into_tasks().remove(0);
    assert_eq!(task.state, TaskState::Running);
    assert_eq!(task.cancel_reason, None);
}

#[test]
fn process_argv_is_literal_and_identical_starts_are_independent() {
    let root = Scratch::new();
    let ids = Ids::default();
    let clock = Time(Instant::now());
    let launcher = TestLauncher(&root.0);
    let processes = NativeProcesses::new(&launcher, root.0.clone());
    let files = NativeFiles::new(&root, &ids);
    let mut tools = Tools::new(&files, &root, &ids).with_processes(&processes, &clock);
    let owner = caller("owner");
    let start = json!({"options":{"argv":["/bin/cat"],"is_stdin_open":true}});
    let a = call(
        &mut tools,
        &owner,
        "session.shell",
        json!([]),
        start.clone(),
    );
    let b = call(&mut tools, &owner, "session.shell", json!([]), start);
    assert_ne!(a["id"], b["id"]);
    for task in [a, b] {
        call(
            &mut tools,
            &owner,
            "session.shell_operation",
            json!([]),
            json!({"handle":task,"operation":"cancel","options":{}}),
        );
    }
}

fn bash_files(root: &std::path::Path) -> Vec<PathBuf> {
    let mut files: Vec<PathBuf> = fs::read_dir(root)
        .unwrap()
        .flatten()
        .map(|entry| entry.path())
        .filter(|path| {
            path.file_name()
                .and_then(|name| name.to_str())
                .is_some_and(|name| name.starts_with("bash-"))
        })
        .collect();
    files.sort();
    files
}

#[test]
fn partial_remove_retries_only_the_files_still_owned() {
    let root = Scratch::new();
    let ids = Ids::default();
    let clock = Time(Instant::now());
    let launcher = TestLauncher(&root.0);
    let processes = NativeProcesses::new(&launcher, root.0.clone());
    let files = NativeFiles::new(&root, &ids);
    let mut tools = Tools::new(&files, &root, &ids).with_processes(&processes, &clock);
    let owner = caller("owner");
    let handle = call(
        &mut tools,
        &owner,
        "bash",
        json!(["printf proof"]),
        json!({"wait":5}),
    );
    assert_eq!(handle["snapshot"]["exit"], 0);
    let remove = json!({"operation":"remove","options":{"id":handle["id"]}});
    // The log and the copy of stdout. The empty copy of stderr is gone.
    let paths = bash_files(&root.0);
    assert_eq!(paths.len(), 2);
    let blocked = &paths[1];
    fs::remove_file(blocked).unwrap();
    fs::create_dir(blocked).unwrap();
    assert!(matches!(
        tools.call(
            &owner,
            "session.shell_operation",
            args(json!([]), remove.clone())
        ),
        Some(HostResult::Error { .. })
    ));
    assert_eq!(bash_files(&root.0), vec![blocked.clone()]);
    assert_eq!(
        call(
            &mut tools,
            &owner,
            "session.shell_operation",
            json!([]),
            json!({"operation":"list","options":{"status":"finished"}})
        ),
        json!([handle["id"]])
    );
    fs::write(&paths[0], b"new owner").unwrap();
    fs::remove_dir(blocked).unwrap();
    fs::write(blocked, b"retry").unwrap();
    assert_eq!(
        call(
            &mut tools,
            &owner,
            "session.shell_operation",
            json!([]),
            remove
        ),
        json!(true)
    );
    assert!(!blocked.exists());
    assert_eq!(fs::read(&paths[0]).unwrap(), b"new owner");
}

#[test]
fn removal_deletes_only_the_files_of_that_shell() {
    let root = Scratch::new();
    let ids = Ids::default();
    let clock = Time(Instant::now());
    let launcher = TestLauncher(&root.0);
    let processes = NativeProcesses::new(&launcher, root.0.clone());
    let files = NativeFiles::new(&root, &ids);
    let mut tools = Tools::new(&files, &root, &ids).with_processes(&processes, &clock);
    let owner = caller("owner");
    let mut finished = Vec::new();
    for _ in 0..2 {
        let started = call(
            &mut tools,
            &owner,
            "session.shell",
            json!([]),
            json!({"options":{"command":"printf 'first\\n'; exit 3"}}),
        );
        let handle = json!({"id":started["id"],"token":started["token"]});
        let waited = call(
            &mut tools,
            &owner,
            "session.shell_wait",
            json!([]),
            json!({"handles":[handle],"timeout":5}),
        );
        assert_eq!(waited["done"], json!([0]));
        assert_eq!(waited["finished"][0]["snapshot"]["exit"], 3);
        finished.push(started["id"].as_str().unwrap().to_owned());
    }
    assert_eq!(bash_files(&root.0).len(), 4);
    let unrelated = root.0.join("notes.txt");
    fs::write(&unrelated, b"keep me").unwrap();
    let before = bash_files(&root.0);
    // Removing one generation deletes its own log and the copy of its stream.
    assert_eq!(
        call(
            &mut tools,
            &owner,
            "session.shell_operation",
            json!([]),
            json!({"operation":"remove","options":{"id":finished[0]}}),
        ),
        json!(true)
    );
    let after = bash_files(&root.0);
    let deleted: Vec<_> = before.iter().filter(|f| !after.contains(f)).collect();
    assert_eq!(deleted.len(), 2, "{deleted:?}");
    let stem = deleted[0].file_name().unwrap().to_str().unwrap().to_owned();
    let stem = stem.split(".log").next().unwrap().to_owned();
    for file in &deleted {
        assert!(
            file.file_name()
                .unwrap()
                .to_str()
                .unwrap()
                .starts_with(&stem),
            "{file:?}"
        );
    }
    // The other live generation and the unrelated file are untouched.
    assert_eq!(after.len(), 2);
    assert_eq!(fs::read(&unrelated).unwrap(), b"keep me");
    // A repeated remove cannot reach another task.
    assert!(matches!(
        tools.call(
            &owner,
            "session.shell_operation",
            args(
                json!([]),
                json!({"operation":"remove","options":{"id":finished[0]}})
            ),
        ),
        Some(HostResult::Error { .. })
    ));
    assert_eq!(bash_files(&root.0), after);
    assert_eq!(
        call(
            &mut tools,
            &owner,
            "session.shell_operation",
            json!([]),
            json!({"operation":"remove","options":{"id":finished[1]}}),
        ),
        json!(true)
    );
    assert!(bash_files(&root.0).is_empty());
    assert_eq!(fs::read(&unrelated).unwrap(), b"keep me");
    // A live shell is refused and keeps its log. Only a terminal one is removed.
    let long = call(
        &mut tools,
        &owner,
        "session.shell",
        json!([]),
        json!({"options":{"command":"while :; do /bin/sleep 1; done"}}),
    );
    let long_handle = json!({"id":long["id"],"token":long["token"]});
    assert!(matches!(
        tools.call(
            &owner,
            "session.shell_operation",
            args(
                json!([]),
                json!({"operation":"remove","options":{"id":long["id"]}})
            ),
        ),
        Some(HostResult::Error { .. })
    ));
    assert_eq!(bash_files(&root.0).len(), 3);
    call(
        &mut tools,
        &owner,
        "session.shell_operation",
        json!([]),
        json!({"handle":long_handle,"operation":"cancel","options":{}}),
    );
    call(
        &mut tools,
        &owner,
        "session.shell_wait",
        json!([]),
        json!({"handles":[long_handle],"timeout":5}),
    );
    assert_eq!(
        call(
            &mut tools,
            &owner,
            "session.shell_operation",
            json!([]),
            json!({"operation":"remove","options":{"id":long["id"]}}),
        ),
        json!(true)
    );
    assert!(bash_files(&root.0).is_empty());
    // A log the host already dropped is gone, not an error.
    let short = call(
        &mut tools,
        &owner,
        "session.shell",
        json!([]),
        json!({"options":{"command":"printf 'first\\n'; exit 3"}}),
    );
    let short_handle = json!({"id":short["id"],"token":short["token"]});
    call(
        &mut tools,
        &owner,
        "session.shell_wait",
        json!([]),
        json!({"handles":[short_handle],"timeout":5}),
    );
    for file in bash_files(&root.0) {
        fs::remove_file(file).unwrap();
    }
    assert_eq!(
        call(
            &mut tools,
            &owner,
            "session.shell_operation",
            json!([]),
            json!({"operation":"remove","options":{"id":short["id"]}}),
        ),
        json!(true)
    );
    assert_eq!(
        call(
            &mut tools,
            &owner,
            "session.shell_operation",
            json!([]),
            json!({"operation":"list","options":{}}),
        ),
        json!([])
    );
    assert_eq!(fs::read(&unrelated).unwrap(), b"keep me");
}

#[test]
fn native_grep_shows_matches_and_listings_once_in_name_order() {
    let root = Scratch::new();
    let repo = root.0.join("ordered");
    // The index groups files by folder: `b.rs` comes before `a/z.rs` there.
    for name in ["b.rs", "a/z.rs", "a/b/c.rs", "a.rs", "a-b/x.rs"] {
        let path = repo.join(name);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, "needle\n").unwrap();
    }
    std::fs::write(repo.join("other.rs"), "nothing\n").unwrap();
    let id = Ids::default();
    let clock = Time(Instant::now());
    let files = NativeFiles::new(&root, &id);
    let search = NativeSearch::new(repo.clone(), &root, &files, &clock).with_global_excludes(None);
    let mut tools = Tools::new(&files, &root, &id).with_search(&search, &clock);
    let client = caller("native");
    let mut shown = |query: Value, mark: &str| -> Vec<String> {
        let spec = json!([{"query": query, "paths": [repo.to_str().unwrap()]}]);
        let value = call(&mut tools, &client, "grep", spec, Value::Null);
        let text = value["__vis_page__"]["text"].as_str().unwrap().to_owned();
        text.lines()
            .skip(1)
            .filter(|line| line.contains(mark))
            .filter_map(|line| line.split(".rs").next())
            .map(|line| {
                line.rsplit("ordered/")
                    .next()
                    .unwrap()
                    .trim_start_matches("~ ")
                    .to_owned()
            })
            .collect()
    };
    let expected = ["a-b/x", "a", "a/b/c", "a/z", "b"];
    assert_eq!(shown(json!(["needle"]), ".rs"), expected);
    let listed = shown(json!(""), "~ ");
    assert_eq!(listed[..5], expected);
    assert_eq!(listed[5..], ["other"]);
}

#[test]
fn a_stop_ends_only_the_shells_that_the_block_awaited() {
    use vis_contract::task::{TaskCancelReason, TaskState};
    use vis_gateway_core::services::WorkCall;
    let root = Scratch::new();
    let ids = Ids::default();
    let clock = Time(Instant::now());
    let launcher = TestLauncher(&root.0);
    let processes = NativeProcesses::new(&launcher, root.0.clone());
    let files = NativeFiles::new(&root, &ids);
    let mut tools = Tools::new(&files, &root, &ids).with_processes(&processes, &clock);
    for id in ["awaited", "background"] {
        call(
            &mut tools,
            &caller("own"),
            "bash",
            json!(["while :; do /bin/sleep 1; done"]),
            json!({"id":id}),
        );
    }
    let tasks = || {
        let list = tools.managed_work("own", WorkCall::Tasks).unwrap();
        assert_schema("gateway", "task_list", &json!(list));
        list.into_tasks()
    };
    let awaited = vec![tasks().remove(0).id, "p99".to_owned()];
    tools
        .managed_work("own", WorkCall::WaiterEnded(awaited))
        .unwrap();
    let deadline = Instant::now() + std::time::Duration::from_secs(5);
    let rows = loop {
        let rows = tasks();
        if rows[0].state == TaskState::Cancelled {
            break rows;
        }
        assert!(
            Instant::now() < deadline,
            "the shell did not stop: {rows:?}"
        );
        std::thread::sleep(std::time::Duration::from_millis(10));
    };
    assert_eq!(rows[0].cancel_reason, Some(TaskCancelReason::Turn));
    assert_eq!(rows[1].state, TaskState::Running);
    assert_eq!(rows[1].cancel_reason, None);
}
