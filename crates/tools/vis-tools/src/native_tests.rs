use super::native::{Launcher, NativeFiles, NativeProcesses, NativeSearch, ShellChild};
use super::tests::{Ids, args, call, caller};
use super::*;
use std::{
    fs::{self, File},
    os::unix::{
        fs::{DirBuilderExt, symlink},
        process::CommandExt,
    },
    path::{Component, Path, PathBuf},
    process::{Command, Stdio},
    sync::atomic::{AtomicU64, Ordering},
    time::{Duration, Instant, SystemTime, UNIX_EPOCH},
};
use vis_core::ports::LocalBoxFuture;
use vis_testkit::assert_schema;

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
    fn sleep(&self, ms: u64) -> LocalBoxFuture<'_, ()> {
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

struct TestLauncher<'a>(&'a Path);
impl Launcher for TestLauncher<'_> {
    fn launch(
        &self,
        _: &Caller,
        request: &ShellRequest,
        output: File,
    ) -> Result<ShellChild, Error> {
        assert_eq!(Path::new(&request.cwd.path), self.0);
        assert!(!request.tty);
        // Test literals only. Never use this launcher in the gateway.
        assert!(matches!(
            request.command.as_str(),
            "printf 'first\\n'; exit 3" | "while :; do /bin/sleep 1; done" | "printf proof"
        ));
        let duplicate = output.try_clone().unwrap();
        Command::new("/bin/bash")
            .arg("-c")
            .arg(&request.command)
            .env_clear()
            .env("HOME", self.0)
            .env("VIS_HOME", self.0)
            .current_dir(self.0)
            .stdin(Stdio::null())
            .stdout(output)
            .stderr(duplicate)
            .process_group(0)
            .spawn()
            .map_err(|e| Error::tool(e.to_string()))
            .and_then(ShellChild::from_group)
    }
}

#[test]
fn package_shell_wait_and_snapshot_require_the_owned_handle() {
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
        "session.bash",
        json!([]),
        json!({"options":{"command":"printf proof"}}),
    );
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
    assert_eq!(finished["snapshot"]["out"], "proof");
    assert!(finished["display"].as_str().unwrap().ends_with("\nproof"));
    let same = call(
        &mut tools,
        &owner,
        "session.shell_operation",
        json!([]),
        snapshot,
    );
    assert_eq!(same, *finished);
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
    let result = &finished["__vis_shell_task__"]["snapshot"];
    assert_schema("shell-result", "shell_result", result);
    assert_eq!(result["status"], "exited");
    assert_eq!(result["exit"], 3);
    assert_eq!(result["out"], "first\n");
    let t = call(
        &mut tools,
        &client,
        "bash",
        json!(["while :; do /bin/sleep 1; done"]),
        json!({"timeout":1}),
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
    let stop = call(&mut tools, &client, "wait", json!([c, 7000]), Value::Null);
    assert_eq!(stop["state"], "cancelled");
    assert_eq!(stop["snapshot"]["timed_out"], false);
    let timer = call(&mut tools, &client, "wait", json!([t, 7000]), Value::Null);
    assert_eq!(timer["snapshot"]["timed_out"], true);
    assert_eq!(timer["snapshot"]["timeout_secs"], 1);
    tools.close();
}
