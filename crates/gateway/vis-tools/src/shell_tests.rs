use super::tests::{Ids, TestPolicy, asked, call, caller, refused};
use super::*;
use serde_json::{Value, json};
use std::sync::atomic::{AtomicBool, AtomicU64, AtomicUsize, Ordering};
use vis_codec::lock::Lock;
use vis_contract::{
    nullable::Nullable,
    runtime::FileErrorKind,
    services::{self, shell::EnvValue},
    shell::{
        Interpreter, ShellRange, ShellResult, ShellStage, ShellStart, ShellStatus, ShellStream,
        ShellText, TaskHandle,
    },
    task::Task,
};
use vis_gateway_core::{
    ports::BoxFuture,
    services::{WorkAnswer, WorkCall},
};
use vis_testkit::assert_schema;

struct Time(AtomicU64);
impl Clock for Time {
    fn wall_ms(&self) -> u64 {
        self.0.load(Ordering::SeqCst)
    }
    fn monotonic_ms(&self) -> u64 {
        self.0.load(Ordering::SeqCst)
    }
    fn sleep(&self, ms: u64) -> BoxFuture<'_, ()> {
        Box::pin(async move {
            self.0.fetch_add(ms, Ordering::SeqCst);
        })
    }
}
struct Fake<'a> {
    clock: &'a Time,
    log: Vec<u8>,
    stdout: Vec<u8>,
    exits_at: u64,
    last_output_at: Lock<Option<u64>>,
    stop: AtomicBool,
    timeout_ms: Lock<Option<u64>>,
    retires: AtomicUsize,
    removal: Lock<Removal>,
    removed: Lock<Vec<String>>,
    gone: AtomicBool,
    unreadable_log: AtomicBool,
    input: Lock<Vec<u8>>,
    has_bridge: bool,
    request: Lock<Option<ShellRequest>>,
    snapshots: AtomicUsize,
    /// The tasks as clients saw them first.
    tasks: Lock<Vec<Task>>,
    ends_read: AtomicUsize,
}
impl Processes for Fake<'_> {
    fn start(&self, _: &Caller, r: &ShellRequest) -> Result<Started, Error> {
        if r.command == "vis-no-jail-profile" {
            return Err(Error::file(
                FileErrorKind::FileNotFoundError,
                "compile profile: missing parent",
            ));
        }
        if r.command == "vis-no-such-program" {
            return Err(Error::file(
                FileErrorKind::FileNotFoundError,
                crate::shell::PROGRAM_NOT_FOUND,
            ));
        }
        self.timeout_ms.set(r.timeout_ms);
        self.request.replace(Some(r.clone()));
        Ok(Started {
            process: "job".into(),
            pid: 9,
            started_at: 0,
            has_bridge: self.has_bridge,
        })
    }
    fn process_state(&self, _: &str) -> Result<ProcessState, Error> {
        if self.gone.load(Ordering::SeqCst) {
            return Err(Error::tool("The host no longer holds this process."));
        }
        let at = self.clock.wall_ms();
        let timed_out = self.timeout_ms.get().is_some_and(|ms| at >= ms);
        let state = if timed_out || self.stop.load(Ordering::SeqCst) {
            ProcessState::Stopped {
                exit: Some(143),
                finished_at: at,
                timed_out,
            }
        } else if at >= self.exits_at {
            ProcessState::Exited {
                exit: 7,
                finished_at: self.exits_at,
            }
        } else {
            ProcessState::Running
        };
        Ok(state)
    }
    fn snapshot(&self, process: &str) -> Result<ProcessSnapshot, Error> {
        self.snapshots.fetch_add(1, Ordering::SeqCst);
        if self.unreadable_log.load(Ordering::SeqCst) {
            return Err(Error::tool("Log unavailable or too large."));
        }
        Ok(ProcessSnapshot {
            state: self.process_state(process)?,
            log: self.log.clone().into(),
            stdout: self.stdout.clone().into(),
            stderr: StreamLog::empty(),
            cpu_ms: None,
            cpu_percent: None,
            rss_bytes: None,
            waiting_for_input: false,
            last_output_at: self.last_output_at.get(),
        })
    }
    fn publish_task(&self, _: &str, task: Task) {
        self.tasks.lock().push(task);
    }
    fn read_end(&self, _: &str) {
        self.ends_read.fetch_add(1, Ordering::SeqCst);
    }
    fn cancel(&self, _: &str, _: crate::shell::Canceller) -> Result<bool, Error> {
        Ok(!self.stop.swap(true, Ordering::SeqCst))
    }
    fn send(&self, _: &str, data: &[u8], last: bool) -> Result<(), Error> {
        assert!(!last, "TTY input must stay open");
        self.input.lock().extend_from_slice(data);
        Ok(())
    }
    fn await_end(&self, _: &[&str], _: &[Signal], ms: u64) {
        self.clock
            .0
            .store(self.clock.wall_ms() + ms, Ordering::SeqCst);
    }
    fn retire(&self, _: &str) {
        self.retires.fetch_add(1, Ordering::SeqCst);
    }
    fn remove(&self, process: &str) -> Result<Removal, Error> {
        self.removed.lock().push(process.into());
        Ok(self.removal.get())
    }
}

/// A result with no output.
pub(super) fn result(id: &str, command: &str, status: ShellStatus) -> ShellResult {
    ShellResult {
        already_running: false,
        attach: None,
        command: command.into(),
        cpu_ms: None,
        cpu_percent: None,
        cwd: "/".into(),
        duration_ms: None,
        exit: None,
        finished_at: None,
        id: id.into(),
        idle_ms: 0,
        keys: None,
        note: None,
        stdout: None,
        stdout_omitted_chars: None,
        stderr: None,
        stderr_omitted_chars: None,
        pid: 9,
        rss_bytes: None,
        shell: Interpreter::Bash,
        stage: ShellStage::Run,
        started_at: 0,
        status,
        timed_out: None,
        timeout_ms: Nullable::Absent,
        uptime_ms: 0,
        waiting_for_input: false,
        op: None,
    }
}

/// Start a command as a session does.
pub(super) fn bash(
    tools: &mut Tools<'_>,
    owner: &Caller,
    command: &str,
    mut options: Value,
) -> Value {
    options["command"] = command.into();
    let service = services::SHELL;
    let task = call(tools, owner, service, json!([options]), Value::Null);
    assert_schema("shell-result", "shell_task", &task);
    task
}

/// The part of a task that a call names it by.
pub(super) fn held(task: &Value) -> Value {
    json!({"id":task["id"],"token":task["token"]})
}

/// Act on a task by its handle.
pub(super) fn operate(
    tools: &mut Tools<'_>,
    owner: &Caller,
    task: &Value,
    operation: &str,
    options: Value,
) -> Value {
    let request = json!([held(task), operation, options]);
    let service = services::SHELL_OPERATION;
    let answer = call(tools, owner, service, request, Value::Null);
    let shape = match operation {
        "snapshot" => "shell_state",
        "read_text" => "shell_text",
        "read_bytes" => "stream_bytes",
        "send" => "shell_result",
        _ => return answer,
    };
    assert_schema("shell-result", shape, &answer);
    answer
}

/// Wait for the end of a task, then look which ended.
pub(super) fn waited(tools: &mut Tools<'_>, owner: &Caller, task: &Value, seconds: f64) -> Value {
    let handle: TaskHandle = serde_json::from_value(held(task)).unwrap();
    let millis = (seconds * 1000.0) as u64;
    crate::shell::await_first(tools, owner, &[handle], millis).unwrap();
    let service = services::SHELL_WAIT;
    let settled = call(tools, owner, service, json!([[held(task)], 0]), Value::Null);
    assert_schema("shell-result", "settled_shells", &settled);
    settled
}

/// The task of a handle as a person sees it.
pub(super) fn task_of(tools: &Tools<'_>, session: &str, handle: &Value) -> Task {
    let call = WorkCall::Task {
        id: handle["id"].as_str().unwrap().into(),
        include_record: false,
    };
    let answer = tools.managed_work(session, call).unwrap();
    assert_schema("gateway", "task_status", &json!(answer));
    let WorkAnswer::Task(status) = answer else {
        panic!("{answer:?}")
    };
    status.task
}

fn rig(clock: &Time, log: Vec<u8>) -> Fake<'_> {
    Fake {
        clock,
        stdout: log.clone(),
        log,
        exits_at: 1500,
        last_output_at: Lock::new(None),
        stop: AtomicBool::new(false),
        timeout_ms: Lock::new(None),
        retires: AtomicUsize::new(0),
        removal: Lock::new(Removal::Gone),
        removed: Lock::new(Vec::new()),
        gone: AtomicBool::new(false),
        unreadable_log: AtomicBool::new(false),
        input: Lock::new(Vec::new()),
        has_bridge: false,
        request: Lock::new(None),
        snapshots: AtomicUsize::new(0),
        tasks: Lock::new(Vec::new()),
        ends_read: AtomicUsize::new(0),
    }
}

fn part(raw: &[u8], offset: u64, limit: u64) -> ShellText {
    let mut range = ShellRange::new(ShellStream::Stdout);
    (range.offset, range.limit) = (Some(offset), Some(limit));
    shell_log::part(&raw.to_vec().into(), &range).unwrap()
}

#[test]
fn terminal_log_keeps_the_last_frame_and_tracks_escape_state_across_parts() {
    let text =
        b"\x1b[?1h\x1b=first longer\rlast\x08\x1b[m\r\n\r\x1b[K\x1b[?1l\x1b>--- status ---\r";
    let shown = shell_log::bounded(&text.to_vec().into()).unwrap();
    assert_eq!(shown, ("last\n--- status ---".into(), 0));
    let raw = b"\x1b]title\x1b\\shown";
    assert!(part(raw, 0, 4).text.is_empty() && part(raw, 4, 4).text.is_empty());
    assert_eq!(part(raw, 8, 100).text, "shown");
    assert_eq!(part(raw, 4, 100).text, "shown");
}

#[test]
fn shell_result_is_bounded_without_limiting_text_reads() {
    let raw = format!(
        "head {} tail",
        "x".repeat(vis_gateway_core::tool_output::MAX_INLINE_BYTES)
    );
    let (output, omitted) = shell_log::bounded(&raw.clone().into_bytes().into()).unwrap();
    assert!(output.len() <= vis_gateway_core::tool_output::MAX_INLINE_BYTES && omitted > 0);
    assert!(output.starts_with("head ") && output.ends_with(" tail"));
    let first = part(raw.as_bytes(), 0, 8);
    assert_eq!((first.text.as_str(), first.next), ("head xxx", 8));
    assert_eq!(first.size, raw.len() as u64);
}

#[test]
fn a_long_log_needs_little_memory_and_no_place_of_a_part_shows() {
    use vis_testkit::heap;
    // Each round moves the codes and the wide characters over the border of a part.
    let row = "\u{1b}[32m─ zażółć\u{1b}[0m 🪵\rthe line\u{9b}K stays\r\n";
    for shift in 0..row.len() {
        let mut raw = "x".repeat(shift);
        raw.push('\n');
        let count = 900_000 / row.len();
        raw.push_str(&row.repeat(count));
        let log = raw.into_bytes().into();
        let (shown, used) = heap::used(|| shell_log::bounded(&log).unwrap());
        let whole = format!(
            "{}\n{}",
            "x".repeat(shift),
            "the line stays\n".repeat(count)
        );
        let (text, omitted) = vis_gateway_core::tool_output::inline(&whole);
        assert_eq!(shown, (text.into_owned(), omitted), "{shift}");
        assert!(used.bytes < 1024 * 1024, "{used:?}");
    }
}

#[test]
fn a_long_log_is_read_at_both_ends_only() {
    let raw = format!("first\n{}last\n", "middle\n".repeat(1 << 20));
    let len = raw.len();
    let (text, omitted) = shell_log::bounded(&raw.into_bytes().into()).unwrap();
    assert!(text.len() <= vis_gateway_core::tool_output::MAX_INLINE_BYTES);
    assert!(text.starts_with("first\n") && text.ends_with("middle\nlast\n"));
    assert!(omitted > len - 70_000 && omitted < len, "{omitted}/{len}");
}

#[test]
fn a_long_log_is_named_and_read_in_parts() {
    use super::tests::TestFile;
    let owner = caller("owner");
    let clock = Time(AtomicU64::new(0));
    let log = format!("{}the end\n", "line\n".repeat(400_000)).into_bytes();
    let mut processes = rig(&clock, log);
    processes.exits_at = 0;
    let file = TestFile(Lock::new(Vec::new()), None);
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_processes(&processes, &clock);
    let task = bash(&mut tools, &owner, "job", json!({}));
    let ended = waited(&mut tools, &owner, &task, 1.0);
    let result = &ended["finished"][0]["snapshot"];
    assert_eq!(result["exit"], 7);
    let stdout = result["stdout"].as_str().unwrap();
    assert!(stdout.ends_with("line\nthe end\n"));
    assert_eq!(result["note"], "Output: 2.0 MB.");
    // A part stops below the limit of the wire. The parts together are the whole text.
    let (mut text, mut offset) = (String::new(), 0);
    loop {
        let options = json!({"stream":"stdout","offset":offset,"limit":10_000_000});
        let part = operate(&mut tools, &owner, &task, "read_text", options);
        assert!(part.to_string().len() <= 1024 * 1024);
        text.push_str(part["text"].as_str().unwrap());
        offset = part["next"].as_u64().unwrap();
        if part["next"] == part["size"] {
            break;
        }
    }
    assert_eq!(text, format!("{}the end\n", "line\n".repeat(400_000)));
}

#[test]
fn a_part_never_cuts_a_character() {
    let raw = "zażółć gęślą\n".as_bytes();
    let read = |offset, limit| {
        let part = part(raw, offset, limit);
        (part.text, part.next)
    };
    assert_eq!(read(0, 5), ("zaż".into(), 4));
    assert_eq!(read(3, 6), ("ół".into(), 8));
    assert_eq!(read(4, 1), ("ół".into(), 8));
    assert_eq!(read(1_000_000, 5), (String::new(), 20));
    let (mut text, mut offset) = (String::new(), 0);
    while offset < 20 {
        let (piece, next) = read(offset, 4);
        text.push_str(&piece);
        offset = next;
    }
    assert_eq!(text.as_bytes(), raw);
}

#[test]
fn task_lifecycle_checks_capability_schema_and_timeout() {
    use super::tests::TestFile;
    let owner = caller("owner");
    let other = caller("other");
    for (options, status) in [(json!({}), "exited"), (json!({"timeout":1}), "stopped")] {
        let id = Ids::default();
        let clock = Time(AtomicU64::new(0));
        let processes = rig(&clock, b"one\ntwo\n".to_vec());
        let file = TestFile(Lock::new(Vec::new()), None);
        let mut tools = Tools::new(&file, &TestPolicy, &id).with_processes(&processes, &clock);
        let start = bash(&mut tools, &owner, "test", options);
        assert_eq!(start["id"], "p1");
        assert_eq!(start["snapshot"]["attach"], Value::Null);
        assert_schema("shell-result", "shell_result", &start["snapshot"]);
        let look = json!([held(&start), "snapshot", {}]);
        let service = services::SHELL_OPERATION;
        refused(&mut tools, &other, service, look, Value::Null);
        // The look gives the output of an ended process only, so a running one is not read.
        let before = processes.snapshots.load(Ordering::SeqCst);
        let v = waited(&mut tools, &owner, &start, 0.01);
        assert_eq!(v, json!({"done":[],"pending":[0],"finished":[]}));
        assert_eq!(processes.snapshots.load(Ordering::SeqCst), before);
        assert!(!processes.stop.load(Ordering::SeqCst));
        let join = json!([{"command":"test","id":start["snapshot"]["id"]}]);
        let again = call(&mut tools, &owner, services::SHELL, join, Value::Null);
        assert_eq!(again["snapshot"]["already_running"], true);
        assert_eq!(again["id"], start["id"]);
        // A wait polls the state and reads the logs once, not on every poll.
        let before = processes.snapshots.load(Ordering::SeqCst);
        let v = waited(&mut tools, &owner, &start, 2.0);
        assert_eq!(processes.snapshots.load(Ordering::SeqCst) - before, 1);
        assert_eq!(v["done"], json!([0]));
        let ended = &v["finished"][0]["snapshot"];
        assert_schema("shell-result", "shell_result", ended);
        assert_eq!(ended["status"], status);
        assert_eq!(ended["timed_out"], status == "stopped");
        tools.close();
        assert_eq!(processes.retires.load(Ordering::SeqCst), 1);
    }
}

// Regression, session 05d20c66: js.run_tests and js.check ran in parallel through one
// Bash wrapper. The second start attached to the first process, so vitest never ran.
#[test]
fn a_start_with_other_words_or_env_does_not_attach_to_a_running_task() {
    use super::tests::TestFile;
    use vis_gateway_core::services::ShellCall;
    let owner = caller("owner");
    let id = Ids::default();
    let clock = Time(AtomicU64::new(0));
    let processes = rig(&clock, b"one\n".to_vec());
    let file = TestFile(Lock::new(Vec::new()), None);
    let mut tools = Tools::new(&file, &TestPolicy, &id).with_processes(&processes, &clock);
    let mut run = |word: &str, env: Option<&str>| {
        let start = ShellStart {
            args: vec![word.into()],
            env: env.map(|out| [("OUT".into(), Some(out.into()))].into()),
            ..ShellStart::new("vis_run")
        };
        json!(
            tools
                .sdk_shell(&owner, ShellCall::Start(start), [])
                .unwrap()
        )
    };
    let first = run("tsc", None);
    let words = run("vitest", None);
    assert_ne!(words["id"], first["id"]);
    let env = run("tsc", Some("/b"));
    assert_ne!(env["id"], first["id"]);
    let same = run("tsc", None);
    assert_eq!(same["id"], first["id"]);
    tools.close();
}

#[test]
fn private_binary_shell_operations() {
    use super::tests::TestFile;
    let id = Ids::default();
    let clock = Time(AtomicU64::new(0));
    let mut process = rig(&clock, Vec::new());
    process.stdout = vec![0xff; 65537];
    let owner = caller("binary");
    let file = TestFile(Lock::new(Vec::new()), None);
    let mut tools = Tools::new(&file, &TestPolicy, &id).with_processes(&process, &clock);
    let started = bash(&mut tools, &owner, "test", json!({"is_stdin_open":true}));
    let service = services::SHELL_OPERATION;
    let read = json!({"stream":"stdout","offset":0});
    let foreign = json!([held(&started), "read_bytes", read]);
    refused(&mut tools, &caller("other"), service, foreign, Value::Null);
    let huge = "AAAA".repeat(21846);
    for (operation, options) in [
        ("read_bytes", json!({"stream":"stdout","offset":-1})),
        ("read_bytes", json!({"stream":"stdout","offset":65538})),
        ("read_bytes", json!({"stream":"other","offset":0})),
        ("send", json!({"data":{"base64":"?"}})),
        ("send", json!({"data":{"base64":huge}})),
    ] {
        let bad = json!([held(&started), operation, options]);
        refused(&mut tools, &owner, service, bad, Value::Null);
    }
    let mut ask = |operation, options| operate(&mut tools, &owner, &started, operation, options);
    ask("send", json!({"data":{"base64":"AP8="}}));
    assert_eq!(process.input.lock().as_slice(), &[0, 255]);
    assert_eq!(
        ask("read_bytes", json!({"stream":"stderr","offset":0})),
        json!({"base64":"","next":0,"eof":false})
    );
    clock.0.store(process.exits_at, Ordering::SeqCst);
    let page = ask("read_bytes", read);
    assert_eq!(page["next"], 65536);
    assert_eq!(page["eof"], false);
    assert_eq!(
        ask("read_bytes", json!({"stream":"stdout","offset":65536})),
        json!({"base64":"/w==","next":65537,"eof":true})
    );
}

#[test]
fn send_defaults_to_enter_and_labels_control_keys() {
    use super::tests::TestFile;
    let id = Ids::default();
    let clock = Time(AtomicU64::new(0));
    let process = rig(&clock, Vec::new());
    let owner = caller("send");
    let file = TestFile(Lock::new(Vec::new()), None);
    let mut tools = Tools::new(&file, &TestPolicy, &id).with_processes(&process, &clock);
    let started = bash(&mut tools, &owner, "test", json!({"is_tty":true}));
    let mut send = |options| operate(&mut tools, &owner, &started, "send", options);
    let sent = send(json!({"text":"y\u{3}"}));
    assert_schema("shell-result", "shell_result", &sent);
    assert_eq!(sent["keys"], "\"y\" C-c ↵");
    assert_eq!(process.input.lock().as_slice(), b"y\x03\n");
    let sent = send(json!({"text":"n","is_enter":false,"is_last":true}));
    assert_eq!(sent["keys"], "\"n\"");
    assert_eq!(process.input.lock().as_slice(), b"y\x03\nn");
}

#[test]
fn bash_takes_stdin_bytes_a_terminal_flag_and_words() {
    use super::tests::TestFile;
    let id = Ids::default();
    let clock = Time(AtomicU64::new(0));
    let process = rig(&clock, Vec::new());
    let owner = caller("stdin");
    let file = TestFile(Lock::new(Vec::new()), None);
    let mut tools = Tools::new(&file, &TestPolicy, &id).with_processes(&process, &clock);
    let refused = |tools: &mut Tools<'_>, options: Value| {
        let service = services::SHELL;
        refused(tools, &owner, service, json!([options]), Value::Null).message
    };
    let cat = |mut options: Value| {
        options["command"] = "cat".into();
        options
    };
    for bad in [
        json!({"stdin": {"base64": "%%"}}),
        json!({"stdin": 3}),
        json!({"inherit_env": "no"}),
        json!({"inherit_env": null}),
        json!({"start_new_session": null}),
        json!({"start_new_session": 1}),
        json!({"is_tty": "yes"}),
        json!({"is_stdin_open": "yes"}),
        json!({"args": ["ok", 1]}),
    ] {
        assert!(
            refused(&mut tools, cat(bad.clone())).contains("bash"),
            "{bad}"
        );
        assert!(process.request.lock().is_none(), "{bad}");
    }
    let options =
        json!({"stdin": {"base64": "AP8K"}, "args": ["a b", "$x"], "start_new_session": true});
    let started = bash(&mut tools, &owner, "cat", options);
    let request = process.request.lock().clone().unwrap();
    assert_eq!(request.stdin.as_deref(), Some(&b"\0\xff\n"[..]));
    assert_eq!(request.args, ["a b", "$x"]);
    assert_eq!(request.environment, crate::ShellEnvironment::Inherit);
    assert_eq!(request.session, ShellSession::New);
    assert!(!request.tty);
    let send = asked(
        services::SHELL_OPERATION,
        json!([held(&started), "send", {"text": "y"}]),
        Value::Null,
    );
    let error = tools.call(&owner, send).unwrap_err();
    assert!(error.message.contains("stdin is closed"));
    assert!(process.input.lock().is_empty());
    let options =
        json!({"stdin": "x\n", "is_tty": true, "inherit_env": false, "env": {"FOO": "bar"}});
    bash(&mut tools, &owner, "read x", options);
    let request = process.request.lock().clone().unwrap();
    assert_eq!(request.stdin.as_deref(), Some(&b"x\n"[..]));
    assert_eq!(request.environment, crate::ShellEnvironment::Replace);
    assert_eq!(request.session, ShellSession::Default);
    assert_eq!(request.env["FOO"], EnvValue::Text("bar".into()));
    assert!(request.tty && request.args.is_empty());
}

#[test]
fn bash_checks_launch_ops_and_pass_fds() {
    use super::tests::TestFile;
    use vis_contract::shell::{LaunchOp, Rlimit};
    let id = Ids::default();
    let clock = Time(AtomicU64::new(0));
    let process = rig(&clock, Vec::new());
    let owner = caller("launch");
    let file = TestFile(Lock::new(Vec::new()), None);
    let mut tools = Tools::new(&file, &TestPolicy, &id).with_processes(&process, &clock);
    let many_ops: Vec<_> = (0..17).map(|_| json!({"op": "setpgid"})).collect();
    let many_fds: Vec<_> = (3..68).collect();
    for bad in [
        json!({"launch_ops": {"op": "setpgid"}}),
        json!({"launch_ops": [{"op": "fork"}]}),
        json!({"launch_ops": [{"op": "setpgid", "value": 1}]}),
        json!({"launch_ops": [{"op": "umask"}]}),
        json!({"launch_ops": [{"op": "umask", "value": 512}]}),
        json!({"launch_ops": [{"op": "nice", "value": 0}]}),
        json!({"launch_ops": [{"op": "nice", "value": 20}]}),
        json!({"launch_ops": [{"op": "reset_signal", "signal": 0}]}),
        json!({"launch_ops": [{"op": "setrlimit", "resource": "rss", "soft": 1, "hard": 1}]}),
        json!({"launch_ops": [{"op": "setrlimit", "resource": "core", "soft": 2, "hard": 1}]}),
        json!({"launch_ops": [{"op": "setrlimit", "resource": "core", "soft": -1, "hard": 1}]}),
        json!({"launch_ops": [{"op": "setrlimit", "resource": "core", "soft": 1}]}),
        json!({"launch_ops": [{"op": "setpgid"}], "is_tty": true}),
        json!({"launch_ops": many_ops}),
        json!({"pass_fds": [0]}),
        json!({"pass_fds": [2]}),
        json!({"pass_fds": [4, 3]}),
        json!({"pass_fds": [3, 3]}),
        json!({"pass_fds": ["3"]}),
        json!({"pass_fds": many_fds}),
    ] {
        let mut options = bad.clone();
        options["command"] = "cat".into();
        let service = services::SHELL;
        refused(&mut tools, &owner, service, json!([options]), Value::Null);
        assert!(process.request.lock().is_none(), "{bad}");
    }
    bash(
        &mut tools,
        &owner,
        "cat",
        json!({"launch_ops": [
            {"op": "setpgid"},
            {"op": "umask", "value": 0o22},
            {"op": "nice", "value": 5},
            {"op": "setrlimit", "resource": "nofile", "soft": 64, "hard": null},
            {"op": "reset_signal", "signal": 13}
        ], "pass_fds": [3, 9]}),
    );
    let request = process.request.lock().clone().unwrap();
    assert_eq!(
        request.launch_ops,
        [
            LaunchOp::Setpgid {},
            LaunchOp::Umask { value: 0o22 },
            LaunchOp::Nice { value: 5 },
            LaunchOp::Setrlimit {
                resource: Rlimit::Nofile,
                soft: Some(64),
                hard: None
            },
            LaunchOp::ResetSignal { signal: 13 },
        ]
    );
    assert_eq!(request.pass_fds, [3, 9]);
}

#[test]
fn shell_sdk_uses_the_admitted_generation_and_different_origin_does_not_attach() {
    use super::tests::TestFile;
    use vis_gateway_core::services::{ShellCall, ShellReply};
    let id = Ids::default();
    let clock = Time(AtomicU64::new(0));
    let process = rig(&clock, b"one\ntwo\n".to_vec());
    let owner = caller("extension");
    let file = TestFile(Lock::new(Vec::new()), None);
    let mut tools = Tools::new(&file, &TestPolicy, &id).with_processes(&process, &clock);
    let first = tools
        .sdk_shell(
            &owner,
            ShellCall::Start(ShellStart {
                id: Some("demo".into()),
                is_jailed: true,
                ..ShellStart::new("FOO=1 /bin/tool run")
            }),
            [],
        )
        .unwrap();
    let ShellReply::Process(first) = first else {
        panic!("a start answers with its process");
    };
    assert_eq!(first.name, "demo");
    let refusal = tools
        .sdk_shell(
            &owner,
            ShellCall::Start(ShellStart {
                id: Some("demo".into()),
                ..ShellStart::new("FOO=1 /bin/tool run")
            }),
            [],
        )
        .unwrap_err();
    assert!(format!("{refusal:?}").contains("different trust origin"));
    let task = first.result.id;
    let result = tools
        .sdk_shell(
            &owner,
            ShellCall::Read {
                id: task.clone(),
                wait_ms: 1800,
            },
            [],
        )
        .unwrap();
    assert_eq!(json!(result)["exit"], 7);
    for (stream, text) in [
        (ShellStream::Stdout, "one\ntwo\n"),
        (ShellStream::Stderr, ""),
    ] {
        let (id, range) = (task.clone(), ShellRange::new(stream));
        let part = tools
            .sdk_shell(&owner, ShellCall::Output { id, range }, [])
            .unwrap();
        let part = json!(part);
        assert_schema("gateway", "shell_text", &part);
        assert_eq!(part["text"], text);
    }
}

#[test]
fn sdk_shell_missing_cwd_is_public() {
    use super::tests::TestFile;
    use vis_gateway_core::services::ShellCall;
    struct MissingCwd;
    impl Policy for MissingCwd {
        fn admit(&self, _: &Caller) -> Result<(), Error> {
            Ok(())
        }
        fn path(&self, _: &Caller, _: Access, _: &str) -> Result<PathGrant, Error> {
            Err(Error::file(
                FileErrorKind::FileNotFoundError,
                "Cannot find /private/fixture",
            ))
        }
    }
    let id = Ids::default();
    let clock = Time(AtomicU64::new(0));
    let process = rig(&clock, vec![]);
    let file = TestFile(Lock::new(Vec::new()), None);
    let mut tools = Tools::new(&file, &MissingCwd, &id).with_processes(&process, &clock);
    let error = tools
        .sdk_shell(
            &caller("owner"),
            ShellCall::Start(ShellStart {
                cwd: Some("private/fixture".into()),
                is_jailed: true,
                ..ShellStart::new("true")
            }),
            [],
        )
        .unwrap_err();
    assert_eq!(error.status, 400);
    let body = error.envelope();
    assert_schema("gateway", "error_response", &body);
    assert_eq!(
        body,
        json!({"error":{"message":"Shell cwd does not exist.","is_public":true,"type":"shell-cwd-not-found"}})
    );
}

// E2E report: py.check said "Shell cwd does not exist." when a program was missing.
#[test]
fn sdk_shell_missing_program_names_the_program() {
    use super::tests::TestFile;
    use vis_gateway_core::services::ShellCall;
    let id = Ids::default();
    let clock = Time(AtomicU64::new(0));
    let process = rig(&clock, vec![]);
    let file = TestFile(Lock::new(Vec::new()), None);
    let mut tools =
        Tools::new(&file, &super::tests::TestPolicy, &id).with_processes(&process, &clock);
    let start = ShellStart::new("vis-no-such-program");
    let error = tools
        .sdk_shell(&caller("owner"), ShellCall::Start(start), [])
        .unwrap_err();
    let body = error.envelope();
    assert_schema("gateway", "error_response", &body);
    assert_eq!(
        body,
        json!({"error":{"message":"Shell program was not found: vis-no-such-program","is_public":true,"type":"shell-program-not-found"}})
    );
}

// E2E report: a jail profile error said "Shell cwd does not exist." without a cwd.
#[test]
fn sdk_shell_launch_failure_keeps_its_message() {
    use super::tests::TestFile;
    use vis_gateway_core::services::ShellCall;
    let id = Ids::default();
    let clock = Time(AtomicU64::new(0));
    let process = rig(&clock, vec![]);
    let file = TestFile(Lock::new(Vec::new()), None);
    let mut tools =
        Tools::new(&file, &super::tests::TestPolicy, &id).with_processes(&process, &clock);
    let start = ShellStart::new("vis-no-jail-profile");
    let error = tools
        .sdk_shell(&caller("owner"), ShellCall::Start(start), [])
        .unwrap_err();
    assert_eq!(
        error.envelope(),
        json!({"error":{"message":"The Shell process could not start: compile profile: missing parent","is_public":true,"type":"invalid-request"}})
    );
}

#[test]
fn sdk_shell_start_reports_the_current_snapshot() {
    use super::tests::TestFile;
    use vis_gateway_core::services::ShellCall;
    let id = Ids::default();
    let clock = Time(AtomicU64::new(20));
    let mut process = rig(&clock, b"ready\n".to_vec());
    process.has_bridge = true;
    let owner = caller("extension");
    let file = TestFile(Lock::new(Vec::new()), None);
    let mut tools = Tools::new(&file, &TestPolicy, &id).with_processes(&process, &clock);
    let start = |id: &str| {
        ShellCall::Start(ShellStart {
            id: Some(id.into()),
            is_jailed: true,
            ..ShellStart::new("printf ready")
        })
    };

    let live = json!(tools.sdk_shell(&owner, start("live"), []).unwrap());
    assert_schema("gateway", "sdk_shell", &live);
    assert_eq!(live["id"], "p1");
    assert_eq!(live["status"], "running");
    // A running process has more text later, so its state has no text.
    assert!(live.get("stdout").is_none() && live.get("stderr").is_none());
    assert_eq!(live["duration_ms"], 20);
    assert_eq!(live["attach"], "vis-agent extension bash attach live");

    clock.0.store(1500, Ordering::SeqCst);
    let done = json!(tools.sdk_shell(&owner, start("done"), []).unwrap());
    assert_schema("gateway", "sdk_shell", &done);
    assert_eq!(done["id"], "p2");
    assert_eq!(done["status"], "exited");
    assert_eq!(done["exit"], 7);
    assert_eq!(done["stdout"], "ready\n");
    assert!(done["attach"].is_null());
}

#[test]
fn shell_task_names_the_tool_without_exposing_its_arguments() {
    use super::tests::TestFile;
    use vis_gateway_core::services::ShellCall;
    let owner = caller("extension");
    let clock = Time(AtomicU64::new(0));
    let processes = rig(&clock, Vec::new());
    let file = TestFile(Lock::new(Vec::new()), None);
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_processes(&processes, &clock);
    let mut start = ShellStart::new(r#"exec >"$VIS_LANG_OUT" 2>"$VIS_LANG_ERR";"#);
    start.args = vec!["/bin/cargo".into(), "test".into(), "--private".into()];
    start.env = Some(
        [
            ("VIS_LANG_OUT".into(), Some("out".into())),
            ("VIS_LANG_ERR".into(), Some("err".into())),
        ]
        .into(),
    );
    tools
        .sdk_shell(&owner, ShellCall::Start(start), [])
        .unwrap();
    let label = processes.tasks.lock().remove(0).label;
    assert_eq!(label.as_deref(), Some("cargo"));
}

#[test]
fn shell_task_names_the_repl_without_exposing_its_arguments() {
    use super::tests::TestFile;
    use vis_gateway_core::services::ShellCall;
    let owner = caller("extension");
    let clock = Time(AtomicU64::new(0));
    let processes = rig(&clock, Vec::new());
    let file = TestFile(Lock::new(Vec::new()), None);
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_processes(&processes, &clock);
    let mut start = ShellStart::new("exec");
    start.args = vec!["/bin/node".into(), "/private/driver.mjs".into()];
    start.env = Some([("VIS_LANG_RENDEZVOUS".into(), Some("/private".into()))].into());
    tools
        .sdk_shell(&owner, ShellCall::Start(start), [])
        .unwrap();
    let label = processes.tasks.lock().remove(0).label;
    assert_eq!(label.as_deref(), Some("Node.js REPL"));
}

#[test]
fn managed_resources_and_tasks_share_the_session_process() {
    use super::tests::TestFile;
    let owner = caller("owner");
    let clock = Time(AtomicU64::new(0));
    let processes = rig(&clock, b"one\r\ntwo\r\n".to_vec());
    let file = TestFile(Lock::new(Vec::new()), None);
    let id = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &id).with_processes(&processes, &clock);
    let start = bash(&mut tools, &owner, "\u{1b}test", json!({"id":"resource"}));
    let id = start["id"].as_str().unwrap().to_owned();
    let work = |request| json!(tools.managed_work(&owner.session, request).unwrap());
    let list = json!({"tasks":*processes.tasks.lock()});
    assert_schema("gateway", "task_list", &list);
    assert_eq!(list["tasks"][0]["id"], id);
    assert_eq!(list["tasks"][0]["label"], "test");
    let resources = work(WorkCall::Resources);
    assert_schema("gateway", "session_resources", &resources);
    assert_eq!(resources["resources"][0]["id"], "resource");
    let resource_log = work(WorkCall::ResourceLogs("resource".into()));
    assert_schema("gateway", "session_resource_logs", &resource_log);
    assert_eq!(resource_log["lines"], json!(["one", "two"]));
    assert_eq!(
        tools
            .managed_work("another-session", WorkCall::Resources)
            .unwrap(),
        WorkAnswer::resources(Vec::new())
    );
    assert!(
        tools
            .managed_work("another-session", WorkCall::TaskCancel(id.clone()))
            .is_err()
    );
    assert!(!processes.stop.load(Ordering::SeqCst));
    assert_eq!(
        work(WorkCall::TaskAcknowledge(id.clone())),
        json!({"acknowledged":false})
    );
    let stop = work(WorkCall::ResourceStop("resource".into()));
    assert_schema("gateway", "session_resource_stop", &stop);
    assert_eq!(stop["result"], "stopped");
    assert!(processes.stop.load(Ordering::SeqCst));
    let row = work(WorkCall::Task {
        id: id.clone(),
        include_record: true,
    });
    assert_schema("gateway", "task_status", &row);
    assert_eq!(row["task"]["state"], "cancelled");
    assert_eq!(row["task"]["cancel_reason"], "person");
    let cancel = work(WorkCall::TaskCancel(id.clone()));
    assert_schema("gateway", "task_cancel", &cancel);
    assert_eq!(cancel, json!({"requested":false,"reason":"already_ended"}));
    let task_log = work(WorkCall::TaskLog(id.clone()));
    assert_schema("gateway", "task_log", &task_log);
    assert_eq!(task_log, resource_log);
    assert_eq!(processes.ends_read.load(Ordering::SeqCst), 0);
    assert_eq!(
        work(WorkCall::TaskAcknowledge(id)),
        json!({"acknowledged":true})
    );
    assert_eq!(processes.ends_read.load(Ordering::SeqCst), 1);
    // The agent learns who stopped it.
    let read = operate(&mut tools, &owner, &start, "snapshot", json!({}));
    assert_eq!(read["snapshot"]["status"], "stopped");
    assert_eq!(read["snapshot"]["note"], "The person stopped this command.");
    assert_eq!(processes.ends_read.load(Ordering::SeqCst), 2);
}

#[test]
fn owner_ended_stops_only_its_live_shells_and_keeps_the_task() {
    use super::tests::TestFile;
    use vis_contract::task::{TaskCancelReason, TaskState};
    let owner = caller("child");
    let clock = Time(AtomicU64::new(0));
    let processes = rig(&clock, b"ready\n".to_vec());
    let file = TestFile(Lock::new(Vec::new()), None);
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_processes(&processes, &clock);
    let handle = bash(&mut tools, &owner, "sleep 600", json!({"id":"long"}));
    tools.managed_work("leader", WorkCall::OwnerEnded).unwrap();
    assert!(!processes.stop.load(Ordering::SeqCst));
    tools
        .managed_work(&owner.session, WorkCall::OwnerEnded)
        .unwrap();
    assert!(processes.stop.load(Ordering::SeqCst));
    let task = task_of(&tools, &owner.session, &handle);
    assert_eq!(task.state, TaskState::Cancelled);
    assert_eq!(task.cancel_reason, Some(TaskCancelReason::OwnerEnded));
    assert!(task.ended_at.is_some());
    tools
        .managed_work(&owner.session, WorkCall::OwnerEnded)
        .unwrap();
    assert_eq!(task_of(&tools, &owner.session, &handle), task);
}

#[test]
fn shell_context_tracks_a_long_task_without_exposing_inputs() {
    use super::tests::TestFile;
    let owner = caller("owner");
    let clock = Time(AtomicU64::new(0));
    let mut processes = rig(&clock, b"onetwo".to_vec());
    processes.exits_at = 80_000;
    processes.last_output_at.set(Some(500));
    let file = TestFile(Lock::new(Vec::new()), None);
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_processes(&processes, &clock);
    let command = "x".repeat(125);
    let handle = bash(
        &mut tools,
        &owner,
        &command,
        json!({
            "stdin":"private input","args":["private arg"],"is_tty":true,
        }),
    );
    let view = super::shell::context::collect;
    clock.0.store(29_999, Ordering::SeqCst);
    let early = view(&tools, "owner").running;
    assert_eq!(early[0].id, "p1");
    assert!(!early[0].prompt);
    clock.0.store(30_000, Ordering::SeqCst);
    let running = view(&tools, "owner").running;
    assert_eq!(running[0].id, "p1");
    assert!(running[0].prompt);
    assert_eq!(
        json!(running[0].shell),
        json!({
            "command":"x".repeat(120), "shell":if cfg!(windows) { "pwsh" } else { "bash" }, "started_at":0,
            "uptime_ms":30_000, "idle_ms":0, "new_bytes":6, "is_tty":true,
        })
    );
    assert_eq!(view(&tools, "other").running.len(), 0);
    let snap = operate(&mut tools, &owner, &handle, "snapshot", json!({}))["snapshot"].take();
    assert_schema("shell-result", "shell_result", &snap);
    assert_eq!(snap["idle_ms"], 29_500);
    assert_eq!(snap["waiting_for_input"], false);
    let options = json!({"stream":"stdout","offset":0,"limit":4});
    let part = operate(&mut tools, &owner, &handle, "read_text", options);
    assert_eq!(part["next"], 4);
    assert_eq!(view(&tools, "owner").running[0].shell.new_bytes, 2);
    clock.0.store(60_500, Ordering::SeqCst);
    let shell = view(&tools, "owner").running.remove(0).shell;
    assert_eq!((shell.uptime_ms, shell.idle_ms), (60_000, 60_000));
    tools.managed_work("owner", WorkCall::OwnerEnded).unwrap();
    let closed = view(&tools, "owner");
    assert!(closed.running.is_empty());
    assert_eq!(closed.finished, [("p1".into(), Some(143))].into());
    assert!(view(&tools, "owner").finished.is_empty());
}

#[test]
fn shell_context_reports_a_long_exit_even_if_never_listed() {
    use super::shell::context::collect;
    use super::tests::TestFile;
    for (finished_at, expect_notice) in [(29_999, false), (30_000, true)] {
        let owner = caller("owner");
        let clock = Time(AtomicU64::new(0));
        let log = (0..30).map(|i| format!("line {i}\n")).collect::<String>();
        let mut processes = rig(&clock, log.into_bytes());
        processes.exits_at = finished_at;
        let file = TestFile(Lock::new(Vec::new()), None);
        let ids = Ids::default();
        let mut tools = Tools::new(&file, &TestPolicy, &ids).with_processes(&processes, &clock);
        let task = bash(&mut tools, &owner, "test", json!({}));
        waited(&mut tools, &owner, &task, 60.0);
        assert!(clock.wall_ms() >= finished_at);
        let answer = collect(&tools, "owner");
        assert!(answer.running.is_empty());
        if expect_notice {
            assert_eq!(answer.finished, [("p1".into(), Some(7))].into());
        } else {
            assert!(answer.finished.is_empty());
        }
        assert!(collect(&tools, "owner").finished.is_empty());
    }
}

fn answered(tools: &mut Tools<'_>, who: &Caller, operation: &str, options: Value) -> Value {
    let request = json!({"operation":operation,"options":options});
    let service = services::SHELL_OPERATION;
    let answer = call(tools, who, service, json!([]), request);
    match operation {
        "get" => assert_schema("shell-result", "shell_task", &answer),
        "list" => {
            // Without a summary, each row is only the ID of a shell.
            for row in answer.as_array().unwrap() {
                if !row.is_string() {
                    assert_schema("shell-result", "listed_shell", row);
                }
            }
        }
        _ => {}
    }
    answer
}

fn is_refused(tools: &mut Tools<'_>, who: &Caller, operation: &str, options: Value) -> bool {
    let request = json!({"operation":operation,"options":options});
    let service = services::SHELL_OPERATION;
    tools.call(who, asked(service, json!([]), request)).is_err()
}

/// A caller in the same session but another namespace, as an extension actor has.
fn extension(owner: &str) -> Caller {
    Caller {
        session: owner.into(),
        namespace: Namespace("extension".into()),
        call: Some(CallId("block".into())),
    }
}

#[test]
fn shell_list_filters_before_paging_without_consuming_exits() {
    use super::tests::TestFile;
    let owner = caller("owner");
    let clock = Time(AtomicU64::new(0));
    let mut processes = rig(&clock, b"private".to_vec());
    processes.exits_at = 30_000;
    let file = TestFile(Lock::new(Vec::new()), None);
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_processes(&processes, &clock);
    for command in ["first", "second"] {
        bash(&mut tools, &owner, command, json!({}));
    }
    clock.0.store(30_000, Ordering::SeqCst);
    assert_eq!(
        answered(&mut tools, &owner, "list", json!({"status":"running"})),
        json!([])
    );
    assert_eq!(
        answered(
            &mut tools,
            &owner,
            "list",
            json!({"status":"finished","limit":1,"summary":true})
        ),
        json!([{"id":"p1","status":"finished","started_at":0,"exit":7}])
    );
    assert_eq!(
        super::shell::context::collect(&tools, "owner")
            .finished
            .len(),
        2
    );
    assert_eq!(
        answered(&mut tools, &owner, "list", json!({"status":"finished"})),
        json!(["p1", "p2"])
    );
}

#[test]
fn shell_service_lists_and_gets_by_exact_id() {
    use super::tests::TestFile;
    let owner = caller("owner");
    let clock = Time(AtomicU64::new(0));
    let processes = rig(&clock, b"one\n".to_vec());
    let file = TestFile(Lock::new(Vec::new()), None);
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_processes(&processes, &clock);
    let first = bash(&mut tools, &owner, "test", json!({}));
    bash(&mut tools, &owner, "other", json!({}));
    assert_eq!(first["id"], "p1");
    assert_eq!(
        answered(&mut tools, &owner, "list", json!({})),
        json!(["p1", "p2"])
    );
    assert_eq!(
        answered(
            &mut tools,
            &owner,
            "list",
            json!({
                "status":"running","summary":true,"offset":1,"limit":1
            })
        ),
        json!([{"id":"p2","status":"running","started_at":0,"exit":null}])
    );
    for options in [
        json!({"status":"done"}),
        json!({"limit":0}),
        json!({"summary":1}),
        json!({"offset":-1}),
    ] {
        assert!(is_refused(&mut tools, &owner, "list", options));
    }
    // `get` answers with the handle `session.shell` gave, and never waits.
    let got = answered(&mut tools, &owner, "get", json!({"id":"p1"}));
    for key in ["id", "name", "token"] {
        assert_eq!(got[key], first[key], "{key}");
    }
    assert_eq!(got["snapshot"]["status"], "running");
    assert!(got["snapshot"].get("log_path").is_none());
    assert_eq!(clock.0.load(Ordering::SeqCst), 0);
    let text = got.to_string();
    assert!(!text.contains("tail"), "{text}");
    // Exact IDs only. A foreign session, another namespace and an unknown id all refuse.
    assert_eq!(
        answered(&mut tools, &caller("other"), "list", json!({})),
        json!([])
    );
    assert!(is_refused(
        &mut tools,
        &caller("other"),
        "get",
        json!({"id":"p1"})
    ));
    let other_namespace = extension("owner");
    assert_eq!(
        answered(&mut tools, &other_namespace, "list", json!({})),
        json!([])
    );
    assert!(is_refused(
        &mut tools,
        &other_namespace,
        "get",
        json!({"id":"p1"})
    ));
    assert!(is_refused(&mut tools, &owner, "get", json!({"id":"p9"})));
    assert!(is_refused(&mut tools, &owner, "get", json!({"id":"1"})));
    assert!(is_refused(&mut tools, &owner, "get", json!({"id":"test"})));
    assert!(is_refused(
        &mut tools,
        &owner,
        "get",
        json!({"id":"p1","alias":"test"})
    ));
    assert!(is_refused(&mut tools, &owner, "get", json!({})));
    assert!(is_refused(&mut tools, &owner, "list", json!({"id":"p1"})));
    // A call that names a handle still uses the handle, as before.
    let options = json!({"stream":"stdout","offset":0,"limit":4});
    let part = operate(&mut tools, &owner, &first, "read_text", options);
    assert_eq!(part["text"], "one\n");
}

#[test]
fn removing_a_shell_is_explicit_and_reports_retention() {
    use super::tests::TestFile;
    let owner = caller("owner");
    let clock = Time(AtomicU64::new(0));
    let mut processes = rig(&clock, Vec::new());
    // Every task is already finished, so only a live refusal is simulated.
    processes.exits_at = 0;
    let file = TestFile(Lock::new(Vec::new()), None);
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_processes(&processes, &clock);
    let first = bash(&mut tools, &owner, "test", json!({}));
    let handle = json!({"id":first["id"],"token":first["token"]});
    // A live or stopping task is refused and its record stays.
    processes.removal.set(Removal::Live);
    assert!(is_refused(&mut tools, &owner, "remove", json!({"id":"p1"})));
    assert_eq!(
        answered(&mut tools, &owner, "list", json!({})),
        json!(["p1"])
    );
    // The host decides liveness, so it was asked before the refusal.
    assert_eq!(processes.removed.lock().as_slice(), ["job".to_owned()]);
    // A finished task removes its record and log, and the id stays dead.
    processes.removal.set(Removal::Gone);
    assert_eq!(
        answered(&mut tools, &owner, "remove", json!({"id":"p1"})),
        json!(true)
    );
    assert_eq!(answered(&mut tools, &owner, "list", json!({})), json!([]));
    assert!(is_refused(&mut tools, &owner, "get", json!({"id":"p1"})));
    assert!(is_refused(&mut tools, &owner, "remove", json!({"id":"p1"})));
    // An old handle dies with the record.
    let look = json!([held(&handle), "snapshot", {}]);
    let service = services::SHELL_OPERATION;
    refused(&mut tools, &owner, service, look, Value::Null);
    // Retention keeps the log: the answer is false and the record is gone.
    bash(&mut tools, &owner, "second", json!({}));
    processes.removal.set(Removal::Retained);
    assert_eq!(
        answered(&mut tools, &owner, "remove", json!({"id":"p2"})),
        json!(false)
    );
    assert_eq!(answered(&mut tools, &owner, "list", json!({})), json!([]));
    // A partial delete keeps the record, so the same id can be retried safely.
    bash(&mut tools, &owner, "third", json!({}));
    processes.removal.set(Removal::Partial);
    assert!(is_refused(&mut tools, &owner, "remove", json!({"id":"p3"})));
    assert_eq!(
        answered(&mut tools, &owner, "list", json!({})),
        json!(["p3"])
    );
    processes.removal.set(Removal::Gone);
    assert_eq!(
        answered(&mut tools, &owner, "remove", json!({"id":"p3"})),
        json!(true)
    );
    assert_eq!(answered(&mut tools, &owner, "list", json!({})), json!([]));
}

#[test]
fn alias_checks_ignore_oversized_logs_and_pending_deletions() {
    use super::tests::TestFile;
    let owner = caller("owner");
    let clock = Time(AtomicU64::new(0));
    let processes = rig(&clock, vec![]);
    let file = TestFile(Lock::new(Vec::new()), None);
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_processes(&processes, &clock);
    let opts = json!({"id":"build"});
    bash(&mut tools, &owner, "first", opts.clone());
    processes.unreadable_log.store(true, Ordering::SeqCst);
    let second = json!([{"command":"second","id":"build"}]);
    let error = refused(&mut tools, &owner, services::SHELL, second, Value::Null);
    assert!(error.message.contains("already running"));
    clock.0.store(processes.exits_at, Ordering::SeqCst);
    processes.removal.set(Removal::Partial);
    assert!(is_refused(&mut tools, &owner, "remove", json!({"id":"p1"})));
    let next = bash(&mut tools, &owner, "second", opts);
    assert_eq!(next["id"], "p2");
}

#[test]
fn a_shell_the_host_dropped_is_unavailable_and_still_removable() {
    use super::tests::TestFile;
    let owner = caller("owner");
    let clock = Time(AtomicU64::new(0));
    let mut processes = rig(&clock, b"one\n".to_vec());
    processes.exits_at = 0;
    let file = TestFile(Lock::new(Vec::new()), None);
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_processes(&processes, &clock);
    let first = bash(&mut tools, &owner, "test", json!({}));
    let handle = json!({"id":first["id"],"token":first["token"]});
    // A restart keeps the record and the log, but no process to look at.
    processes.gone.store(true, Ordering::SeqCst);
    let got = answered(&mut tools, &owner, "get", json!({"id":"p1"}));
    assert_eq!(got["snapshot"]["status"], "unavailable");

    assert_eq!(got["snapshot"]["id"], "test");
    assert_eq!(got["id"], "p1");
    let text = got.to_string();
    assert!(!text.contains("tail"), "{text}");
    // The stale record never becomes a handle to a new process.
    let look = json!([held(&handle), "wait", {}]);
    let service = services::SHELL_OPERATION;
    refused(&mut tools, &owner, service, look, Value::Null);
    // A retained log is reported, and the record goes anyway.
    processes.removal.set(Removal::Retained);
    assert_eq!(
        answered(&mut tools, &owner, "remove", json!({"id":"p1"})),
        json!(false)
    );
    assert_eq!(answered(&mut tools, &owner, "list", json!({})), json!([]));
}

pub(super) fn shell_block(row: &Row) -> &vis_contract::activity::ContentShell {
    let [vis_contract::activity::Content::Shell(block)] =
        row.presentation.as_ref().unwrap().content.as_slice()
    else {
        panic!("one shell block")
    };
    block
}

#[test]
fn git_argv_names_the_work_in_activity_without_publishing_arguments() {
    use super::tests::TestFile;
    use vis_contract::{activity::Row, shell::LaunchOptions};
    #[derive(Default)]
    struct Log(Lock<Vec<Row>>);
    impl Activity for Log {
        fn call(&self, _: &Caller, row: Row) {
            self.0.lock().push(row);
        }
    }
    let clock = Time(AtomicU64::new(0));
    let log = Log::default();
    let process = rig(&clock, Vec::new());
    let file = TestFile(Lock::default(), None);
    let id = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &id)
        .with_processes(&process, &clock)
        .with_activity(&log);
    let owner = caller("owner");
    let options = LaunchOptions {
        argv: Some(
            [
                "git",
                "-C",
                "private-dir",
                "-c",
                "key=private-value",
                "show",
                "private-ref",
            ]
            .map(String::from)
            .into(),
        ),
        ..Default::default()
    };
    let task = call(
        &mut tools,
        &owner,
        services::SHELL,
        json!([options]),
        Value::Null,
    );
    waited(&mut tools, &owner, &task, 2.0);
    let rows = log.0.lock();
    assert_eq!(rows.len(), 2);
    for row in rows.iter() {
        assert_eq!(row.presentation.as_ref().unwrap().headline, "git show");
        assert!(!json!(row).to_string().contains("private"));
    }
    assert_eq!(
        process.request.lock().as_ref().unwrap().args,
        options.argv.unwrap()[1..]
    );
}

#[test]
fn bash_reports_start_before_wait_and_exit_for_the_same_handle() {
    use super::tests::TestFile;
    use vis_contract::activity::State;
    struct Log<'a>(&'a Time, Lock<Vec<(u64, Row)>>);
    impl Activity for Log<'_> {
        fn call(&self, _: &Caller, row: Row) {
            self.1.lock().push((self.0.wall_ms(), row));
        }
    }
    let clock = Time(AtomicU64::new(0));
    let log = Log(&clock, Lock::default());
    let mut process = rig(&clock, b"finished".to_vec());
    process.exits_at = 250;
    let file = TestFile(Lock::default(), None);
    let id = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &id)
        .with_processes(&process, &clock)
        .with_activity(&log);
    let owner = caller("owner");
    let task = bash(&mut tools, &owner, "cargo test", json!({}));
    waited(&mut tools, &owner, &task, 1.0);
    let events = log.1.lock();
    assert_eq!(events.len(), 2);
    assert_eq!(events[0].0, 0);
    assert_eq!(events[0].1.state, State::Running);
    assert_eq!(events[0].1.summary, "cargo test");
    assert!(events[0].1.handle_id.is_some());
    assert_eq!(events[1].1.handle_id, events[0].1.handle_id);
    assert_eq!(events[1].1.state, State::Succeeded);
    assert!(shell_block(&events[0].1).output.is_empty());
    assert_eq!(shell_block(&events[1].1).output[0].text, "finished");
}

#[test]
fn the_output_of_a_command_keeps_the_full_home() {
    use super::tests::TestFile;
    let id = Ids::default();
    let clock = Time(AtomicU64::new(0));
    let process = rig(&clock, b"/Users/ann/a\n".to_vec());
    let owner = caller("owner");
    let file = TestFile(Lock::default(), None);
    let home = std::path::Path::new("/Users/ann");
    let mut tools = Tools::new(&file, &TestPolicy, &id)
        .with_processes(&process, &clock)
        .with_display_home(home);
    let started = bash(&mut tools, &owner, "ls /Users/ann", json!({}));
    assert_eq!(started["snapshot"]["command"], "ls /Users/ann");
    let ended = waited(&mut tools, &owner, &started, 2.0);
    let shown = operate(&mut tools, &owner, &started, "snapshot", json!({}));
    for snapshot in [&ended["finished"][0]["snapshot"], &shown["snapshot"]] {
        assert_eq!(snapshot["stdout"], "/Users/ann/a\n");
    }
}
