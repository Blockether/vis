use super::tests::{Ids, TestPolicy, args, caller};
use super::*;
use std::sync::atomic::{AtomicBool, AtomicU64, AtomicUsize, Ordering};
use vis_codec::lock::Lock;
use vis_contract::{
    nullable::Nullable,
    shell::{Interpreter, ShellResult, ShellStage, ShellStart, ShellStatus},
};
use vis_gateway_core::ports::BoxFuture;
use vis_testkit::{assert_schema, load_fixture};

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
}
impl Processes for Fake<'_> {
    fn start(&self, _: &Caller, r: &ShellRequest) -> Result<Started, Error> {
        if r.command == "vis-no-jail-profile" {
            return Err(Error::file(
                "FileNotFoundError",
                "compile profile: missing parent",
            ));
        }
        if r.command == "vis-no-such-program" {
            return Err(Error::file(
                "FileNotFoundError",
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
    fn cancel(&self, _: &str) -> Result<bool, Error> {
        Ok(!self.stop.swap(true, Ordering::SeqCst))
    }
    fn send(&self, _: &str, data: &[u8], last: bool) -> Result<(), Error> {
        assert!(!last, "TTY input must stay open");
        self.input.lock().extend_from_slice(data);
        Ok(())
    }
    fn pause(&self, ms: u64) {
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
        is_eof: status != ShellStatus::Running,
        keys: None,
        next_offset: 0,
        note: None,
        offset: 0,
        out: String::new(),
        out_omitted_chars: 0,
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

fn rig(clock: &Time, log: Vec<u8>) -> Fake<'_> {
    Fake {
        clock,
        log,
        stdout: Vec::new(),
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
    }
}

#[test]
fn terminal_log_keeps_the_last_frame_and_tracks_escape_state_across_pages() {
    let text =
        b"\x1b[?1h\x1b=first longer\rlast\x08\x1b[m\r\n\r\x1b[K\x1b[?1l\x1b>--- status ---\r";
    let shown = shell_log::bounded(&text.to_vec().into()).unwrap();
    assert_eq!(shown, ("last\n--- status ---".into(), 0));
    let raw = b"\x1b]title\x1b\\shown";
    let log = &raw.to_vec().into();
    let mut reader = shell_log::Reader::default();
    let first = reader.chunk(log, Some(0), 0, Some(4)).unwrap();
    let second = reader.chunk(log, Some(4), 0, Some(4)).unwrap();
    let third = reader.chunk(log, Some(8), 0, None).unwrap();
    assert!(first.text.is_empty() && second.text.is_empty());
    assert_eq!(third.text, "shown");
    assert_eq!(shell_log::chunk(raw, Some(4), 0, None).text, "shown");
}

#[test]
fn shell_result_is_bounded_without_limiting_log_reads() {
    let raw = format!(
        "head {} tail",
        "x".repeat(vis_gateway_core::tool_output::MAX_INLINE_BYTES)
    );
    let (output, omitted) = shell_log::bounded(&raw.clone().into_bytes().into()).unwrap();
    assert!(output.len() <= vis_gateway_core::tool_output::MAX_INLINE_BYTES && omitted > 0);
    assert!(output.starts_with("head ") && output.ends_with(" tail"));
    let first = shell_log::chunk(raw.as_bytes(), Some(0), 0, Some(8));
    assert_eq!(first.text, "head xxx");
    assert_eq!(first.next, 8);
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
    use super::tests::{TestFile, call};
    let owner = caller("owner");
    let clock = Time(AtomicU64::new(0));
    let log = format!("{}the end\n", "line\n".repeat(400_000)).into_bytes();
    let mut processes = rig(&clock, log.clone());
    processes.stdout = log;
    processes.exits_at = 0;
    let file = TestFile(Lock::new(Vec::new()), None);
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_processes(&processes, &clock);
    let task = call(
        &mut tools,
        &owner,
        "bash",
        json!(["job"]),
        json!({"wait":1}),
    );
    let result = &task["snapshot"];
    assert_eq!(result["exit"], 7);
    let stdout = result["stdout"].as_str().unwrap();
    assert!(stdout.ends_with("line\nthe end\n"));
    assert_eq!(result["note"], "Output: 2.0 MB.");
    // The answer for all pages stops below the limit of the wire and says where to go on.
    let logs = |tools: &mut Tools<'_>, offset: usize| {
        let options = json!({"offset":offset,"max_pages":1_000_000});
        let text = call(tools, &owner, "logs", json!([task]), options);
        assert!(text.to_string().len() <= 1024 * 1024);
        text.as_str().unwrap().to_owned()
    };
    let text = logs(&mut tools, 0);
    let (shown, rest) = text.rsplit_once("\n… ").unwrap();
    let at = shown.len();
    assert_eq!(rest, format!("1.2 MB more. Go on from offset {at}."));
    let next = logs(&mut tools, at);
    assert_eq!(next[..100], "line\n".repeat(400_000)[at..at + 100]);
    let last = logs(&mut tools, 1_900_000);
    assert!(last.ends_with("line\nthe end\n"));
}

#[test]
fn shell_log_fixture() {
    let fixture = load_fixture("shell-handle");
    let line_log = (1..=12)
        .map(|i| format!("line{i}\n"))
        .collect::<String>()
        .into_bytes();
    let utf8_log = "zażółć gęślą\n".as_bytes();
    let cases = [
        (0, None, 0, None),
        (1, Some(-5), 0, None),
        (2, Some(0), 10, None),
        (3, Some(-5), 2, None),
        (4, None, 2, None),
        (5, None, 2, None),
        (6, None, 2, None),
        (7, None, 0, None),
        (8, Some(12), 0, None),
        (9, Some(12), 2, None),
        (10, Some(24), -2, None),
        (11, None, -2, None),
        (12, Some(12), -9, None),
        (13, None, 0, Some(20)),
        (14, Some(0), 0, Some(20)),
        (15, Some(0), 0, Some(3)),
        (16, Some(1_000_000_000), 0, None),
        (17, None, 0, Some(0)),
        (19, None, 3, Some(10)),
        (20, Some(-5), 0, Some(10)),
        (21, Some(0), 0, Some(5)),
        (22, Some(3), 0, Some(6)),
        (23, None, 0, Some(3)),
    ];
    for (i, offset, lines, limit) in cases {
        let log = if i < 21 { &line_log } else { utf8_log };
        let chunk = shell_log::chunk(log, offset, lines, limit);
        assert_eq!(
            json!([chunk.text, chunk.offset, chunk.next, chunk.eof, 0]),
            fixture["cases"][i]["expect"],
            "{}",
            fixture["cases"][i]["name"]
        );
    }
    let long = (1..=5000).map(|i| format!("{i}\n")).collect::<String>();
    let c = shell_log::chunk(long.as_bytes(), None, 0, None);
    assert_eq!(
        json!([c.text.len(), &c.text[..12], c.offset, c.next, c.eof, 0]),
        fixture["cases"][24]["expect"]
    );
}

#[test]
fn task_lifecycle_checks_capability_schema_and_timeout() {
    use super::tests::{TestFile, call};
    let owner = caller("owner");
    let other = caller("other");
    for (options, expect) in [(json!({}), "done"), (json!({"timeout":1}), "cancelled")] {
        let id = Ids::default();
        let clock = Time(AtomicU64::new(0));
        let processes = rig(&clock, b"one\ntwo\n".to_vec());
        let file = TestFile(Lock::new(Vec::new()), None);
        let mut tools = Tools::new(&file, &TestPolicy, &id).with_processes(&processes, &clock);
        let start = call(&mut tools, &owner, "bash", json!(["test"]), options);
        assert_eq!(start["id"], "p1");
        assert_eq!(start["snapshot"]["attach"], Value::Null);
        assert_schema("shell-result", "shell_result", &start["snapshot"]);
        assert!(matches!(
            tools.call(&other, "snapshot", args(json!([start]), Value::Null)),
            Some(HostResult::Error { .. })
        ));
        let before = processes.snapshots.load(Ordering::SeqCst);
        let v = call(
            &mut tools,
            &owner,
            "wait",
            json!([start, 0.01]),
            Value::Null,
        );
        assert_eq!(v, json!({"state":"running"}));
        // A wait polls the state and reads the logs once, not on every poll.
        assert_eq!(processes.snapshots.load(Ordering::SeqCst) - before, 1);
        // The service gives the output of an ended process only, so a running one is not read.
        let handle = json!({"id":start["id"],"token":start["token"]});
        let before = processes.snapshots.load(Ordering::SeqCst);
        let v = call(
            &mut tools,
            &owner,
            "session.shell_wait",
            json!([]),
            json!({"handles":[handle],"timeout":0}),
        );
        assert_eq!(v, json!({"done":[],"pending":[0],"finished":[]}));
        assert_eq!(processes.snapshots.load(Ordering::SeqCst), before);
        assert!(!processes.stop.load(Ordering::SeqCst));
        let again = call(
            &mut tools,
            &owner,
            "bash",
            json!([]),
            json!({"op":"attach","id":start["snapshot"]["id"]}),
        );
        assert_eq!(again["snapshot"]["already_running"], true);
        assert_eq!(again["id"], start["id"]);
        let v = call(&mut tools, &owner, "wait", json!([start, 2]), Value::Null);
        assert_schema("shell-result", "shell_result", &v["snapshot"]);
        assert_eq!(v["state"], expect);
        assert_eq!(v["snapshot"]["timed_out"], expect == "cancelled");
        let page = call(
            &mut tools,
            &owner,
            "logs",
            json!([start]),
            json!({"offset":0,"limit":4}),
        );
        let page = &page["__vis_page__"];
        assert_eq!(page["data"]["out"], "one\n");
        assert_schema("shell-result", "shell_result", &page["data"]);
        let next = call(
            &mut tools,
            &owner,
            "__vis_page_call__",
            json!([page["next"]]),
            Value::Null,
        );
        assert_eq!(next["__vis_page__"]["data"]["out"], "two\n");
        tools.close();
        assert_eq!(processes.retires.load(Ordering::SeqCst), 1);
    }
}

// Regression, session 05d20c66: js.run_tests and js.check ran in parallel through one
// Bash wrapper. The second start attached to the first process, so vitest never ran.
#[test]
fn a_start_with_other_words_or_env_does_not_attach_to_a_running_task() {
    use super::tests::{TestFile, call};
    let owner = caller("owner");
    let id = Ids::default();
    let clock = Time(AtomicU64::new(0));
    let processes = rig(&clock, b"one\n".to_vec());
    let file = TestFile(Lock::new(Vec::new()), None);
    let mut tools = Tools::new(&file, &TestPolicy, &id).with_processes(&processes, &clock);
    let wrapper = json!(["vis_run"]);
    let first = call(
        &mut tools,
        &owner,
        "bash",
        wrapper.clone(),
        json!({"args": ["tsc"]}),
    );
    let words = call(
        &mut tools,
        &owner,
        "bash",
        wrapper.clone(),
        json!({"args": ["vitest"]}),
    );
    assert_ne!(words["id"], first["id"]);
    assert_eq!(words["snapshot"]["already_running"], false);
    let env = call(
        &mut tools,
        &owner,
        "bash",
        wrapper.clone(),
        json!({"args": ["tsc"], "env": {"OUT": "/b"}}),
    );
    assert_ne!(env["id"], first["id"]);
    let same = call(
        &mut tools,
        &owner,
        "bash",
        wrapper,
        json!({"args": ["tsc"]}),
    );
    assert_eq!(same["id"], first["id"]);
    assert_eq!(same["snapshot"]["already_running"], true);
    tools.close();
}

#[test]
fn private_binary_shell_operations() {
    use super::tests::{TestFile, call};
    let id = Ids::default();
    let clock = Time(AtomicU64::new(0));
    let mut process = rig(&clock, Vec::new());
    process.stdout = vec![0xff; 65537];
    let owner = caller("binary");
    let file = TestFile(Lock::new(Vec::new()), None);
    let mut tools = Tools::new(&file, &TestPolicy, &id).with_processes(&process, &clock);
    let started = call(
        &mut tools,
        &owner,
        "bash",
        json!(["test"]),
        json!({"is_stdin_open":true,"wait":0}),
    );
    let op = |operation: &str, options: Value| json!({"handle":started,"operation":operation,"options":options});
    let service = "session.shell_operation";
    let read = op("read_bytes", json!({"stream":"stdout","offset":0}));
    assert!(matches!(
        tools.call(&caller("other"), service, args(json!([]), read.clone())),
        Some(HostResult::Error { .. })
    ));
    for options in [
        json!({"stream":"stdout","offset":-1}),
        json!({"stream":"stdout","offset":65538}),
        json!({"stream":"other","offset":0}),
    ] {
        let bad = op("read_bytes", options);
        assert!(matches!(
            tools.call(&owner, service, args(json!([]), bad)),
            Some(HostResult::Error { .. })
        ));
    }
    let send = op("send", json!({"data":{"base64":"AP8="}}));
    call(&mut tools, &owner, service, json!([]), send);
    assert_eq!(process.input.lock().as_slice(), &[0, 255]);
    for data in [
        json!({"base64":"?"}),
        json!({"base64":"AAAA".repeat(21846)}),
    ] {
        let bad = op("send", json!({"data":data}));
        assert!(matches!(
            tools.call(&owner, service, args(json!([]), bad)),
            Some(HostResult::Error { .. })
        ));
    }
    let err = op("read_bytes", json!({"stream":"stderr","offset":0}));
    assert_eq!(
        call(&mut tools, &owner, service, json!([]), err),
        json!({"base64":"","next":0,"eof":false})
    );
    clock.0.store(process.exits_at, Ordering::SeqCst);
    let page = call(&mut tools, &owner, service, json!([]), read);
    assert_eq!(page["next"], 65536);
    assert_eq!(page["eof"], false);
    let tail = op("read_bytes", json!({"stream":"stdout","offset":65536}));
    assert_eq!(
        call(&mut tools, &owner, service, json!([]), tail),
        json!({"base64":"/w==","next":65537,"eof":true})
    );
}

#[test]
fn send_defaults_to_enter_and_labels_control_keys() {
    use super::tests::{TestFile, call};
    let id = Ids::default();
    let clock = Time(AtomicU64::new(0));
    let process = rig(&clock, Vec::new());
    let owner = caller("send");
    let file = TestFile(Lock::new(Vec::new()), None);
    let mut tools = Tools::new(&file, &TestPolicy, &id).with_processes(&process, &clock);
    let started = call(
        &mut tools,
        &owner,
        "bash",
        json!(["test"]),
        json!({"is_tty":true}),
    );
    let sent = call(
        &mut tools,
        &owner,
        "send",
        json!([started]),
        json!({"text":"y\u{3}"}),
    );
    assert_schema("shell-result", "shell_result", &sent);
    assert_eq!(sent["keys"], "\"y\" C-c ↵");
    assert_eq!(process.input.lock().as_slice(), b"y\x03\n");
    let sent = call(
        &mut tools,
        &owner,
        "send",
        json!([started]),
        json!({"text":"n","is_enter":false,"is_last":true}),
    );
    assert_eq!(sent["keys"], "\"n\"");
    assert_eq!(process.input.lock().as_slice(), b"y\x03\nn");
}

#[test]
fn bash_takes_stdin_bytes_a_terminal_flag_and_words() {
    use super::tests::{TestFile, call};
    let id = Ids::default();
    let clock = Time(AtomicU64::new(0));
    let process = rig(&clock, Vec::new());
    let owner = caller("stdin");
    let file = TestFile(Lock::new(Vec::new()), None);
    let mut tools = Tools::new(&file, &TestPolicy, &id).with_processes(&process, &clock);
    let refused = |tools: &mut Tools<'_>, opts: Value| {
        format!(
            "{:?}",
            tools.call(&owner, "bash", args(json!(["cat"]), opts))
        )
    };
    for old in ["tty", "null"] {
        assert!(refused(&mut tools, json!({"stdin": old})).contains("is_tty=True"));
    }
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
        assert!(refused(&mut tools, bad.clone()).contains("bash"), "{bad}");
        assert!(process.request.lock().is_none(), "{bad}");
    }
    assert!(
        refused(
            &mut tools,
            json!({"op":"attach", "start_new_session":false})
        )
        .contains("start_new_session only applies at launch")
    );
    let started = call(
        &mut tools,
        &owner,
        "bash",
        json!(["cat"]),
        json!({"stdin": {"base64": "AP8K"}, "args": ["a b", "$x"], "start_new_session": true}),
    );
    let request = process.request.lock().clone().unwrap();
    assert_eq!(request.stdin.as_deref(), Some(&b"\0\xff\n"[..]));
    assert_eq!(request.args, ["a b", "$x"]);
    assert_eq!(request.environment, crate::ShellEnvironment::Inherit);
    assert_eq!(request.session, ShellSession::New);
    assert!(!request.tty);
    let sent = tools.call(&owner, "send", args(json!([started]), json!({"text": "y"})));
    assert!(format!("{sent:?}").contains("stdin is closed"));
    assert!(process.input.lock().is_empty());
    call(
        &mut tools,
        &owner,
        "bash",
        json!(["read x"]),
        json!({"stdin": "x\n", "is_tty": true, "inherit_env": false, "env": {"FOO": "bar"}}),
    );
    let request = process.request.lock().clone().unwrap();
    assert_eq!(request.stdin.as_deref(), Some(&b"x\n"[..]));
    assert_eq!(request.environment, crate::ShellEnvironment::Replace);
    assert_eq!(request.session, ShellSession::Default);
    assert_eq!(request.env["FOO"], "bar");
    assert!(request.tty && request.args.is_empty());
}

#[test]
fn bash_checks_launch_ops_and_pass_fds() {
    use super::tests::{TestFile, call};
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
        let answer = format!(
            "{:?}",
            tools.call(&owner, "bash", args(json!(["cat"]), bad.clone()))
        );
        assert!(answer.contains("Error"), "{bad}: {answer}");
        assert!(process.request.lock().is_none(), "{bad}");
    }
    call(
        &mut tools,
        &owner,
        "bash",
        json!(["cat"]),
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
    use vis_gateway_core::services::ShellCall;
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
            || false,
        )
        .unwrap();
    assert_eq!(first["name"], "demo");
    let refusal = tools
        .sdk_shell(
            &owner,
            ShellCall::Start(ShellStart {
                id: Some("demo".into()),
                ..ShellStart::new("FOO=1 /bin/tool run")
            }),
            || false,
        )
        .unwrap_err();
    assert!(format!("{refusal:?}").contains("different trust origin"));
    let task = first["id"].as_str().unwrap().to_owned();
    let result = tools
        .sdk_shell(
            &owner,
            ShellCall::Read {
                id: task.clone(),
                wait_ms: 1800,
            },
            || false,
        )
        .unwrap();
    assert_eq!(result["exit"], 7);
    let mut options = serde_json::Map::new();
    options.insert("start".into(), json!(0));
    let logs = tools
        .sdk_shell(&owner, ShellCall::Logs { id: task, options }, || false)
        .unwrap();
    assert_eq!(logs["out"], "one\ntwo\n");
}

#[test]
fn sdk_shell_missing_cwd_is_public() {
    use super::tests::TestFile;
    use vis_gateway_core::services::ShellCall;
    struct MissingCwd;
    impl Policy for MissingCwd {
        fn tool(&self, _: &Caller, _: &str) -> Result<(), Error> {
            Ok(())
        }
        fn path(&self, _: &Caller, _: Access, _: &str) -> Result<PathGrant, Error> {
            Err(Error::file(
                "FileNotFoundError",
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
            || false,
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
        .sdk_shell(&caller("owner"), ShellCall::Start(start), || false)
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
        .sdk_shell(&caller("owner"), ShellCall::Start(start), || false)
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

    let live = tools.sdk_shell(&owner, start("live"), || false).unwrap();
    assert_schema("gateway", "sdk_shell", &live);
    assert_eq!(live["id"], "p1");
    assert_eq!(live["status"], "running");
    assert_eq!(live["out"], "ready\n");
    assert_eq!(live["duration_ms"], 20);
    assert_eq!(live["next_offset"], 6);
    assert_eq!(live["is_eof"], false);
    assert_eq!(live["attach"], "vis-agent extension bash attach live");

    clock.0.store(1500, Ordering::SeqCst);
    let done = tools.sdk_shell(&owner, start("done"), || false).unwrap();
    assert_schema("gateway", "sdk_shell", &done);
    assert_eq!(done["id"], "p2");
    assert_eq!(done["status"], "exited");
    assert_eq!(done["exit"], 7);
    assert_eq!(done["out"], "ready\n");
    assert!(done["attach"].is_null());
}

#[test]
fn shell_task_names_the_tool_without_exposing_its_arguments() {
    use super::tests::TestFile;
    use vis_gateway_core::services::{ShellCall, WorkCall};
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
        .sdk_shell(&owner, ShellCall::Start(start), || false)
        .unwrap();
    let list = tools.managed_work(&owner.session, WorkCall::Tasks).unwrap();
    assert_eq!(list["tasks"][0]["label"], "cargo");
}

#[test]
fn shell_task_names_the_repl_without_exposing_its_arguments() {
    use super::tests::TestFile;
    use vis_gateway_core::services::{ShellCall, WorkCall};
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
        .sdk_shell(&owner, ShellCall::Start(start), || false)
        .unwrap();
    let list = tools.managed_work(&owner.session, WorkCall::Tasks).unwrap();
    assert_eq!(list["tasks"][0]["label"], "Node.js REPL");
}

#[test]
fn managed_resources_and_tasks_share_the_session_process() {
    use super::tests::{TestFile, call};
    use vis_gateway_core::services::WorkCall;
    let owner = caller("owner");
    let clock = Time(AtomicU64::new(0));
    let processes = rig(&clock, b"one\r\ntwo\r\n".to_vec());
    let file = TestFile(Lock::new(Vec::new()), None);
    let id = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &id).with_processes(&processes, &clock);
    let start = call(
        &mut tools,
        &owner,
        "bash",
        json!(["test"]),
        json!({"id":"resource"}),
    );
    let id = start["id"].as_str().unwrap().to_owned();
    let work = |request| tools.managed_work(&owner.session, request).unwrap();
    let list = work(WorkCall::Tasks);
    assert_schema("gateway", "task_list", &list);
    assert_eq!(list["tasks"][0]["id"], id);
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
        json!({"resources":[]})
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
    assert_eq!(
        work(WorkCall::TaskAcknowledge(id)),
        json!({"acknowledged":true})
    );
    assert_eq!(work(WorkCall::Tasks), json!({"tasks":[]}));
}

#[test]
fn owner_ended_stops_only_its_live_shells_and_keeps_the_task() {
    use super::tests::{TestFile, call};
    use vis_gateway_core::services::WorkCall;
    let owner = caller("child");
    let clock = Time(AtomicU64::new(0));
    let processes = rig(&clock, b"ready\n".to_vec());
    let file = TestFile(Lock::new(Vec::new()), None);
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_processes(&processes, &clock);
    call(
        &mut tools,
        &owner,
        "bash",
        json!(["sleep 600"]),
        json!({"id":"long"}),
    );
    tools.managed_work("leader", WorkCall::OwnerEnded).unwrap();
    assert!(!processes.stop.load(Ordering::SeqCst));
    tools
        .managed_work(&owner.session, WorkCall::OwnerEnded)
        .unwrap();
    assert!(processes.stop.load(Ordering::SeqCst));
    let list = tools.managed_work(&owner.session, WorkCall::Tasks).unwrap();
    assert_schema("gateway", "task_list", &list);
    assert_eq!(list["tasks"][0]["state"], "cancelled");
    assert_eq!(list["tasks"][0]["cancel_reason"], "owner_ended");
    assert!(list["tasks"][0]["ended_at"].is_number());
    tools
        .managed_work(&owner.session, WorkCall::OwnerEnded)
        .unwrap();
    assert_eq!(
        tools.managed_work(&owner.session, WorkCall::Tasks).unwrap(),
        list
    );
}

#[test]
fn shell_context_tracks_a_long_task_without_exposing_inputs() {
    use super::tests::{TestFile, call};
    use vis_gateway_core::services::WorkCall;
    let owner = caller("owner");
    let clock = Time(AtomicU64::new(0));
    let mut processes = rig(&clock, b"onetwo".to_vec());
    processes.exits_at = 80_000;
    processes.last_output_at.set(Some(500));
    let file = TestFile(Lock::new(Vec::new()), None);
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_processes(&processes, &clock);
    let command = "x".repeat(125);
    let handle = call(
        &mut tools,
        &owner,
        "bash",
        json!([command]),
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
        running[0].row,
        json!({
            "command":"x".repeat(120), "shell":if cfg!(windows) { "pwsh" } else { "bash" }, "started_at":0,
            "uptime_ms":30_000, "idle_ms":0, "next_offset":6, "new_bytes":6, "is_tty":true,
        })
    );
    assert_eq!(view(&tools, "other").running.len(), 0);
    let snap = call(&mut tools, &owner, "snapshot", json!([handle]), Value::Null);
    assert_schema("shell-result", "shell_result", &snap);
    assert_eq!(snap["idle_ms"], 29_500);
    assert_eq!(snap["waiting_for_input"], false);
    let page = call(
        &mut tools,
        &owner,
        "logs",
        json!([handle]),
        json!({"offset":0,"limit":3}),
    );
    assert_eq!(page["__vis_page__"]["data"]["next_offset"], 3);
    assert_eq!(view(&tools, "owner").running[0].row["new_bytes"], 3);
    clock.0.store(60_500, Ordering::SeqCst);
    let row = view(&tools, "owner").running[0].row.clone();
    assert_eq!(row["uptime_ms"], 60_000);
    assert_eq!(row["idle_ms"], 60_000);
    tools.managed_work("owner", WorkCall::OwnerEnded).unwrap();
    let closed = view(&tools, "owner");
    assert!(closed.running.is_empty());
    assert_eq!(closed.finished["p1"], json!({"id":"p1","exit":143}));
    let notice = closed.finished["p1"].to_string();
    assert!(
        !notice.contains("log_path") && !notice.contains("tail"),
        "{notice}"
    );
    assert!(view(&tools, "owner").finished.is_empty());
}

#[test]
fn shell_context_reports_a_long_exit_even_if_never_listed() {
    use super::shell::context::collect;
    use super::tests::{TestFile, call};
    for (finished_at, expect_notice) in [(29_999, false), (30_000, true)] {
        let owner = caller("owner");
        let clock = Time(AtomicU64::new(0));
        let log = (0..30).map(|i| format!("line {i}\n")).collect::<String>();
        let mut processes = rig(&clock, log.into_bytes());
        processes.exits_at = finished_at;
        let file = TestFile(Lock::new(Vec::new()), None);
        let ids = Ids::default();
        let mut tools = Tools::new(&file, &TestPolicy, &ids).with_processes(&processes, &clock);
        call(
            &mut tools,
            &owner,
            "bash",
            json!(["test"]),
            json!({"wait":60}),
        );
        assert!(clock.wall_ms() >= finished_at);
        let answer = collect(&tools, "owner");
        assert!(answer.running.is_empty());
        if expect_notice {
            // One finish notice: the ID and its exit, never a log excerpt.
            assert_eq!(answer.finished["p1"], json!({"id":"p1","exit":7}));
        } else {
            assert!(answer.finished.is_empty());
        }
        assert!(collect(&tools, "owner").finished.is_empty());
    }
}

fn by_id(
    tools: &mut Tools<'_>,
    who: &Caller,
    operation: &str,
    options: Value,
) -> Option<HostResult> {
    tools.call(
        who,
        "session.shell_operation",
        args(json!([]), json!({"operation":operation,"options":options})),
    )
}

fn answered(tools: &mut Tools<'_>, who: &Caller, operation: &str, options: Value) -> Value {
    match by_id(tools, who, operation, options) {
        Some(HostResult::Value { value }) => value,
        other => panic!("{operation} did not answer: {other:?}"),
    }
}

fn refused(tools: &mut Tools<'_>, who: &Caller, operation: &str, options: Value) -> bool {
    matches!(
        by_id(tools, who, operation, options),
        Some(HostResult::Error { .. })
    )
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
    use super::tests::{TestFile, call};
    let owner = caller("owner");
    let clock = Time(AtomicU64::new(0));
    let mut processes = rig(&clock, b"private".to_vec());
    processes.exits_at = 30_000;
    let file = TestFile(Lock::new(Vec::new()), None);
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_processes(&processes, &clock);
    for command in ["first", "second"] {
        call(&mut tools, &owner, "bash", json!([command]), json!({}));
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
    use super::tests::{TestFile, call};
    let owner = caller("owner");
    let clock = Time(AtomicU64::new(0));
    let processes = rig(&clock, b"one\n".to_vec());
    let file = TestFile(Lock::new(Vec::new()), None);
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_processes(&processes, &clock);
    let first = call(&mut tools, &owner, "bash", json!(["test"]), json!({}));
    call(&mut tools, &owner, "bash", json!(["other"]), json!({}));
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
        assert!(refused(&mut tools, &owner, "list", options));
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
    assert!(refused(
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
    assert!(refused(
        &mut tools,
        &other_namespace,
        "get",
        json!({"id":"p1"})
    ));
    assert!(refused(&mut tools, &owner, "get", json!({"id":"p9"})));
    assert!(refused(&mut tools, &owner, "get", json!({"id":"1"})));
    assert!(refused(&mut tools, &owner, "get", json!({"id":"test"})));
    assert!(refused(
        &mut tools,
        &owner,
        "get",
        json!({"id":"p1","alias":"test"})
    ));
    assert!(refused(&mut tools, &owner, "get", json!({})));
    assert!(refused(&mut tools, &owner, "list", json!({"id":"p1"})));
    // A call that names a handle still uses the handle, as before.
    let page = call(
        &mut tools,
        &owner,
        "session.shell_operation",
        json!([]),
        json!({"handle":first,"operation":"logs","options":{"offset":0,"limit":4}}),
    );
    assert_eq!(page["__vis_page__"]["data"]["out"], "one\n");
}

#[test]
fn removing_a_shell_is_explicit_and_reports_retention() {
    use super::tests::{TestFile, call};
    let owner = caller("owner");
    let clock = Time(AtomicU64::new(0));
    let mut processes = rig(&clock, Vec::new());
    // Every task is already finished, so only a live refusal is simulated.
    processes.exits_at = 0;
    let file = TestFile(Lock::new(Vec::new()), None);
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_processes(&processes, &clock);
    let first = call(&mut tools, &owner, "bash", json!(["test"]), json!({}));
    let handle = json!({"id":first["id"],"token":first["token"]});
    // A live or stopping task is refused and its record stays.
    processes.removal.set(Removal::Live);
    assert!(refused(&mut tools, &owner, "remove", json!({"id":"p1"})));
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
    assert!(refused(&mut tools, &owner, "get", json!({"id":"p1"})));
    assert!(refused(&mut tools, &owner, "remove", json!({"id":"p1"})));
    // An old handle dies with the record.
    assert!(matches!(
        tools.call(
            &owner,
            "session.shell_operation",
            args(
                json!([]),
                json!({"handle":handle,"operation":"logs","options":{}})
            ),
        ),
        Some(HostResult::Error { .. })
    ));
    // Retention keeps the log: the answer is false and the record is gone.
    call(&mut tools, &owner, "bash", json!(["second"]), json!({}));
    processes.removal.set(Removal::Retained);
    assert_eq!(
        answered(&mut tools, &owner, "remove", json!({"id":"p2"})),
        json!(false)
    );
    assert_eq!(answered(&mut tools, &owner, "list", json!({})), json!([]));
    // A partial delete keeps the record, so the same id can be retried safely.
    call(&mut tools, &owner, "bash", json!(["third"]), json!({}));
    processes.removal.set(Removal::Partial);
    assert!(refused(&mut tools, &owner, "remove", json!({"id":"p3"})));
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
    use super::tests::{TestFile, call};
    let owner = caller("owner");
    let clock = Time(AtomicU64::new(0));
    let processes = rig(&clock, vec![]);
    let file = TestFile(Lock::new(Vec::new()), None);
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_processes(&processes, &clock);
    let opts = json!({"id":"build"});
    call(&mut tools, &owner, "bash", json!(["first"]), opts.clone());
    processes.unreadable_log.store(true, Ordering::SeqCst);
    assert!(matches!(
        tools.call(&owner, "bash", args(json!(["second"]), opts.clone())),
        Some(HostResult::Error { error, .. }) if error.contains("already running")
    ));
    clock.0.store(processes.exits_at, Ordering::SeqCst);
    processes.removal.set(Removal::Partial);
    assert!(refused(&mut tools, &owner, "remove", json!({"id":"p1"})));
    let next = call(&mut tools, &owner, "bash", json!(["second"]), opts);
    assert_eq!(next["id"], "p2");
}

#[test]
fn a_shell_the_host_dropped_is_unavailable_and_still_removable() {
    use super::tests::{TestFile, call};
    let owner = caller("owner");
    let clock = Time(AtomicU64::new(0));
    let mut processes = rig(&clock, b"one\n".to_vec());
    processes.exits_at = 0;
    let file = TestFile(Lock::new(Vec::new()), None);
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_processes(&processes, &clock);
    let first = call(&mut tools, &owner, "bash", json!(["test"]), json!({}));
    let handle = json!({"id":first["id"],"token":first["token"]});
    // A restart keeps the record and the log, but no process to look at.
    processes.gone.store(true, Ordering::SeqCst);
    let got = answered(&mut tools, &owner, "get", json!({"id":"p1"}));
    assert_eq!(got["snapshot"]["status"], "unavailable");
    assert_eq!(got["snapshot"]["is_eof"], true);
    assert_eq!(got["snapshot"]["id"], "test");
    assert_eq!(got["id"], "p1");
    let text = got.to_string();
    assert!(!text.contains("tail"), "{text}");
    // The stale record never becomes a handle to a new process.
    assert!(matches!(
        tools.call(
            &owner,
            "session.shell_operation",
            args(
                json!([]),
                json!({"handle":handle,"operation":"wait","options":{}})
            ),
        ),
        Some(HostResult::Error { .. })
    ));
    // A retained log is reported, and the record goes anyway.
    processes.removal.set(Removal::Retained);
    assert_eq!(
        answered(&mut tools, &owner, "remove", json!({"id":"p1"})),
        json!(false)
    );
    assert_eq!(answered(&mut tools, &owner, "list", json!({})), json!([]));
}

#[test]
fn bash_reports_start_before_wait_and_exit_for_the_same_handle() {
    use super::tests::{TestFile, call};
    struct Log<'a>(&'a Time, Lock<Vec<(u64, ShellResult)>>);
    impl Activity for Log<'_> {
        fn shell(&self, _: &Caller, result: &ShellResult) {
            self.1.lock().push((self.0.wall_ms(), result.clone()));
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
    call(
        &mut tools,
        &caller("owner"),
        "bash",
        json!(["cargo test"]),
        json!({"wait":1}),
    );
    let events = log.1.lock();
    assert_eq!(events.len(), 2);
    assert_eq!(events[0].0, 0);
    assert_eq!(events[0].1.status, ShellStatus::Running);
    assert_eq!(events[0].1.command, "cargo test");
    assert_eq!(events[1].1.id, events[0].1.id);
    assert_eq!(events[1].1.status, ShellStatus::Exited);
    assert_eq!(events[1].1.out, "finished");
}

#[test]
fn the_home_reads_as_a_tilde_only_in_output_that_has_no_text_beside_it() {
    use super::tests::{TestFile, call};
    let id = Ids::default();
    let clock = Time(AtomicU64::new(0));
    let process = rig(&clock, b"/Users/ann/a\n".to_vec());
    let owner = caller("owner");
    let file = TestFile(Lock::default(), None);
    let home = std::path::Path::new("/Users/ann");
    let mut tools = Tools::new(&file, &TestPolicy, &id)
        .with_processes(&process, &clock)
        .with_display_home(home);
    let mut run =
        |tool: &str, list: Value, options: Value| call(&mut tools, &owner, tool, list, options);
    let started = run("bash", json!(["ls /Users/ann"]), json!({"wait":2}));
    assert_eq!(started["snapshot"]["out"], "~/a\n");
    assert_eq!(started["snapshot"]["command"], "ls /Users/ann");
    let waited = run("wait", json!([started, 1]), Value::Null);
    assert_eq!(waited["value"]["out"], "~/a\n");
    assert_eq!(waited["snapshot"]["out"], "~/a\n");
    let logs = run("logs", json!([started]), json!({"offset":0}));
    assert_eq!(logs["__vis_page__"]["text"], "/Users/ann/a\n");
    let shown = run(
        "session.shell_operation",
        json!([]),
        json!({"handle":started,"operation":"snapshot"}),
    );
    assert_eq!(shown["snapshot"]["out"], "/Users/ann/a\n");
    assert!(shown["display"].as_str().unwrap().contains("\n~/a"));
}
