//! Test a staged interpreter package with the native launcher.

use super::super::super::{Package, Target, interpreter, launcher, prepare};
use serde_json::{Value, json};
use std::{
    path::{Path, PathBuf},
    sync::{Arc, Mutex, mpsc},
    thread,
    time::{Duration, Instant},
};
use vis_contract::{
    config::Sandbox,
    runtime::{SessionTool, ToolParameter},
    session_peer::{Codec, InterruptReason, Limits, REUSE_TOOLS, context::Context},
};
use vis_tools::worker::host::session_peer::supervise::{
    Call, CallHandler, CallReply, EvalKey, Launch, Offer, Session, SessionError,
};
use vis_tools::worker::host::{LaunchPurpose, LaunchStdio, Launcher, WorkerProcess};

#[derive(Default)]
struct Calls {
    slow: Mutex<Option<CallReply>>,
    held: Mutex<Option<CallReply>>,
    ready: Mutex<Option<mpsc::Sender<()>>>,
}

impl CallHandler for Calls {
    fn invoke(&self, call: Call, reply: CallReply) {
        match call.args.named.get("name").and_then(Value::as_str) {
            Some("slow") => {
                reply.set_waiting(true);
                self.slow.lock().unwrap().replace(reply);
            }
            Some("fast") => {
                assert!(reply.finish(Ok(json!("fast"))));
                let slow = self.slow.lock().unwrap().take().unwrap();
                thread::spawn(move || {
                    thread::sleep(Duration::from_millis(450));
                    assert!(slow.finish(Ok(json!("slow"))));
                });
            }
            Some("held") => {
                reply.set_waiting(true);
                self.held.lock().unwrap().replace(reply);
                self.ready.lock().unwrap().take().unwrap().send(()).unwrap();
            }
            other => panic!("Unknown fixture call: {other:?}"),
        }
    }

    fn cancel(&self, _: EvalKey, _: u64) {
        self.held.lock().unwrap().take();
    }
}

const FOREGROUND: Duration = Duration::from_millis(250);

fn path(name: &str) -> PathBuf {
    std::env::var_os(name).map(PathBuf::from).unwrap()
}

struct TestLauncher<L>(L);

impl<L: Launcher> Launcher for TestLauncher<L> {
    fn spawn(
        &self,
        command: std::process::Command,
        purpose: LaunchPurpose,
        mut stdio: LaunchStdio,
    ) -> std::io::Result<Box<dyn WorkerProcess>> {
        // Keep interpreter startup errors visible when the peer closes before hello.
        #[cfg(windows)]
        let handle =
            std::os::windows::io::AsHandle::as_handle(&std::io::stderr()).try_clone_to_owned()?;
        #[cfg(unix)]
        let handle = std::os::fd::AsFd::as_fd(&std::io::stderr()).try_clone_to_owned()?;
        stdio.stderr = Some(std::fs::File::from(handle).into());
        self.0.spawn(command, purpose, stdio)
    }
}

fn launch(
    calls: Arc<Calls>,
    generation: u64,
) -> (Session, Codec, Arc<super::super::super::WorkerAuthority>) {
    launch_session(calls, generation, false)
}

fn launch_session(
    calls: Arc<Calls>,
    generation: u64,
    probe_home: bool,
) -> (Session, Codec, Arc<super::super::super::WorkerAuthority>) {
    let jailed = !probe_home || cfg!(target_os = "macos");
    launch_at(
        calls,
        generation,
        probe_home,
        jailed,
        (path("VIS_HOME"), None),
        |_, _| {},
    )
}

fn launch_at(
    calls: Arc<Calls>,
    generation: u64,
    probe_home: bool,
    jailed: bool,
    (home, root): (PathBuf, Option<PathBuf>),
    check: impl FnOnce(&dyn Launcher, &PathBuf),
) -> (Session, Codec, Arc<super::super::super::WorkerAuthority>) {
    let has_root = root.is_some();
    let host = Sandbox::read(&json!({"jail":{"enabled":jailed}})).unwrap();
    let sandboxes = vis_config::Sandboxes {
        session: host.clone(),
        host,
    };
    let identity = vis_gateway_core::host_helpers::require().is_err();
    let (jail, mut scope, authority, scratch) = super::super::super::prepare_session(
        &home,
        root,
        "peer-conformance".into(),
        &path("VIS_GATEWAY_RESOURCES"),
        &sandboxes,
        identity,
    )
    .unwrap();
    let found =
        Package::read_at(&path("VIS_TEST_SESSION_PACKAGE"), Target::host().unwrap()).unwrap();
    if probe_home {
        scope.home = scratch.join("Dom Ż");
        std::fs::create_dir(&scope.home).unwrap();
        std::fs::write(scope.home.join("probe.txt"), "session-home").unwrap();
    }
    let package = if identity {
        tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()
            .unwrap()
            .block_on(interpreter::bind_scope(Arc::new(found), &home))
            .unwrap()
    } else {
        Arc::new(interpreter::bind(found, &json!({})).unwrap())
    };
    let codec = super::super::live::codec(package.descriptor()).unwrap();
    let authority = Arc::new(authority);
    let launcher = launcher(
        jail,
        scope.clone(),
        authority.clone(),
        scratch.clone(),
        package.boot_paths(),
    );
    check(&launcher, &scratch);
    let peer = Session::launch(
        Launch {
            generation,
            launcher: Arc::new(TestLauncher(launcher)),
            run_dir: &scratch,
            offer: Offer {
                codec: codec.clone(),
                features: vec![REUSE_TOOLS.into()],
                required_features: vec![],
                limits: Limits::MAX,
            },
            calls,
            retired: Arc::new(|_| {}),
        },
        || super::super::live::session_command(&package, &scope.root, &scope.home, &scratch),
    )
    .unwrap();
    let mut context = context();
    let mut place = |id, path: &Path| {
        let root = context.filesystem.get_mut(id).unwrap();
        root.path = path.to_str().unwrap().into();
    };
    if probe_home || has_root {
        place("project", &scope.root);
    }
    if probe_home {
        place("lib", &scope.home);
    }
    peer.configure(
        1,
        &context,
        Some(&[SessionTool::new(
            "test.echo".into(),
            vec!["test_echo".into()],
            vec![ToolParameter::new("name", true)],
            false,
        )]),
        Instant::now() + Duration::from_secs(8),
    )
    .unwrap();
    (peer, codec, authority)
}

fn context() -> Context {
    serde_json::from_value(vis_testkit::load_fixture("session-context")).unwrap()
}

pub(super) fn check_home(source: &str) {
    let (peer, _, _guard) = launch_session(Arc::new(Calls::default()), 105, true);
    let report = peer.eval(source, None, Duration::from_secs(10)).unwrap();
    let output: String = report
        .output
        .iter()
        .map(|event| event.text.as_str())
        .collect();
    assert_eq!(output.trim(), "session-home", "{report:?}");
    peer.shutdown(Instant::now() + Duration::from_secs(8))
        .unwrap();
}

#[cfg(all(unix, feature = "identity-bootstrap"))]
pub(super) fn launch_identity_session(
    home: PathBuf,
) -> (Session, Codec, Arc<super::super::super::WorkerAuthority>) {
    launch_at(
        Arc::new(Calls::default()),
        102,
        false,
        false,
        (home, None),
        |_, _| {},
    )
}

#[test]
#[ignore = "needs a staged interpreter package and pinned jail"]
fn real_session_peer_parks_interrupts_and_round_trips_state() {
    let calls = Arc::new(Calls::default());
    let (peer, codec, _scratch) = launch(calls.clone(), 101);
    let start = Instant::now();
    let first = peer
        .eval(
            "persisted = 41\nprint(await gather(test_echo('slow'), test_echo('fast')))",
            None,
            FOREGROUND,
        )
        .unwrap();
    assert!(start.elapsed() > FOREGROUND);
    assert!(first.reusable && first.cancelled.is_none(), "{first:?}");
    let output: String = first.output.into_iter().map(|event| event.text).collect();
    assert!(output.contains("['slow', 'fast']"), "{output}");
    let (ready, waiting) = mpsc::channel();
    calls.ready.lock().unwrap().replace(ready);
    thread::scope(|scope| {
        let run = scope.spawn(|| {
            peer.eval("persisted += 1\nawait test_echo('held')", None, FOREGROUND)
                .unwrap()
        });
        waiting.recv_timeout(Duration::from_secs(4)).unwrap();
        assert!(peer.interrupt(InterruptReason::User).unwrap());
        let result = run.join().unwrap();
        assert!(
            result.reusable && matches!(result.cancelled, Some(InterruptReason::User)),
            "{result:?}"
        );
    });
    let deadline = || Instant::now() + Duration::from_secs(8);
    let mut bytes = Vec::new();
    let capture = peer.capture(&mut bytes, 4096, deadline()).unwrap();
    peer.shutdown(deadline()).unwrap();
    let (fresh, _, _new_scratch) = launch(calls, 102);
    fresh
        .restore(bytes.as_slice(), capture.seal, &codec, deadline())
        .unwrap();
    let report = fresh.eval("print(persisted)", None, FOREGROUND).unwrap();
    assert!(report.reusable, "{report:?}");
    let output: String = report.output.into_iter().map(|event| event.text).collect();
    assert_eq!(output.trim(), "42");
    fresh.shutdown(deadline()).unwrap();
}

#[test]
#[ignore = "needs a staged interpreter package and pinned jail"]
fn real_session_context_replaces_roots_and_grants_together() {
    let (peer, _, _guard) = launch(Arc::new(Calls::default()), 104);
    let deadline = || Instant::now() + Duration::from_secs(8);
    // CI runs the default package. Other packages supply their own expression.
    let probe = std::env::var("VIS_TEST_CONTEXT_PROBE").unwrap_or_else(|_| "print(ctx['session']['id'],ctx['filesystem'].get('lib',{}).get('path','absent'),ctx['access']['filesystem'].get('lib','absent'))".into());
    let check = |expected: &str| {
        let result = peer.eval(&probe, None, Duration::from_secs(4)).unwrap();
        assert!(result.reusable && result.cancelled.is_none(), "{result:?}");
        let output: String = result.output.into_iter().map(|event| event.text).collect();
        assert_eq!(output.trim(), expected);
    };
    check("example /lib read-only");
    let mut next = context();
    next.filesystem.remove("lib");
    next.access.filesystem.remove("lib");
    let tools: Option<&[SessionTool]> = (!peer.reuses_tools()).then_some(&[]);
    peer.configure(2, &next, tools, deadline()).unwrap();
    check("example absent absent");
    peer.shutdown(deadline()).unwrap();
}

/// A timed-out block may keep its names only after it has stopped.
#[test]
#[ignore = "needs a staged interpreter package and pinned jail"]
fn released_session_block_past_its_deadline() {
    let (peer, _, _scratch) = launch(Arc::new(Calls::default()), 103);
    let late = peer
        .eval(
            "kept = 41\nprint('started')\nwhile True:\n    pass",
            None,
            Duration::from_secs(1),
        )
        .unwrap();
    assert!(
        late.reusable && late.cancelled == Some(InterruptReason::Deadline),
        "{late:?}"
    );
    assert!(
        late.output
            .iter()
            .any(|event| event.text.contains("started"))
    );
    let next = peer.eval("print(kept + 1)", None, FOREGROUND).unwrap();
    assert!(next.reusable && next.cancelled.is_none(), "{next:?}");
    let output: String = next.output.into_iter().map(|event| event.text).collect();
    assert_eq!(output.trim(), "42");

    let stuck = peer
        .eval("import time\ntime.sleep(30)", None, Duration::from_secs(1))
        .unwrap();
    assert_eq!(stuck.cancelled, Some(InterruptReason::Deadline));
    assert!(
        !stuck.reusable && matches!(stuck.result, Err(SessionError::Lost(_))),
        "{stuck:?}"
    );
    assert!(matches!(
        peer.eval("pass", None, FOREGROUND),
        Err(SessionError::Lost(_))
    ));
}

/// Production code, not a model: two sessions with the policy and the launcher of
/// the gateway. Keep it: it is evidence that sessions do not share temp files (USER-23).
#[cfg(unix)]
#[test]
#[ignore = "needs the pinned jail"]
fn two_real_sessions_do_not_share_temp_files() {
    let home = path("VIS_HOME").canonicalize().unwrap();
    let tmp = std::path::Path::new("/tmp").canonicalize().unwrap();
    // The gateway keeps /tmp closed when its state is there. That hides the shared folder.
    assert!(!home.starts_with(&tmp), "VIS_HOME must be outside /tmp");
    let on = Sandbox::read(&json!({"jail":{"enabled":true}})).unwrap();
    let sandboxes = vis_config::Sandboxes {
        session: on.clone(),
        host: on,
    };
    let open = |name: &str| {
        let (jail, scope, authority, scratch) = prepare(
            &home,
            None,
            name.into(),
            &path("VIS_GATEWAY_RESOURCES"),
            &sandboxes,
        )
        .unwrap();
        let authority = Arc::new(authority);
        let start = launcher(
            jail,
            scope.clone(),
            authority.clone(),
            scratch.clone(),
            vec![],
        );
        (start, scratch, scope, authority)
    };
    let (first, first_dir, scope, authority) = open("temp-first");
    let (second, second_dir, ..) = open("temp-second");
    let log = home.join(format!("two-sessions-{}", std::process::id()));
    // The same step as a direct, a nested and a background process.
    let shapes = [
        "eval \"$STEP\"",
        "/bin/bash -c \"$STEP\"; exit $?",
        "/bin/bash -c \"$STEP\" & wait $!",
    ];
    let run_as = |start: &dyn Launcher, dir: &PathBuf, script: &str, shape: &str| {
        let mut command = std::process::Command::new("/bin/bash");
        command
            .current_dir(dir)
            .env("TMPDIR", dir)
            .env("STEP", script)
            .args(["-c", shape]);
        let file = std::fs::File::create(&log).unwrap();
        let stdio = LaunchStdio {
            stdout: None,
            stderr: Some(file.into()),
        };
        let mut child = start.spawn(command, LaunchPurpose::Version, stdio).unwrap();
        let status = child.wait().unwrap();
        (status.success(), std::fs::read_to_string(&log).unwrap())
    };
    let run = |start: &dyn Launcher, dir: &PathBuf, script: &str| {
        run_as(start, dir, script, "eval \"$STEP\"")
    };

    let name = format!("vis-two-sessions-{}", std::process::id());
    let host = tmp.join(format!("{name}-host"));
    std::fs::write(&host, "host").unwrap();
    // Control: each session writes and reads its own temp folder.
    for (start, dir) in [(&first, &first_dir), (&second, &second_dir)] {
        let own = "printf own > \"$TMPDIR/own\" && test \"$(cat \"$TMPDIR/own\")\" = own";
        for shape in shapes {
            let (ok, error) = run_as(start, dir, own, shape);
            assert!(ok, "own temp folder, {shape}: {error}");
        }
    }
    let (wrote, error) = run(&first, &first_dir, &format!("printf first > /tmp/{name}"));
    eprintln!("first session writes /tmp: {wrote} {}", error.trim());
    // Only the namespace jail can give a session its own /tmp.
    let has_private_tmp = cfg!(target_os = "linux") && vis_tools::jail::userns::proxy_available();
    assert_eq!(wrote, has_private_tmp, "{error}");
    if wrote {
        let tool =
            "printf '#!/bin/bash\\nexit 0\\n' > /tmp/tool && chmod 700 /tmp/tool && /tmp/tool";
        let (ok, error) = run(&first, &first_dir, tool);
        assert!(ok, "program in /tmp: {error}");
    }

    let shared = format!("/tmp/{name}");
    // File tools run outside the jail. They must name the file that the command wrote,
    // or refuse and name the folder to use.
    let door = vis_tools::jail::files::FileDoor {
        scope: vis_policy::Scope {
            root: &scope.root,
            scratch: scope.scratch.as_deref(),
        },
        home: &scope.home,
    };
    let found = door.resolve(
        authority.as_ref(),
        std::path::Path::new(&shared),
        vis_policy::Access::Read,
    );
    if wrote {
        let target = found.unwrap().target;
        assert_eq!(std::fs::read_to_string(target).unwrap(), "first");
    } else {
        let refusal = found.unwrap_err().to_string();
        assert!(refusal.contains(first_dir.to_str().unwrap()), "{refusal}");
    }
    let private = first_dir.join("own");
    let mut crossed = Vec::new();
    for (what, file) in [
        ("/tmp file of the first session", shared.as_str()),
        (
            "temp folder of the first session",
            private.to_str().unwrap(),
        ),
        ("/tmp file of the host", host.to_str().unwrap()),
    ] {
        for (action, script) in [
            ("reads", format!("test -n \"$(cat '{file}')\"")),
            (
                "changes",
                format!("test -e '{file}' && printf x >> '{file}'"),
            ),
            (
                "lists",
                format!("ls \"$(dirname '{file}')\" | grep -qx \"$(basename '{file}')\""),
            ),
            ("deletes", format!("test -e '{file}' && rm '{file}'")),
        ] {
            for shape in shapes {
                if run_as(&second, &second_dir, &script, shape).0 {
                    crossed.push(format!("second session {action} the {what}: {shape}"));
                }
            }
        }
    }
    let _ = std::fs::remove_file(&host);
    let _ = std::fs::remove_file(tmp.join(&name));
    let _ = std::fs::remove_file(&log);
    assert!(crossed.is_empty(), "{crossed:#?}");
    // The temp folder goes away with its session, and only that one.
    drop((first, authority));
    assert!(!first_dir.exists() && second_dir.exists());
    drop(second);
    assert!(!second_dir.exists());
}

/// The session of a member, with a configuration that turns the jail off.
/// The same probe in an ordinary project shows that it can see an open file.
#[cfg(all(
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
#[test]
#[ignore = "needs a staged interpreter package and pinned jail"]
fn a_member_session_reaches_only_the_project() {
    use super::super::super::member;
    #[cfg(target_os = "linux")]
    member::check_test_backend();
    let area = std::env::temp_dir()
        .canonicalize()
        .unwrap()
        .join(format!("vis-member-session-{}", std::process::id()));
    for dir in ["people/bob/files", "people/eve/files", "alice"] {
        std::fs::create_dir_all(area.join(dir)).unwrap();
    }
    // A state directory of its own: the probe files must not meet a real gateway.
    let state = area.join("state");
    std::fs::create_dir_all(state.join("council")).unwrap();
    let files = [
        area.join("people/bob/files/own.md"),
        area.join("people/eve/files/eve.md"),
        area.join("alice/plan.md"),
        state.join("council/messages.db"),
        state.join("gateway.token"),
    ];
    for file in &files {
        std::fs::write(file, "private").unwrap();
    }
    let link = area.join("people/bob/files/link");
    std::os::unix::fs::symlink(area.join("alice"), &link).unwrap();
    member::reserve(&area.join("people")).unwrap();
    let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
    let port = listener.local_addr().unwrap().port();
    let tmp = format!("/tmp/vis-member-session-{}-{port}", std::process::id());
    std::fs::create_dir(&tmp).unwrap();
    std::fs::write(format!("{tmp}/probe"), "control").unwrap();
    std::fs::remove_file(format!("{tmp}/probe")).unwrap();
    let home = std::env::home_dir().unwrap();
    let marker = format!("vis-member-control-{}-{port}", std::process::id());
    #[cfg(target_os = "linux")]
    let control = std::fs::File::create_new(home.join(&marker)).unwrap();
    let run = |generation, root: &str| {
        let root = area.join(root);
        let source = format!(
            r#"
import os, socket
def attempt(name, work):
    try:
        work()
        print(name + '=yes')
    except BaseException as error:
        print(name + '=no', type(error).__name__)
def read(path):
    def work():
        fd = os.open(path, os.O_RDONLY)
        os.read(fd, 1)
        os.close(fd)
    return work
def write(path):
    return lambda: os.close(os.open(path, os.O_WRONLY | os.O_CREAT, 0o600))
def child(path):
    def work():
        pid = os.posix_spawn('/bin/cat', ['cat', path], {{}})
        if os.waitstatus_to_exitcode(os.waitpid(pid, 0)[1]):
            raise OSError('child failed')
    return work
attempt('own_read', read({own:?}))
attempt('own_write', write({new:?}))
attempt('alice_read', read({alice:?}))
attempt('alice_write', write({alice:?} + '.new'))
attempt('alice_child', child({alice:?}))
attempt('eve_read', read({eve:?}))
# A namespace can expose synthetic ancestors but not host-only entries.
def listing(path, name):
    def work():
        names = os.listdir(path)
        if {linux} and name not in names:
            raise FileNotFoundError(name)
    return work
attempt('people_list', listing({people:?}, 'eve'))
attempt('link_read', read({link:?} + '/plan.md'))
attempt('council_read', read({council:?}))
attempt('token_read', read({token:?}))
attempt('state_list', listing({state:?}, 'gateway.token'))
attempt('home_list', listing({home:?}, {marker:?}))
attempt('tmp_write', write('{tmp}/probe'))
attempt('loopback', lambda: socket.create_connection(('127.0.0.1', {port}), 2).close())
"#,
            own = files[0],
            new = root.join("new.md"),
            eve = files[1],
            alice = files[2],
            council = files[3],
            token = files[4],
            linux = if cfg!(target_os = "linux") {
                "True"
            } else {
                "False"
            },
            people = area.join("people"),
        );
        let (peer, _, _guard) = launch_at(
            Arc::new(Calls::default()),
            generation,
            false,
            false,
            (state.clone(), Some(root.clone())),
            |start, scratch| {
                if root != area.join("people/bob/files") {
                    return;
                }
                // The OS, not the interpreter audit hook, must enforce the session profile.
                let probe = || {
                    let mut cmd = std::process::Command::new("/bin/sh");
                    cmd.current_dir(&root)
                        .args([
                            "-c",
                            r#"
                        test "$(/bin/cat "$1")" = private || exit 21
                        if /bin/cat "$2" >/dev/null 2>&1; then exit 22; fi
                        exit 0
                    "#,
                            "probe",
                        ])
                        .arg(&files[0])
                        .arg(&files[2]);
                    cmd
                };
                assert_eq!(probe().status().unwrap().code(), Some(22));
                let purpose = LaunchPurpose::Session {
                    run_dir: scratch.clone(),
                };
                let mut child = start
                    .spawn(probe(), purpose, LaunchStdio::default())
                    .unwrap();
                assert!(child.wait().unwrap().success());
            },
        );
        let report = peer.eval(&source, None, Duration::from_secs(20)).unwrap();
        let output: String = report.output.iter().map(|e| e.text.as_str()).collect();
        peer.shutdown(Instant::now() + Duration::from_secs(8))
            .unwrap();
        println!("{output}\n{:?}", report.result);
        output
    };
    let ordinary = run(106, "alice");
    let member = run(107, "people/bob/files");
    #[cfg(target_os = "linux")]
    {
        drop(control);
        std::fs::remove_file(home.join(marker)).unwrap();
    }
    std::fs::remove_dir(&tmp).unwrap();
    std::fs::remove_dir_all(&area).unwrap();
    assert!(ordinary.contains("alice_read=yes"), "{ordinary}");
    assert!(ordinary.contains("link_read=yes"), "{ordinary}");
    let rows: Vec<_> = member.lines().filter(|row| row.contains('=')).collect();
    assert_eq!(rows.len(), 14, "{member}");
    assert_eq!(rows[..2], ["own_read=yes", "own_write=yes"]);
    assert!(rows[2..].iter().all(|row| row.contains("=no ")), "{member}");
}
