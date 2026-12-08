#![cfg(unix)]

use serde_json::{Value, json};
use std::{
    env, fs,
    future::Future,
    io,
    path::{Path, PathBuf},
    process::{Child, Command, ExitStatus},
    sync::{
        Arc,
        atomic::{AtomicBool, AtomicU32, Ordering},
        mpsc,
    },
    task::{Context, Poll, Wake, Waker},
    thread,
    time::{Duration, Instant},
};
use vis_guest::native::{
    CallbackCancel, HostCalls, HostFailure, HostRequest, LaunchPurpose, LaunchStdio, Launcher,
    Package, PackageRuntime, StopScope, Target, WorkerProcess,
};
use vis_guest::{
    CallId, HostResult, Namespace,
    runtime::{self, Operation, Role, Runtime, ToolBinding},
};

struct Temp(PathBuf);
impl Temp {
    fn new() -> Self {
        // The socket spelling must fit even when TMPDIR is very long.
        let path = Path::new("/tmp").join(format!("vis-guest-test-{}", std::process::id()));
        use std::os::unix::fs::DirBuilderExt;
        fs::DirBuilder::new().mode(0o700).create(&path).unwrap();
        Self(path)
    }
}
impl Drop for Temp {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

/// The only unjailed launcher in this crate. The test owns its state directory.
struct TestLauncher(Arc<AtomicU32>, Arc<AtomicBool>);

impl Launcher for TestLauncher {
    fn spawn(
        &self,
        mut command: Command,
        _purpose: LaunchPurpose,
        stdio: LaunchStdio,
    ) -> io::Result<Box<dyn WorkerProcess>> {
        stdio.apply(&mut command);
        let child = command.spawn()?;
        self.0.store(child.id(), Ordering::Release);
        Ok(Box::new(ChildProcess {
            child,
            exited: self.1.clone(),
        }))
    }
}

#[derive(Debug)]
struct ChildProcess {
    child: Child,
    exited: Arc<AtomicBool>,
}

impl WorkerProcess for ChildProcess {
    fn id(&self) -> u32 {
        self.child.id()
    }
    fn try_wait(&mut self) -> io::Result<Option<ExitStatus>> {
        let status = self.child.try_wait()?;
        self.exited.store(status.is_some(), Ordering::Release);
        Ok(status)
    }
    fn capture_descendants(&mut self, _scope: StopScope) -> io::Result<()> {
        Ok(())
    }
    fn signal(&mut self, _scope: StopScope, force: bool) -> io::Result<()> {
        if self.exited.load(Ordering::Acquire) || self.try_wait()?.is_some() {
            return Ok(());
        }
        if force {
            return self.child.kill();
        }
        // SAFETY: this test owns the child and has not reaped it.
        if unsafe { libc::kill(self.id() as i32, libc::SIGTERM) } == 0 {
            Ok(())
        } else {
            Err(io::Error::last_os_error())
        }
    }
    fn wait(&mut self) -> io::Result<ExitStatus> {
        let status = self.child.wait()?;
        self.exited.store(true, Ordering::Release);
        Ok(status)
    }
}

struct Host(mpsc::SyncSender<()>);
impl HostCalls for Host {
    fn call(
        &self,
        request: HostRequest,
        _cancel: CallbackCancel,
    ) -> Result<HostResult, HostFailure> {
        assert_eq!(request.caller.0, "test-session");
        let args = request.arguments;
        let value = match (request.tool.as_str(), request.active_block.0.as_str()) {
            ("echo", "block") => json!(format!(
                "<{}>",
                args.kwargs.as_ref().unwrap()["text"].as_str().unwrap()
            )),
            ("ready", "spin") => {
                self.0.send(()).map_err(|_| HostFailure)?;
                Value::Null
            }
            _ => return Err(HostFailure),
        };
        Ok(HostResult::Value { value })
    }
}

#[test]
fn real_session_package_reaps_the_worker_after_cancel_and_stop() {
    let Some(path) = env::var_os("VIS_TEST_SESSION_PACKAGE") else {
        eprintln!("Skip: set VIS_TEST_SESSION_PACKAGE to a native session package.");
        return;
    };
    let package = Arc::new(Package::read_at(Path::new(&path), Target::host().unwrap()).unwrap());
    let descriptor = package.descriptor().clone();
    let temp = Temp::new();
    let (notify, ready) = mpsc::sync_channel(1);
    let pid = Arc::new(AtomicU32::new(0));
    let reaped = Arc::new(AtomicBool::new(false));
    let runtime = PackageRuntime::new(
        package,
        temp.0.clone(),
        temp.0.clone(),
        Arc::new(TestLauncher(pid.clone(), reaped.clone())),
        Arc::new(Host(notify)),
        Namespace("test-session".into()),
    );
    let worker = wait(runtime.start(descriptor, Role::Session)).unwrap();
    wait(worker.hello(runtime::Hello {
        role: Role::Session,
        protocol_version: runtime::PROTOCOL_VERSION,
        limits: Default::default(),
    }))
    .unwrap();
    let run = |source: &str| {
        wait(worker.eval(runtime::Eval {
            block: "block".into(),
            source: source.into(),
            limits: Default::default(),
        }))
        .unwrap()
    };
    assert_eq!(run("print(1 + 1)").stdout, "2\n");
    assert!(run("answer = 42").stdout.is_empty());
    assert_eq!(run("print(answer)").stdout, "42\n");
    assert!(
        run("def failing_helper():\n    raise ValueError('bad')")
            .error
            .is_none()
    );
    let failed = run("print('before')\nfailing_helper()");
    assert_eq!(failed.stdout, "before\n");
    assert_eq!(failed.error.unwrap().message, "ValueError: bad");
    let binding = |name: &str, parameters| ToolBinding {
        tool: name.into(),
        contract: runtime::Object::from_iter([("parameters".into(), parameters)]),
        summary: String::new(),
        public_contract: None,
    };
    wait(worker.request(Operation::BindTools {
        add: vec![
            binding("echo", json!([{"name":"text","required":true}])),
            binding("ready", json!([])),
        ],
        remove: vec![],
    }))
    .unwrap();
    assert_eq!(run("print(await echo('hi'))").stdout, "<hi>\n");
    let spinning = worker.eval(runtime::Eval {
        block: "spin".into(),
        source: "await ready()\nwhile True: pass".into(),
        limits: Default::default(),
    });
    ready.recv_timeout(Duration::from_secs(10)).unwrap();
    wait(worker.cancel(CallId("spin".into()))).unwrap();
    let result = wait(spinning).unwrap();
    assert!(result.error.is_some(), "{result:?}");
    assert_eq!(run("print(answer)").stdout, "42\n");
    wait(worker.stop()).unwrap();
    let deadline = Instant::now() + Duration::from_secs(5);
    while !reaped.load(Ordering::Acquire) {
        assert!(
            Instant::now() < deadline,
            "The process owner did not reap the worker"
        );
        thread::sleep(Duration::from_millis(10));
    }
    let pid = pid.load(Ordering::Acquire);
    assert_ne!(pid, 0);
    // SAFETY: waitpid with WNOHANG only inspects this test's known child ID.
    assert_eq!(
        unsafe { libc::waitpid(pid as i32, std::ptr::null_mut(), libc::WNOHANG) },
        -1
    );
    assert_eq!(
        io::Error::last_os_error().raw_os_error(),
        Some(libc::ECHILD)
    );
}

fn wait<T>(future: impl Future<Output = T>) -> T {
    struct TestWake(thread::Thread);
    impl Wake for TestWake {
        fn wake(self: Arc<Self>) {
            self.0.unpark();
        }
    }
    let mut future = std::pin::pin!(future);
    let waker = Waker::from(Arc::new(TestWake(thread::current())));
    let mut context = Context::from_waker(&waker);
    let deadline = Instant::now() + Duration::from_secs(30);
    loop {
        if let Poll::Ready(value) = future.as_mut().poll(&mut context) {
            return value;
        }
        assert!(Instant::now() < deadline, "worker request timed out");
        thread::park_timeout(deadline.saturating_duration_since(Instant::now()));
    }
}
