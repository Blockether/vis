#![cfg(unix)]

use std::{
    env, fs,
    future::Future,
    io,
    path::PathBuf,
    process::Command,
    sync::Arc,
    task::{Context, Poll, Wake, Waker},
    thread,
    time::{Duration, Instant},
};
use vis_contract::package::{Role, Target};
use vis_contract::worker::Namespace;
use vis_tools::worker::HostResult;
use vis_tools::worker::host::{
    CallbackCancel, HostCalls, HostFailure, HostRequest, LaunchPurpose, LaunchStdio, Launcher,
    Package, PackageRuntime, WorkerProcess,
};
use vis_tools::worker::runtime::Runtime;

struct Temp(PathBuf);
impl Temp {
    fn new() -> Self {
        let root = env::temp_dir().join(format!("vis-extension-worker-{}", std::process::id()));
        fs::create_dir(&root).unwrap();
        Self(root)
    }
}
impl Drop for Temp {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

struct RejectSpawn;
impl Launcher for RejectSpawn {
    fn spawn(
        &self,
        _: Command,
        _: LaunchPurpose,
        _: LaunchStdio,
    ) -> io::Result<Box<dyn WorkerProcess>> {
        panic!("a session reached the extension launcher")
    }
}

struct NoCalls;
impl HostCalls for NoCalls {
    fn call(&self, _: HostRequest, _: CallbackCancel) -> Result<HostResult, HostFailure> {
        Err(HostFailure)
    }
}

#[test]
fn extension_worker_does_not_start_a_session() {
    let temp = Temp::new();
    let descriptor =
        vis_testkit::load_fixture("runtime-package")["valid"]["Session role only"]["value"].clone();
    fs::create_dir(temp.0.join("bin")).unwrap();
    fs::write(temp.0.join("bin/toy"), b"not an executable").unwrap();
    fs::write(temp.0.join("vis-runtime.json"), descriptor.to_string()).unwrap();
    let package = Arc::new(Package::read_at(&temp.0, Target::host().unwrap()).unwrap());
    let descriptor = package.descriptor().clone();
    let runtime = PackageRuntime::new(
        package,
        temp.0.clone(),
        temp.0.clone(),
        Arc::new(RejectSpawn),
        Arc::new(NoCalls),
        Namespace("test-session".into()),
    );
    let Err(fault) = wait(runtime.start(descriptor, Role::Session)) else {
        panic!("the extension worker started a session");
    };
    assert_eq!(fault.code, "runtime-protocol");
}

fn wait<T>(future: impl Future<Output = T>) -> T {
    wait_for(future, Duration::from_secs(30))
}

fn wait_for<T>(future: impl Future<Output = T>, timeout: Duration) -> T {
    struct TestWake(thread::Thread);
    impl Wake for TestWake {
        fn wake(self: Arc<Self>) {
            self.0.unpark();
        }
    }
    let mut future = std::pin::pin!(future);
    let waker = Waker::from(Arc::new(TestWake(thread::current())));
    let mut context = Context::from_waker(&waker);
    let deadline = Instant::now() + timeout;
    loop {
        if let Poll::Ready(value) = future.as_mut().poll(&mut context) {
            return value;
        }
        assert!(Instant::now() < deadline, "worker request timed out");
        thread::park_timeout(deadline.saturating_duration_since(Instant::now()));
    }
}
