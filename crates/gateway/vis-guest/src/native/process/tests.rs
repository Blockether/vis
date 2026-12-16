use super::*;
#[cfg(unix)]
use std::os::unix::process::ExitStatusExt;
#[cfg(windows)]
use std::os::windows::process::ExitStatusExt;
use std::{cell::RefCell, sync::Mutex};

#[cfg(target_os = "linux")]
mod linux;

struct SignalOnThreadExit(mpsc::Sender<()>);
impl Drop for SignalOnThreadExit {
    fn drop(&mut self) {
        let _ = self.0.send(());
    }
}
thread_local! { static THREAD_END: RefCell<Option<SignalOnThreadExit>> = const { RefCell::new(None) }; }

struct TestLauncher(mpsc::Sender<()>, Arc<Mutex<Vec<&'static str>>>);
impl Launcher for TestLauncher {
    fn spawn(
        &self,
        _: Command,
        _: LaunchPurpose,
        _: LaunchStdio,
    ) -> io::Result<Box<dyn WorkerProcess>> {
        THREAD_END.set(Some(SignalOnThreadExit(self.0.clone())));
        Ok(Box::new(TestChild(self.1.clone())))
    }
}

#[derive(Debug)]
struct TestChild(Arc<Mutex<Vec<&'static str>>>);
impl WorkerProcess for TestChild {
    fn id(&self) -> u32 {
        999
    }
    fn try_wait(&mut self) -> io::Result<Option<ExitStatus>> {
        Ok(self
            .0
            .lock()
            .unwrap()
            .contains(&"eof")
            .then(|| ExitStatus::from_raw(0)))
    }
    fn capture_descendants(&mut self, _: StopScope) -> io::Result<()> {
        self.0.lock().unwrap().push("capture");
        Ok(())
    }
    fn signal(&mut self, _: StopScope, force: bool) -> io::Result<()> {
        self.0
            .lock()
            .unwrap()
            .push(if force { "kill" } else { "term" });
        Ok(())
    }
    fn wait(&mut self) -> io::Result<ExitStatus> {
        Ok(ExitStatus::from_raw(0))
    }
}

#[test]
fn keep_the_spawning_thread_until_reaping_and_preserve_children_on_eof() {
    let (end, thread_ended) = mpsc::channel();
    let events = Arc::new(Mutex::new(Vec::new()));
    let mut process = Process::spawn_package(
        Arc::new(TestLauncher(end, events.clone())),
        Command::new("unused-test-command"),
        LaunchPurpose::Version,
        LaunchStdio::default(),
        Instant::now() + Duration::from_secs(3),
    )
    .unwrap();
    assert!(matches!(
        thread_ended.try_recv(),
        Err(mpsc::TryRecvError::Empty)
    ));
    process
        .stop(StopScope::Worker, || events.lock().unwrap().push("eof"))
        .unwrap();
    thread_ended.recv_timeout(Duration::from_secs(3)).unwrap();
    assert!(process.id().is_none());
    assert_eq!(*events.lock().unwrap(), ["capture", "eof"]);
}

#[cfg(unix)]
#[test]
fn denied_session_spawn_logs_paths_but_no_arguments_or_env() {
    struct Denied;
    impl Launcher for Denied {
        fn spawn(
            &self,
            _: Command,
            _: LaunchPurpose,
            _: LaunchStdio,
        ) -> io::Result<Box<dyn WorkerProcess>> {
            Err(io::Error::from_raw_os_error(libc::EPERM))
        }
    }

    let mut command = Command::new("/example/worker");
    command
        .current_dir("/project")
        .arg("private-arg")
        .env("KEY", "private-env");
    let error = Process::spawn_package(
        Arc::new(Denied),
        command,
        LaunchPurpose::Session {
            run_dir: "/scratch".into(),
        },
        LaunchStdio::default(),
        Instant::now() + Duration::from_secs(5),
    )
    .unwrap_err()
    .to_string();
    for field in ["/example/worker", "/project", "/scratch", "os error 1"] {
        assert!(error.contains(field), "{error}");
    }
    assert!(!error.contains("private"));
}
