use super::*;
use std::{io::Read, process::Child};

struct LinuxLauncher;

impl Launcher for LinuxLauncher {
    fn spawn(
        &self,
        mut command: Command,
        _: LaunchPurpose,
        _: LaunchStdio,
    ) -> io::Result<Box<dyn WorkerProcess>> {
        let mut child = LinuxChild(
            command
                .stdin(Stdio::piped())
                .stdout(Stdio::piped())
                .spawn()?,
        );
        let mut ready = [0];
        // The helper reports only after the kernel has set the parent death signal.
        child.0.stdout.take().unwrap().read_exact(&mut ready)?;
        assert_eq!(ready, [b'R']);
        Ok(Box::new(child))
    }
}

#[derive(Debug)]
struct LinuxChild(Child);

impl WorkerProcess for LinuxChild {
    fn id(&self) -> u32 {
        self.0.id()
    }
    fn try_wait(&mut self) -> io::Result<Option<ExitStatus>> {
        self.0.try_wait()
    }
    fn capture_descendants(&mut self, _: StopScope) -> io::Result<()> {
        Ok(())
    }
    fn signal(&mut self, _: StopScope, _: bool) -> io::Result<()> {
        self.0.kill()
    }
    fn wait(&mut self) -> io::Result<ExitStatus> {
        self.0.wait()
    }
}

impl Drop for LinuxChild {
    fn drop(&mut self) {
        let _ = self.0.kill();
        let _ = self.0.wait();
    }
}

#[test]
#[ignore = "needs Linux util-linux setpriv with parent death signal support"]
fn packaged_process_survives_the_request_thread_on_linux() {
    let mut process = thread::spawn(|| {
        let mut command = Command::new("setpriv");
        command.args([
            "--pdeathsig=TERM",
            "/bin/sh",
            "-c",
            "printf R; read -r unused",
        ]);
        Process::spawn_package(
            Arc::new(LinuxLauncher),
            command,
            LaunchPurpose::Worker {
                control_socket: "/unused/socket".into(),
                run_dir: "/unused".into(),
            },
            LaunchStdio::default(),
            Instant::now() + Duration::from_secs(3),
        )
        .unwrap()
    })
    .join()
    .unwrap();
    let running = process.wait_until(Instant::now() + Duration::from_millis(250), "test");
    assert!(
        matches!(running, Err(Error::Deadline("test"))),
        "{running:?}"
    );
    process.stop(StopScope::Worker, || {}).unwrap();
    assert!(process.id().is_none());
}
