//! Count session runtimes and extension workers under their session in the
//! resource panel, not as anonymous gateway children.

use super::{Life, ResourceRegistry, ResourceRoot, ResourceWatch};
use crate::worker::host::{
    ControlPipes, LaunchPurpose, LaunchStdio, Launcher as GuestLauncher, StopScope, WorkerProcess,
};
use std::{
    fmt, io,
    process::{Command, ExitStatus},
    sync::{
        Arc, LazyLock, Mutex, PoisonError,
        atomic::{AtomicU64, Ordering},
    },
};

static WORKERS: LazyLock<ResourceRegistry> = LazyLock::new(ResourceRegistry::default);
static NEXT: AtomicU64 = AtomicU64::new(0);

/// Workers of every session in this gateway process.
pub(in crate::native) fn workers() -> &'static ResourceRegistry {
    &WORKERS
}

/// Wrap `launcher` so each session or extension worker it starts shows under
/// `session` with `label` while it runs.
pub fn track_workers(
    launcher: Arc<dyn GuestLauncher>,
    session: &str,
    label: &str,
) -> Arc<dyn GuestLauncher> {
    Arc::new(Tracked {
        inner: launcher,
        registry: WORKERS.clone(),
        session: session.into(),
        label: label.into(),
    })
}

struct Tracked {
    inner: Arc<dyn GuestLauncher>,
    registry: ResourceRegistry,
    session: String,
    label: String,
}

impl GuestLauncher for Tracked {
    fn spawn(
        &self,
        command: Command,
        purpose: LaunchPurpose,
        stdio: LaunchStdio,
    ) -> io::Result<Box<dyn WorkerProcess>> {
        // A version probe ends at once; only long-lived workers get a row.
        let long_lived = purpose.run_dir().is_some();
        let inner = self.inner.spawn(command, purpose, stdio)?;
        if !long_lived {
            return Ok(inner);
        }
        let life = Arc::new(Mutex::new(Life::Running));
        let id = format!("worker-{}", NEXT.fetch_add(1, Ordering::Relaxed));
        let watch = self.registry.watch(
            &id,
            ResourceRoot {
                pid: inner.id(),
                session_id: self.session.clone(),
                id: id.clone(),
                label: self.label.clone(),
                is_tty: false,
                generation: Arc::downgrade(&life),
            },
        );
        Ok(Box::new(Watched {
            inner,
            life,
            watch: Some(watch),
        }))
    }
}

struct Watched {
    inner: Box<dyn WorkerProcess>,
    life: Arc<Mutex<Life>>,
    watch: Option<ResourceWatch>,
}

impl Watched {
    fn settle(&mut self) {
        *self.life.lock().unwrap_or_else(PoisonError::into_inner) = Life::Draining;
        self.watch = None;
    }
}

impl fmt::Debug for Watched {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.inner.fmt(out)
    }
}

impl WorkerProcess for Watched {
    fn reaped(&self) -> bool {
        self.inner.reaped()
    }
    fn id(&self) -> u32 {
        self.inner.id()
    }
    fn take_control(&mut self) -> Option<ControlPipes> {
        self.inner.take_control()
    }
    fn try_wait(&mut self) -> io::Result<Option<ExitStatus>> {
        // Hold the generation through the reap, so a reused PID is never
        // measured as this worker.
        let status = {
            let _life = self.life.lock().unwrap_or_else(PoisonError::into_inner);
            self.inner.try_wait()
        };
        if matches!(status, Ok(Some(_))) {
            self.settle();
        }
        status
    }
    fn capture_descendants(&mut self, scope: StopScope) -> io::Result<()> {
        self.inner.capture_descendants(scope)
    }
    fn signal(&mut self, scope: StopScope, force: bool) -> io::Result<()> {
        self.inner.signal(scope, force)
    }
    fn wait(&mut self) -> io::Result<ExitStatus> {
        // A blocking wait reaps without the lock; stop measuring first.
        self.settle();
        self.inner.wait()
    }
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;
    use std::process::Stdio;

    #[derive(Debug)]
    struct Child(std::process::Child);

    impl WorkerProcess for Child {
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

    struct Plain;

    impl GuestLauncher for Plain {
        fn spawn(
            &self,
            mut command: Command,
            _: LaunchPurpose,
            _: LaunchStdio,
        ) -> io::Result<Box<dyn WorkerProcess>> {
            let child = command.stdin(Stdio::null()).stdout(Stdio::null()).spawn()?;
            Ok(Box::new(Child(child)))
        }
    }

    fn tracked(registry: &ResourceRegistry) -> Tracked {
        Tracked {
            inner: Arc::new(Plain),
            registry: registry.clone(),
            session: "s1".into(),
            label: "Session runtime".into(),
        }
    }

    fn stdio() -> LaunchStdio {
        LaunchStdio {
            stdout: None,
            stderr: None,
        }
    }

    #[test]
    fn a_running_worker_counts_under_its_session_until_it_exits() {
        let registry = ResourceRegistry::default();
        let purpose = LaunchPurpose::Session {
            run_dir: std::env::temp_dir(),
        };
        let mut sleep = Command::new("/bin/sleep");
        sleep.arg("30");
        let mut worker = tracked(&registry).spawn(sleep, purpose, stdio()).unwrap();
        let roots = registry.roots();
        assert_eq!(roots.len(), 1);
        assert_eq!(roots[0].session_id, "s1");
        assert_eq!(roots[0].label, "Session runtime");
        assert_eq!(roots[0].pid, worker.id());
        assert!(roots[0].live());
        worker.signal(StopScope::Worker, true).unwrap();
        while worker.try_wait().unwrap().is_none() {
            std::thread::sleep(std::time::Duration::from_millis(5));
        }
        assert!(registry.roots().is_empty());
        assert!(!roots[0].live());
    }

    #[test]
    fn a_version_probe_gets_no_row() {
        let registry = ResourceRegistry::default();
        let mut probe = tracked(&registry)
            .spawn(
                Command::new("/usr/bin/true"),
                LaunchPurpose::Version,
                stdio(),
            )
            .unwrap();
        assert!(registry.roots().is_empty());
        probe.wait().unwrap();
    }
}
