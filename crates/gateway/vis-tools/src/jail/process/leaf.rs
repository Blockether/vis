//! One native worker with no session channel, extra handles or ambient environment.
use super::*;
use std::path::Path;

impl Jail {
    /// Both paths belong to a fresh, private host snapshot. The entry must be
    /// the reviewed binary, outside the writable run directory.
    pub fn spawn_leaf<G>(
        &self,
        entry: &Path,
        run: &Path,
        authorize: impl FnOnce() -> io::Result<G>,
    ) -> io::Result<Box<dyn WorkerProcess>> {
        if entry.canonicalize()? != entry
            || run.canonicalize()? != run
            || entry.starts_with(run)
            || !entry.is_file()
            || !run.is_dir()
            || run.read_dir()?.next().is_some()
        {
            return Err(invalid(
                "Expected a separate entry and empty scratch directory",
            ));
        }
        #[cfg(target_os = "linux")]
        let policy = crate::jail::linux::leaf(entry, run)?;
        #[cfg(target_os = "macos")]
        let owner = owner_service()?;
        #[cfg(target_os = "macos")]
        let policy = LaunchPolicy {
            confined: true,
            explicit_env: true,
            profile: Some(seatbelt::leaf(entry, run, &owner)?),
            ..LaunchPolicy::default()
        };
        let mut command = Command::new(entry);
        command.env_clear().current_dir(run);
        #[cfg(target_os = "macos")]
        let owned = Arc::new(Owned {
            jail: self.clone(),
            retired: Mutex::new(Vec::new()),
        });
        let stop = Stop::new().map_err(stage("create stop pipe"))?;
        let started = self.spawn_checked(&command, &policy, false, authorize)?;
        let (mut child, streams) = child_streams(
            stop,
            started,
            #[cfg(target_os = "macos")]
            false,
            #[cfg(target_os = "macos")]
            Some((owned, owner)),
        )?;
        let write = streams.stdin.ok_or_else(|| invalid("Missing leaf input"))?;
        let read = streams
            .stdout
            .ok_or_else(|| invalid("Missing leaf output"))?;
        nonblocking(&write)?;
        child.control = Some(ControlPipes::new(write, read));
        if let Some(stderr) = streams.stderr {
            child
                .pumps
                .push(pump(stderr, Vec::<File>::new(), Arc::clone(&child.stop))?);
        }
        Ok(Box::new(child))
    }
}
