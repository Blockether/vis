//! Local debug signals. Do not write args, credentials or event bodies.

use std::{
    fs::{self, OpenOptions},
    future::Future,
    io::Write,
    path::{Path, PathBuf},
    sync::{Once, OnceLock},
    time::Instant,
};
use vis_tui_wire::target::vis_home;

static TIMINGS: OnceLock<(PathBuf, Instant)> = OnceLock::new();

pub(crate) async fn timed<T>(stage: &'static str, work: impl Future<Output = T>) -> T {
    let start = Instant::now();
    let result = work.await;
    record(stage, start.elapsed().as_millis());
    result
}

pub(crate) fn limits_painted() {
    static FIRST: Once = Once::new();
    FIRST.call_once(|| record("first-footer-with-limits", 0));
}

fn record(stage: &'static str, elapsed_ms: u128) {
    if let Some((path, launch)) = TIMINGS.get()
        && let Ok(mut log) = OpenOptions::new().create(true).append(true).open(path)
    {
        let _ = writeln!(
            log,
            "+{}ms {stage} {}ms",
            launch.elapsed().as_millis(),
            elapsed_ms
        );
    }
}

pub struct Log {
    path: Option<PathBuf>,
    verbose: bool,
}

impl Log {
    pub fn open(verbose: bool) -> Self {
        // Each kind of log has its own folder in the log tree.
        let dir = vis_home().join("logs").join("tui");
        let stamp = time::OffsetDateTime::now_utc()
            .format(time::macros::format_description!(
                "[year][month][day]T[hour][minute][second]Z"
            ))
            .unwrap_or_else(|_| "unknown-start".into());
        let path = dir.join(format!("tui-{stamp}-pid{}.log", std::process::id()));
        let result = fs::create_dir_all(dir)
            .and_then(|_| OpenOptions::new().create_new(true).write(true).open(&path));
        if result.is_ok() {
            let _ = TIMINGS.set((path.clone(), Instant::now()));
        }
        Self {
            path: result.ok().map(|_| path),
            verbose,
        }
    }

    fn append(path: &Path, message: &'static str) {
        // Reopen for each chunk. Log rotation can rename an open file.
        if let Ok(mut log) = OpenOptions::new().create(true).append(true).open(path) {
            let _ = writeln!(log, "{message}");
        }
    }

    pub fn note(&self, message: &'static str) {
        if let Some(path) = self.path.as_deref() {
            Self::append(path, message);
        }
    }

    pub fn detail(&self, message: &'static str) {
        if self.verbose {
            self.note(message);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn writes_to_the_current_path_after_log_rotation() {
        let dir = std::env::temp_dir().join(format!("vis-tui-log-test-{}", std::process::id()));
        fs::create_dir(&dir).unwrap();
        let path = dir.join("tui.log");
        let rotated = dir.join("tui.log.1");
        let log = Log {
            path: Some(path.clone()),
            verbose: true,
        };
        log.note("before");
        fs::rename(&path, &rotated).unwrap();
        log.note("after");
        let before = fs::read_to_string(rotated).unwrap();
        let after = fs::read_to_string(path).unwrap();
        fs::remove_dir_all(dir).unwrap();
        assert_eq!(before, "before\n");
        assert_eq!(after, "after\n");
    }
}
