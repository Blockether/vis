//! Local debug signals. Do not write args, credentials or event bodies.

use std::{
    fs::{self, OpenOptions},
    io::Write,
    path::{Path, PathBuf},
};
use vis_tui_wire::target::vis_home;

pub struct Log(Option<PathBuf>);

impl Log {
    pub fn open(enabled: bool) -> Self {
        if !enabled {
            return Self(None);
        }
        let dir = vis_home().join("logs");
        let stamp = time::OffsetDateTime::now_utc()
            .format(time::macros::format_description!(
                "[year][month][day]T[hour][minute][second]Z"
            ))
            .unwrap_or_else(|_| "unknown-start".into());
        let path = dir.join(format!("tui-{stamp}-pid{}.log", std::process::id()));
        let result = fs::create_dir_all(dir)
            .and_then(|_| OpenOptions::new().create_new(true).write(true).open(&path));
        Self(result.ok().map(|_| path))
    }

    fn append(path: &Path, message: &'static str) {
        // Reopen for each chunk. Log rotation can rename an open file.
        if let Ok(mut log) = OpenOptions::new().create(true).append(true).open(path) {
            let _ = writeln!(log, "{message}");
        }
    }

    pub fn note(&self, message: &'static str) {
        if let Some(path) = self.0.as_deref() {
            Self::append(path, message);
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
        let log = Log(Some(path.clone()));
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
