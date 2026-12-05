//! Local debug signals. Do not write args, credentials or event bodies.

use std::{
    fs::{self, File, OpenOptions},
    io::Write,
    time::{SystemTime, UNIX_EPOCH},
};
use vis_tui_wire::target::vis_home;

pub struct Log(Option<File>);

impl Log {
    pub fn open(enabled: bool) -> Self {
        if !enabled {
            return Self(None);
        }
        let dir = vis_home().join("logs");
        let start = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap_or_default()
            .as_millis();
        let file = dir.join(format!("tui-{start}-pid{}.log", std::process::id()));
        let result = fs::create_dir_all(dir)
            .and_then(|_| OpenOptions::new().create_new(true).write(true).open(file));
        Self(result.ok())
    }

    pub fn note(&self, message: &'static str) {
        if let Some(mut log) = self.0.as_ref() {
            let _ = writeln!(log, "{message}");
        }
    }
}
