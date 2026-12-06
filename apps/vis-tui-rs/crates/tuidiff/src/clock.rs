use crate::terminal::Terminal;
use anyhow::{Context, Result, ensure};
use std::{
    fs,
    io::Write,
    path::Path,
    time::{Duration, Instant},
};
use tempfile::{NamedTempFile, TempDir};

pub struct Clock {
    directory: TempDir,
    now_ms: i64,
}

impl Clock {
    pub fn new(now_ms: i64) -> Result<Self> {
        let clock = Self {
            directory: tempfile::tempdir().context("create test clock directory")?,
            now_ms,
        };
        clock.publish()?;
        Ok(clock)
    }

    pub fn path(&self) -> &Path {
        self.directory.path()
    }

    fn publish(&self) -> Result<()> {
        let mut next = NamedTempFile::new_in(self.path())?;
        write!(next, "{}", self.now_ms)?;
        next.persist(self.path().join("now-ms"))?;
        Ok(())
    }

    pub fn tick(&mut self, millis: u32, terminal: &mut Terminal) -> Result<()> {
        self.now_ms = self
            .now_ms
            .checked_add(i64::from(millis))
            .context("test clock overflow")?;
        self.publish()?;
        let expected = self.now_ms.to_string();
        let painted = self.path().join("painted-ms");
        let deadline = Instant::now() + Duration::from_secs(30);
        while !fs::read_to_string(&painted).is_ok_and(|value| value == expected) {
            ensure!(
                Instant::now() < deadline,
                "client did not paint at test time {expected}"
            );
            terminal.pump_for(Duration::from_millis(10))?;
        }
        terminal.wait_idle(Duration::from_millis(30))
    }
}
