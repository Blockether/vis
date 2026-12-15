//! Keep macOS awake while an automation run executes: `caffeinate -i -s -w <gateway pid>`.
//! `-w` also ends the assertion when the gateway exits. Other systems do nothing.

#[derive(Default)]
pub(crate) struct Awake {
    /// The `caffeinate` process. Always `None` on other systems.
    child: Option<std::process::Child>,
}

impl Awake {
    /// Hold the assertion while `running` is true and release it after.
    #[cfg(target_os = "macos")]
    pub(crate) fn set(&mut self, running: bool) {
        if running == self.child.is_some() {
            return;
        }
        if let Some(mut child) = self.child.take() {
            let _ = child.kill();
            let _ = child.wait();
            return;
        }
        self.child = std::process::Command::new("/usr/bin/caffeinate")
            .args(["-i", "-s", "-w", &std::process::id().to_string()])
            .stdin(std::process::Stdio::null())
            .stdout(std::process::Stdio::null())
            .stderr(std::process::Stdio::null())
            .spawn()
            .ok();
    }

    #[cfg(not(target_os = "macos"))]
    pub(crate) fn set(&mut self, _running: bool) {
        self.child = None;
    }

    #[cfg(all(test, target_os = "macos"))]
    fn holds(&self) -> Option<u32> {
        self.child.as_ref().map(std::process::Child::id)
    }
}

impl Drop for Awake {
    fn drop(&mut self) {
        self.set(false);
    }
}

#[cfg(all(test, target_os = "macos"))]
mod tests {
    use super::*;

    #[test]
    fn a_running_automation_holds_one_assertion_and_releases_it() {
        let mut awake = Awake::default();
        awake.set(true);
        let pid = awake.holds().expect("caffeinate started");
        awake.set(true);
        assert_eq!(awake.holds(), Some(pid));
        let alive = |pid: u32| crate::discovery::pid_alive(i64::from(pid));
        assert!(alive(pid));
        awake.set(false);
        assert_eq!(awake.holds(), None);
        assert!(!alive(pid));
    }
}
