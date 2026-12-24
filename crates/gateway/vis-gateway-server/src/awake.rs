//! One idle sleep assertion per gateway. The display can still sleep.
use std::sync::{
    Arc,
    atomic::{AtomicBool, Ordering},
};
use vis_gateway_core::{AwakeStatus, Gateway};

fn requested(mode: &str, turns: usize, automation: bool) -> bool {
    match mode {
        "on" => true,
        "agent" => turns > 0 || automation,
        _ => false,
    }
}

pub(crate) async fn monitor(gateway: Arc<Gateway>, automation: Arc<AtomicBool>) {
    let service = &gateway.services().configuration;
    let mut paths = service.paths.clone();
    paths.root = None;
    let mut generation = None;
    let mut mode = String::new();
    let mut awake = Awake::default();
    let mut refresh = 0_u8;
    loop {
        let current = crate::host::prompt_watch::generation();
        if refresh == 0 || generation != Some(current) {
            generation = Some(current);
            refresh = 30;
            if let Ok(config) =
                vis_config::Config::read(service.files.clone(), paths.clone(), Default::default())
                    .await
                && let Some(serde_json::Value::String(value)) =
                    vis_config::settings::global_value(&config, "keep_awake")
            {
                mode = value;
            }
        }
        refresh = refresh.saturating_sub(1);
        let turns = gateway.services().turns.status_running_count();
        gateway.set_awake_status(
            awake
                .set(requested(&mode, turns, automation.load(Ordering::SeqCst)))
                .await,
        );
        tokio::time::sleep(std::time::Duration::from_secs(1)).await;
    }
}

#[derive(Default)]
struct Awake {
    hold: Option<platform::Hold>,
    retry: Option<tokio::time::Instant>,
}

impl Awake {
    async fn set(&mut self, needed: bool) -> AwakeStatus {
        use tokio::time::Instant;
        if !needed {
            *self = Self::default();
            return AwakeStatus::Inactive;
        }
        #[cfg(target_os = "linux")]
        let active = self.hold.as_mut().is_some_and(platform::Hold::alive);
        #[cfg(not(target_os = "linux"))]
        let active = self.hold.is_some();
        if active {
            return AwakeStatus::Active;
        }
        self.hold = None;
        if self.retry.is_some_and(|at| at > Instant::now()) {
            return AwakeStatus::Unavailable;
        }
        #[cfg(target_os = "linux")]
        let acquire = platform::Hold::acquire();
        #[cfg(not(target_os = "linux"))]
        let acquire = std::future::ready(platform::Hold::acquire());
        self.hold = acquire.await;
        if self.hold.is_some() {
            self.retry = None;
            AwakeStatus::Active
        } else {
            if self.retry.is_none() {
                glog!("Cannot prevent idle sleep on this host. Retrying in 30 seconds.");
            }
            self.retry = Instant::now().checked_add(std::time::Duration::from_secs(30));
            AwakeStatus::Unavailable
        }
    }
}

#[cfg(target_os = "macos")]
mod platform {
    use std::ffi::{CStr, c_void};
    type CFString = *const c_void;

    #[link(name = "CoreFoundation", kind = "framework")]
    unsafe extern "C" {
        fn CFStringCreateWithCString(
            allocator: *const c_void,
            text: *const std::ffi::c_char,
            encoding: u32,
        ) -> CFString;
        fn CFRelease(value: CFString);
    }
    #[link(name = "IOKit", kind = "framework")]
    unsafe extern "C" {
        fn IOPMAssertionCreateWithName(
            kind: CFString,
            level: u32,
            name: CFString,
            id: *mut u32,
        ) -> i32;
        fn IOPMAssertionRelease(id: u32) -> i32;
    }
    struct Text(CFString);
    impl Text {
        fn new(text: &CStr) -> Option<Self> {
            // SAFETY: NUL-terminated UTF-8. A null allocator selects the default.
            let ptr =
                unsafe { CFStringCreateWithCString(std::ptr::null(), text.as_ptr(), 0x0800_0100) };
            (!ptr.is_null()).then(|| Self(ptr))
        }
    }
    impl Drop for Text {
        fn drop(&mut self) {
            // SAFETY: owned non-null Create result.
            unsafe { CFRelease(self.0) };
        }
    }
    pub(super) struct Hold(pub(super) u32);
    impl Hold {
        pub(super) fn acquire() -> Option<Self> {
            let kind = Text::new(c"PreventUserIdleSystemSleep")?;
            let name = Text::new(c"Vis gateway")?;
            let mut id = 0;
            // SAFETY: both strings live through the call; id is writable. 255 = kIOPMAssertionLevelOn.
            let result = unsafe { IOPMAssertionCreateWithName(kind.0, 255, name.0, &mut id) };
            (result == 0).then(|| Self(id))
        }
    }
    impl Drop for Hold {
        fn drop(&mut self) {
            // SAFETY: only a successful create yields a Hold. Release it once.
            unsafe { IOPMAssertionRelease(self.0) };
        }
    }
}

#[cfg(windows)]
mod platform {
    use std::sync::mpsc::{Sender, channel};

    #[link(name = "kernel32")]
    unsafe extern "system" {
        fn SetThreadExecutionState(flags: u32) -> u32;
    }
    const CONTINUOUS: u32 = 0x8000_0000;
    const SYSTEM_REQUIRED: u32 = 1;
    /// Windows ties the execution state to one thread. A thread of its own keeps the
    /// state until this value drops the sender.
    pub(super) struct Hold(
        #[expect(dead_code, reason = "the thread waits for its drop")] Sender<()>,
    );
    impl Hold {
        pub(super) fn acquire() -> Option<Self> {
            let (release, released) = channel::<()>();
            let (ready, held) = channel();
            std::thread::Builder::new()
                .name("vis-awake".into())
                .spawn(move || {
                    // SAFETY: valid execution flags, no pointers.
                    let previous = unsafe { SetThreadExecutionState(CONTINUOUS | SYSTEM_REQUIRED) };
                    if ready.send(previous != 0).is_ok() && previous != 0 {
                        // Ends with an error when the hold is gone.
                        let _ = released.recv();
                    }
                    // SAFETY: the same thread set the state.
                    unsafe { SetThreadExecutionState(CONTINUOUS) };
                })
                .ok()?;
            held.recv().ok()?.then_some(Self(release))
        }
    }
}

#[cfg(any(target_os = "linux", test))]
fn wsl_kernel(release: &str) -> bool {
    release.to_ascii_lowercase().contains("microsoft")
}

#[cfg(target_os = "linux")]
mod platform {
    use std::process::Stdio;
    use tokio::{
        io::AsyncReadExt,
        process::{Child, Command},
    };
    pub(super) struct Hold(Child);
    impl Hold {
        pub(super) async fn acquire() -> Option<Self> {
            if std::env::var_os("WSL_INTEROP").is_some()
                || std::env::var_os("WSL_DISTRO_NAME").is_some()
                // A service started by systemd may inherit neither variable.
                || std::fs::read_to_string("/proc/sys/kernel/osrelease")
                    .is_ok_and(|release| super::wsl_kernel(&release))
            {
                // logind cannot prevent the Windows host from sleeping.
                return Self::start("powershell.exe", &["-NoProfile", "-NonInteractive", "-Command", r#"$p = Add-Type -Namespace Vis -Name Power -PassThru -MemberDefinition '[DllImport("kernel32.dll")] public static extern uint SetThreadExecutionState(uint flags);'; if ($p::SetThreadExecutionState([uint32]2147483649)) { [Console]::Out.Write('1'); [void][Console]::In.ReadToEnd() }"#]).await;
            }
            // Only signal readiness after the inhibitor launches our command. EOF
            // releases it even if the gateway is killed without running Drop.
            let wait = "printf 1; exec /bin/cat >/dev/null";
            if let Some(hold) = Self::start(
                "/usr/bin/systemd-inhibit",
                &[
                    "--what=sleep",
                    "--mode=block",
                    "--who=Vis",
                    "--why=Keep computer awake",
                    "/bin/sh",
                    "-c",
                    wait,
                ],
            )
            .await
            {
                return Some(hold);
            }
            Self::start(
                "/usr/bin/gnome-session-inhibit",
                &[
                    "--inhibit",
                    "suspend",
                    "--reason",
                    "Vis gateway",
                    "/bin/sh",
                    "-c",
                    wait,
                ],
            )
            .await
        }
        async fn start(program: &str, args: &[&str]) -> Option<Self> {
            let mut child = Command::new(program)
                .args(args)
                .stdin(Stdio::piped())
                .stdout(Stdio::piped())
                .stderr(Stdio::null())
                .kill_on_drop(true)
                .spawn()
                .ok()?;
            let ready = tokio::time::timeout(
                std::time::Duration::from_secs(5),
                child.stdout.as_mut()?.read_u8(),
            )
            .await
            .ok()?
            .ok()?;
            if ready != b'1' || child.try_wait().ok()?.is_some() {
                return None;
            }
            Some(Self(child))
        }
        pub(super) fn alive(&mut self) -> bool {
            matches!(self.0.try_wait(), Ok(None))
        }
    }
}

#[cfg(not(any(target_os = "macos", target_os = "linux", windows)))]
mod platform {
    pub(super) enum Hold {}
    impl Hold {
        pub(super) fn acquire() -> Option<Self> {
            None
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn detects_wsl_services_without_interactive_environment() {
        assert!(wsl_kernel("6.6.87.2-microsoft-standard-WSL2"));
        assert!(wsl_kernel("4.4.0-19041-Microsoft"));
        assert!(!wsl_kernel("6.11.0-25-generic"));
    }

    #[test]
    fn policy_counts_all_turns_but_not_scheduled_future_work() {
        assert!(requested("on", 0, false));
        assert!(!requested("off", 2, true));
        assert!(requested("agent", 2, false));
        assert!(requested("agent", 1, false));
        assert!(requested("agent", 0, true));
        assert!(!requested("agent", 0, false));
    }

    #[cfg(any(target_os = "macos", windows))]
    #[tokio::test]
    async fn a_running_automation_holds_one_assertion_and_releases_it() {
        let mut awake = Awake::default();
        assert_eq!(awake.set(true).await, AwakeStatus::Active);
        #[cfg(target_os = "macos")]
        let id = awake.hold.as_ref().unwrap().0;
        assert_eq!(awake.set(true).await, AwakeStatus::Active);
        #[cfg(target_os = "macos")]
        assert_eq!(awake.hold.as_ref().unwrap().0, id);
        assert_eq!(awake.set(false).await, AwakeStatus::Inactive);
        assert!(awake.hold.is_none());
    }
}
