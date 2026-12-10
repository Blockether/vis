//! User namespaces for the Linux jail.
//!
//! The Linux jail starts each worker in a new user namespace. Ubuntu 23.10 and
//! later can refuse a user namespace to a program that has no AppArmor profile
//! that allows it (`kernel.apparmor_restrict_unprivileged_userns = 1`). Then no
//! confined worker can start. This module finds that state and gives the fix.
//!
//! The jail library runs in the process that starts the worker, so the AppArmor
//! profile must name that executable: the installed engine.

use std::path::Path;

/// The sysctl that makes AppArmor restrict unprivileged user namespaces.
pub const RESTRICT_SYSCTL: &str = "/proc/sys/kernel/apparmor_restrict_unprivileged_userns";
/// The AppArmor profile that Vis installs.
pub const PROFILE_PATH: &str = "/etc/apparmor.d/vis-agent";
/// The name of the AppArmor profile that Vis installs.
pub const PROFILE_NAME: &str = "vis-agent";

/// Whether this program can make the user namespace that the jail needs.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Namespaces {
    /// The jail can start its worker.
    Available,
    /// AppArmor refuses user namespaces to this program.
    AppArmor,
    /// The kernel refuses user namespaces for another reason.
    Unavailable(String),
}

/// What is wrong and how to fix it.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Diagnosis {
    /// One sentence for the person: the problem and its effect.
    pub problem: String,
    /// How to fix it.
    pub fix: String,
}

/// The program pattern for the AppArmor profile. An installed bundle changes
/// its folder on each update, so its folder name becomes a glob.
pub fn program_pattern(exe: &Path) -> Option<String> {
    let text = exe.to_str()?;
    // Quoted attachments still expand AppArmor patterns and variables.
    if !exe.is_absolute()
        || !text
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || b"/._-+ ".contains(&b))
    {
        return None;
    }
    let parts: Vec<&str> = text.split('/').collect();
    Some(match parts.as_slice() {
        [head @ .., "install", "bundles", _bundle, "vis-agent-native"] if !head.is_empty() => {
            format!("{}/install/bundles/*/vis-agent-native", head.join("/"))
        }
        _ => text.to_owned(),
    })
}

/// The AppArmor profile that lets `program` make user namespaces. It confines
/// nothing else: the jail itself confines the worker.
pub fn profile(program: &str) -> String {
    let program = program.replace('\\', "\\\\").replace('"', "\\\"");
    format!(
        "# Vis: allow the jail in the installed engine to make user namespaces.\n\
         abi <abi/4.0>,\n\
         include <tunables/global>\n\
         \n\
         profile {PROFILE_NAME} \"{program}\" flags=(unconfined) {{\n  \
         userns,\n\
         \n  \
         include if exists <local/{PROFILE_NAME}>\n\
         }}\n"
    )
}

/// The diagnosis for `state`, or `None` when the jail can start.
pub fn diagnose(state: &Namespaces, exe: &Path) -> Option<Diagnosis> {
    match state {
        Namespaces::Available => None,
        Namespaces::AppArmor => Some(Diagnosis {
            problem: "AppArmor does not let Vis make the user namespace that the Linux jail needs \
                      (kernel.apparmor_restrict_unprivileged_userns is 1). Session runtime tools \
                      cannot start."
                .into(),
            fix: apparmor_fix(exe),
        }),
        Namespaces::Unavailable(reason) => Some(Diagnosis {
            problem: format!(
                "Linux does not let Vis make the user namespace that the jail needs ({reason}). \
                 Session runtime tools cannot start."
            ),
            fix: "Enable unprivileged user namespaces: set kernel.unprivileged_userns_clone=1 \
                  and a non-zero user.max_user_namespaces, or run Vis outside a container that \
                  blocks them."
                .into(),
        }),
    }
}

fn apparmor_fix(exe: &Path) -> String {
    let Some(program) = program_pattern(exe) else {
        return "Install Vis in a directory with a plain path, then run `vis-agent apparmor`."
            .into();
    };
    let restart = "Then restart the gateway: vis-agent gateway stop";
    if program.contains('*') {
        return format!("Run `vis-agent apparmor` as the Vis user (it asks for sudo).\n{restart}");
    }
    format!(
        "Load an AppArmor profile for this standalone engine:\n\
         sudo tee {PROFILE_PATH} <<'EOF'\n{}EOF\n\
         sudo apparmor_parser -r {PROFILE_PATH}\n{restart}",
        profile(&program)
    )
}

/// True when the sysctl says that AppArmor restricts user namespaces.
pub fn apparmor_restricts(sysctl: &str) -> bool {
    sysctl.trim() == "1"
}

/// Test whether this program can make the user namespace that the jail needs.
#[cfg(target_os = "linux")]
pub fn probe() -> Namespaces {
    let restricted =
        std::fs::read_to_string(RESTRICT_SYSCTL).is_ok_and(|text| apparmor_restricts(&text));
    match linux::child() {
        Ok(()) => Namespaces::Available,
        Err(_) if restricted => Namespaces::AppArmor,
        Err(reason) => Namespaces::Unavailable(reason),
    }
}

/// User namespaces are a Linux matter. Other systems have their own jail.
#[cfg(not(target_os = "linux"))]
pub fn probe() -> Namespaces {
    Namespaces::Available
}

#[cfg(target_os = "linux")]
mod linux {
    use std::ffi::CString;

    const STEPS: [&str; 4] = [
        "",
        "cannot make a user namespace",
        "cannot map the user ID in the namespace",
        "cannot change mounts in the namespace",
    ];

    /// Make a user and mount namespace in a child, as the jail does, and map
    /// the user. AppArmor allows the namespace but refuses the map or the mount.
    pub(super) fn child() -> Result<(), String> {
        // SAFETY: getuid has no preconditions.
        let uid = unsafe { libc::getuid() };
        let map = format!("0 {uid} 1");
        let (Ok(setgroups), Ok(uid_map), Ok(root)) = (
            CString::new("/proc/self/setgroups"),
            CString::new("/proc/self/uid_map"),
            CString::new("/"),
        ) else {
            return Err("cannot prepare the namespace test".into());
        };
        // SAFETY: the child calls only async-signal-safe functions and _exit.
        let pid = unsafe { libc::fork() };
        if pid < 0 {
            return Err(std::io::Error::last_os_error().to_string());
        }
        if pid == 0 {
            // The child calls only async-signal-safe functions on buffers made before fork.
            exit_child(in_namespace(&setgroups, &uid_map, map.as_bytes(), &root));
        }
        let mut status = 0;
        // SAFETY: pid is the child made above.
        while unsafe { libc::waitpid(pid, &raw mut status, 0) } < 0 {
            let error = std::io::Error::last_os_error();
            if error.kind() != std::io::ErrorKind::Interrupted {
                return Err(error.to_string());
            }
        }
        if !libc::WIFEXITED(status) {
            return Err("the namespace test stopped".into());
        }
        match usize::try_from(libc::WEXITSTATUS(status)) {
            Ok(0) => Ok(()),
            Ok(step) => Err(STEPS
                .get(step)
                .map_or("the namespace test failed", |s| s)
                .into()),
            Err(_) => Err("the namespace test failed".into()),
        }
    }

    /// The step that failed in the child, or 0. Only async-signal-safe calls.
    fn in_namespace(setgroups: &CString, uid_map: &CString, map: &[u8], root: &CString) -> i32 {
        // SAFETY: unshare takes only flags.
        if unsafe { libc::unshare(libc::CLONE_NEWUSER | libc::CLONE_NEWNS) } != 0 {
            return 1;
        }
        // A kernel without the setgroups file still maps the user.
        let _ = write_file(setgroups, b"deny");
        if !write_file(uid_map, map) {
            return 2;
        }
        // SAFETY: the target is a terminated path. The other pointers may be null.
        let private = unsafe {
            libc::mount(
                std::ptr::null(),
                root.as_ptr(),
                std::ptr::null(),
                libc::MS_REC | libc::MS_PRIVATE,
                std::ptr::null(),
            )
        };
        if private == 0 { 0 } else { 3 }
    }

    fn write_file(path: &CString, data: &[u8]) -> bool {
        // SAFETY: path is a terminated string.
        let fd = unsafe { libc::open(path.as_ptr(), libc::O_WRONLY) };
        if fd < 0 {
            return false;
        }
        // SAFETY: data is a live buffer of data.len() bytes.
        let written = unsafe { libc::write(fd, data.as_ptr().cast(), data.len()) };
        // SAFETY: fd is the descriptor opened above.
        unsafe { libc::close(fd) };
        usize::try_from(written).is_ok_and(|count| count == data.len())
    }

    fn exit_child(code: i32) -> ! {
        // SAFETY: _exit ends the forked child without running parent destructors.
        unsafe { libc::_exit(code) }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn bundle_folders_become_a_glob() {
        assert_eq!(
            program_pattern(Path::new(
                "/home/ann/.vis/install/bundles/build-0a1b/vis-agent-native"
            ))
            .as_deref(),
            Some("/home/ann/.vis/install/bundles/*/vis-agent-native")
        );
        assert_eq!(
            program_pattern(Path::new("/usr/local/bin/vis-agent")).as_deref(),
            Some("/usr/local/bin/vis-agent")
        );
    }

    #[test]
    fn the_executable_path_cannot_add_profile_patterns() {
        for path in [
            "/home/*/.vis/install/bundles/build/vis-agent-native",
            "/home/{ann,bob}/vis-agent",
            "/home/ann\nEOF\n/vis-agent",
            "relative/vis-agent",
        ] {
            assert!(program_pattern(Path::new(path)).is_none(), "{path:?}");
        }
        assert_eq!(
            program_pattern(Path::new("/tmp/install/bundles/build/other-program")).as_deref(),
            Some("/tmp/install/bundles/build/other-program")
        );
    }

    #[test]
    fn the_profile_allows_user_namespaces_only_for_the_program() {
        let text = profile("/home/a b/.vis/install/bundles/*/vis-agent-native");
        assert!(text.contains(
            "profile vis-agent \"/home/a b/.vis/install/bundles/*/vis-agent-native\" flags=(unconfined) {"
        ));
        assert!(text.contains("\n  userns,\n"));
        assert!(text.starts_with("# Vis"));
        assert!(text.ends_with("}\n"));
    }

    #[test]
    fn an_apparmor_refusal_names_only_the_scoped_fix() {
        let exe = Path::new("/home/ann/.vis/install/bundles/build/vis-agent-native");
        let found = diagnose(&Namespaces::AppArmor, exe).unwrap();
        assert!(
            found
                .problem
                .contains("apparmor_restrict_unprivileged_userns")
        );
        assert!(found.problem.contains("cannot start"));
        assert!(found.fix.contains("vis-agent apparmor"));
        assert!(!found.fix.contains("sysctl"), "{}", found.fix);
        let standalone = apparmor_fix(Path::new("/tmp/vis-agent"));
        assert!(standalone.contains("apparmor_parser -r"));
        assert!(standalone.contains("\"/tmp/vis-agent\""));
        assert!(!standalone.contains("sysctl"), "{standalone}");
        assert_eq!(diagnose(&Namespaces::Available, exe), None);
    }

    /// On a host where AppArmor restricts user namespaces, the probe must say so.
    #[cfg(target_os = "linux")]
    #[test]
    fn the_probe_finds_an_apparmor_restriction() {
        let restricted =
            std::fs::read_to_string(RESTRICT_SYSCTL).is_ok_and(|text| apparmor_restricts(&text));
        let state = probe();
        if restricted {
            assert_eq!(state, Namespaces::AppArmor);
        } else {
            eprintln!("user namespaces on this host: {state:?}");
        }
    }

    #[test]
    fn only_one_restricts() {
        for (text, expected) in [("1\n", true), ("0\n", false), ("", false)] {
            assert_eq!(apparmor_restricts(text), expected, "{text:?}");
        }
    }
}
