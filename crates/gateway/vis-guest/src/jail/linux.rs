//! Compile live paths for the bubblewrap in the pinned jail library.

#[path = "linux_landlock.rs"]
pub(super) mod landlock;

use crate::jail::{abi::LaunchPolicy, files::real_or_missing};
use std::{
    collections::BTreeSet,
    env,
    ffi::OsString,
    fs, io,
    path::{Component, Path, PathBuf},
    process::Command,
};
use vis_policy::{Egress, Profile, Rule};

pub(crate) const SYSTEM: &[&str] = &[
    "/usr", "/bin", "/sbin", "/lib", "/lib64", "/lib32", "/etc", "/opt", "/nix", "/run", "/var/lib",
];
const LOADER_DATA: &[&str] = &[
    "/etc/ld.so.cache",
    "/etc/localtime",
    "/usr/share/zoneinfo",
    "/etc/ssl/certs",
    "/etc/nsswitch.conf",
    "/etc/passwd",
    "/etc/group",
];
const LIB_ROOTS: &[&str] = &[
    "/lib",
    "/lib64",
    "/lib32",
    "/usr/lib",
    "/usr/lib64",
    "/usr/lib32",
];
const MAX_LIBRARIES: usize = 8192;
const BIN: &[&str] = &[
    "/usr/bin",
    "/bin",
    "/usr/sbin",
    "/sbin",
    "/usr/local/bin",
    "/usr/local/sbin",
];

pub(super) fn compile(
    profile: &Profile,
    _home: &Path,
    temp: &Path,
    command: &mut Command,
) -> io::Result<LaunchPolicy> {
    let mut launch = LaunchPolicy {
        confined: true,
        explicit_env: profile.explicit_env,
        ..LaunchPolicy::default()
    };
    let args = &mut launch.prefix;
    // The PID namespace gives forced tree stop a kernel boundary even if a
    // descendant calls setsid. Do not share the host PID namespace.
    args.extend(
        [
            "visjail",
            "--die-with-parent",
            "--unshare-pid",
            "--proc",
            "/proc",
            "--dev",
            "/dev",
        ]
        .map(OsString::from),
    );
    if profile.start_new_session {
        args.push(OsString::from("--new-session"));
    }
    let mut mounted: Vec<PathBuf> = Vec::new();
    let mut aliases = Vec::new();
    let restricted = profile.exec_root.is_some();
    for path in (if restricted { LOADER_DATA } else { SYSTEM })
        .iter()
        .map(Path::new)
    {
        bind(args, "--ro-bind-try", path, path);
        mounted.push(path.into());
    }
    if restricted {
        worker_libraries(args, &mut mounted, &mut aliases)?;
    }
    let mut read = BTreeSet::new();
    for path in &profile.read_only {
        grant_path(path)?;
        if path.exists() {
            let canonical = path.canonicalize()?;
            read.insert(canonical);
            record_links(path, &mut aliases)?;
        }
    }
    for path in read {
        bind(args, "--ro-bind-try", &path, &path);
        mounted.push(path);
    }
    for path in &profile.exec_files {
        if !path.is_file() || path.canonicalize()? != *path || !restricted {
            return Err(io::Error::other("The reviewed worker executable changed."));
        }
        bind(args, "--ro-bind", path, path);
        mounted.push(path.clone());
    }
    let mut writes = BTreeSet::new();
    let mut missing = Vec::new();
    for path in profile
        .read_write
        .iter()
        .map(PathBuf::as_path)
        // Host programs get their private temp directory, not other sessions' files.
        .chain((!restricted && !profile.program).then_some(Path::new("/tmp")))
        .chain([temp])
    {
        grant_path(path)?;
        match path.canonicalize() {
            Ok(canonical) => {
                record_links(path, &mut aliases)?;
                writes.insert(canonical);
            }
            Err(e) if e.kind() == io::ErrorKind::NotFound => {
                let resolved = resolve_missing(path);
                missing.push((path, resolved));
            }
            Err(e) => return Err(e),
        }
    }
    for (path, resolved) in missing {
        if !resolved.is_ok_and(|p| writes.iter().any(|dir| dir.is_dir() && p.starts_with(dir))) {
            return Err(io::Error::new(
                io::ErrorKind::PermissionDenied,
                format!(
                    "Process denied: Linux cannot grant write access to a missing path: {}",
                    path.display()
                ),
            ));
        }
    }
    let shared: Vec<_> = writes
        .iter()
        .filter(|p| !profile.unix_socket_dirs.contains(p))
        .cloned()
        .collect();
    for path in writes {
        if !(profile.unix_socket_dirs.contains(&path)
            && shared.iter().any(|dir| path.starts_with(dir)))
        {
            bind(args, "--bind-try", &path, &path);
        }
        mounted.push(path);
    }
    aliases.sort_by_key(|(link, _)| link.components().count());
    for (link, target) in aliases {
        if !mounted.iter().any(|dir| link.starts_with(dir)) {
            bind(args, "--symlink", &target, &link);
            mounted.push(link);
        }
    }
    for path in expand(&profile.deny_write)? {
        bind(args, "--ro-bind-try", &path, &path);
    }
    let mut masked_dirs = Vec::new();
    for path in expand(&profile.deny_read)? {
        if path.is_dir() {
            args.extend(["--tmpfs".into(), path.as_os_str().to_owned()]);
            masked_dirs.push(path);
        } else {
            bind(args, "--ro-bind-try", Path::new("/dev/null"), &path);
        }
    }
    let mut masked = BTreeSet::new();
    for path in expand(&profile.deny_exec)? {
        if let Some(name) = path.file_name() {
            masked.extend(BIN.iter().map(|directory| Path::new(directory).join(name)));
        }
        masked.insert(path);
    }
    for path in masked.into_iter().filter(|p| p.exists()) {
        bind(args, "--ro-bind-try", Path::new("/dev/null"), &path);
    }
    if profile.keychain
        && let Some(runtime) = env::var_os("XDG_RUNTIME_DIR")
        && let Some(bus) =
            Some(Path::new(&runtime).join("bus")).filter(|p| p.is_absolute() && p.exists())
    {
        bind(args, "--ro-bind-try", &bus, &bus);
        let mut address = OsString::from("unix:path=");
        address.push(bus);
        if !profile.explicit_env {
            command.env("DBUS_SESSION_BUS_ADDRESS", address);
        }
    }
    launch.proxy_port = match profile.egress {
        Egress::Proxy { port, .. } if port > 0 => port,
        Egress::Proxy { .. } => {
            return Err(io::Error::new(
                io::ErrorKind::InvalidInput,
                "The proxy port must not be zero",
            ));
        }
        _ => 0,
    };
    launch.inbound_port = profile.inbound.first().copied().unwrap_or_default();
    if profile.inbound.first() == Some(&0) {
        return Err(io::Error::new(
            io::ErrorKind::InvalidInput,
            "The inbound port must not be zero",
        ));
    }
    if profile.egress == Egress::Off && launch.inbound_port == 0 {
        args.push("--unshare-net".into());
    }
    // Finish the mounts before a read-only mask can block a nested mount.
    for path in masked_dirs {
        args.extend(["--remount-ro".into(), path.into_os_string()]);
    }
    // Explicit writable mounts stay writable. Synthetic parents do not.
    args.extend(["--remount-ro".into(), "/".into()]);
    args.extend([
        "--chdir".into(),
        command
            .get_current_dir()
            .ok_or_else(|| {
                io::Error::new(
                    io::ErrorKind::InvalidInput,
                    "The confined working directory is required",
                )
            })?
            .as_os_str()
            .to_owned(),
        "--".into(),
    ]);
    Ok(launch)
}

fn worker_libraries(
    args: &mut Vec<OsString>,
    mounted: &mut Vec<PathBuf>,
    aliases: &mut Vec<(PathBuf, PathBuf)>,
) -> io::Result<()> {
    let mut paths = BTreeSet::new();
    for root in LIB_ROOTS.iter().map(Path::new) {
        if let Ok(real) = root.canonicalize()
            && root != real
            && LIB_ROOTS.iter().any(|entry| Path::new(entry) == real)
        {
            aliases.push((root.into(), real));
        } else {
            collect_libraries(root, &mut paths, true)?;
        }
    }
    for path in paths {
        bind(args, "--ro-bind-try", &path, &path);
        mounted.push(path);
    }
    Ok(())
}

fn collect_libraries(
    directory: &Path,
    paths: &mut BTreeSet<PathBuf>,
    multiarch: bool,
) -> io::Result<()> {
    if !directory.is_dir() {
        return Ok(());
    }
    for file in directory.read_dir()? {
        let file = file?;
        let name = file.file_name();
        let Some(name) = name.to_str() else {
            continue;
        };
        let library = (name.starts_with("lib") || name.starts_with("ld"))
            && name.split_once(".so").is_some_and(|(_, tail)| {
                tail.is_empty()
                    || tail.strip_prefix('.').is_some_and(|s| {
                        !s.is_empty()
                            && s.bytes()
                                .all(|b| b.is_ascii_alphanumeric() || b"_.-".contains(&b))
                    })
            });
        if library && file.path().is_file() {
            paths.insert(file.path());
            if paths.len() > MAX_LIBRARIES {
                return Err(io::Error::other(
                    "Too many system library paths for a worker.",
                ));
            }
        } else if multiarch
            && name.split_once("-linux-").is_some_and(|(arch, abi)| {
                !arch.is_empty()
                    && arch
                        .bytes()
                        .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || b == b'_')
                    && ["gnu", "musl"].into_iter().any(|prefix| {
                        abi.strip_prefix(prefix).is_some_and(|s| {
                            s.bytes()
                                .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit())
                        })
                    })
            })
        {
            collect_libraries(&file.path(), paths, false)?;
        }
    }
    Ok(())
}

fn grant_path(path: &Path) -> io::Result<()> {
    if !path.is_absolute()
        || path.parent().is_none()
        || path.components().any(|c| matches!(c, Component::ParentDir))
    {
        Err(io::Error::new(
            io::ErrorKind::InvalidInput,
            "A jail grant needs an absolute, non-root path",
        ))
    } else {
        Ok(())
    }
}

fn bind(args: &mut Vec<OsString>, flag: &str, from: &Path, to: &Path) {
    args.extend([flag.into(), from.as_os_str().into(), to.as_os_str().into()]);
}

fn record_links(path: &Path, out: &mut Vec<(PathBuf, PathBuf)>) -> io::Result<()> {
    for ancestor in path.ancestors() {
        if fs::symlink_metadata(ancestor)?.is_symlink() {
            let entry = (ancestor.to_owned(), ancestor.canonicalize()?);
            if !out.contains(&entry) {
                out.push(entry);
            }
        }
    }
    Ok(())
}

fn resolve_missing(path: &Path) -> io::Result<PathBuf> {
    for ancestor in path.ancestors() {
        if fs::symlink_metadata(ancestor).is_ok_and(|m| m.is_symlink()) {
            ancestor.canonicalize()?;
        }
    }
    real_or_missing(path)
}

fn expand(rules: &[Rule]) -> io::Result<BTreeSet<PathBuf>> {
    let mut out = BTreeSet::new();
    for rule in rules {
        let mut pending = vec![rule.root().to_owned()];
        while let Some(path) = pending.pop() {
            let metadata = match fs::symlink_metadata(&path) {
                Ok(metadata) => metadata,
                Err(e) if e.kind() == io::ErrorKind::NotFound => continue,
                Err(e) => return Err(e),
            };
            if rule.covers(&path) {
                out.insert(path);
            } else if rule.is_glob() && metadata.is_dir() {
                for entry in fs::read_dir(path)? {
                    pending.push(entry?.path());
                }
            }
        }
    }
    Ok(out)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn host_program_mounts_private_temp_without_shared_tmp() {
        let profile = Profile {
            program: true,
            ..Profile::default()
        };
        let mut command = Command::new("/bin/sh");
        command.current_dir("/usr");
        let private = vis_testkit::current_workspace()
            .unwrap()
            .canonicalize()
            .unwrap();
        let plan = compile(&profile, Path::new("/home"), &private, &mut command).unwrap();
        let writable = |path: &Path| {
            plan.prefix
                .windows(3)
                .any(|args| args[0] == "--bind-try" && args[2] == path.as_os_str())
        };
        assert!(writable(&private));
        assert!(!writable(Path::new("/tmp")));
    }

    #[test]
    fn locks_masks_and_root_after_mounts() {
        let root = vis_testkit::current_workspace()
            .unwrap()
            .join("crates/gateway/vis-guest")
            .canonicalize()
            .unwrap();
        let masked = root.join("src");
        let file = masked.join("jail").join("linux.rs");
        let profile = Profile {
            start_new_session: true,
            read_write: vec![root.clone()],
            deny_read: vec![Rule::literal(masked.clone()).unwrap()],
            deny_exec: vec![Rule::literal(file.clone()).unwrap()],
            ..Profile::default()
        };
        let mut command = Command::new("/bin/sh");
        command.current_dir(&root);
        let plan = compile(&profile, Path::new("/home"), &root, &mut command).unwrap();
        let args = plan.prefix;
        let pair = |flag: &str, path: &Path| {
            args.windows(2)
                .position(|pair| pair[0] == flag && pair[1] == path.as_os_str())
                .unwrap()
        };
        assert!(args.iter().any(|arg| arg == "--new-session"));
        let mask = pair("--tmpfs", &masked);
        let nested = args
            .windows(3)
            .position(|a| {
                a[0] == "--ro-bind-try" && a[1] == "/dev/null" && a[2] == file.as_os_str()
            })
            .unwrap();
        let lock_mask = pair("--remount-ro", &masked);
        let lock_root = pair("--remount-ro", Path::new("/"));
        assert!(pair("--bind-try", &root) < mask);
        assert!(mask < nested && nested < lock_mask && lock_mask < lock_root);
    }

    #[test]
    fn refuses_missing_write_grant_outside_writable_roots() {
        let path = PathBuf::from("/vis-test-missing/closed.txt");
        let profile = Profile {
            read_write: vec![path.clone()],
            ..Profile::default()
        };
        let mut command = Command::new("/bin/sh");
        command.current_dir("/tmp");
        let error = compile(
            &profile,
            Path::new("/home"),
            Path::new("/tmp"),
            &mut command,
        )
        .err()
        .unwrap();
        assert_eq!(error.kind(), io::ErrorKind::PermissionDenied);
        assert_eq!(
            error.to_string(),
            format!(
                "Process denied: Linux cannot grant write access to a missing path: {}",
                path.display()
            )
        );
    }
}
