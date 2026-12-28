//! Compile live paths into a Linux namespace plan for the pinned jail library.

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
    "/usr",
    "/bin",
    "/sbin",
    "/lib",
    "/lib64",
    "/lib32",
    "/etc",
    "/opt",
    "/nix",
    // Tool data only. `/run` and the rest of `/var/lib` hold the sockets of host
    // services, and a read-only mount does not stop a connection.
    "/var/lib/dpkg",
    "/var/lib/apt",
    "/var/lib/rpm",
    "/var/lib/pacman",
    "/var/lib/alternatives",
    "/var/lib/gems",
    "/var/lib/ghc",
    "/var/lib/texmf",
    "/var/lib/snapd/snap",
    "/var/lib/flatpak",
];
/// NixOS puts its programs behind this link.
const CURRENT_SYSTEM: &str = "/run/current-system";

/// The file behind `/etc/resolv.conf` when it is in `/run`. Name resolution needs it.
fn resolver_file() -> Option<PathBuf> {
    let path = fs::canonicalize("/etc/resolv.conf").ok()?;
    (path.starts_with("/run") && path.is_file()).then_some(path)
}

/// The links between `/etc/resolv.conf` and its file, such as `/run/a -> /run/b`.
/// A missing one in the middle breaks name resolution.
fn resolver_links(out: &mut Vec<(PathBuf, PathBuf)>) -> io::Result<()> {
    let mut path = PathBuf::from("/etc/resolv.conf");
    // The kernel follows at most 40 links.
    for _ in 0..40 {
        let Ok(target) = fs::read_link(&path) else {
            break;
        };
        let mut next = PathBuf::new();
        for part in path.parent().unwrap_or(&path).join(target).components() {
            match part {
                Component::ParentDir => {
                    next.pop();
                }
                Component::CurDir => {}
                Component::Prefix(_) | Component::RootDir | Component::Normal(_) => next.push(part),
            }
        }
        if !next.exists() {
            break;
        }
        record_links(&next, out)?;
        path = next;
    }
    Ok(())
}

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

fn namespace_prefix(args: &mut Vec<OsString>) {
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
}

// A leaf gets no session mounts, host commands, proxy or inherited descriptors.
// The library requires both the v2 flag and the matching offline plan.
pub(super) fn leaf(entry: &Path, run: &Path) -> io::Result<LaunchPolicy> {
    if !super::userns::proxy_available() {
        return Err(io::Error::new(
            io::ErrorKind::Unsupported,
            "Linux leaf workers require user and mount namespaces",
        ));
    }
    let mut launch = LaunchPolicy {
        confined: true,
        explicit_env: true,
        mode: super::abi::LaunchMode::Leaf,
        ..LaunchPolicy::default()
    };
    let args = &mut launch.prefix;
    namespace_prefix(args);
    args.push("--leaf-no-tasks".into());
    let mut mounted = Vec::new();
    let mut aliases = Vec::new();
    worker_libraries(args, &mut mounted, &mut aliases)?;
    append_aliases(args, &mut mounted, aliases);
    bind(args, "--ro-bind", entry, entry);
    bind(args, "--bind-try", run, run);
    args.extend([
        "--unshare-net".into(),
        "--remount-ro".into(),
        "/".into(),
        "--chdir".into(),
        run.as_os_str().into(),
        "--".into(),
    ]);
    Ok(launch)
}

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
    namespace_prefix(args);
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
    } else {
        if let Some(path) = resolver_file() {
            bind(args, "--ro-bind-try", &path, &path);
            mounted.push(path);
        }
        resolver_links(&mut aliases)?;
        let link = Path::new(CURRENT_SYSTEM);
        if let Ok(target) = link.canonicalize()
            && target.starts_with("/nix")
        {
            aliases.push((link.into(), target));
        }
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
        if mounted.contains(&path) {
            continue;
        }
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
        .chain([temp])
    {
        grant_path(path)?;
        match path.canonicalize() {
            Ok(canonical) => {
                record_links(path, &mut aliases)?;
                if canonical == Path::new("/usr") {
                    return Err(io::Error::new(
                        io::ErrorKind::PermissionDenied,
                        "The Linux system root /usr must be read-only",
                    ));
                }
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
    append_aliases(args, &mut mounted, aliases);
    // The session sees its own temp folder as /tmp, never the shared one. visjail
    // mounts a path only at itself, so /tmp is a link. A grant or a deny rule inside the
    // host /tmp needs the real directory there: /tmp then stays closed, and TMPDIR works.
    let tmp = Path::new("/tmp");
    let has_rule = [&profile.deny_write, &profile.deny_read, &profile.deny_exec]
        .into_iter()
        .flatten()
        .any(|rule| rule.root().starts_with(tmp));
    let has_grant = mounted.iter().any(|path| path.starts_with(tmp));
    if !restricted && !profile.program && !has_grant && !has_rule {
        bind(args, "--symlink", &temp.canonicalize()?, tmp);
        mounted.push(tmp.into());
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
    // A literal missing on the host may resolve inside the final guest view.
    let mut denies = expand(&profile.deny_write)?;
    for rule in &profile.deny_write {
        if !rule.is_glob() {
            denies.insert(rule.root().to_owned());
        }
    }
    for path in denies {
        args.extend(["--deny-write".into(), path.into_os_string()]);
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
    project_libraries(args, mounted, aliases, paths)
}

fn project_libraries(
    args: &mut Vec<OsString>,
    mounted: &mut Vec<PathBuf>,
    aliases: &mut Vec<(PathBuf, PathBuf)>,
    paths: BTreeSet<PathBuf>,
) -> io::Result<()> {
    // A loader may point into a different multiarch directory. Recreate
    // that link inside the guest only for an independently listed file.
    let mut targets = BTreeSet::new();
    let mut links = BTreeSet::new();
    for path in &paths {
        if !path.is_symlink() {
            continue;
        }
        let loader = path
            .file_name()
            .is_some_and(|name| name.as_encoded_bytes().starts_with(b"ld"));
        let real = match path.canonicalize() {
            Ok(real) if loader || paths.contains(&real) => real,
            Err(error) if loader => return Err(error),
            // Optional links into unlisted subdirectories grant nothing.
            _ => {
                links.insert(path.clone());
                continue;
            }
        };
        if !paths.contains(&real) {
            return Err(io::Error::new(
                io::ErrorKind::PermissionDenied,
                "Worker library target is not in the library set",
            ));
        }
        // Flatten even relative chains inside the guest: later hops may
        // be absolute. Only the loader needs a mandatory target bind.
        if loader {
            targets.insert(real.clone());
        }
        links.insert(path.clone());
        aliases.push((path.clone(), real));
    }
    for path in paths {
        if links.contains(&path) {
            continue;
        }
        let mode = if targets.contains(&path) {
            "--ro-bind"
        } else {
            "--ro-bind-try"
        };
        bind(args, mode, &path, &path);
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

fn append_aliases(
    args: &mut Vec<OsString>,
    mounted: &mut Vec<PathBuf>,
    mut aliases: Vec<(PathBuf, PathBuf)>,
) {
    aliases.sort_by_key(|(link, _)| link.components().count());
    for (link, target) in aliases {
        if !mounted.iter().any(|dir| link.starts_with(dir)) {
            bind(args, "--symlink", &target, &link);
            mounted.push(link);
        }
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
    fn optional_chain_uses_guest_alias_and_optional_target() {
        let temp = tempfile::tempdir().unwrap();
        let root = temp.path().canonicalize().unwrap();
        let link = root.join("libsample.so");
        let hop = root.join("libsample.so.1");
        let file = root.join("libsample.so.1.0");
        fs::write(&file, b"fixture").unwrap();
        std::os::unix::fs::symlink("libsample.so.1", &link).unwrap();
        std::os::unix::fs::symlink(&file, &hop).unwrap();
        let mut args = Vec::new();
        let mut aliases = Vec::new();
        let mut mounted = Vec::new();
        project_libraries(
            &mut args,
            &mut mounted,
            &mut aliases,
            BTreeSet::from([link.clone(), hop.clone(), file.clone()]),
        )
        .unwrap();
        assert_eq!(mounted, std::slice::from_ref(&file));
        assert_eq!(args[0], "--ro-bind-try");
        assert_eq!(aliases, [(link, file.clone()), (hop, file)]);
    }

    #[test]
    fn restricted_worker_binds_loader_target_before_alias() {
        let temp = tempfile::tempdir().unwrap();
        let root = temp.path().canonicalize().unwrap();
        let loader = root.join("lib64/ld-linux-x86-64.so.2");
        let file = root.join("lib/x86_64-linux-gnu/ld-linux-x86-64.so.2");
        fs::create_dir_all(loader.parent().unwrap()).unwrap();
        fs::create_dir_all(file.parent().unwrap()).unwrap();
        fs::write(&file, b"fixture").unwrap();
        std::os::unix::fs::symlink(&file, &loader).unwrap();
        let optional = root.join("lib/liboptional.so");
        let hidden = root.join("lib/plugin/liboptional.so.1");
        fs::create_dir_all(hidden.parent().unwrap()).unwrap();
        fs::write(&hidden, b"not listed").unwrap();
        std::os::unix::fs::symlink(&hidden, &optional).unwrap();
        let mut args = Vec::new();
        let mut aliases = Vec::new();
        let mut mounted = Vec::new();
        project_libraries(
            &mut args,
            &mut mounted,
            &mut aliases,
            BTreeSet::from([loader.clone(), file.clone(), optional]),
        )
        .unwrap();
        assert_eq!(mounted, std::slice::from_ref(&file));
        assert_eq!(aliases, [(loader.clone(), file.clone())]);
        append_aliases(&mut args, &mut mounted, std::mem::take(&mut aliases));
        assert_eq!(
            args,
            [
                OsString::from("--ro-bind"),
                file.clone().into_os_string(),
                file.clone().into_os_string(),
                "--symlink".into(),
                file.into_os_string(),
                loader.clone().into_os_string()
            ]
        );
        assert!(
            project_libraries(
                &mut args,
                &mut mounted,
                &mut aliases,
                BTreeSet::from([loader])
            )
            .is_err()
        );
    }

    #[test]
    fn explicit_usr_keeps_one_system_mount() {
        let profile = Profile {
            read_only: vec![PathBuf::from("/usr")],
            ..Profile::default()
        };
        let mut command = Command::new("/bin/sh");
        command.current_dir("/usr");
        let plan = compile(
            &profile,
            Path::new("/home"),
            Path::new("/tmp"),
            &mut command,
        )
        .unwrap();
        let binds = plan
            .prefix
            .windows(3)
            .filter(|w| w[0] == "--ro-bind-try" && w[1] == "/usr" && w[2] == "/usr");
        assert_eq!(binds.count(), 1);
    }

    #[test]
    fn rejects_usr_write_before_launch() {
        let profile = Profile {
            read_write: vec![PathBuf::from("/usr")],
            ..Profile::default()
        };
        let mut command = Command::new("/bin/sh");
        command.current_dir("/usr");
        let result = compile(
            &profile,
            Path::new("/home"),
            Path::new("/tmp"),
            &mut command,
        );
        assert_eq!(
            result.err().unwrap().kind(),
            io::ErrorKind::PermissionDenied
        );
    }

    #[test]
    fn missing_write_deny_reaches_the_guest_view() {
        let root = vis_testkit::current_workspace()
            .unwrap()
            .canonicalize()
            .unwrap();
        let missing = root.join("not-created");
        assert!(!missing.try_exists().unwrap());
        let profile = Profile {
            deny_write: vec![Rule::literal(missing.clone()).unwrap()],
            ..Profile::default()
        };
        let mut command = Command::new("/bin/sh");
        command.current_dir("/usr");
        let plan = compile(&profile, Path::new("/home"), &root, &mut command).unwrap();
        assert!(
            plan.prefix
                .windows(2)
                .any(|args| args[0] == "--deny-write" && args[1] == missing.as_os_str())
        );
    }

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
