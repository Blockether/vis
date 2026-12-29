//! Compile a Linux policy for Landlock when the namespace jail is unavailable.

use super::{
    LIB_ROOTS, LOADER_DATA, SYSTEM, collect_libraries, grant_path, resolve_missing, resolver_file,
};
use crate::jail::abi::LaunchPolicy;
use std::{
    collections::{BTreeMap, BTreeSet},
    ffi::CString,
    io,
    os::unix::{ffi::OsStrExt, fs::FileTypeExt},
    path::{Path, PathBuf},
    process::Command,
};
use vis_contract::env::Var;
use vis_policy::{Egress, Profile, Rule};

const WRITE: u8 = 1;
const EXECUTE: u8 = 2;
const MAX_PROFILE_BYTES: usize = 1024 * 1024;

type Grants = BTreeMap<PathBuf, u8>;

pub(in crate::jail) fn compile(
    profile: &Profile,
    home: &Path,
    temp: &Path,
    command: &mut Command,
) -> io::Result<LaunchPolicy> {
    let mode = mode(profile)?;
    if !profile.inbound.is_empty() {
        return Err(unsupported("inbound network ports"));
    }
    // Program mode lets the jailed program use Unix sockets; Landlock still limits its files.
    if !profile.program {
        check_sockets(profile)?;
    }
    if profile.keychain {
        return Err(unsupported("keychain socket access"));
    }
    let grants = grants(profile, home, temp)?;
    check_rules(profile, &grants, "deny_read", &profile.deny_read, 0)?;
    check_rules(profile, &grants, "deny_write", &profile.deny_write, WRITE)?;
    // On Linux this field also masks system executables by basename.
    if let Some(rule) = profile.deny_exec.first() {
        return Err(refuse_rule("deny_exec", rule));
    }
    if !profile.explicit_env
        && command
            .get_envs()
            .all(|(name, _)| name != Var::TmpDir.name())
    {
        command.env(Var::TmpDir, temp);
    }
    Ok(LaunchPolicy {
        confined: true,
        explicit_env: profile.explicit_env,
        profile: Some(encode(mode, grants)?),
        ..LaunchPolicy::default()
    })
}

fn mode(profile: &Profile) -> io::Result<&'static [u8]> {
    Ok(
        match (&profile.egress, profile.program, profile.landlock_shell) {
            (Egress::Proxy { .. }, _, _) => return Err(unsupported("network proxy ports")),
            (Egress::Off, true, _) => b"landlock:program-off\n",
            (Egress::Open, true, _) => b"landlock:program-open\n",
            (Egress::Off, false, false) => b"landlock:off\n",
            (Egress::Open, false, false) => b"landlock:open\n",
            (Egress::Off, false, true) => b"landlock:shell-off\n",
            (Egress::Open, false, true) => b"landlock:shell-open\n",
        },
    )
}

fn check_sockets(profile: &Profile) -> io::Result<()> {
    let socket = profile
        .unix_connect
        .first()
        .or_else(|| profile.unix_socket_dirs.first())
        .or_else(|| {
            profile
                .read_only
                .iter()
                .chain(&profile.read_write)
                .find(|path| {
                    path.metadata()
                        .is_ok_and(|meta| meta.file_type().is_socket())
                })
        });
    if let Some(path) = socket {
        return Err(unsupported(&format!(
            "the Unix socket grant for {}. Enable user namespaces or turn off the shell jail",
            path.display()
        )));
    }
    Ok(())
}

/// The system files of a command. A restricted one gets only the libraries that it loads.
fn system_grants(restricted: bool) -> io::Result<Grants> {
    let mut grants = Grants::new();
    for path in (if restricted { LOADER_DATA } else { SYSTEM })
        .iter()
        .map(Path::new)
    {
        grant(&mut grants, path, if restricted { 0 } else { EXECUTE })?;
    }
    if restricted {
        let mut paths = BTreeSet::new();
        for path in LIB_ROOTS.iter().map(Path::new) {
            collect_libraries(path, &mut paths, true)?;
        }
        for path in paths {
            grant(&mut grants, &path, EXECUTE)?;
        }
    } else if let Some(path) = resolver_file() {
        grant(&mut grants, &path, 0)?;
    }
    Ok(grants)
}

fn grants(profile: &Profile, home: &Path, temp: &Path) -> io::Result<Grants> {
    let restricted = profile.exec_root.is_some();
    let mut grants = system_grants(restricted)?;
    for path in [
        "/dev/null",
        "/dev/zero",
        "/dev/full",
        "/dev/random",
        "/dev/urandom",
    ] {
        grant(&mut grants, Path::new(path), WRITE)?;
    }
    if profile.program {
        grant(&mut grants, Path::new("/dev/shm"), WRITE)?;
    }
    // No /dev/shm for a shell: Landlock cannot make it private, so sessions would share it.
    if profile.landlock_shell {
        for path in [home.join(".local/bin"), home.join(".cargo/bin")] {
            // Do not turn a symlink out of the bin directory into a new grant.
            if path.canonicalize().is_ok_and(|resolved| resolved == path) {
                grant_path(&path)?;
                *grants.entry(path).or_default() |= EXECUTE;
            }
        }
    }
    for path in &profile.read_only {
        // Deny wins, as in the macOS jail: a read grant inside a deny_read rule
        // is dropped, since Landlock cannot mask a path inside a grant.
        let real = path.canonicalize().unwrap_or_else(|_| path.clone());
        if profile
            .deny_read
            .iter()
            .any(|rule| rule.covers(path) || rule.covers(&real))
        {
            continue;
        }
        grant(&mut grants, path, EXECUTE)?;
    }
    for path in &profile.exec_files {
        if !path.is_file() || path.canonicalize()? != *path || !restricted {
            return Err(io::Error::other("The reviewed worker executable changed."));
        }
        grant(&mut grants, path, EXECUTE)?;
    }
    grant_writable(&mut grants, profile, temp)?;
    Ok(grants)
}

fn grant_writable(grants: &mut Grants, profile: &Profile, temp: &Path) -> io::Result<()> {
    let mut missing = Vec::new();
    for path in profile
        .read_write
        .iter()
        .map(PathBuf::as_path)
        .chain([temp])
    {
        if !grant(grants, path, WRITE | EXECUTE)? {
            missing.push((path, resolve_missing(path)?));
        }
    }
    for (path, resolved) in missing {
        if !grants
            .iter()
            .any(|(dir, rights)| rights & WRITE != 0 && dir.is_dir() && resolved.starts_with(dir))
        {
            return Err(io::Error::new(
                io::ErrorKind::PermissionDenied,
                format!(
                    "Linux cannot grant write access to the missing path {}.",
                    path.display()
                ),
            ));
        }
    }
    Ok(())
}

fn grant(grants: &mut Grants, path: &Path, rights: u8) -> io::Result<bool> {
    grant_path(path)?;
    let real = match path.canonicalize() {
        Ok(real) => real,
        Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(false),
        Err(error) => return Err(error),
    };
    grant_path(&real)?;
    if rights & WRITE != 0 && real == Path::new("/usr") {
        return Err(io::Error::new(
            io::ErrorKind::PermissionDenied,
            "The Linux system root /usr must be read-only",
        ));
    }
    *grants.entry(real).or_default() |= rights;
    Ok(true)
}

fn check_rules(
    profile: &Profile,
    grants: &Grants,
    field: &str,
    rules: &[Rule],
    needed: u8,
) -> io::Result<()> {
    for rule in rules {
        let real = resolve_missing(rule.root())?;
        let overlaps =
            |path: &Path| path.starts_with(&real) || real.starts_with(path) || rule.covers(path);
        if grants
            .iter()
            .any(|(path, rights)| rights & needed == needed && overlaps(path))
            || profile.read_write.iter().any(|p| rule.covers(p))
        {
            return Err(refuse_rule(field, rule));
        }
    }
    Ok(())
}

fn encode(mode: &[u8], grants: Grants) -> io::Result<CString> {
    let mut bytes = mode.to_vec();
    for (path, access) in grants {
        let path = path.as_os_str().as_bytes();
        if path.contains(&b'\n') {
            return Err(unsupported("a newline in a path"));
        }
        bytes.push(b'r');
        if access & WRITE != 0 {
            bytes.push(b'w');
        }
        if access & EXECUTE != 0 {
            bytes.push(b'x');
        }
        bytes.push(b':');
        bytes.extend(path);
        bytes.push(b'\n');
        if bytes.len() > MAX_PROFILE_BYTES {
            return Err(unsupported("more than 1 MiB of path grants"));
        }
    }
    CString::new(bytes).map_err(|_| unsupported("a NUL byte in a path"))
}

fn refuse_rule(field: &str, rule: &Rule) -> io::Error {
    unsupported(&format!("{field} rule {}", rule.as_str()))
}

/// The requested policy needs a guarantee the namespace-free jail cannot provide.
#[derive(Debug)]
pub struct LinuxPolicyRefusal(String);

impl std::fmt::Display for LinuxPolicyRefusal {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            out,
            "The Linux jail without user namespaces cannot enforce {}.",
            self.0
        )
    }
}

impl std::error::Error for LinuxPolicyRefusal {}

fn unsupported(field: &str) -> io::Error {
    io::Error::new(
        io::ErrorKind::Unsupported,
        LinuxPolicyRefusal(field.to_owned()),
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn refuses_usr_write_through_alias() {
        let dir = tempfile::tempdir().unwrap();
        let alias = dir.path().join("system");
        std::os::unix::fs::symlink("/usr", &alias).unwrap();
        for path in [PathBuf::from("/usr"), alias] {
            let mut grants = Grants::new();
            assert_eq!(
                grant(&mut grants, &path, WRITE).unwrap_err().kind(),
                io::ErrorKind::PermissionDenied
            );
            assert!(grants.is_empty());
        }
    }

    #[test]
    fn refuses_a_granted_socket_by_name() {
        let temp = tempfile::tempdir().unwrap();
        let socket = temp.path().join("agent.sock");
        let _listener = std::os::unix::net::UnixListener::bind(&socket).unwrap();
        let profile = Profile {
            read_only: vec![socket.clone()],
            ..Profile::default()
        };
        let mut command = Command::new("/bin/bash");
        let err = compile(&profile, temp.path(), temp.path(), &mut command)
            .err()
            .expect("socket grant must fail");
        let message = err.to_string();
        assert!(message.contains(socket.to_str().unwrap()), "{message}");
        assert!(message.contains("user namespaces") && message.contains("shell jail"));
    }

    #[test]
    fn shells_get_home_executables_but_no_shared_memory() {
        let temp = tempfile::tempdir().unwrap();
        let home = temp.path().canonicalize().unwrap();
        let bin = home.join(".local/bin");
        std::fs::create_dir_all(&bin).unwrap();
        let profile = Profile::default();
        let strict = grants(&profile, &home, &home).unwrap();
        assert!(!strict.contains_key(&bin));
        let shell = Profile {
            landlock_shell: true,
            ..profile
        };
        let grants = grants(&shell, &home, &home).unwrap();
        assert_eq!(grants.get(&bin), Some(&EXECUTE));
        if let Ok(shm) = Path::new("/dev/shm").canonicalize() {
            assert!(!strict.contains_key(&shm));
            assert!(!grants.contains_key(&shm));
        }
        assert!(!grants.contains_key(Path::new("/proc")));
    }

    #[test]
    fn program_profiles_pick_program_modes_and_allow_sockets() {
        let program = Profile {
            program: true,
            ..Profile::default()
        };
        assert_eq!(mode(&program).unwrap(), b"landlock:program-off\n");
        let open = Profile {
            egress: Egress::Open,
            ..program.clone()
        };
        assert_eq!(mode(&open).unwrap(), b"landlock:program-open\n");
        let temp = tempfile::tempdir().unwrap();
        let home = temp.path().canonicalize().unwrap();
        let socket = home.join("agent.sock");
        let _listener = std::os::unix::net::UnixListener::bind(&socket).unwrap();
        let with_socket = Profile {
            read_write: vec![home.clone()],
            ..program
        };
        let mut command = Command::new("/bin/sh");
        let policy = compile(&with_socket, &home, &home, &mut command).unwrap();
        let text =
            String::from_utf8_lossy(policy.profile.as_ref().unwrap().to_bytes()).into_owned();
        assert!(text.starts_with("landlock:program-off\n"), "{text}");
        if let Ok(shm) = Path::new("/dev/shm").canonicalize() {
            assert_eq!(
                grants(&with_socket, &home, &home).unwrap().get(&shm),
                Some(&WRITE)
            );
        }
    }

    #[test]
    fn disjoint_deny_write_keeps_package_files_read_only() {
        let state = PathBuf::from("/tmp/vis-state");
        let work = PathBuf::from("/tmp/vis-work");
        let profile = Profile {
            deny_write: vec![Rule::literal(state.clone()).unwrap()],
            ..Profile::default()
        };
        let grants = Grants::from([(state.join("runtime"), EXECUTE), (work, WRITE)]);
        check_rules(&profile, &grants, "deny_write", &profile.deny_write, WRITE).unwrap();
    }

    // Ubuntu 24.04 report: py tools failed with "cannot enforce deny_read rule"
    // because each gateway state entry is a read grant and the state is denied.
    #[test]
    fn a_read_grant_inside_a_deny_read_rule_is_dropped() {
        let temp = tempfile::tempdir().unwrap();
        let state = temp.path().canonicalize().unwrap().join("state");
        std::fs::create_dir_all(state.join("runtimes")).unwrap();
        let profile = Profile {
            read_only: vec![state.join("runtimes")],
            deny_read: vec![Rule::literal(state.clone()).unwrap()],
            ..Profile::default()
        };
        let scratch = tempfile::tempdir().unwrap();
        let scratch = scratch.path().canonicalize().unwrap();
        let granted = grants(&profile, &scratch, &scratch).unwrap();
        assert!(!granted.keys().any(|path| path.starts_with(&state)));
        check_rules(&profile, &granted, "deny_read", &profile.deny_read, 0).unwrap();
    }

    #[test]
    fn rejects_deny_masks_under_a_grant_including_future_glob_matches() {
        let root = PathBuf::from("/tmp/vis-work");
        let grants = Grants::from([(root.clone(), WRITE)]);
        let profile = Profile {
            deny_read: vec![Rule::glob(root, "secret-*").unwrap()],
            ..Profile::default()
        };
        let err = check_rules(&profile, &grants, "deny_read", &profile.deny_read, 0).unwrap_err();
        assert!(err.to_string().contains("secret-*"));
    }
}
