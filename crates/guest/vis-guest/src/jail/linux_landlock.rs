//! Compile a Linux policy for Landlock when the namespace jail is unavailable.

use super::{LIB_ROOTS, LOADER_DATA, SYSTEM, collect_libraries, grant_path, resolve_missing};
use crate::jail::abi::LaunchPolicy;
use std::{
    collections::{BTreeMap, BTreeSet},
    ffi::CString,
    io,
    os::unix::ffi::OsStrExt,
    path::{Path, PathBuf},
    process::Command,
};
use vis_policy::{Egress, Profile, Rule};

const WRITE: u8 = 1;
const EXECUTE: u8 = 2;
const MAX_PROFILE_BYTES: usize = 1024 * 1024;

type Grants = BTreeMap<PathBuf, u8>;

pub(in crate::jail) fn compile(
    profile: &Profile,
    temp: &Path,
    command: &mut Command,
) -> io::Result<LaunchPolicy> {
    let mode = match profile.egress {
        Egress::Off => b"landlock:off\n".as_slice(),
        Egress::Open => b"landlock:open\n".as_slice(),
        Egress::Proxy { .. } => return Err(unsupported("network proxy ports")),
    };
    if !profile.inbound.is_empty() {
        return Err(unsupported("inbound network ports"));
    }
    if profile.keychain || !profile.unix_connect.is_empty() || !profile.unix_socket_dirs.is_empty()
    {
        return Err(unsupported("Unix socket grants"));
    }
    let grants = grants(profile, temp)?;
    check_rules(profile, &grants, "deny_read", &profile.deny_read, 0)?;
    check_rules(profile, &grants, "deny_write", &profile.deny_write, WRITE)?;
    // On Linux this field also masks system executables by basename.
    if let Some(rule) = profile.deny_exec.first() {
        return Err(refuse_rule("deny_exec", rule));
    }
    if command.get_envs().all(|(name, _)| name != "TMPDIR") {
        command.env("TMPDIR", temp);
    }
    Ok(LaunchPolicy {
        confined: true,
        profile: Some(encode(mode, grants)?),
        ..LaunchPolicy::default()
    })
}

fn grants(profile: &Profile, temp: &Path) -> io::Result<Grants> {
    let restricted = profile.exec_root.is_some();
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
    }
    for path in [
        "/dev/null",
        "/dev/zero",
        "/dev/full",
        "/dev/random",
        "/dev/urandom",
    ] {
        grant(&mut grants, Path::new(path), WRITE)?;
    }
    for path in &profile.read_only {
        grant(&mut grants, path, EXECUTE)?;
    }
    for path in &profile.exec_files {
        if !path.is_file() || path.canonicalize()? != *path || !restricted {
            return Err(io::Error::other("The reviewed worker executable changed."));
        }
        grant(&mut grants, path, EXECUTE)?;
    }
    let mut missing = Vec::new();
    for path in profile
        .read_write
        .iter()
        .map(PathBuf::as_path)
        .chain([temp])
    {
        if !grant(&mut grants, path, WRITE | EXECUTE)? {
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
    Ok(grants)
}

fn grant(grants: &mut Grants, path: &Path, rights: u8) -> io::Result<bool> {
    grant_path(path)?;
    let real = match path.canonicalize() {
        Ok(real) => real,
        Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(false),
        Err(error) => return Err(error),
    };
    grant_path(&real)?;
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
