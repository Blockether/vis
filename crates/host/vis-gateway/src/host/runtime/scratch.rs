//! Worker scratch directories in the system temporary directory.
//!
//! A gateway removes its scratch when the owner ends. A gateway that was killed
//! cannot, so each name carries the gateway's process ID, and the next gateway
//! removes the scratch of each gateway that no longer runs.

use std::{
    env, fs, io,
    path::{Path, PathBuf},
};
use vis_core::ports::Random;

use crate::server::NativeRandom;

/// The scratch families that this sweep owns.
const FAMILIES: [&str; 2] = ["vis-turn-", "vis-ext-"];

/// Make `<temp>/<family>p<pid>-<id>` with owner-only access. Returns the ID and the path.
pub(crate) fn create(family: &str) -> io::Result<(String, PathBuf)> {
    let id = NativeRandom
        .uuid()
        .ok_or_else(|| io::Error::other("Cannot generate a worker directory ID."))?;
    let name = format!("{family}p{}-{id}", std::process::id());
    let path = env::temp_dir().canonicalize()?.join(name);
    let mut builder = fs::DirBuilder::new();
    #[cfg(unix)]
    std::os::unix::fs::DirBuilderExt::mode(&mut builder, 0o700);
    builder.create(&path)?;
    Ok((id, path))
}

/// The gateway that made scratch `name`, or `None` for another name.
fn owner(name: &str) -> Option<u32> {
    let rest = FAMILIES
        .iter()
        .find_map(|family| name.strip_prefix(family))?;
    rest.strip_prefix('p')?.split_once('-')?.0.parse().ok()
}

/// Remove the scratch in `temp` whose gateway is not `alive`. Returns the count.
fn sweep(temp: &Path, alive: impl Fn(u32) -> bool) -> usize {
    let Ok(entries) = fs::read_dir(temp) else {
        return 0;
    };
    let mut removed = 0_usize;
    for entry in entries.flatten() {
        let Some(pid) = entry.file_name().to_str().and_then(owner) else {
            continue;
        };
        if pid == std::process::id() || alive(pid) {
            continue;
        }
        if entry.file_type().is_ok_and(|kind| kind.is_dir())
            && fs::remove_dir_all(entry.path()).is_ok()
        {
            removed = removed.saturating_add(1);
        }
    }
    removed
}

/// Whether process `pid` runs. A process of another user also counts.
#[cfg(unix)]
fn running(pid: u32) -> bool {
    let Ok(pid) = libc::pid_t::try_from(pid) else {
        return true;
    };
    // SAFETY: signal 0 only checks that the process exists.
    let status = unsafe { libc::kill(pid, 0) };
    status == 0 || io::Error::last_os_error().raw_os_error() != Some(libc::ESRCH)
}

/// Without a cheap check, keep every scratch.
#[cfg(not(unix))]
fn running(_pid: u32) -> bool {
    true
}

/// Remove the scratch of gateways that ended, in the background.
pub(crate) fn sweep_at_startup() {
    let started = std::thread::Builder::new()
        .name("vis-scratch-sweep".into())
        .spawn(|| {
            if let Ok(temp) = env::temp_dir().canonicalize() {
                sweep(&temp, running);
            }
        });
    // Without a thread, the next start sweeps.
    drop(started);
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_killed_gateway_leaves_no_scratch_for_the_next_one() {
        // User report: the temporary folder held thousands of old worker folders.
        let temp = env::temp_dir()
            .canonicalize()
            .unwrap()
            .join(format!("vis-sweep-{}", NativeRandom.uuid().unwrap()));
        let me = std::process::id();
        let names = [
            "vis-turn-p4000000001-a".to_owned(),
            "vis-ext-p4000000001-b".to_owned(),
            "vis-ext-p4000000002-c".to_owned(),
            format!("vis-turn-p{me}-d"),
            "vis-turn-0b5ba03-legacy".to_owned(),
            "vis-ext-bash-e".to_owned(),
            "other-p4000000001-f".to_owned(),
        ];
        for name in &names {
            fs::create_dir_all(temp.join(name).join("run")).unwrap();
        }
        let removed = sweep(&temp, |pid| pid == 4_000_000_002);
        let mut left: Vec<_> = fs::read_dir(&temp)
            .unwrap()
            .map(|entry| entry.unwrap().file_name().into_string().unwrap())
            .collect();
        left.sort();
        fs::remove_dir_all(&temp).unwrap();
        assert_eq!(removed, 2);
        assert_eq!(
            left,
            [
                "other-p4000000001-f",
                "vis-ext-bash-e",
                "vis-ext-p4000000002-c",
                "vis-turn-0b5ba03-legacy",
                &format!("vis-turn-p{me}-d"),
            ]
        );
        assert_eq!(owner("vis-turn-p12-x"), Some(12));
        assert_eq!(owner("vis-turn-12-x"), None);
        let (_, made) = create("vis-turn-").unwrap();
        assert_eq!(
            made.file_name()
                .and_then(|name| name.to_str())
                .and_then(owner),
            Some(me)
        );
        fs::remove_dir(made).unwrap();
    }
}
