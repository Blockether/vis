//! Worker scratch directories in the system temporary directory.
//!
//! A gateway removes its scratch when the owner ends. A gateway that was killed
//! cannot, so each name carries the gateway's process ID, and the next gateway
//! removes the scratch of each gateway that no longer runs.

use std::{
    env, fs, io,
    path::{Path, PathBuf},
};
use vis_gateway_core::ports::Random;

use crate::server::{Canonical, NativeRandom};

/// The scratch families that this sweep owns.
const FAMILIES: [&str; 2] = ["vis-turn-", "vis-ext-"];

/// Where jailed sessions keep their scratch when the temporary directory is `/tmp`.
#[cfg(target_os = "linux")]
const OUTSIDE_TMP: &str = "/var/tmp";

/// Make `<temp>/<family>p<pid>-<id>` with owner-only access. Returns the ID and the path.
pub(crate) fn create(family: &str) -> io::Result<(String, PathBuf)> {
    create_in(&env::temp_dir(), family)
}

/// Make the scratch of a jailed session. The Linux namespace jail shows it as `/tmp`
/// through a link, so it must not lie in `/tmp` itself.
pub(crate) fn create_jailed(family: &str) -> io::Result<(String, PathBuf)> {
    #[cfg(target_os = "linux")]
    if env::temp_dir().canonicalize()?.starts_with("/tmp") {
        return create_in(Path::new(OUTSIDE_TMP), family);
    }
    create(family)
}

fn create_in(temp: &Path, family: &str) -> io::Result<(String, PathBuf)> {
    let id = NativeRandom
        .uuid()
        .ok_or_else(|| io::Error::other("Cannot generate a worker directory ID."))?;
    let name = format!("{family}p{}-{id}", std::process::id());
    // A plain drive path on Windows: snapshot checks compare it with `canonical`.
    let path = temp.canonical()?.join(name);
    let builder = &mut fs::DirBuilder::new();
    #[cfg(unix)]
    std::os::unix::fs::DirBuilderExt::mode(builder, 0o700);
    builder.create(&path)?;
    Ok((id, path))
}

/// The directory in the scratch of an extension that its programs can write.
pub(crate) const RUN: &str = "run";

/// How long macOS can still read a program or a library after its start. When the file goes
/// away in this time, the system service `syspolicyd` crashes and new programs hang.
#[cfg(target_os = "macos")]
const CHECK: std::time::Duration = std::time::Duration::from_secs(1);

/// Delete the scratch of an extension. The end of a session kills its live Rust driver, so the
/// driver cannot wait for macOS before its libraries go. The scratch waits instead. A gateway
/// that ends in this time leaves it to the next one.
pub(crate) fn remove(path: &Path) {
    #[cfg(target_os = "macos")]
    if has_rust_driver(path) {
        let path = path.to_owned();
        std::thread::spawn(move || {
            std::thread::sleep(CHECK);
            fs::remove_dir_all(path)
        });
        return;
    }
    let _ = fs::remove_dir_all(path);
}

#[cfg(target_os = "macos")]
fn has_rust_driver(path: &Path) -> bool {
    let entries = fs::read_dir(path.join(RUN)).into_iter().flatten().flatten();
    entries.map(|entry| entry.file_name()).any(|name| {
        name.to_string_lossy()
            .starts_with(vis_lang_rust::REPL_PREFIX)
    })
}

/// The gateway that made scratch `name`, or `None` for another name.
fn owner(name: &str) -> Option<u32> {
    let rest = FAMILIES
        .iter()
        .find_map(|family| name.strip_prefix(family))?;
    let (pid, id) = rest.strip_prefix('p')?.split_once('-')?;
    if id.len() != 36
        || !id.bytes().enumerate().all(|(i, byte)| {
            if matches!(i, 8 | 13 | 18 | 23) {
                byte == b'-'
            } else {
                byte.is_ascii_digit() || matches!(byte, b'a'..=b'f')
            }
        })
    {
        return None;
    }
    pid.parse().ok().filter(|pid| *pid != 0)
}

#[cfg(unix)]
fn owned_directory(entry: &fs::DirEntry) -> bool {
    use std::os::unix::fs::MetadataExt;
    // SAFETY: geteuid has no inputs.
    let uid = unsafe { libc::geteuid() };
    entry
        .metadata()
        .is_ok_and(|meta| meta.is_dir() && meta.uid() == uid)
}

#[cfg(not(unix))]
fn owned_directory(entry: &fs::DirEntry) -> bool {
    entry.file_type().is_ok_and(|kind| kind.is_dir())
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
        if owned_directory(&entry) && fs::remove_dir_all(entry.path()).is_ok() {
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
            // The gateway before this one can have ended just now.
            #[cfg(target_os = "macos")]
            std::thread::sleep(CHECK);
            if let Ok(temp) = env::temp_dir().canonicalize() {
                sweep(&temp, running);
            }
            #[cfg(target_os = "linux")]
            sweep(Path::new(OUTSIDE_TMP), running);
        });
    // Without a thread, the next start sweeps.
    drop(started);
}

#[cfg(test)]
mod tests {
    use super::*;

    // User report: on Windows no native extension loaded. The scratch was a
    // verbatim `\\?\` path, which the snapshot check saw as changed.
    #[test]
    fn scratch_is_its_own_canonical_path() {
        let (_, path) = create("vis-ext-").unwrap();
        let canonical = path.canonical();
        fs::remove_dir(&path).unwrap();
        assert_eq!(canonical.unwrap(), path);
    }

    #[cfg(target_os = "macos")]
    #[test]
    fn the_scratch_of_a_rust_driver_stays_while_macos_reads_its_libraries() {
        let stays = [vis_lang_rust::REPL_PREFIX, "other-"].map(|name| {
            let (_, path) = create("vis-ext-").unwrap();
            fs::create_dir_all(path.join(RUN).join(format!("{name}1"))).unwrap();
            remove(&path);
            let is_there = path.exists();
            let _ = fs::remove_dir_all(&path);
            is_there
        });
        assert_eq!(stays, [true, false]);
    }

    #[test]
    fn a_killed_gateway_leaves_no_scratch_for_the_next_one() {
        // User report: the temporary folder held thousands of old worker folders.
        let temp = env::temp_dir()
            .canonicalize()
            .unwrap()
            .join(format!("vis-sweep-{}", NativeRandom.uuid().unwrap()));
        let me = std::process::id();
        let id = "aa5ba03a-e8fa-43b6-9f4b-696e471800b8";
        let dead_turn = format!("vis-turn-p4000000001-{id}");
        let dead_extension = format!("vis-ext-p4000000001-{id}");
        let keep = [
            format!("vis-ext-p4000000002-{id}"),
            format!("vis-turn-p{me}-{id}"),
            format!("vis-turn-{id}"),
            "vis-ext-p4000000001-not-worker-scratch".into(),
            format!("other-p4000000001-{id}"),
        ];
        for name in keep.iter().chain([&dead_turn, &dead_extension]) {
            fs::create_dir_all(temp.join(name).join("run")).unwrap();
        }
        let removed = sweep(&temp, |pid| pid == 4_000_000_002);
        let kept = keep.iter().all(|name| temp.join(name).is_dir());
        fs::remove_dir_all(&temp).unwrap();
        assert_eq!(removed, 2);
        assert!(kept);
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
