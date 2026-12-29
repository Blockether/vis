//! The gateways that run from a bundle of this Vis home.
//!
//! A gateway reads its jail and runtimes from the folder of its own program, so
//! an install or update must keep that bundle until the gateway stops.
use crate::paths::Layout;
use serde::Deserialize;
use std::{
    collections::BTreeMap,
    fs, io,
    path::{Path, PathBuf},
};

/// The bundles that live gateways of this Vis home run from, with one pid each.
/// `None` when the program of a live gateway cannot be read: then no bundle is
/// safe to remove.
pub(crate) fn bundles_in_use(layout: &Layout) -> Option<BTreeMap<String, u32>> {
    let mut used = BTreeMap::new();
    let bundles = layout.bundles();
    let canonical = bundles.canonicalize().ok();
    for pid in registered_pids(&layout.home)? {
        if !crate::uninstall::alive(pid) {
            continue;
        }
        let exe = program(pid)?;
        let name = [Some(&bundles), canonical.as_ref()]
            .into_iter()
            .flatten()
            .find_map(|root| bundle_name(root, &exe));
        if let Some(name) = name {
            used.entry(name).or_insert(pid);
        }
    }
    Some(used)
}

/// The part of a registry file that names its gateway.
#[derive(Deserialize)]
struct Registered {
    pid: u32,
}

/// Include both startup records and published gateways. An unreadable registry
/// may hold a live gateway, so skip pruning until it can be read.
fn registered_pids(home: &Path) -> Option<Vec<u32>> {
    let entries = match fs::read_dir(home.join("gateway/registry")) {
        Ok(entries) => entries,
        Err(error) if error.kind() == io::ErrorKind::NotFound => return Some(Vec::new()),
        Err(_) => return None,
    };
    let mut pids = Vec::new();
    for entry in entries {
        let path = entry.ok()?.path();
        if path.extension().is_some_and(|ext| ext == "json") {
            let text = fs::read(path).ok()?;
            let Registered { pid } = serde_json::from_slice(&text).ok()?;
            pids.push(pid);
        }
    }
    Some(pids)
}

/// The first folder under `root` that holds `exe`.
fn bundle_name(root: &Path, exe: &Path) -> Option<String> {
    let rest = exe.strip_prefix(root).ok()?;
    let first = rest.components().next()?;
    (rest.components().count() > 1).then(|| first.as_os_str().to_string_lossy().into_owned())
}

/// The program file of a process.
#[cfg(target_os = "linux")]
fn program(pid: u32) -> Option<PathBuf> {
    // A deleted executable has a suffix on its filename. Its parent is unchanged.
    fs::read_link(format!("/proc/{pid}/exe")).ok()
}

/// The program file of a process.
#[cfg(target_os = "macos")]
fn program(pid: u32) -> Option<PathBuf> {
    use std::os::unix::ffi::OsStringExt;
    let pid = libc::c_int::try_from(pid).ok()?;
    let mut buffer = vec![0u8; usize::try_from(libc::PROC_PIDPATHINFO_MAXSIZE).ok()?];
    let size = u32::try_from(buffer.len()).ok()?;
    // SAFETY: the buffer is valid for `size` bytes.
    let written = unsafe { libc::proc_pidpath(pid, buffer.as_mut_ptr().cast(), size) };
    buffer.truncate(usize::try_from(written).ok().filter(|n| *n > 0)?);
    Some(PathBuf::from(std::ffi::OsString::from_vec(buffer)))
}

/// The program file of a process.
#[cfg(windows)]
fn program(pid: u32) -> Option<PathBuf> {
    use std::os::windows::ffi::OsStringExt;
    use windows_sys::Win32::{
        Foundation::CloseHandle,
        System::Threading::{
            OpenProcess, PROCESS_NAME_WIN32, PROCESS_QUERY_LIMITED_INFORMATION,
            QueryFullProcessImageNameW,
        },
    };
    // SAFETY: OpenProcess has no pointer arguments.
    let handle = unsafe { OpenProcess(PROCESS_QUERY_LIMITED_INFORMATION, 0, pid) };
    if handle.is_null() {
        return None;
    }
    let mut buffer = vec![0u16; 32_768];
    let mut size = u32::try_from(buffer.len()).ok()?;
    // SAFETY: the handle is open, and the buffer is valid for `size` units.
    let ok = unsafe {
        QueryFullProcessImageNameW(
            handle,
            PROCESS_NAME_WIN32,
            buffer.as_mut_ptr(),
            &raw mut size,
        )
    } != 0;
    // SAFETY: the handle is open and is closed once.
    unsafe { CloseHandle(handle) };
    buffer.truncate(usize::try_from(size).ok()?);
    ok.then(|| PathBuf::from(std::ffi::OsString::from_wide(&buffer)))
}

/// The program file of a process. This platform cannot read it.
#[cfg(not(any(target_os = "linux", target_os = "macos", windows)))]
fn program(_pid: u32) -> Option<PathBuf> {
    None
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_program_in_a_bundle_names_that_bundle() {
        let root = Path::new("/home/ann/.vis/install/bundles");
        assert_eq!(
            bundle_name(root, &root.join("v1.0.1.vis.abc/vis-agent-native")).as_deref(),
            Some("v1.0.1.vis.abc")
        );
        assert_eq!(
            bundle_name(root, Path::new("/usr/local/bin/vis-agent")),
            None
        );
        assert_eq!(bundle_name(root, &root.join("loose-file")), None);
    }
}
