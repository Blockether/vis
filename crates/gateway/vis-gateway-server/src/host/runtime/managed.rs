//! Publication and removal of user-approved runtime releases.
use super::{Package, Target, digest, store_cleanup};
use serde::{Deserialize, Serialize};
use std::{collections::BTreeMap, fs, io, path::Path};
use vis_guest::runtime::{Role, package::valid_id};

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Receipt {
    pub source: String,
    pub source_redacted: bool,
    pub release: Option<String>,
    pub target: String,
    pub size: u64,
    pub archive_sha256: String,
    pub tree_sha256: String,
}

#[derive(Default, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
struct State {
    selected: Option<String>,
    #[serde(default)]
    pending: Option<String>,
    releases: BTreeMap<String, Receipt>,
}

/// The release number is safe as a directory name on all supported platforms.
pub fn valid_version(name: &str) -> bool {
    name.len() <= 80
        && name.as_bytes().first().is_some_and(u8::is_ascii_digit)
        && !name.ends_with('.')
        && name
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'.' | b'-' | b'_' | b'+'))
}

fn path(store: &Path, id: &str) -> std::path::PathBuf {
    store.join(format!(".managed-{id}.json"))
}

fn read(store: &Path, id: &str) -> io::Result<Option<State>> {
    if !valid_id(id) {
        return Err(invalid("Invalid runtime ID."));
    }
    let path = path(store, id);
    match fs::symlink_metadata(&path) {
        Ok(meta) if meta.is_file() && meta.len() <= 4 * 1024 * 1024 => {
            serde_json::from_slice(&fs::read(path)?)
                .map(Some)
                .map_err(Into::into)
        }
        Ok(_) => Err(invalid("Invalid managed runtime record.")),
        Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(None),
        Err(error) => Err(error),
    }
}

fn write(store: &Path, id: &str, state: &State) -> io::Result<()> {
    crate::discovery::write_atomic(&path(store, id), &vis_codec::json::to_vec(state)?)?;
    #[cfg(unix)]
    fs::File::open(store)?.sync_all()?;
    Ok(())
}

fn invalid(message: &str) -> io::Error {
    io::Error::other(message)
}

fn check_id_version(id: &str, version: &str) -> io::Result<()> {
    if valid_id(id) && valid_version(version) {
        Ok(())
    } else {
        Err(invalid("Invalid runtime ID or version."))
    }
}

/// Compute the canonical review digest with the host's native hasher.
pub fn tree_sha256(package: &Package) -> io::Result<String> {
    package.clone().with_sha256(digest::sha256).digest()
}

/// Whether at least one runtime wire in the release can run on this host.
pub fn supports_protocol_range(min: u8, max: u8) -> bool {
    min > 0
        && [
            vis_guest::runtime::PROTOCOL_VERSION,
            super::session_peer::PEER_PROTOCOL,
        ]
        .into_iter()
        .any(|wire| (min..=max).contains(&wire))
}

/// Reject unsupported native session wires before approval.
pub fn check_package(package: &Package) -> io::Result<()> {
    let d = package.descriptor();
    check_id_version(&d.id, &d.version)?;
    if !Package::valid_release(&d.version) {
        return Err(invalid("Runtime releases need semantic versions."));
    }
    if d.roles.contains(&Role::Session) && !super::can_run(package) {
        return Err(invalid(
            "This engine cannot run the package's session role.",
        ));
    }
    Ok(())
}

/// A managed ID overrides bundle selection even when its selection was removed.
pub(super) fn overrides(store: &Path, id: &str) -> bool {
    !matches!(fs::symlink_metadata(path(store, id)), Err(error) if error.kind() == io::ErrorKind::NotFound)
}

/// The selected managed release and its update source, if any.
pub fn current(home: &Path, id: &str) -> io::Result<Option<(String, Receipt)>> {
    Ok(read(&home.join("runtimes"), id)?.and_then(|mut state| {
        let version = state.selected?;
        let receipt = state.releases.remove(&version)?;
        Some((version, receipt))
    }))
}

/// One installed runtime release, whether or not selected for use.
#[derive(Debug, Serialize)]
pub struct ListRow {
    pub id: String,
    pub version: String,
    pub display_name: String,
    pub target: &'static str,
    pub protocol: Option<u8>,
    pub origin: &'static str,
    pub approval: Option<Receipt>,
    pub selected: bool,
}

/// List every installed package for the host, including nonselected versions.
pub fn list(home: &Path, bundle: Option<&Path>, target: Target) -> io::Result<Vec<ListRow>> {
    let home = fs::canonicalize(home).or_else(|e| {
        if e.kind() == io::ErrorKind::NotFound {
            std::path::absolute(home)
        } else {
            Err(e)
        }
    })?;
    let store = home.join("runtimes");
    let selected = store_cleanup::selected_packages(&home, bundle)?;
    let mut rows = Vec::new();
    for id in store_cleanup::entries(&store)?.into_iter().flatten() {
        let id = id?;
        let name = id.file_name();
        let Some(id) = name.to_str().filter(|id| valid_id(id)) else {
            continue;
        };
        list_id(&home, bundle, target, id, &selected, &mut rows)?;
    }
    rows.sort_by(|a, b| (&a.id, &a.version).cmp(&(&b.id, &b.version)));
    Ok(rows)
}

fn list_id(
    home: &Path,
    bundle: Option<&Path>,
    target: Target,
    id: &str,
    selected: &[Package],
    rows: &mut Vec<ListRow>,
) -> io::Result<()> {
    let store = home.join("runtimes");
    let state = read(&store, id)?.unwrap_or_default();
    for entry in store_cleanup::entries(&store.join(id))?
        .into_iter()
        .flatten()
    {
        let name = entry?.file_name();
        let Some(version) = name.to_str() else {
            continue;
        };
        let Ok(package) = Package::resolve_at(home, id, version, target) else {
            continue;
        };
        let d = package.descriptor();
        let bundled = store_cleanup::bundle_owns(home, bundle, id, version)?;
        let approval = state.releases.get(version);
        let origin = if approval.is_some() {
            "managed"
        } else if bundled {
            "bundle"
        } else {
            "local"
        };
        rows.push(ListRow {
            id: id.to_owned(),
            version: version.to_owned(),
            display_name: d.display_name.clone(),
            target: target.tag(),
            protocol: d
                .protocol_for(Role::Session)
                .or_else(|| d.protocol_for(Role::Extension)),
            origin,
            approval: approval.cloned(),
            selected: selected.iter().any(|p| p.root() == package.root()),
        });
    }
    Ok(())
}

/// Publish already reviewed bytes; never replace an existing version.
pub fn publish(
    home: &Path,
    bundle: Option<&Path>,
    package: &Package,
    approval: Receipt,
    previous: Option<&str>,
) -> io::Result<bool> {
    check_package(package)?;
    let d = package.descriptor();
    let id = &d.id;
    let version = &d.version;
    let home = home.canonicalize()?;
    let _installer = store_cleanup::installing(&home)?;
    let store = home.join("runtimes");
    let mut state = read(&store, id)?.unwrap_or_default();
    if previous.is_some() && state.selected.as_deref() != previous {
        return Err(invalid(
            "The runtime selection changed. Review the update again.",
        ));
    }
    let parent = store.join(id);
    real_directory(&store)?;
    real_directory(&parent)?;
    let destination = parent.join(version);
    if state
        .selected
        .as_deref()
        .is_some_and(|active| package.downgrades(active))
    {
        return Err(invalid(
            "Remove the selected newer release before installing an older one.",
        ));
    }
    if state
        .releases
        .get(version)
        .is_some_and(|old| old.tree_sha256 != approval.tree_sha256)
    {
        return Err(invalid(
            "This version already has an approval for different bytes.",
        ));
    }
    let installed = same_tree(&home, id, version, &approval)?;
    if !installed && store_cleanup::bundle_owns(&home, bundle, id, version)? {
        return Err(invalid("A Vis bundle owns this runtime version."));
    }
    if !state.releases.contains_key(version) && state.releases.len() >= 256 {
        return Err(invalid("Too many managed versions of this runtime."));
    }
    if !installed {
        state = publish_tree(&store, state, package, &destination, &approval)?;
    } else if state.selected.as_ref() == Some(version) {
        return Ok(false);
    }
    state.releases.insert(version.to_owned(), approval);
    state.selected = Some(version.clone());
    state.pending = None;
    write(&store, id, &state)?;
    Ok(true)
}

fn publish_tree(
    store: &Path,
    mut state: State,
    package: &Package,
    destination: &Path,
    approval: &Receipt,
) -> io::Result<State> {
    let d = package.descriptor();
    let pending = state.pending.replace(d.version.clone());
    let old = state.releases.insert(d.version.clone(), approval.clone());
    write(store, &d.id, &state)?;
    if let Err(error) = rename_new(package.root(), destination) {
        state.pending = pending;
        if let Some(old) = old {
            state.releases.insert(d.version.clone(), old);
        } else {
            state.releases.remove(&d.version);
        }
        write(store, &d.id, &state)?;
        return Err(error);
    }
    #[cfg(unix)]
    let parent = destination
        .parent()
        .ok_or_else(|| invalid("The runtime has no store directory."))?;
    #[cfg(unix)]
    fs::File::open(parent)?.sync_all()?;
    Ok(state)
}

fn real_directory(path: &Path) -> io::Result<()> {
    match fs::create_dir(path) {
        Ok(()) => Ok(()),
        Err(error) if error.kind() == io::ErrorKind::AlreadyExists => {
            let _ = store_cleanup::entries(path)?;
            Ok(())
        }
        Err(error) => Err(error),
    }
}

fn same_tree(home: &Path, id: &str, version: &str, approval: &Receipt) -> io::Result<bool> {
    let target = Target::host().ok_or_else(|| invalid("Unsupported runtime platform."))?;
    let destination = home.join("runtimes").join(id).join(version);
    match fs::symlink_metadata(destination) {
        Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(false),
        Err(error) => Err(error),
        Ok(meta)
            if meta.is_dir()
                && Package::resolve_at(home, id, version, target)?
                    .with_sha256(digest::sha256)
                    .digest()?
                    == approval.tree_sha256 =>
        {
            Ok(true)
        }
        Ok(_) => Err(invalid(
            "This runtime version already has different bytes. Publish a new version.",
        )),
    }
}

#[cfg(unix)]
fn rename_new(from: &Path, to: &Path) -> io::Result<()> {
    use std::{ffi::CString, os::unix::ffi::OsStrExt};
    let from = CString::new(from.as_os_str().as_bytes())?;
    let to = CString::new(to.as_os_str().as_bytes())?;
    // SAFETY: both owned C strings stay alive and these flags forbid replacement.
    let result = unsafe {
        #[cfg(target_os = "macos")]
        {
            libc::renamex_np(from.as_ptr(), to.as_ptr(), libc::RENAME_EXCL)
        }
        #[cfg(target_os = "linux")]
        {
            libc::renameat2(
                libc::AT_FDCWD,
                from.as_ptr(),
                libc::AT_FDCWD,
                to.as_ptr(),
                libc::RENAME_NOREPLACE,
            )
        }
    };
    if result == 0 {
        Ok(())
    } else {
        Err(io::Error::last_os_error())
    }
}

#[cfg(windows)]
fn rename_new(from: &Path, to: &Path) -> io::Result<()> {
    use std::os::windows::ffi::OsStrExt;
    let from: Vec<_> = from.as_os_str().encode_wide().chain([0]).collect();
    let to: Vec<_> = to.as_os_str().encode_wide().chain([0]).collect();
    // SAFETY: both UTF-16 paths are terminated and remain alive for the call.
    if unsafe { windows_sys::Win32::Storage::FileSystem::MoveFileW(from.as_ptr(), to.as_ptr()) }
        == 0
    {
        Err(io::Error::last_os_error())
    } else {
        Ok(())
    }
}

/// Remove only managed releases that are not owned by a bundle.
pub fn remove(home: &Path, bundle: Option<&Path>, id: &str, version: &str) -> io::Result<()> {
    check_id_version(id, version)?;
    let home = home.canonicalize()?;
    let _installer = store_cleanup::installing(&home)?;
    let _store = store_cleanup::exclusive(&home)?;
    let store = home.join("runtimes");
    let mut state = read(&store, id)?.unwrap_or_default();
    if store_cleanup::bundle_owns(&home, bundle, id, version)? {
        return Err(invalid("A Vis bundle owns this runtime version."));
    }
    if !state.releases.contains_key(version) {
        return Err(invalid(
            "This runtime version was not installed with vis-agent runtime install.",
        ));
    }
    let path = store.join(id).join(version);
    let trash = store_cleanup::tombstone(&path)?;
    if trash.is_none()
        && state.selected.as_deref() != Some(version)
        && state.pending.as_deref() != Some(version)
    {
        return Err(invalid("This runtime version is not installed."));
    }
    if state.selected.as_deref() == Some(version) {
        state.selected = None;
    }
    if state.pending.as_deref() == Some(version) {
        state.pending = None;
    }
    write(&store, id, &state)?;
    if let Some(trash) = trash {
        fs::remove_dir_all(trash)?;
    }
    Ok(())
}
