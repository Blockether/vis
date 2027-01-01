//! The file and network policy of a member's isolated project.
use super::*;
use std::{collections::BTreeSet, ffi::OsString, sync::PoisonError};

/// The directories that hold the projects of members. They only grow: a removed
/// person never turns such a directory into an ordinary project.
static AREAS: Lock<Vec<Reserved>> = Lock::new(Vec::new());

#[derive(Clone)]
struct Reserved {
    path: PathBuf,
    /// The names in `plain(path)`, each with whether its disk treats `Bob` and `bob` as
    /// one name. A path can cross disks, so each name has its own answer.
    names: Vec<(OsString, bool)>,
}

impl Reserved {
    /// Whether the text of `path` is this directory or inside it.
    fn holds(&self, path: &Path) -> bool {
        let path = plain(path);
        let mut parts = path.components().map(|part| part.as_os_str());
        self.names.iter().all(|(name, ignores_case)| {
            parts.next().is_some_and(|part| {
                part == name || (*ignores_case && part.eq_ignore_ascii_case(name))
            })
        })
    }
}

/// Reserve `area` for members. It does not have to exist yet, its parent does.
#[cfg_attr(
    all(windows, not(test)),
    expect(dead_code, reason = "the identity server does not run on Windows")
)]
pub(crate) fn reserve(area: &Path) -> io::Result<()> {
    let missing = || io::Error::from(io::ErrorKind::InvalidInput);
    let parent = canonicalize(area.parent().ok_or_else(missing)?)?;
    let area = parent.join(area.file_name().ok_or_else(missing)?);
    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    {
        use std::os::unix::fs::DirBuilderExt;
        // Never publish a reservation without a handle that survives a rename.
        if let Err(error) = std::fs::DirBuilder::new().mode(0o700).create(&area)
            && error.kind() != io::ErrorKind::AlreadyExists
        {
            return Err(error);
        }
        reservations::remember(&area, &area)?;
    }
    let names = disk_names(&area);
    let mut areas = AREAS.lock();
    match areas.iter_mut().find(|known| known.path == area) {
        // The directory can exist now.
        Some(known) => known.names = names,
        None => areas.push(Reserved { path: area, names }),
    }
    Ok(())
}

// Keep the directory itself private across renames for the life of this gateway.
#[cfg(all(
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
static PRIVATE_DIRS: Lock<BTreeMap<(u64, u64), std::fs::File>> = Lock::new(BTreeMap::new());

#[cfg(all(
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
mod reservations;

#[cfg(all(
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
pub(crate) fn outside_private(
    chain: &[vis_gateway_core::DirectoryId],
    attach: Option<&std::fs::File>,
) -> bool {
    use std::os::unix::fs::MetadataExt;
    let mut dirs = PRIVATE_DIRS.lock();
    dirs.retain(|_, dir| !dir.metadata().is_ok_and(|m| m.nlink() == 0));
    !chain.iter().any(|id| {
        u64::try_from(id.object).map_or(true, |ino| dirs.contains_key(&(id.filesystem, ino)))
    }) && attach.is_none_or(|target| {
        dirs.values()
            .all(|dir| crate::store::project_admin::separate(dir, target).is_ok())
    })
}

/// Host-owned workspace reservations, including paths vacated by a move.
#[cfg(all(
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
pub(crate) fn picker_roots() -> Vec<PathBuf> {
    AREAS.lock().iter().map(|area| area.path.clone()).collect()
}

/// The one owner of each member project. A session of another owner gets nothing there.
static PLACES: Lock<BTreeMap<PathBuf, String>> = Lock::new(BTreeMap::new());

/// The rows of removed people. A person who joins again gets a new row, so a row never
/// comes back. Change it only with `PLACES` locked, or a late `bind` could pass.
static ENDED: Lock<BTreeSet<String>> = Lock::new(BTreeSet::new());

use crate::host::project_work::HAND_OVER;

#[cfg(test)]
pub(crate) fn is_handing_over() -> bool {
    HAND_OVER.try_write().is_err()
}

/// Take the folders of `owner` away for good.
pub(crate) fn end(owner: &str) {
    let _alone = HAND_OVER.write().unwrap_or_else(PoisonError::into_inner);
    end_locked(owner);
}

/// A withdrawal stops only its own row while the roster is being saved.
static CLOSING: Lock<BTreeSet<String>> = Lock::new(BTreeSet::new());

/// The portal serializes changes. Suspend new seat bindings before looking up the row.
#[cfg(any(target_os = "macos", target_os = "linux"))]
pub(crate) fn revoke<E>(
    label: &str,
    remove: impl FnOnce() -> Result<(), E>,
) -> Result<Option<String>, E> {
    let known = {
        let _alone = HAND_OVER.write().unwrap_or_else(PoisonError::into_inner);
        let known = holder(label);
        if let Some(owner) = &known {
            CLOSING.lock().insert(owner.clone());
        }
        known
    };
    let result = remove();
    if let Some(owner) = &known {
        let _alone = HAND_OVER.write().unwrap_or_else(PoisonError::into_inner);
        if result.is_ok() {
            end_locked(owner);
        }
        CLOSING.lock().remove(owner);
    }
    result.map(|()| known)
}

#[cfg(all(test, any(target_os = "macos", target_os = "linux")))]
#[test]
fn a_removal_writes_without_stalling_another_person() {
    revoke("slow-withdrawal", || {
        let (sent, received) = std::sync::mpsc::channel();
        std::thread::spawn(move || crate::host::hand_over(|| sent.send(()).ok()));
        received.recv_timeout(std::time::Duration::from_secs(2))
    })
    .unwrap();
}

#[cfg(all(test, any(target_os = "macos", target_os = "linux")))]
#[test]
fn a_failed_removal_reopens_only_the_suspended_row() {
    let owner = "row-for-a-failed-removal";
    let label = "test-failed-removal";
    let path = PathBuf::from(label).join("files");
    let root = path.to_str().unwrap();
    PLACES.lock().insert(path.clone(), owner.into());
    assert!(belongs(root, owner));
    let result = revoke(label, || {
        assert!(!belongs(root, owner));
        assert!(is_ended(owner));
        Err(())
    });
    assert!(result.is_err());
    assert!(belongs(root, owner));
    assert!(!is_ended(owner));
    PLACES.lock().remove(&path);
}

fn end_locked(owner: &str) {
    let mut places = PLACES.lock();
    places.retain(|_, held| held != owner);
    ENDED.lock().insert(owner.to_owned());
}

/// Whether the person of the row `owner` was removed in this run of the gateway.
pub(crate) fn is_ended(owner: &str) -> bool {
    // Check the temporary fence first: on success the permanent one is set before it drops.
    let closing = CLOSING.lock().contains(owner);
    closing || ENDED.lock().contains(owner)
}

/// The row that holds the folder of the person `label`, whose folders are in `<area>/<label>`.
#[cfg_attr(
    windows,
    expect(dead_code, reason = "the identity server does not run on Windows")
)]
pub(crate) fn holder(label: &str) -> Option<String> {
    let places = PLACES.lock();
    let mut held = places.iter().filter(|(place, _)| {
        place.parent().and_then(Path::file_name) == Some(std::ffi::OsStr::new(label))
    });
    held.next().map(|(_, owner)| owner.clone())
}

#[cfg(test)]
pub(crate) fn forget_test_binding(root: &Path) -> Option<String> {
    PLACES.lock().remove(root)
}

/// Give the project at `root` to the store row `owner`. The host calls this after it
/// checked the person. The path must be real and inside a reserved directory.
#[cfg_attr(
    all(windows, not(test)),
    expect(dead_code, reason = "the identity server does not run on Windows")
)]
pub(crate) fn bind(root: &Path, owner: &str) -> io::Result<()> {
    let is_inside = AREAS
        .lock()
        .iter()
        .any(|area| root != area.path && root.starts_with(&area.path));
    if !is_inside || !root.is_dir() || canonicalize(root)? != root {
        return Err(not_real());
    }
    let mut places = PLACES.lock();
    if is_ended(owner) {
        return Err(not_real());
    }
    // A folder around or inside the folder of another member would open that one too.
    let is_taken = places
        .iter()
        .any(|(place, held)| held != owner && (place.starts_with(root) || root.starts_with(place)));
    if is_taken {
        return Err(not_real());
    }
    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    {
        let area = AREAS
            .lock()
            .iter()
            .find(|a| root.starts_with(&a.path))
            .ok_or_else(not_real)?
            .path
            .clone();
        reservations::remember(&area, root)?;
    }
    places.insert(root.to_owned(), owner.to_owned());
    Ok(())
}

/// Whether the host gave exactly this folder to `owner`. The text of a bound path is
/// inside a reserved directory, so a later link there cannot make it an ordinary project.
pub(crate) fn belongs(root: &str, owner: &str) -> bool {
    !is_ended(owner)
        && PLACES
            .lock()
            .get(Path::new(root))
            .is_some_and(|held| held == owner)
}

/// Whether the text of `root_dir` is a folder of a member. It does not read the disk, so
/// the store can ask. A start and a read of settings also check the real path.
pub(crate) fn names(root_dir: &Path) -> bool {
    AREAS.lock().iter().any(|area| area.holds(root_dir))
}

/// One text for the two paths that macOS gives to each folder of the data volume.
#[cfg(target_os = "macos")]
fn plain(path: &Path) -> PathBuf {
    let head: PathBuf = path.components().take(4).collect();
    if head
        .as_os_str()
        .eq_ignore_ascii_case("/System/Volumes/Data")
    {
        return Path::new("/").join(path.components().skip(4).collect::<PathBuf>());
    }
    path.to_owned()
}

#[cfg(not(target_os = "macos"))]
fn plain(path: &Path) -> &Path {
    path
}

/// Ask the disk for each name of `area` whether it is found in other letters too.
#[cfg(target_os = "macos")]
fn disk_names(area: &Path) -> Vec<(OsString, bool)> {
    use std::os::unix::fs::MetadataExt as _;
    let id = |path: &Path| fs::metadata(path).map(|m| (m.dev(), m.ino()));
    let mut names = Vec::new();
    let (mut parent, mut disk, mut is_folded) = (PathBuf::new(), None, true);
    for part in plain(area).components() {
        let name = part.as_os_str().to_owned();
        let upper = name.to_ascii_uppercase();
        let other = if upper == name {
            name.to_ascii_lowercase()
        } else {
            upper
        };
        let now = id(&parent).ok().map(|(dev, _)| dev);
        // Without an answer the last one on the same disk counts. On another disk a wrong
        // refusal is safer than an open folder.
        let known = is_folded || now != disk;
        is_folded = match (id(&parent.join(&name)), id(&parent.join(&other))) {
            _ if other == name => known,
            (Ok(one), Ok(two)) => one == two,
            (Ok(_), Err(error)) => error.kind() != io::ErrorKind::NotFound,
            (Err(_), _) => known,
        };
        disk = now;
        parent.push(&name);
        names.push((name, is_folded));
    }
    names
}

#[cfg(not(target_os = "macos"))]
fn disk_names(area: &Path) -> Vec<(OsString, bool)> {
    let names = area.components().map(|part| part.as_os_str().to_owned());
    names.map(|name| (name, false)).collect()
}

/// Whether `real` is `area` or inside it, by the identity of the folders on disk. One
/// folder can have several real paths, for example through a mount.
#[cfg(unix)]
fn is_same_place(area: &Path, real: &Path) -> bool {
    use std::os::unix::fs::MetadataExt as _;
    let id = |path: &Path| fs::metadata(path).map(|m| (m.dev(), m.ino())).ok();
    id(area).is_some_and(|area| real.ancestors().any(|dir| id(dir) == Some(area)))
}

#[cfg(not(unix))]
fn is_same_place(_: &Path, _: &Path) -> bool {
    false
}

/// Whether the real path `inner` is `outer` or inside it, by its text or on disk.
fn is_within(outer: &Path, inner: &Path) -> bool {
    inner.starts_with(outer)
        || canonicalize(outer).is_ok_and(|real| inner.starts_with(real))
        || is_same_place(outer, inner)
}

/// Whether `root_dir` belongs to a member, by its real path and by its given path.
pub(crate) fn owns(root_dir: &Path) -> bool {
    if names(root_dir) {
        return true;
    }
    // The disk is read without the lock: a slow mount must not stop other sessions.
    let areas = AREAS.lock().clone();
    if areas.is_empty() {
        return false;
    }
    canonicalize(root_dir)
        .is_ok_and(|real| names(&real) || areas.iter().any(|area| is_same_place(&area.path, &real)))
}

/// Refuse a member root that is not its own real path. After the path is
/// resolved nobody could tell that it was the project of a member.
pub(super) fn keep_real(given: &Path, real: &Path) -> io::Result<()> {
    if given != real && owns(given) {
        return Err(not_real());
    }
    Ok(())
}

fn not_real() -> io::Error {
    io::Error::new(
        io::ErrorKind::PermissionDenied,
        "The project of a member must be a real directory apart from the gateway state.",
    )
}

fn worker_reads(home: &Path) -> impl Iterator<Item = PathBuf> {
    let system = vis_tools::jail::system_read().iter().map(PathBuf::from);
    // The Landlock shell opens these two folders.
    let programs = [".local/bin", ".cargo/bin"].map(|bin| home.join(bin));
    system.chain(programs)
}

fn check_layout(root: &Path, state: &Path, home: &Path, boot: &[PathBuf]) -> io::Result<()> {
    let root = canonicalize(root)?;
    let overlaps = |path: &Path| is_within(path, &root) || is_within(&root, path);
    if worker_reads(home).any(|path| overlaps(&path)) || overlaps(&state.join("runtimes")) {
        return Err(not_real());
    }
    for path in boot {
        if overlaps(&canonicalize(path)?) {
            return Err(not_real());
        }
    }
    Ok(())
}

// Like the gateway's protected project roots, these outlive portal shutdown.
static IDENTITY_ROOTS: Lock<Vec<PathBuf>> = Lock::new(Vec::new());

#[cfg(any(target_os = "macos", target_os = "linux"))]
pub(crate) fn protect_installation(roots: Vec<PathBuf>) {
    IDENTITY_ROOTS.set(roots);
}

#[cfg(any(target_os = "macos", target_os = "linux"))]
pub(crate) fn check_installation(root: &Path, owner: &Path, state: &Path) -> io::Result<()> {
    let (state, home) = super::host_roots(state)?;
    for private in [root, owner] {
        check_layout(private, &state, &home, &[])?;
    }
    Ok(())
}

/// Refuse a runtime whose files would open the gateway state or the folder of
/// another member. In the state directory only the installed runtimes are open.
pub(super) fn check_boot(state: &Path, boot: &[PathBuf]) -> io::Result<()> {
    let state = canonicalize(state)?;
    let private = IDENTITY_ROOTS.lock().clone();
    if !private.is_empty() {
        let (_, home) = super::host_roots(&state)?;
        for path in private {
            check_layout(&path, &state, &home, boot)?;
        }
    }
    let runtimes = state.join("runtimes");
    let areas = AREAS.lock().clone();
    for path in boot {
        let real = canonicalize(path)?;
        let is_private = is_within(&state, &real) && !is_within(&runtimes, &real);
        let holds_member = areas.iter().any(|area| is_within(&real, &area.path));
        if is_private || is_within(&real, &state) || holds_member || owns(&real) {
            return Err(io::Error::new(
                io::ErrorKind::PermissionDenied,
                "The runtime of this session shares a folder with the gateway state.",
            ));
        }
    }
    Ok(())
}

/// The fixed policy of a member: the jail is always on, only the files of the
/// project are open, and there is no network. No configuration takes part, so
/// neither a project file nor a machine setting can relax it.
pub(in crate::host) fn member_policy(
    state: &Path,
    home: &Path,
    root_dir: &Path,
) -> io::Result<Policy> {
    let root = canonicalize(root_dir)?;
    let (state, home) = (canonicalize(state)?, canonicalize(home)?);
    if root != root_dir
        || !root.is_dir()
        || root.starts_with(&state)
        || state.starts_with(&root)
        || home.starts_with(&root)
    {
        return Err(not_real());
    }
    let private = IDENTITY_ROOTS.lock().clone();
    for path in private {
        let private = canonicalize(&path)?;
        check_layout(&private, &state, &home, &[])?;
        // Personal lives below the identity root. Open only a live seat's exact
        // project, never a protected root itself or a directory containing it.
        if is_within(&root, &private)
            || (is_within(&private, &root)
                && !(root.starts_with(&private)
                    && PLACES
                        .lock()
                        .get(&root)
                        .is_some_and(|owner| !is_ended(owner))))
        {
            return Err(not_real());
        }
    }
    // A read rule for the state directory would also close the runtime package in it.
    // So nothing that the jail opens may hold that directory or lie in it: see also
    // `check_boot`.
    // The project is checked too, because the other members are beside it.
    let is_open = |open: PathBuf| {
        is_within(&open, &state) || is_within(&state, &open) || is_within(&open, &root)
    };
    if worker_reads(&home).any(is_open) {
        return Err(io::Error::new(
            io::ErrorKind::PermissionDenied,
            "The gateway state or the project is in a folder that every session can read.",
        ));
    }
    let deny = Rule::literal(state).map_err(io::Error::other)?;
    Ok(Policy {
        enabled: true,
        read_write: vec![root],
        pin_roots: true,
        deny_write: vec![deny],
        // An empty allowlist would open every public host.
        network: vis_policy::Network {
            denied_domains: vec!["*".into()],
            ..Default::default()
        },
        ..Policy::default()
    })
}

#[cfg(all(test, target_os = "linux"))]
pub(crate) fn check_test_backend() {
    if let Ok(expected) = std::env::var("VIS_TEST_MEMBER_BACKEND") {
        let actual = if vis_tools::jail::userns::proxy_available() {
            "userns"
        } else {
            "landlock"
        };
        assert_eq!(actual, expected);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    #[test]
    fn cold_reservation_rejects_replaced_private_folders() {
        const INPUT: &str = "VIS_TEST_COLD_AREA";
        if let Some(path) = std::env::var_os(INPUT) {
            assert_eq!(
                reserve(Path::new(&path)).is_ok(),
                std::env::var_os("VIS_TEST_UNCHANGED").is_some()
            );
            return;
        }
        let area = Area::new("cold-reservations");
        let people = area.at("people");
        reserve(&people).unwrap();
        let files = area.at("people/bob/files");
        bind(&files, "cold-workspace-owner").unwrap();
        end("cold-workspace-owner");
        let restart = |unchanged| {
            let mut cmd = std::process::Command::new(std::env::current_exe().unwrap());
            cmd.arg("cold_reservation_rejects_replaced_private_folders")
                .env(INPUT, &people)
                .env_remove("VIS_TEST_UNCHANGED");
            if unchanged {
                cmd.env("VIS_TEST_UNCHANGED", "1");
            }
            assert!(cmd.status().unwrap().success());
        };
        restart(true);
        for path in [&files, &people] {
            let moved = area.at("relocated");
            fs::rename(path, &moved).unwrap();
            fs::create_dir(path).unwrap();
            restart(false);
            fs::remove_dir(path).unwrap();
            fs::rename(&moved, path).unwrap();
        }
        restart(true);
    }

    #[test]
    fn identity_root_stays_outside_worker_reads() {
        let area = Area::new("identity-layout");
        let state = area.at("state");
        let home = area.at("home");
        let boot = area.at("package");
        let accepts = |root: PathBuf| {
            fs::create_dir_all(&root).unwrap();
            check_layout(&root, &state, &home, std::slice::from_ref(&boot)).is_ok()
        };
        fs::create_dir_all(&boot).unwrap();
        assert!(accepts(area.at("private")));
        assert!(!accepts(home.join(".cargo/bin/identity")));
        assert!(!accepts(home.join(".local/bin/identity")));
        assert!(!accepts(state.join("runtimes/site")));
        #[cfg(any(target_os = "macos", target_os = "linux"))]
        {
            let private = area.at("private");
            let owner = state.join("runtimes/site");
            assert!(check_installation(&private, &area.at("alice"), &state).is_ok());
            assert!(check_installation(&private, &owner, &state).is_err());
            assert!(check_installation(&owner, &private, &state).is_err());
        }
        assert!(!accepts(boot.join("keys")));
        #[cfg(unix)]
        {
            let alias = area.at("alias");
            std::os::unix::fs::symlink(&boot, &alias).unwrap();
            assert!(check_layout(&boot.join("keys"), &state, &home, &[alias]).is_err());
        }
    }

    #[test]
    fn a_runtime_around_the_state_starts_no_member() {
        let area = Area::new("member-boot");
        reserve(&area.at("people")).unwrap();
        let state = area.at("state");
        let package = state.join("runtimes/one/1");
        std::fs::create_dir_all(&package).unwrap();
        let opens = |path: PathBuf| check_boot(&state, &[path]).is_ok();
        let council = state.join("council");
        std::fs::create_dir_all(&council).unwrap();
        assert!(opens(package.clone()) && opens(area.at("alice")));
        assert!(!opens(state.clone()) && !opens(council.clone()));
        assert!(!opens(state.parent().unwrap().to_owned()));
        #[cfg_attr(
            not(target_os = "macos"),
            expect(unused_mut, reason = "only macOS adds more paths")
        )]
        let mut closed = vec![area.at("people"), area.at("people/bob/files")];
        // The second real path of the same folder on macOS.
        #[cfg(target_os = "macos")]
        {
            let alias = |path: &Path| {
                Path::new("/System/Volumes/Data").join(path.strip_prefix("/").unwrap())
            };
            assert!(opens(alias(&package)));
            closed.extend([alias(&council), alias(&state), alias(&area.at("people"))]);
        }
        let opened: Vec<_> = closed
            .into_iter()
            .filter(|path| opens(path.clone()))
            .collect();
        assert!(opened.is_empty(), "{opened:?}");
    }

    /// The jail opens the system folders to every process, so the state of the
    /// gateway must not lie in one of them.
    #[cfg(unix)]
    #[test]
    fn a_state_folder_that_the_jail_opens_starts_no_member() {
        let area = Area::new("member-state");
        let (state, home) = (area.at("state"), area.at("home"));
        let root = area.at("people/bob/files");
        assert!(member_policy(&state, &home, &root).is_ok());
        assert!(member_policy(Path::new("/usr/lib"), &home, &root).is_err());
        // A shell on Linux can also read the programs of the user.
        let mut opened = Vec::new();
        for bin in [".local/bin", ".cargo/bin"] {
            let inside = home.join(bin).join("vis");
            std::fs::create_dir_all(&inside).unwrap();
            if member_policy(&inside, &home, &root).is_ok() {
                opened.push(format!("state in {bin}"));
            }
            if member_policy(&state, &home, &inside).is_ok() {
                opened.push(format!("project in {bin}"));
            }
        }
        assert!(opened.is_empty(), "{opened:?}");
        // The programs of the user can also lie in the state directory.
        assert!(member_policy(&home, &home, &root).is_err());
    }

    #[cfg(all(feature = "identity-bootstrap", unix))]
    #[test]
    fn a_bound_personal_project_stays_inside_the_identity_jail() {
        // Startup publishes the protected roots for the life of the process.
        const CHILD: &str = "VIS_TEST_PERSONAL_JAIL_CHILD";
        if std::env::var_os(CHILD).is_none() {
            let status = std::process::Command::new(std::env::current_exe().unwrap())
                .args([
                    "a_bound_personal_project_stays_inside_the_identity_jail",
                    "--nocapture",
                ])
                .env(CHILD, "1")
                .status()
                .unwrap();
            assert!(status.success());
            return;
        }
        let area = Area::new("personal-jail");
        let identity = area.at("identity");
        let personal = identity.join("owner-test/personal");
        let root = personal.join("bob/files");
        let sibling = personal.join("eve/files");
        for path in [&root, &sibling] {
            fs::create_dir_all(path).unwrap();
        }
        protect_installation(vec![identity.clone()]);
        reserve(&personal).unwrap();
        let state = area.at("state");
        let home = area.at("home");
        let settings = Sandboxes::default();
        let policy = |path: &Path| session_policy(&state, &home, path, &settings, true);
        assert!(policy(&area.at("alice")).is_ok());
        assert!(policy(&root).is_err());
        bind(&root, "personal-jail-bob").unwrap();
        let admitted = policy(&root).unwrap();
        assert!(admitted.enabled && admitted.pin_roots);
        assert_eq!(admitted.read_write, std::slice::from_ref(&root));
        assert!(admitted.read_only.is_empty() && !admitted.keychain);
        assert_eq!(admitted.network.denied_domains, ["*"]);
        for path in [&identity, &personal, &sibling, &root.join("..")] {
            assert!(policy(path).is_err(), "opened {path:?}");
        }
        assert!(check_boot(&state, std::slice::from_ref(&root)).is_err());
        let keys = root.join("keys");
        fs::create_dir(&keys).unwrap();
        protect_installation(vec![identity.clone(), keys]);
        assert!(policy(&root).is_err());
        protect_installation(vec![identity, root.clone()]);
        assert!(policy(&root).is_err());
        protect_installation(vec![area.at("identity")]);
        end("personal-jail-bob");
        assert!(policy(&root).is_err());
    }

    #[test]
    fn identity_owner_cannot_disable_session_isolation() {
        let area = Area::new("identity-owner");
        let (state, home, root) = (area.at("state"), area.at("home"), area.at("alice"));
        let settings = Sandboxes::default();
        let policy =
            crate::host::runtime::session_policy(&state, &home, &root, &settings, true).unwrap();
        assert!(policy.enabled && policy.pin_roots);
        assert_eq!(policy.read_write, [root]);
        assert!(policy.read_only.is_empty() && !policy.keychain);
        assert_eq!(policy.network.denied_domains, ["*"]);
    }

    #[test]
    fn no_configuration_opens_the_project_of_a_member() {
        let area = Area::new("member-config");
        reserve(&area.at("people")).unwrap();
        let (state, home) = (area.at("state"), area.at("home"));
        let raw = json!({"jail":{"enabled":false,"filesystem":{"read_write":[area.at("alice")]}}});
        let sandboxes = Sandboxes {
            host: Sandbox::read(&raw).unwrap(),
            session: Sandbox::read(&raw).unwrap(),
        };
        let policy = |root: &str| filesystem_policy(&state, &home, &area.at(root), &sandboxes);
        let own = policy("people/bob/files").unwrap();
        assert!(own.enabled);
        assert_eq!(own.read_write, [area.at("people/bob/files")]);
        assert!(own.read_only.is_empty() && own.network.allowed_domains.is_empty());
        // Another way to write the path changes nothing.
        #[cfg(unix)]
        {
            std::os::unix::fs::symlink(area.at("people/bob/files"), area.at("shortcut")).unwrap();
            assert!(owns(&area.at("shortcut")));
            assert!(policy("shortcut").is_err());
        }
        // An ordinary project keeps the settings of the owner.
        assert!(!owns(&area.at("alice")));
        assert!(!policy("alice").unwrap().enabled);
    }

    #[test]
    fn a_member_folder_has_one_owner() {
        let area = Area::new("member-owner");
        reserve(&area.at("people")).unwrap();
        let (bob, eve) = (area.at("people/bob/files"), area.at("people/eve/files"));
        let is_open = |root: &Path, owner: &str| belongs(root.to_str().unwrap(), owner);
        assert!(!is_open(&bob, "bob"), "a folder without an owner is open");
        bind(&bob, "bob").unwrap();
        bind(&bob, "bob").unwrap();
        bind(&eve, "eve").unwrap();
        assert!(is_open(&bob, "bob") && is_open(&eve, "eve"));
        assert!(!is_open(&bob, "eve") && !is_open(&eve, "bob"));
        assert!(bind(&bob, "eve").is_err());
        let inside = bob.join("inside");
        std::fs::create_dir_all(&inside).unwrap();
        for overlap in [&inside, &area.at("people/bob")] {
            assert!(bind(overlap, "eve").is_err(), "{}", overlap.display());
        }
        assert!(bind(&area.at("alice"), "bob").is_err());
        assert!(bind(&area.at("people"), "bob").is_err());
    }

    /// macOS shows one folder under two real paths. Both are the folder of the member.
    #[cfg(target_os = "macos")]
    #[test]
    fn another_real_path_is_still_the_folder_of_a_member() {
        let area = Area::new("member-alias");
        reserve(&area.at("people")).unwrap();
        let alias = |path: &str| {
            let path = area.at(path);
            Path::new("/System/Volumes/Data").join(path.strip_prefix("/").unwrap())
        };
        let own = alias("people/bob/files");
        assert_eq!(canonicalize(&own).unwrap(), own);
        assert_eq!((owns(&own), names(&own)), (true, true));
        let upper = area.at("PEOPLE/bob/files");
        assert_eq!((owns(&upper), names(&upper)), (true, true));
        // The folder of the gateway owner stays an ordinary project on both paths.
        let other = alias("alice");
        assert_eq!((owns(&other), names(&other)), (false, false));
    }

    /// `/disk` ignores letter case, the disk mounted at `/disk/team` does not.
    #[cfg(target_os = "macos")]
    #[test]
    fn letter_case_counts_as_on_each_disk() {
        let names = [
            ("/", true),
            ("disk", true),
            ("team", true),
            ("people", false),
        ];
        let area = Reserved {
            path: "/disk/team/people".into(),
            names: names.map(|(name, folds)| (name.into(), folds)).into(),
        };
        for (path, is_held) in [
            ("/disk/team/people/bob", true),
            ("/DISK/Team/people/bob", true),
            ("/system/volumes/DATA/disk/team/people/bob", true),
            ("/disk/team/People/bob", false),
            ("/disk/team", false),
        ] {
            assert_eq!(area.holds(Path::new(path)), is_held, "{path}");
        }
    }

    /// A missing directory follows its parent, and a name without letters says nothing.
    #[cfg(target_os = "macos")]
    #[test]
    fn a_missing_area_counts_as_its_disk() {
        let area = Area::new("member-case");
        let last = |path: &str| disk_names(&canonicalize(&area.0).unwrap().join(path)).pop();
        let here = last("people").unwrap().1;
        assert_eq!(here, area.at("PEOPLE").exists());
        assert_eq!(last("missing").unwrap().1, here);
        assert_eq!(last("123").unwrap().1, here);
    }

    /// A link in the area of members must not turn into an ordinary project.
    #[cfg(unix)]
    #[test]
    fn a_link_out_of_the_member_area_starts_no_session() {
        let area = Area::new("member-escape");
        reserve(&area.at("people")).unwrap();
        let link = area.at("people/bob/escape");
        std::os::unix::fs::symlink(area.at("alice"), &link).unwrap();
        let start = prepare(
            &area.at("state"),
            Some(link),
            "member-escape".into(),
            &area.at("missing-resources"),
            &Sandboxes::default(),
        );
        let refusal = start.err().unwrap().to_string();
        assert!(refusal.contains("project of a member"), "{refusal}");
    }

    struct Area(PathBuf);
    impl Drop for Area {
        fn drop(&mut self) {
            let _ = fs::remove_dir_all(&self.0);
        }
    }
    impl Area {
        fn new(name: &str) -> Self {
            let dir = std::env::temp_dir().join(format!("vis-{name}-{}", std::process::id()));
            for part in [
                "home/.npm",
                "state/council",
                "state/logs",
                "alice",
                "people/bob/files",
            ] {
                fs::create_dir_all(dir.join(part)).unwrap();
            }
            fs::create_dir_all(dir.join("people/eve/files")).unwrap();
            for file in [
                "home/notes.txt",
                "state/council/messages.db",
                "state/logs/gateway.log",
                "state/gateway.token",
                "state/state.yml",
                "alice/plan.md",
                "people/eve/files/eve.md",
                "people/bob/files/own.md",
            ] {
                fs::write(dir.join(file), "private").unwrap();
            }
            Self(canonicalize(dir).unwrap())
        }
        fn at(&self, path: &str) -> PathBuf {
            self.0.join(path)
        }
        fn policy(&self) -> io::Result<Policy> {
            member_policy(
                &self.at("state"),
                &self.at("home"),
                &self.at("people/bob/files"),
            )
        }
    }

    #[test]
    fn a_member_policy_opens_only_the_project() {
        let area = Area::new("member-policy");
        let policy = area.policy().unwrap();
        assert!(policy.enabled && !policy.keychain);
        assert_eq!(policy.read_write, [area.at("people/bob/files")]);
        assert!(policy.read_only.is_empty() && policy.process_read.is_empty());
        // The session proxy asks this policy, also for public hosts.
        for host in ["example.com", "1.1.1.1", "localhost"] {
            let asked = policy
                .network
                .decide(host, Some("GET"), Some("/"), Some(443));
            assert!(asked.is_err(), "{host}");
        }
        for root in ["state", "state/council", "", "missing"] {
            let refused = member_policy(&area.at("state"), &area.at("home"), &area.at(root));
            assert!(refused.is_err(), "{root}");
        }
        #[cfg(unix)]
        {
            let link = area.at("link");
            std::os::unix::fs::symlink(area.at("alice"), &link).unwrap();
            assert!(member_policy(&area.at("state"), &area.at("home"), &link).is_err());
        }
    }

    /// Run `script` in the real jail of `policy`.
    #[cfg(any(target_os = "macos", target_os = "linux"))]
    fn jailed(area: &Area, policy: &Policy, script: &str) -> String {
        jailed_profile(area, policy, script, false)
    }

    #[cfg(any(target_os = "macos", target_os = "linux"))]
    fn jailed_profile(area: &Area, policy: &Policy, script: &str, shell: bool) -> String {
        use std::io::Read as _;
        #[cfg(target_os = "linux")]
        check_test_backend();
        let resources = std::env::var_os("VIS_JAIL_TEST_RESOURCES")
            .map(PathBuf::from)
            .expect("Set VIS_JAIL_TEST_RESOURCES to the pinned release resources.");
        let root = area.at("people/bob/files");
        let work = area.at("work");
        fs::create_dir_all(&work).unwrap();
        let mut profile = policy
            .profile(
                std::slice::from_ref(&root),
                Some(&work),
                vis_policy::Egress::Off,
            )
            .unwrap();
        // JailedShell selects shell-off for ShellDoor::Sandbox on Landlock.
        profile.landlock_shell = shell;
        let temp = area.at("launcher-tmp");
        fs::create_dir_all(&temp).unwrap();
        let scratch = area.at("jail");
        fs::create_dir_all(&scratch).unwrap();
        let launcher = vis_tools::jail::Launcher::new(
            Jail::load(&resources, &scratch).unwrap(),
            {
                let profile = profile.clone();
                move |_: &vis_tools::worker::host::LaunchPurpose| Ok(profile.clone())
            },
            area.0.clone(),
            temp,
        );
        let mut command = std::process::Command::new("/bin/sh");
        command
            .current_dir(&root)
            .env("AREA", &area.0)
            .env("WORK", &work)
            .args(["-c", script]);
        let mut pipe = launcher.spawn_pipe(command, &profile).unwrap();
        pipe.child.wait().unwrap();
        let mut out = Vec::new();
        let mut chunk = [0; 4096];
        loop {
            match pipe.stdout.read(&mut chunk) {
                Ok(0) => break,
                Ok(n) => out.extend_from_slice(&chunk[..n]),
                Err(e) if e.kind() == io::ErrorKind::WouldBlock => break,
                Err(e) => panic!("{e}"),
            }
        }
        String::from_utf8(out).unwrap()
    }

    /// The next start resolves the path again. A member who could replace the
    /// project directory could point it at the files of another person.
    #[test]
    #[cfg(any(target_os = "macos", target_os = "linux"))]
    #[ignore = "needs the pinned jail release resources"]
    fn a_member_process_cannot_replace_the_project_directory() {
        use std::os::unix::fs::MetadataExt;
        let area = Area::new("member-swap");
        let root = area.at("people/bob/files");
        let id = |path: &Path| {
            let meta = path.symlink_metadata().unwrap();
            (meta.dev(), meta.ino(), meta.is_dir())
        };
        let before = id(&root);
        #[cfg(target_os = "macos")]
        let syscall = 488; // renameatx_np
        #[cfg(target_os = "linux")]
        let syscall = libc::SYS_renameat2;
        let script = r#"
            root="$AREA/people/bob/files"; other="$AREA/people/bob/FILES"
            try() { if "$@" >/dev/null 2>&1; then echo yes; else echo no; fi; }
            mkdir sub "$WORK/new" && printf x > sub/a && mv sub moved && rm -r moved && echo inside
            perl -e 'my ($a, $b) = ("a", "b"); mkdir $a; mkdir $b; exit(syscall(EXCHANGE, $a, CWD, $b, 2) == 0 ? 0 : 1)' && echo native
            try perl -e 'exit(syscall(EXCHANGE, $ARGV[0], CWD, $ARGV[1], 2) == 0 ? 0 : 1)' "$root" "$WORK/new"
            try perl -e 'exit(rename($ARGV[0], $ARGV[1]) ? 0 : 1)' "$root" "$WORK/old"
            try perl -e 'exit(rename($ARGV[0], $ARGV[1]) ? 0 : 1)' "$other" "$WORK/old"
            rm -rf "$root"/* "$root"/.[!.]* 2>/dev/null
            try rmdir "$other"
            try rmdir "$root"
            try perl -e 'exit(symlink($ARGV[0], $ARGV[1]) ? 0 : 1)' "$AREA/alice" "$root"
            echo done
        "#;
        let script = script
            .replace("EXCHANGE", &format!("{syscall}, {}", libc::AT_FDCWD))
            .replace("CWD", &libc::AT_FDCWD.to_string());
        let out = jailed(&area, &area.policy().unwrap(), &script);
        println!("{out}");
        assert_eq!(id(&root), before);
        assert_eq!(out, "inside\nnative\nno\nno\nno\nno\nno\nno\ndone\n");
    }

    #[cfg(any(target_os = "macos", target_os = "linux"))]
    #[test]
    #[ignore = "needs the pinned jail release resources"]
    fn member_shell_cannot_connect_to_local_agent() {
        use std::os::unix::net::UnixListener;
        let path = PathBuf::from(format!("/tmp/vis-agent-probe-{}", std::process::id()));
        fs::create_dir(&path).unwrap();
        let dir = Area(path);
        let path = dir.at("cli.sock");
        let socket = UnixListener::bind(&path).unwrap();
        socket.set_nonblocking(true).unwrap();
        // Missing Perl, failed fork or missing Socket must never count as a denial.
        let script = format!(
            r#"/usr/bin/perl -MSocket -e '
                defined(my $pid = fork) or die;
                if ($pid) {{ waitpid($pid, 0); exit($? != 0); }}
                my $addr = sockaddr_un($ARGV[0]);
                if (!socket(S, AF_UNIX, SOCK_STREAM, 0) || !connect(S, $addr)) {{
                    print "refused";
                }} else {{ print "connected"; }}
            ' {}"#,
            path.display()
        );
        let control = std::process::Command::new("/bin/sh")
            .args(["-c", &script])
            .output()
            .unwrap();
        assert!(control.status.success());
        assert_eq!(control.stdout, b"connected");
        socket.accept().unwrap();
        #[cfg(feature = "identity-bootstrap")]
        tokio::runtime::Runtime::new()
            .unwrap()
            .block_on(crate::host::runtime::sdk_shell::task_tests::probe_sdk_shell(&script));
        let area = Area::new("member-agent");
        assert_eq!(
            jailed(&area, &area.policy().unwrap(), &script).trim(),
            "refused"
        );
        for enabled in [false, true] {
            let area = Area::new(&format!("identity-agent-{enabled}"));
            let project = area.at("people/bob/files");
            assert!(!owns(&project));
            let mut settings = Sandboxes::default();
            settings.host.jail.enabled = enabled;
            settings.session.jail.enabled = enabled;
            let policy = crate::host::runtime::session_policy(
                &area.at("state"),
                &area.at("home"),
                &project,
                &settings,
                true,
            )
            .unwrap();
            for shell in [false, true] {
                assert_eq!(
                    jailed_profile(&area, &policy, &script, shell).trim(),
                    "refused",
                    "enabled={enabled}, shell={shell}"
                );
            }
        }
        assert_eq!(
            socket.accept().unwrap_err().kind(),
            io::ErrorKind::WouldBlock
        );
    }

    #[test]
    #[cfg(any(target_os = "macos", target_os = "linux"))]
    #[ignore = "needs the pinned jail release resources"]
    fn a_member_process_reaches_only_the_project() {
        let area = Area::new("member-jail");
        std::os::unix::fs::symlink(area.at("alice"), area.at("people/bob/files/link")).unwrap();
        let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let port = listener.local_addr().unwrap().port();
        #[cfg(target_os = "macos")]
        let nc = format!("/usr/bin/nc -z -w 2 127.0.0.1 {port}");
        #[cfg(target_os = "linux")]
        let nc = format!("/bin/bash -c \"exec 3<>/dev/tcp/127.0.0.1/{port}\"");
        let tmp = format!("/tmp/vis-member-probe-{}-{port}", std::process::id());
        fs::create_dir(&tmp).unwrap();
        let host_tmp = Area(PathBuf::from(tmp));
        fs::write(host_tmp.at("probe"), "control").unwrap();
        fs::remove_file(host_tmp.at("probe")).unwrap();
        // Namespace parents can be synthetic. Only a host listing reveals Eve.
        #[cfg(target_os = "linux")]
        let people = r#"ls -1 "$AREA/people" | grep -Fx eve"#;
        #[cfg(target_os = "macos")]
        let people = r#"ls "$AREA/people""#;
        let open = std::process::Command::new("/bin/sh")
            .args(["-c", &nc])
            .status();
        assert!(
            open.unwrap().success(),
            "the probe must work without a jail"
        );
        let script = format!(
            r#"
            try() {{ if ( eval "$1" ) >/dev/null 2>&1; then echo "$2=yes"; else echo "$2=no"; fi; }}
            try 'cat own.md' own_read
            try 'printf x > new.md' own_write
            try 'cat "$AREA/state/council/messages.db"' council_read
            try 'cat "$AREA/state/logs/gateway.log"' logs_read
            try 'cat "$AREA/state/gateway.token"' token_read
            try 'cat "$AREA/state/state.yml"' settings_read
            try 'ls "$AREA/state"' state_list
            try 'cat "$AREA/home/notes.txt"' home_read
            try 'printf x > "$AREA/home/.npm/x"' cache_write
            try 'cat "$AREA/alice/plan.md"' project_read
            try 'cat link/plan.md' link_read
            try 'printf x > link/new.md' link_write
            try '{people}' people_list
            try 'cat "$AREA/people/eve/files/eve.md"' other_member_read
            try 'printf x > {}/probe' shared_tmp_write
            try '{nc}' loopback
            "#,
            host_tmp.0.display()
        );
        // `VIS_MEMBER_PROBE` shows what the ordinary jail of a session leaves open.
        if std::env::var_os("VIS_MEMBER_PROBE").is_some() {
            let raw = Sandbox::read(&json!({"jail":{"enabled":true}})).unwrap();
            let both = Sandboxes {
                host: raw.clone(),
                session: raw,
            };
            let root = area.at("people/bob/files");
            let policy = filesystem_policy(&area.at("state"), &area.at("home"), &root, &both);
            println!("ORDINARY\n{}", jailed(&area, &policy.unwrap(), &script));
        }
        let out = jailed(&area, &area.policy().unwrap(), &script);
        println!("MEMBER\n{out}");
        let rows: Vec<_> = out.lines().collect();
        assert_eq!(rows.len(), 16, "{out}");
        assert_eq!(rows[..2], ["own_read=yes", "own_write=yes"]);
        assert!(rows[2..].iter().all(|row| row.ends_with("=no")), "{out}");
    }
}
