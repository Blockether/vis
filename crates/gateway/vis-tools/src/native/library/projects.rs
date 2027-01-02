//! Keep the nested skill projects found by the shared FFF index.
use super::{CACHE, CACHED_ROOTS, DEPENDENCY, PROJECT, RESCAN, read_limited};
use crate::native::index;
use serde::{Deserialize, Serialize};
use std::{
    collections::HashMap,
    fs,
    path::{Path, PathBuf},
    sync::{
        LazyLock, Mutex, OnceLock,
        atomic::{AtomicU64, Ordering},
    },
    time::{Duration, Instant},
};

#[derive(Default)]
struct Walk {
    owners: Vec<PathBuf>,
    checked: Option<Instant>,
    active: bool,
    /// Something changed after the last look at the index.
    is_stale: bool,
}

static WALKS: LazyLock<Mutex<HashMap<PathBuf, Walk>>> = LazyLock::new(Mutex::default);
static GENERATION: AtomicU64 = AtomicU64::new(0);
static ON_NESTED: OnceLock<fn()> = OnceLock::new();

pub(super) fn generation() -> u64 {
    GENERATION.load(Ordering::Acquire)
}

/// Call the host when a background scan changes the skill list.
pub fn on_nested_projects(changed: fn()) {
    let _ = ON_NESTED.set(changed);
}

fn invalidate(root: &Path) {
    GENERATION.fetch_add(1, Ordering::AcqRel);
    CACHE
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
        .retain(|key, _| key.0.as_deref() != Some(root));
}

/// Return the available list immediately. A worker restores the saved list
/// and refreshes it from FFF, without holding the map lock during I/O.
pub(super) fn owners(root: &Path) -> Vec<PathBuf> {
    let mut walks = WALKS
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    if walks.len() >= CACHED_ROOTS && !walks.contains_key(root) {
        let oldest = walks
            .iter()
            .filter(|(_, w)| !w.active)
            .min_by_key(|(_, w)| w.checked)
            .map(|(key, _)| key.clone());
        let Some(oldest) = oldest else {
            return Vec::new();
        };
        walks.remove(&oldest);
    }
    let walk = walks.entry(root.to_owned()).or_default();
    if walk.checked.is_none_or(|at| at.elapsed() >= RESCAN) {
        start(root, walk);
    }
    walk.owners.clone()
}

/// Refresh affected roots when a skill, project folder or ignore rule changes.
pub fn nested_changed(path: &Path) {
    let mut walks = WALKS
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    for (root, walk) in walks.iter_mut().filter(|(root, _)| path.starts_with(root)) {
        invalidate(root);
        // The root is no nested project, so its own skill folders do not change the list.
        let owner = path
            .ancestors()
            .take_while(|dir| *dir != root)
            .find(|dir| {
                let name = dir.file_name().and_then(|name| name.to_str());
                skill_parents().any(|parent| name == Some(parent))
            })
            .and_then(Path::parent);
        if owner != Some(root.as_path()) {
            walk.is_stale = true;
            start(root, walk);
        }
    }
}

fn start(root: &Path, walk: &mut Walk) {
    if !walk.active {
        let root = root.to_owned();
        let first = walk.checked.is_none();
        walk.active = std::thread::Builder::new()
            .name("vis-skill-projects".into())
            .spawn(move || refresh(&root, first))
            .is_ok();
    }
}

fn publish(root: &Path, owners: Vec<PathBuf>) -> bool {
    let mut walks = WALKS
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    let Some(walk) = walks.get_mut(root) else {
        return false;
    };
    if walk.owners == owners {
        return false;
    }
    walk.owners = owners;
    drop(walks);
    invalidate(root);
    if let Some(changed) = ON_NESTED.get() {
        changed()
    }
    true
}

fn refresh(root: &Path, first: bool) {
    if first && let Some(owners) = saved_owners(root) {
        publish(root, owners);
    }
    loop {
        let is_stale = {
            let mut walks = WALKS
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            let Some(walk) = walks.get_mut(root) else {
                return;
            };
            std::mem::take(&mut walk.is_stale)
        };
        if let Some(owners) = walk_owners(root, is_stale)
            && publish(root, owners.clone())
        {
            save_owners(root, &owners);
        }
        let mut walks = WALKS
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let Some(walk) = walks.get_mut(root) else {
            return;
        };
        walk.checked = Some(Instant::now());
        if !walk.is_stale {
            walk.active = false;
            return;
        }
    }
}

/// The project candidates of the file index of the root (FFF). A folder that
/// holds a file that the index holds is a candidate. A candidate needs a skill
/// parent folder; the skill folder itself can be ignored. `None` when the
/// first scan of the index did not end in time.
fn walk_owners(root: &Path, is_stale: bool) -> Option<Vec<PathBuf>> {
    let index = index::index(root, &index::settings(root)).ok()?;
    if !index.ready(WALK_WAIT) {
        return None;
    }
    if is_stale {
        // The watcher of the index can see a change later than the caller. This reads only files
        // that changed, and it finds an ordinary file next to a new ignored skill folder.
        let end = Instant::now() + WALK_WAIT;
        while !index.catch_up(WALK_WAIT) {
            // A full scan is still due, for example after a change of an ignore file.
            let left = end.saturating_duration_since(Instant::now());
            if left.is_zero() || !index.settled(left) {
                return None;
            }
        }
    }
    let files = index.files("");
    let mut owners = std::collections::HashSet::new();
    for file in &files {
        let mut rest = file.relative.as_str();
        while let Some((dir, _)) = rest.rsplit_once('/') {
            if dir.is_empty() || !owners.insert(dir) {
                break;
            }
            rest = dir;
        }
    }
    let mut owners: Vec<PathBuf> = owners
        .into_iter()
        .filter(|owner| !owner.split('/').any(|part| DEPENDENCY.contains(&part)))
        .map(|owner| root.join(owner))
        .filter(|owner| has_skill_parent(owner))
        .collect();
    owners.sort_unstable();
    Some(owners)
}

/// The longest wait for the first scan of a file index.
const WALK_WAIT: Duration = Duration::from_secs(120);

/// The names of the folders that hold a skill folder, such as `.claude`.
fn skill_parents() -> impl Iterator<Item = &'static str> {
    PROJECT.iter().filter_map(|rel| rel.split('/').next())
}

fn has_skill_parent(owner: &Path) -> bool {
    skill_parents().any(|parent| owner.join(parent).is_dir())
}

/// The folder for the saved nested project lists. The host sets it once.
static NESTED_CACHE: OnceLock<PathBuf> = OnceLock::new();

/// Save the nested project list of each Git root in `dir`, so that a new
/// gateway has the list before its first walk ends.
pub fn keep_nested_projects_in(dir: PathBuf) {
    let _ = NESTED_CACHE.set(dir);
}

fn saved_file(root: &Path) -> Option<PathBuf> {
    use std::hash::{Hash, Hasher};
    let dir = NESTED_CACHE.get()?;
    let mut hash = std::hash::DefaultHasher::new();
    root.hash(&mut hash);
    Some(dir.join(format!("{:016x}.json", hash.finish())))
}

/// The saved nested projects of one Git root.
#[derive(Deserialize, Serialize)]
struct Saved {
    root: String,
    /// The folders in `root` that have skills of their own.
    owners: Vec<String>,
}

fn saved_owners(root: &Path) -> Option<Vec<PathBuf>> {
    let file = saved_file(root)?;
    let saved: Saved = serde_json::from_str(&read_limited(&file, SAVED_LIMIT)?).ok()?;
    (saved.root == root.to_str()?).then(|| {
        saved
            .owners
            .iter()
            .map(Path::new)
            .filter(|path| {
                !path.as_os_str().is_empty()
                    && path
                        .components()
                        .all(|c| matches!(c, std::path::Component::Normal(_)))
            })
            .map(|owner| root.join(owner))
            .collect()
    })
}

/// The largest saved nested project list that is read.
const SAVED_LIMIT: u64 = 4 * 1024 * 1024;

fn save_owners(root: &Path, owners: &[PathBuf]) {
    let (Some(file), Some(name)) = (saved_file(root), root.to_str()) else {
        return;
    };
    let Some(dir) = file.parent() else { return };
    let owners: Vec<_> = owners
        .iter()
        .filter_map(|owner| Some(owner.strip_prefix(root).ok()?.to_str()?.to_owned()))
        .collect();
    let saved = Saved {
        root: name.to_owned(),
        owners,
    };
    let Ok(text) = vis_codec::json::to_vec(&saved) else {
        return;
    };
    let temp = file.with_extension(format!("{}.tmp", std::process::id()));
    let saved = fs::create_dir_all(dir)
        .and_then(|()| fs::write(&temp, text))
        .and_then(|()| fs::rename(&temp, &file));
    if saved.is_err() {
        let _ = fs::remove_file(&temp);
    }
}
