//! The native Review journal. Each checkpoint stores only changed paths.

#[cfg(unix)]
mod diff;
#[cfg(unix)]
mod fs;
#[cfg(unix)]
mod owners;
#[cfg(unix)]
mod state;
#[cfg(all(test, unix))]
mod tests;

use serde_json::Value;
use std::path::Path;

#[cfg(unix)]
pub(crate) use owners::owners;
#[cfg(unix)]
pub(crate) use state::collect;

#[cfg(not(unix))]
pub(super) fn apply(_: &Path, _: &Path, _: &str, _: &Value) -> Result<Value, String> {
    Err("Review journals are not available on this platform.".into())
}

#[cfg(not(unix))]
pub(crate) fn owners(
    _: &Path,
    _: &Path,
    _: &[(String, String)],
    _: Option<&[String]>,
    _: Option<&str>,
) -> Result<Value, String> {
    Err("Review journals are not available on this platform.".into())
}

#[cfg(unix)]
use {
    serde::{Deserialize, Serialize},
    serde_json::json,
    state::Store,
    std::{
        collections::{BTreeMap, BTreeSet},
        path::PathBuf,
        sync::{
            Arc, Mutex, Weak,
            atomic::{AtomicBool, Ordering},
        },
    },
    vis_codec::etag::sha256_hex,
};

#[cfg(unix)]
pub(super) fn file_stamps(
    root: &Path,
) -> std::io::Result<impl FnMut(&str) -> std::io::Result<String> + use<>> {
    // Git lists siblings together. Pin the root once per scan and reuse the
    // last parent, but open and verify every file even on a directory hit.
    let root = fs::root(root)?;
    let mut last = fs::LastDir::default();
    Ok(move |path: &str| {
        let (parent, name) = last.parent(&root, path)?;
        Ok(format!(
            "{:?}",
            fs::stamp(&fs::input(parent, &name)?.metadata()?)
        ))
    })
}

#[cfg(unix)]
pub(super) fn fingerprint(
    root: &Path,
    path: &str,
    deadline: std::time::Instant,
) -> std::io::Result<String> {
    let (parent, name) = fs::parent(&fs::root(root)?, path, false)?;
    let (blob, _) = fs::read(&parent, &name, None, Some(deadline))?;
    Ok(format!("{}:{}", blob.mode, blob.digest))
}

#[cfg(unix)]
const MAX_BLOB: usize = 8 * 1024 * 1024;
#[cfg(unix)]
type Stamp = (u64, u64, u64, i64, i64, i64, i64);
#[cfg(unix)]
type Snapshot = BTreeMap<String, Blob>;
#[cfg(unix)]
type Changes = BTreeMap<String, Change>;

#[cfg(unix)]
#[derive(Clone, Debug, Deserialize, Serialize)]
struct Blob {
    mode: u32,
    digest: String,
    kept: bool,
    stamp: Stamp,
}

#[cfg(unix)]
impl PartialEq for Blob {
    fn eq(&self, other: &Self) -> bool {
        self.mode == other.mode && self.digest == other.digest
    }
}

#[cfg(unix)]
#[derive(Clone, Debug, Deserialize, Serialize)]
struct Change {
    before: Option<Blob>,
    after: Option<Blob>,
}

#[cfg(unix)]
#[derive(Debug, Deserialize, Serialize)]
struct Checkpoint {
    label: String,
    owned: bool,
    changes: Changes,
    /// Epoch milliseconds when the step was recorded. Journals saved before it have none.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    at: Option<i64>,
}

/// The label of the copy of a subagent's step in its leader's journal.
#[cfg(unix)]
const RELAYED: &str = "Changes of subagents";

#[cfg(unix)]
fn now_ms() -> Option<i64> {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .ok()
        .and_then(|elapsed| i64::try_from(elapsed.as_millis()).ok())
}

#[cfg(unix)]
#[derive(Debug, Deserialize, Serialize)]
struct Journal {
    baseline: Snapshot,
    steps: Vec<Checkpoint>,
}

#[cfg(unix)]
impl Journal {
    fn new(baseline: Snapshot) -> Self {
        Self {
            baseline,
            steps: Vec::new(),
        }
    }

    fn at(&self, index: usize) -> Snapshot {
        let mut snapshot = self.baseline.clone();
        for (path, change) in self.steps.iter().take(index).flat_map(|step| &step.changes) {
            if let Some(after) = &change.after {
                snapshot.insert(path.clone(), after.clone());
            } else {
                snapshot.remove(path);
            }
        }
        snapshot
    }

    fn latest(&self) -> Snapshot {
        self.at(self.steps.len())
    }

    fn append(&mut self, label: &str, owned: bool, changes: Changes) -> bool {
        if changes.is_empty() {
            return false;
        }
        self.steps.push(Checkpoint {
            label: label.into(),
            owned,
            changes,
            at: now_ms(),
        });
        true
    }

    fn scoped(&self, scope: &str, index: Option<usize>) -> Result<Changes, String> {
        match scope {
            "all" => Ok(changes(&self.baseline, &self.latest())),
            "latest" => Ok(self
                .steps
                .last()
                .map_or_else(Changes::new, |s| s.changes.clone())),
            "checkpoint" => Ok(index
                .and_then(|i| i.checked_sub(1))
                .and_then(|i| self.steps.get(i))
                .map_or_else(Changes::new, |s| s.changes.clone())),
            "session" => Ok(self.owned_changes()),
            _ => Err("Unsupported journal scope.".into()),
        }
    }

    fn owned_changes(&self) -> Changes {
        let mut out = Changes::new();
        for (path, change) in self
            .steps
            .iter()
            .filter(|step| step.owned)
            .flat_map(|step| &step.changes)
        {
            out.entry(path.clone())
                .and_modify(|previous| previous.after.clone_from(&change.after))
                .or_insert_with(|| change.clone());
        }
        out.retain(|_, change| change.before != change.after);
        out
    }
}

#[cfg(unix)]
fn changes(before: &Snapshot, after: &Snapshot) -> Changes {
    before
        .iter()
        .filter_map(|(path, old)| {
            let new = after.get(path);
            (Some(old) != new).then(|| {
                (
                    path.clone(),
                    Change {
                        before: Some(old.clone()),
                        after: new.cloned(),
                    },
                )
            })
        })
        .chain(
            after
                .iter()
                .filter(|(path, _)| !before.contains_key(*path))
                .map(|(path, blob)| {
                    (
                        path.clone(),
                        Change {
                            before: None,
                            after: Some(blob.clone()),
                        },
                    )
                }),
        )
        .collect()
}

#[cfg(unix)]
#[derive(Debug)]
struct Active {
    live: Arc<AtomicBool>,
    root: PathBuf,
    claimed: BTreeMap<String, Claim>,
    block: Option<Block>,
    only: Option<String>,
}

#[cfg(unix)]
#[derive(Clone, Debug)]
struct Claim {
    sid: String,
    after: Option<Blob>,
}

#[cfg(unix)]
#[derive(Debug, Default)]
struct Activity {
    next: u64,
    steps: BTreeMap<u64, Active>,
}

#[cfg(unix)]
static ACTIVITY: Mutex<Activity> = Mutex::new(Activity {
    next: 0,
    steps: BTreeMap::new(),
});

#[cfg(unix)]
fn workspace_lock(root: &Path) -> Result<Arc<Mutex<()>>, String> {
    static WORKSPACES: Mutex<BTreeMap<PathBuf, Weak<Mutex<()>>>> = Mutex::new(BTreeMap::new());
    let mut locks = WORKSPACES.lock().map_err(|error| error.to_string())?;
    if let Some(lock) = locks.get(root).and_then(Weak::upgrade) {
        return Ok(lock);
    }
    locks.retain(|_, lock| lock.strong_count() > 0);
    let lock = Arc::new(Mutex::new(()));
    locks.insert(root.into(), Arc::downgrade(&lock));
    Ok(lock)
}

#[cfg(unix)]
#[derive(Clone, Debug)]
struct Block {
    home: PathBuf,
    sid: String,
    leader: Option<String>,
}

#[cfg(unix)]
#[derive(Debug)]
pub(crate) struct Step {
    id: u64,
    live: Arc<AtomicBool>,
    store: Store,
    sid: String,
    leader: Option<String>,
    label: String,
    before: Snapshot,
    named: BTreeSet<String>,
    only: Option<String>,
}

#[cfg(unix)]
impl Drop for Step {
    fn drop(&mut self) {
        self.live.store(false, Ordering::Relaxed);
    }
}

#[cfg(unix)]
pub(crate) fn named_paths(source: &str) -> BTreeSet<String> {
    source
        .split(|ch: char| !ch.is_alphanumeric() && !matches!(ch, '/' | '.' | '_' | '-'))
        .chain(
            source
                .split(['"', '\''])
                .filter(|part| part.contains(' ') && !part.contains(['\n', '\r'])),
        )
        .filter(|part| !part.is_empty())
        .map(str::to_owned)
        .collect()
}

#[cfg(unix)]
fn overlap(activity: &Activity, root: &Path) -> bool {
    activity.steps.values().any(|step| {
        step.live.load(Ordering::Relaxed)
            && (step.root.starts_with(root) || root.starts_with(&step.root))
    })
}

#[cfg(unix)]
fn busy(root: &Path) -> Result<bool, String> {
    let activity = ACTIVITY.lock().map_err(|error| error.to_string())?;
    Ok(overlap(&activity, root))
}

#[cfg(unix)]
impl Step {
    pub(crate) fn begin(
        home: &Path,
        root: &Path,
        sid: String,
        leader: Option<String>,
        label: String,
        named: BTreeSet<String>,
    ) -> Result<Self, String> {
        let store = Store::open(home, root)?;
        let lock = workspace_lock(&store.root)?;
        let _workspace = lock.lock().map_err(|error| error.to_string())?;
        let named = named
            .into_iter()
            .filter_map(|path| {
                let path = Path::new(&path);
                let path = if path.is_absolute() {
                    path.strip_prefix(&store.root).ok()?
                } else {
                    path.strip_prefix(".").unwrap_or(path)
                };
                path.to_str()
                    .filter(|path| store.allowed(path))
                    .map(str::to_owned)
            })
            .collect();
        let saved = store.load(&sid)?;
        let before = store.snapshot(saved.as_ref().map(Journal::latest).as_ref())?;
        let overlapping = busy(&store.root)?;
        sync_before(&store, &sid, saved, &before, overlapping)?;
        if let Some(leader) = &leader {
            sync_before(&store, leader, store.load(leader)?, &before, overlapping)?;
        }
        let block = Some(Block {
            home: home.into(),
            sid: sid.clone(),
            leader: leader.clone(),
        });
        let (id, live) = register(&store.root, block, None)?;
        Ok(Self {
            id,
            live,
            store,
            sid,
            leader,
            label,
            before,
            named,
            only: None,
        })
    }

    pub(crate) fn patch(sid: &str, path: &str) -> Result<Option<Self>, String> {
        let activity = ACTIVITY.lock().map_err(|error| error.to_string())?;
        let mut blocks = activity
            .steps
            .iter()
            .filter(|(_, step)| step.live.load(Ordering::Relaxed))
            .filter_map(|(id, step)| {
                step.block
                    .as_ref()
                    .filter(|block| block.sid == sid)
                    .map(|block| (*id, &step.root, block))
            });
        let Some((parent, root, block)) = blocks.next() else {
            return Ok(None);
        };
        if blocks.next().is_some() {
            return Ok(None);
        }
        let raw = Path::new(path);
        let relative = if raw.is_absolute() {
            let Ok(path) = raw.strip_prefix(root) else {
                return Ok(None);
            };
            path
        } else {
            raw.strip_prefix(".").unwrap_or(raw)
        };
        let Some(path) = relative.to_str() else {
            return Ok(None);
        };
        let block = block.clone();
        let root = root.clone();
        drop(activity);
        let lock = workspace_lock(&root)?;
        let _workspace = lock.lock().map_err(|error| error.to_string())?;
        let active = ACTIVITY
            .lock()
            .map_err(|error| error.to_string())?
            .steps
            .get(&parent)
            .is_some_and(|step| step.live.load(Ordering::Relaxed));
        if !active {
            return Ok(None);
        }
        let store = Store::open(&block.home, &root)?;
        if !store.allowed(path) {
            return Ok(None);
        }
        let before = store.snapshot_path(path, None)?;
        // If a file is already absent, the post-patch snapshot still checks Git ignore rules.
        let (id, live) = register(&store.root, None, Some(path.into()))?;
        Ok(Some(Self {
            id,
            live,
            store,
            sid: block.sid,
            leader: block.leader,
            label: "Patch".into(),
            before,
            named: BTreeSet::from([path.into()]),
            only: Some(path.into()),
        }))
    }

    pub(crate) fn finish(self) -> Result<(), String> {
        let lock = workspace_lock(&self.store.root)?;
        let _workspace = lock.lock().map_err(|error| error.to_string())?;
        let after = match &self.only {
            Some(path) => self.store.snapshot_path(path, Some(&self.before))?,
            None => self.store.snapshot(Some(&self.before))?,
        };
        let mut activity = ACTIVITY.lock().map_err(|error| error.to_string())?;
        let Some(active) = activity.steps.remove(&self.id) else {
            return Err("The Review step did not start.".into());
        };
        let (owned, external) = self.classify(&active, &after);
        for step in activity
            .steps
            .values_mut()
            .filter(|step| step.root == self.store.root)
        {
            let relevant = |path: &str| step.only.as_deref().is_none_or(|only| only == path);
            step.claimed
                .extend(
                    owned
                        .iter()
                        .filter(|(path, _)| relevant(path))
                        .map(|(path, change)| {
                            (
                                path.clone(),
                                Claim {
                                    sid: self.sid.clone(),
                                    after: change.after.clone(),
                                },
                            )
                        }),
                );
        }
        drop(activity);
        record_step(&self.store, &self.sid, &self.label, &owned, &external)?;
        if let Some(leader) = &self.leader {
            record_step(&self.store, leader, RELAYED, &owned, &Changes::new())?;
        }
        Ok(())
    }

    fn classify(&self, active: &Active, after: &Snapshot) -> (Changes, Changes) {
        let mut owned = Changes::new();
        let mut external = Changes::new();
        let mut observed = changes(&self.before, after);
        for (path, claimed) in &active.claimed {
            if claimed.sid == self.sid && claimed.after.as_ref() != after.get(path) {
                observed.entry(path.clone()).or_insert_with(|| Change {
                    before: claimed.after.clone(),
                    after: after.get(path).cloned(),
                });
            }
        }
        for (path, mut change) in observed {
            let Some(claimed) = active.claimed.get(&path) else {
                owned.insert(path, change);
                continue;
            };
            if claimed.after == change.after
                && (claimed.sid == self.sid || !self.named.contains(&path))
            {
                external.insert(path, change);
                continue;
            }
            if claimed.after != change.after {
                change.before.clone_from(&claimed.after);
            }
            owned.insert(path, change);
        }
        (owned, external)
    }
}

#[cfg(unix)]
fn register(
    root: &Path,
    block: Option<Block>,
    only: Option<String>,
) -> Result<(u64, Arc<AtomicBool>), String> {
    let mut activity = ACTIVITY.lock().map_err(|error| error.to_string())?;
    activity
        .steps
        .retain(|_, step| step.live.load(Ordering::Relaxed));
    let live = Arc::new(AtomicBool::new(true));
    let id = activity.next;
    activity.next = id.checked_add(1).ok_or("Too many Review checkpoints.")?;
    activity.steps.insert(
        id,
        Active {
            live: live.clone(),
            root: root.into(),
            claimed: BTreeMap::new(),
            block,
            only,
        },
    );
    Ok((id, live))
}

#[cfg(unix)]
fn sync_before(
    store: &Store,
    sid: &str,
    saved: Option<Journal>,
    before: &Snapshot,
    overlapping: bool,
) -> Result<(), String> {
    let Some(mut journal) = saved else {
        return store.save(sid, &Journal::new(before.clone()));
    };
    if !overlapping
        && journal.append(
            "Changes before step",
            false,
            changes(&journal.latest(), before),
        )
    {
        store.save(sid, &journal)?;
    }
    Ok(())
}

#[cfg(unix)]
fn record_step(
    store: &Store,
    sid: &str,
    label: &str,
    owned: &Changes,
    external: &Changes,
) -> Result<(), String> {
    let Some(mut journal) = store.load(sid)? else {
        return Err("Missing Review baseline.".into());
    };
    let latest = journal.latest();
    let align = owned
        .iter()
        .filter(|(path, change)| {
            let current = latest.get(*path);
            current != change.before.as_ref() && current != change.after.as_ref()
        })
        .map(|(path, change)| {
            (
                path.clone(),
                Change {
                    before: latest.get(path).cloned(),
                    after: change.before.clone(),
                },
            )
        })
        .collect();
    let external = external
        .iter()
        .filter(|(path, change)| latest.get(*path) != change.after.as_ref())
        .map(|(path, change)| {
            (
                path.clone(),
                Change {
                    before: latest.get(path).cloned(),
                    after: change.after.clone(),
                },
            )
        })
        .collect();
    let mut dirty = journal.append("Changes before step", false, align);
    dirty |= journal.append("Changes of others during a step", false, external);
    dirty |= journal.append(label, true, owned.clone());
    if dirty {
        store.save(sid, &journal)?;
    }
    Ok(())
}

#[cfg(unix)]
pub(super) fn apply(home: &Path, root: &Path, sid: &str, request: &Value) -> Result<Value, String> {
    let store = Store::open(home, root)?;
    let lock = workspace_lock(&store.root)?;
    let _workspace = lock.lock().map_err(|error| error.to_string())?;
    let busy = busy(&store.root)?;
    let action = request["action"].as_str().ok_or("Missing Review action.")?;
    let scope = request["scope"].as_str().unwrap_or("session");
    let mutation = matches!(action, "undo_file" | "undo_checkpoint" | "restore");
    if busy && (mutation || action == "refresh") {
        return Err("Wait for the current workspace step to finish.".into());
    }
    let mut journal = match store.load(sid)? {
        Some(journal) => journal,
        None if mutation => return Err("Open Review before restoring files.".into()),
        None => {
            let journal = Journal::new(store.snapshot(None)?);
            store.save(sid, &journal)?;
            journal
        }
    };
    let index = checkpoint(request, &journal)?;
    let selected = request["path"].as_str();
    if selected.is_some_and(|path| !store.allowed(path)) {
        return Err("Invalid Review path.".into());
    }
    if !busy {
        observe(&store, sid, &mut journal, action)?;
    }
    let message = if mutation {
        if request["revision"].as_str() != Some(&revision(&store, sid, &journal)?) {
            return Err("Review changed. Refresh before restoring files.".into());
        }
        // Keep overlapping roots from registering a step during the actual restore.
        let activity = ACTIVITY.lock().map_err(|error| error.to_string())?;
        if overlap(&activity, &store.root) {
            return Err("Wait for the current workspace step to finish.".into());
        }
        restore(&store, sid, &mut journal, action, scope, index, selected)?
    } else if matches!(action, "read" | "refresh") {
        None
    } else {
        return Err("Unsupported journal action.".into());
    };
    let revision = revision(&store, sid, &journal)?;
    let scoped = journal.scoped(scope, index)?;
    let full = request["full"].as_bool().unwrap_or(false);
    let files = diff::files(
        &store,
        scoped,
        full,
        (!mutation).then_some(selected).flatten(),
    )?;
    Ok(view(&journal, revision, files, message))
}

#[cfg(unix)]
fn observe(store: &Store, sid: &str, journal: &mut Journal, action: &str) -> Result<(), String> {
    let latest = journal.latest();
    let observed = store.snapshot(Some(&latest))?;
    let label = if action == "refresh" {
        "Manual refresh"
    } else {
        "External changes"
    };
    if journal.append(label, false, changes(&latest, &observed)) {
        store.save(sid, journal)?;
    }
    Ok(())
}

#[cfg(unix)]
fn restore(
    store: &Store,
    sid: &str,
    journal: &mut Journal,
    action: &str,
    scope: &str,
    index: Option<usize>,
    selected: Option<&str>,
) -> Result<Option<String>, String> {
    let (plan, label) = match action {
        "undo_file" => {
            let path = selected.ok_or("Select a file to undo.")?;
            let mut plan = journal.scoped(scope, index)?;
            plan.retain(|key, _| key == path);
            (plan, "Undo file")
        }
        "undo_checkpoint" => (
            journal.scoped("checkpoint", Some(index.ok_or("Select a checkpoint.")?))?,
            "Undo checkpoint",
        ),
        _ => (
            changes(
                &journal.at(index.ok_or("Select a checkpoint.")?),
                &journal.latest(),
            ),
            "Restore checkpoint",
        ),
    };
    let (applied, refused) = state::undo(store, &plan);
    if journal.append(label, true, applied) {
        store.save(sid, journal)?;
    }
    Ok((!refused.is_empty()).then(|| refused.join("\n")))
}

#[cfg(unix)]
fn view(journal: &Journal, revision: String, files: Value, message: Option<String>) -> Value {
    let checkpoints: Vec<Value> = std::iter::once(json!({"id":"0", "label":"Baseline"}))
        .chain(
            (1_usize..)
                .zip(&journal.steps)
                .map(|(i, step)| json!({"id":i.to_string(), "label":step.label})),
        )
        .collect();
    let mut response = serde_json::Map::from_iter([
        ("revision".into(), revision.into()),
        ("files".into(), files),
        ("checkpoints".into(), checkpoints.into()),
    ]);
    if let Some(message) = message {
        response.insert("message".into(), message.into());
    }
    Value::Object(response)
}

#[cfg(unix)]
fn checkpoint(request: &Value, journal: &Journal) -> Result<Option<usize>, String> {
    request["checkpoint"]
        .as_str()
        .map(|id| {
            id.parse::<usize>()
                .ok()
                .filter(|&i| i <= journal.steps.len())
                .ok_or_else(|| "Unknown Review checkpoint.".into())
        })
        .transpose()
}

#[cfg(unix)]
fn revision(store: &Store, sid: &str, journal: &Journal) -> Result<String, String> {
    serde_json::to_vec(&(store.key(sid), journal))
        .map(|bytes| sha256_hex(&bytes))
        .map_err(|error| error.to_string())
}
