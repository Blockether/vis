//! Tell the prompt cache when an input of a session prompt changes.
//!
//! A change of a skill, a guidance file, a configuration file, an extension or
//! a setting increments one generation. The cache builds a kept prompt part of
//! an older generation again.

use std::{
    collections::{BTreeMap, BTreeSet},
    io::ErrorKind,
    path::{Component, Path, PathBuf},
    sync::{
        Arc, Mutex, MutexGuard, PoisonError, Weak,
        atomic::{AtomicU64, Ordering},
        mpsc,
    },
    time::Duration,
};
use tokio::sync::mpsc::UnboundedSender;
use vis_tools::native::index;

static GENERATION: AtomicU64 = AtomicU64::new(1);
// Finishing a nested project scan changes only the skill list. The runtime
// and its reviewed extension packages still belong to the same revision.
static PACKAGE_GENERATION: AtomicU64 = AtomicU64::new(1);
/// The background task of the prompt cache that builds the recent parts again.
static LISTENERS: Mutex<Vec<UnboundedSender<()>>> = Mutex::new(Vec::new());

/// The most paths that one gateway watches for the prompt cache.
const WATCH_LIMIT: usize = 512;

/// File names whose change can change a prompt.
const NAMES: &[&str] = &[
    "AGENTS.md",
    "CLAUDE.md",
    "AGENTS.local.md",
    "CLAUDE.local.md",
    "SYSTEM.md",
    "APPEND_SYSTEM.md",
    "SKILL.md",
    "config.yml",
    "config.yaml",
    "vis.yml",
    "vis.yaml",
    "state.yml",
    ".mcp.json",
    ".gitignore",
    ".vis",
    ".claude",
    ".agents",
    ".pi",
    ".opencode",
    // A new user skill folder: `~/.pi/agent/skills`, `~/.config/opencode/skills`.
    "agent",
    "opencode",
];

/// Folders whose contents can change a prompt.
const FOLDERS: &[&str] = &["skills", "skill", "plugins"];

/// Folders of a project that can hold inputs also when Git ignores them.
const OWNERS: &[&str] = &[".vis", ".claude", ".agents", ".pi", ".opencode"];

/// Files that decide which folders of a project are watched.
const RULES: &[&str] = &[".gitignore", ".ignore", ".rgignore"];

/// Linux needs one watch for each folder, and all programs of a user share one limit.
/// The other systems have one watch for a whole tree and report also what Git ignores.
const EACH_FOLDER: bool = cfg!(target_os = "linux");

/// How much of a path is watched.
#[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd)]
pub(crate) enum Reach {
    /// The folder alone.
    Folder,
    /// The folder with its subfolders.
    Tree,
    /// A project with the subfolders that can hold an input.
    Project,
}

/// Make each kept prompt part old.
pub(crate) fn bump() {
    PACKAGE_GENERATION.fetch_add(1, Ordering::AcqRel);
    GENERATION.fetch_add(1, Ordering::AcqRel);
    wake();
}

/// An input changed: make the kept parts old and build them again in the
/// background.
pub(crate) fn nested_ready() {
    GENERATION.fetch_add(1, Ordering::AcqRel);
    wake();
}

pub(crate) fn package_generation() -> u64 {
    PACKAGE_GENERATION.load(Ordering::Acquire)
}

fn wake() {
    LISTENERS
        .lock()
        .unwrap_or_else(PoisonError::into_inner)
        .retain(|sender| sender.send(()).is_ok());
}

/// The current generation of the prompt inputs.
pub(crate) fn generation() -> u64 {
    GENERATION.load(Ordering::Acquire)
}

/// Whether a change of this path can change a prompt. Nothing in a `.git` folder can.
fn counts(path: &Path, global_extensions: &Path) -> bool {
    let mut parts = path.components().rev().filter_map(|part| match part {
        Component::Normal(name) => Some(name),
        _ => None,
    });
    let Some(mut child) = parts.next() else {
        return false;
    };
    let folder = |part: &std::ffi::OsStr| part.to_str().is_some_and(|s| FOLDERS.contains(&s));
    let mut relevant = path.starts_with(global_extensions)
        || child.to_str().is_some_and(|s| NAMES.contains(&s))
        || folder(child);
    // Inspect adjacent components without allocating a list on every file event.
    // A project extension lives under .vis/extensions, never src/extensions.
    for parent in parts {
        if parent == ".git" {
            return false;
        }
        relevant |= folder(parent) || (parent == ".vis" && child == "extensions");
        child = parent;
    }
    relevant
}

type Folders = BTreeMap<PathBuf, Reach>;

/// What the gateway watches for the prompt cache.
struct Scope {
    paths: Mutex<Paths>,
    /// Wakes the thread that lists the folders of the stale projects again.
    refresh: mpsc::Sender<()>,
}

impl Scope {
    fn lock(&self) -> MutexGuard<'_, Paths> {
        self.paths.lock().unwrap_or_else(PoisonError::into_inner)
    }
}

#[derive(Default)]
struct Paths {
    projects: BTreeMap<PathBuf, Project>,
    /// The watched paths that are not projects.
    others: Folders,
}

/// A project and its folders with inputs. What Git ignores is not among them, so a build or
/// an install changes no prompt.
#[derive(Default)]
struct Project {
    folders: Folders,
    settings: index::Settings,
    /// Each folder has a watch.
    is_complete: bool,
    /// The project can have a folder that `folders` does not have.
    is_stale: bool,
}

/// What an event can change.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
struct Change {
    is_input: bool,
    is_folder: bool,
}

/// Whether `path` is one of the folders or an entry of one.
fn holds(folders: &Folders, path: &Path) -> bool {
    folders.contains_key(path)
        || path.parent().is_some_and(|dir| folders.contains_key(dir))
        || path
            .ancestors()
            .any(|dir| folders.get(dir) == Some(&Reach::Tree))
}

fn is_owner(path: &Path) -> bool {
    let name = path.file_name().and_then(|name| name.to_str());
    name.is_some_and(|name| OWNERS.contains(&name))
}

impl Paths {
    /// Whether an input can be at `path`. Outside the projects each watched path counts.
    fn holds(&self, path: &Path) -> bool {
        let mut is_outside = true;
        for (root, project) in &self.projects {
            if path.starts_with(root) {
                if holds(&project.folders, path) {
                    return true;
                }
                is_outside = false;
            }
        }
        is_outside || holds(&self.others, path)
    }

    fn notice(
        &mut self,
        event: &notify::Result<notify::Event>,
        global_extensions: &Path,
    ) -> Change {
        use notify::event::{EventKind, ModifyKind};
        let mut change = Change::default();
        let Ok(event) = event else {
            // The system lost a change.
            change.is_input = true;
            return change;
        };
        if event.need_rescan() {
            let is_above = |path: &Path| self.projects.keys().any(|root| root.starts_with(path));
            if event.paths.is_empty() || event.paths.iter().any(|p| self.holds(p) || is_above(p)) {
                self.projects.values_mut().for_each(|p| p.is_stale = true);
                change.is_input = true;
                change.is_folder = true;
            }
            return change;
        }
        let is_name = matches!(event.kind, EventKind::Modify(ModifyKind::Name(_)));
        for path in &event.paths {
            let is_held = self.holds(path);
            change.is_input |= is_held && counts(path, global_extensions);
            if is_name || event.kind.is_remove() {
                change.is_input |= self.forget(path);
            }
            let name = path.file_name().and_then(|name| name.to_str());
            let is_rule = name.is_some_and(|name| RULES.contains(&name));
            // Windows does not say what it made, and a link to a folder is not a folder.
            if is_held && (is_rule || ((is_name || event.kind.is_create()) && path.is_dir())) {
                for (root, project) in &mut self.projects {
                    if path.starts_with(root) {
                        project.is_stale = true;
                        change.is_folder = true;
                    }
                }
            }
        }
        change
    }

    /// Forget a path that went away and all below it. Its watches went with it. True when
    /// an input was there.
    fn forget(&mut self, path: &Path) -> bool {
        let mut projects = self.projects.values();
        if !self.others.contains_key(path) && !projects.any(|p| p.folders.contains_key(path)) {
            return false;
        }
        let count = |paths: &Self| paths.projects.len().saturating_add(paths.others.len());
        let before = count(self);
        self.projects.retain(|root, _| !root.starts_with(path));
        self.others.retain(|dir, _| !dir.starts_with(path));
        let mut had_input = count(self) < before;
        for project in self.projects.values_mut() {
            project.folders.retain(|dir, reach| {
                let is_gone = dir.starts_with(path);
                had_input |= is_gone && (*reach == Reach::Tree || is_owner(dir));
                !is_gone
            });
        }
        had_input
    }

    /// The paths that have no complete watch yet.
    fn pending(&self, paths: &[(PathBuf, Reach)]) -> Vec<(PathBuf, Reach)> {
        let is_ready = |(path, reach): &(PathBuf, Reach)| match reach {
            Reach::Project => self
                .projects
                .get(path)
                .is_some_and(|p| p.is_complete && p.settings == index::settings(path)),
            Reach::Folder | Reach::Tree => self.others.get(path).is_some_and(|has| has >= reach),
        };
        paths.iter().filter(|e| !is_ready(e)).cloned().collect()
    }

    /// A watch that works.
    #[cfg(target_os = "macos")]
    fn any(&self) -> Option<(PathBuf, Reach)> {
        let project = self.projects.keys().next();
        let project = project.map(|root| (root.clone(), Reach::Project));
        project.or_else(|| self.others.iter().next().map(|(p, r)| (p.clone(), *r)))
    }

    /// Whether the system reports the subfolders of `path` too.
    fn is_tree(&self, path: &Path, each_folder: bool) -> bool {
        let is_tree = |folders: &Folders| folders.get(path) == Some(&Reach::Tree);
        is_tree(&self.others)
            || if each_folder {
                self.projects.values().any(|p| is_tree(&p.folders))
            } else {
                self.projects.contains_key(path)
            }
    }
}

/// Invalidate prompt inputs and wake their background builder after a change.
fn watcher(global_extensions: PathBuf, scope: Arc<Scope>) -> Option<notify::RecommendedWatcher> {
    use notify::Watcher;
    let changed = move |event: notify::Result<notify::Event>| {
        let change = scope.lock().notice(&event, &global_extensions);
        if change.is_folder {
            let _ = scope.refresh.send(());
        }
        if change.is_input {
            if let Ok(event) = &event {
                // A new skill parent folder can add a nested project.
                event
                    .paths
                    .iter()
                    .for_each(|path| vis_tools::native::nested_changed(path));
            }
            bump();
        }
    };
    // A read of a file is no change, but can fill the event queue of the system.
    let kinds = notify::Config::default().with_event_kinds(notify::EventKindMask::CORE);
    notify::RecommendedWatcher::new(changed, kinds).ok()
}

/// The file system watcher of the prompt cache. It is made at the first watch.
pub(crate) struct Watch {
    state: Arc<tokio::sync::Mutex<Registration>>,
    scope: Arc<Scope>,
}

struct Registration {
    watcher: Option<notify::RecommendedWatcher>,
    global_extensions: PathBuf,
    each_folder: bool,
}

/// One command can make many folders, and a test run makes them all the time. So the folders
/// of a project are listed at most once in this time.
const SETTLE: Duration = Duration::from_secs(1);

/// List the folders of the stale projects again, until the watch is gone.
fn refresh(
    wake: &mpsc::Receiver<()>,
    state: &Weak<tokio::sync::Mutex<Registration>>,
    scope: &Weak<Scope>,
) {
    while wake.recv().is_ok() {
        std::thread::sleep(SETTLE);
        while wake.try_recv().is_ok() {}
        let (Some(state), Some(scope)) = (state.upgrade(), scope.upgrade()) else {
            return;
        };
        state.blocking_lock().refresh(&scope);
    }
}

impl Watch {
    /// A changed input increments the generation and sends to `kick`.
    pub(crate) fn new(kick: UnboundedSender<()>) -> Self {
        let mut listeners = LISTENERS.lock().unwrap_or_else(PoisonError::into_inner);
        listeners.retain(|sender| !sender.is_closed());
        listeners.push(kick);
        let (send, wake) = mpsc::channel();
        let state = Arc::new(tokio::sync::Mutex::new(Registration {
            watcher: None,
            global_extensions: PathBuf::new(),
            each_folder: EACH_FOLDER,
        }));
        let scope = Arc::new(Scope {
            paths: Mutex::default(),
            refresh: send,
        });
        let (weak_state, weak_scope) = (Arc::downgrade(&state), Arc::downgrade(&scope));
        // Without this thread a new folder counts after the next start.
        let _ = std::thread::Builder::new()
            .name("vis-prompt-folders".into())
            .spawn(move || refresh(&wake, &weak_state, &weak_scope));
        Self { state, scope }
    }

    /// Watch each path as far as it says. False when a folder cannot be
    /// watched: then the cache must not keep its parts long.
    pub(crate) fn ensure(&self, paths: &[(PathBuf, Reach)], global_extensions: &Path) -> bool {
        let (pending, count) = {
            let scope = self.scope.lock();
            let count = scope.projects.len().saturating_add(scope.others.len());
            (scope.pending(paths), count)
        };
        if pending.is_empty() {
            return true;
        }
        // A registration already in progress must not stall a session route.
        let Ok(mut state) = self.state.clone().try_lock_owned() else {
            return false;
        };
        if pending.len() <= WATCH_LIMIT.saturating_sub(count) {
            // Until commit succeeds the caller uses the short, unwatched lifetime.
            let global_extensions = global_extensions.to_owned();
            let scope = Arc::clone(&self.scope);
            drop(super::spawn_blocking(move || {
                state.register(pending, global_extensions, &scope)
            }));
        }
        false
    }
}

fn watch_path(path: PathBuf, reach: Reach) -> notify::PathOp {
    match reach {
        Reach::Folder => notify::PathOp::watch_non_recursive(path),
        Reach::Tree | Reach::Project => notify::PathOp::watch_recursive(path),
    }
}

/// The folders of a project that can hold an input. The folders that Git ignores, such as
/// `target` and `node_modules`, are most of a tree and hold none.
fn project_folders(root: &Path, settings: &index::Settings) -> Folders {
    let Some(mut folders) = index::folders(root, settings) else {
        return Folders::from([(root.to_owned(), Reach::Tree)]);
    };
    folders.push(root.to_owned());
    let mut trees = BTreeSet::new();
    let mut owners = Vec::new();
    for owner in folders
        .iter()
        .flat_map(|folder| OWNERS.iter().map(|name| folder.join(name)))
        .filter(|owner| owner.is_dir())
    {
        let inputs = FOLDERS.iter().chain(&["extensions"]);
        let inputs = inputs.map(|name| owner.join(name));
        trees.extend(inputs.filter(|path| path.is_dir()));
        owners.push(owner);
    }
    // The system reports the real path of a linked skill.
    let entries = trees.iter().filter_map(|tree| std::fs::read_dir(tree).ok());
    let entries = entries.flatten().flatten().map(|entry| entry.path());
    let links: Vec<_> = trees
        .iter()
        .cloned()
        .chain(entries)
        .filter(|path| path.is_symlink() && path.is_dir())
        .filter_map(|path| path.canonicalize().ok())
        .filter(|path| path.starts_with(root))
        .collect();
    trees.extend(links);
    folders.extend(owners);
    folders
        .into_iter()
        .filter(|path| !path.ancestors().any(|dir| trees.contains(dir)))
        .map(|path| (path, Reach::Folder))
        .chain(trees.iter().map(|path| (path.clone(), Reach::Tree)))
        .collect()
}

impl Registration {
    fn register(
        &mut self,
        pending: Vec<(PathBuf, Reach)>,
        global_extensions: PathBuf,
        scope: &Arc<Scope>,
    ) {
        if self.watcher.is_none() {
            self.watcher = watcher(global_extensions.clone(), Arc::clone(scope));
            self.global_extensions = global_extensions;
        }
        let is_project = |entry: &(PathBuf, Reach)| entry.1 == Reach::Project;
        let (projects, others): (Vec<_>, Vec<_>) = pending.into_iter().partition(is_project);
        let mut whole: Folders = others.iter().cloned().collect();
        if !self.each_folder {
            whole.extend(projects.iter().cloned());
        }
        let Some(done) = self.add(whole, scope) else {
            return self.reset(scope);
        };
        let mut is_new = false;
        for (path, reach) in others.into_iter().filter(|(path, _)| done.contains(path)) {
            is_new = true;
            let mut paths = scope.lock();
            let has = paths.others.entry(path).or_insert(reach);
            *has = reach.max(*has);
        }
        for (root, _) in projects {
            if self.each_folder || done.contains(&root) {
                let Some(is_first) = self.find_folders(&root, scope) else {
                    return self.reset(scope);
                };
                is_new |= is_first;
            }
        }
        if is_new {
            // An input can be newer than its reading and older than its watch.
            bump();
        }
    }

    fn refresh(&mut self, scope: &Scope) {
        let projects: Vec<_> = {
            let paths = scope.lock();
            let stale = paths.projects.iter().filter(|(_, p)| p.is_stale);
            stale.map(|(root, _)| root.clone()).collect()
        };
        for root in projects {
            if self.find_folders(&root, scope).is_none() {
                return self.reset(scope);
            }
        }
    }

    /// List the folders of a project and watch the new ones. True for a new project, `None`
    /// when the watcher is broken.
    fn find_folders(&mut self, root: &Path, scope: &Scope) -> Option<bool> {
        let settings = index::settings(root);
        if let Some(project) = scope.lock().projects.get_mut(root) {
            project.is_stale = false;
        }
        let listed = project_folders(root, &settings);
        // The list has a folder before its watch, so an event can take it out again.
        let (is_first, fresh) = {
            let mut paths = scope.lock();
            let is_first = !paths.projects.contains_key(root);
            let project = paths.projects.entry(root.to_owned()).or_default();
            project.folders.retain(|path, _| listed.contains_key(path));
            let mut fresh = listed;
            fresh.retain(|path, reach| project.folders.get(path) < Some(reach));
            project.folders.extend(fresh.clone());
            (is_first, fresh)
        };
        let mut failed = Vec::new();
        if self.each_folder {
            let done = self.add(fresh.clone(), scope)?;
            for path in fresh.keys().filter(|path| !done.contains(*path)) {
                match std::fs::read_dir(path) {
                    Ok(_) => failed.push((path, true)),
                    Err(error) if error.kind() == ErrorKind::NotFound => failed.push((path, false)),
                    // The prompt cannot read an input there either.
                    Err(_) => {}
                }
            }
        }
        if let Some(project) = scope.lock().projects.get_mut(root) {
            for (path, _) in &failed {
                project.folders.remove(*path);
            }
            project.settings = settings;
            project.is_complete = !failed.iter().any(|(_, is_there)| *is_there);
            // A folder can be newer than this list and older than the watch of its parent.
            project.is_stale |= project.is_complete && !fresh.is_empty();
            if project.is_stale {
                let _ = scope.refresh.send(());
            }
        }
        if !is_first && fresh.iter().any(|entry| self.has_input(entry)) {
            let is_top =
                |path: &&PathBuf| !path.parent().is_some_and(|dir| fresh.contains_key(dir));
            let tops = fresh.keys().filter(is_top);
            tops.for_each(|path| vis_tools::native::nested_changed(path));
            bump();
        }
        Some(is_first)
    }

    fn has_input(&self, (dir, reach): (&PathBuf, &Reach)) -> bool {
        let counts = |path: &Path| counts(path, &self.global_extensions);
        *reach == Reach::Tree
            || counts(dir)
            || std::fs::read_dir(dir)
                .is_ok_and(|mut dir| dir.any(|entry| entry.is_ok_and(|e| counts(&e.path()))))
    }

    fn reset(&mut self, scope: &Scope) {
        self.watcher = None;
        let paths = std::mem::take(&mut *scope.lock());
        // Without a working watch the parts live only a short time.
        if !paths.others.is_empty() || paths.projects.values().any(|p| p.is_complete) {
            bump();
        }
    }

    /// Add the watches and return the paths that have one. `None` when the watcher is broken.
    fn add(&mut self, asked: Folders, scope: &Scope) -> Option<BTreeSet<PathBuf>> {
        use notify::Watcher;
        // A watch of the folder alone would replace the watch of its tree.
        let (mut done, asked): (BTreeSet<_>, Vec<_>) = {
            let paths = scope.lock();
            let is_covered = |(path, reach): &(PathBuf, Reach)| {
                *reach == Reach::Folder && paths.is_tree(path, self.each_folder)
            };
            let (covered, asked): (Vec<_>, _) = asked.into_iter().partition(is_covered);
            (covered.into_iter().map(|(path, _)| path).collect(), asked)
        };
        let Some(active) = self.watcher.as_mut().filter(|_| !asked.is_empty()) else {
            return Some(done);
        };
        // FSEvents rebuilds its stream once per batch, not once per path.
        let mut batch = asked
            .iter()
            .map(|(path, reach)| watch_path(path.clone(), *reach))
            .collect();
        #[cfg(target_os = "macos")]
        let mut last = None;
        let mut asked = asked.into_iter();
        loop {
            let Err(error) = active.update_paths(batch) else {
                done.extend(asked.map(|(path, _)| path));
                return Some(done);
            };
            error.origin.as_ref()?;
            // Keep the applied prefix, skip the failed path and try the suffix.
            let applied = asked
                .len()
                .checked_sub(error.remaining.len())
                .and_then(|n| n.checked_sub(1))?;
            for entry in asked.by_ref().take(applied) {
                #[cfg(target_os = "macos")]
                last.replace(entry.clone());
                done.insert(entry.0);
            }
            asked.next();
            // At the limit of the system each other path fails too.
            let is_full = matches!(error.source.kind, notify::ErrorKind::MaxFilesWatch);
            if !is_full && !error.remaining.is_empty() {
                batch = error.remaining;
                continue;
            }
            // FSEvents can mask a stream restart failure behind a path
            // error. A repeat watch only rebuilds a stopped stream.
            #[cfg(target_os = "macos")]
            if let Some((path, reach)) = last.or_else(|| scope.lock().any()) {
                active.update_paths(vec![watch_path(path, reach)]).ok()?;
            }
            return Some(done);
        }
    }
}

/// The folders to watch for one session root: the Git work tree and the
/// session root as projects, each other folder above the session root alone,
/// and each other folder with its subfolders. A folder that does not exist yet is watched by its nearest
/// existing parent, without subfolders. Never watch the user home or the file
/// system root with subfolders. Their trees are too large.
pub(crate) fn folders(
    root: Option<&Path>,
    user: &Path,
    others: impl IntoIterator<Item = PathBuf>,
) -> Option<Vec<(PathBuf, Reach)>> {
    let mut out = Vec::new();
    if let Some(root) = root {
        let top = root
            .ancestors()
            .find(|dir| dir.join(".git").exists())
            .unwrap_or(root);
        if top == user || top.parent().is_none() {
            return None;
        }
        // Git can ignore the session root or a folder between it and the top.
        out.extend([top, root].map(|dir| (dir.to_owned(), Reach::Project)));
        out.extend(
            root.ancestors()
                .skip(1)
                .filter(|dir| *dir != top && dir.parent().is_some())
                .map(|dir| (dir.to_owned(), Reach::Folder)),
        );
    }
    for path in others {
        if path.is_dir() {
            out.push((path, Reach::Tree));
        } else if let Some(parent) = path
            .ancestors()
            .skip(1)
            .find(|dir| dir.is_dir() && dir.starts_with(user))
        {
            out.push((parent.to_owned(), Reach::Folder));
        }
    }
    out.sort();
    out.dedup();
    Some(out)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_settings_write_or_extension_reload_wakes_the_prompt_builder() {
        let (kick, mut changed) = tokio::sync::mpsc::unbounded_channel();
        let _watch = Watch::new(kick);
        bump();
        assert_eq!(changed.try_recv(), Ok(()));
    }

    #[tokio::test]
    async fn cold_watch_registration_does_not_block_the_gateway() {
        let (kick, _changed) = tokio::sync::mpsc::unbounded_channel();
        let watch = Watch::new(kick);
        let paths = [(std::env::current_dir().unwrap(), Reach::Folder)];
        let global = Path::new("/h/vis/extensions");
        // Use the short cache lifetime until registration completes.
        assert!(!watch.ensure(&paths, global));
        tokio::time::timeout(Duration::from_secs(15), async {
            while !watch.ensure(&paths, global) {
                tokio::time::sleep(Duration::from_millis(10)).await;
            }
        })
        .await
        .unwrap();
        assert!(watch.ensure(&paths, global));
    }

    struct Scratch(PathBuf);

    impl Scratch {
        fn new() -> Self {
            use crate::server::NativeRandom;
            use vis_gateway_core::ports::Random;
            let name = format!("vis-prompt-watch-{}", NativeRandom.uuid().unwrap());
            let dir = std::env::temp_dir().join(name);
            std::fs::create_dir_all(&dir).unwrap();
            Self(dir.canonicalize().unwrap())
        }

        /// A Git project that ignores its build output and its private inputs.
        fn project() -> Self {
            let root = Self::new();
            for dir in [
                ".git/objects/ab",
                ".vis/skills/one/scripts",
                "node_modules/pkg/.claude/skills/two",
                "src/deep",
                "src/.agents/other",
                "target/debug/build",
            ] {
                std::fs::create_dir_all(root.0.join(dir)).unwrap();
            }
            let rules = "node_modules\ntarget\n.vis\n.agents\n.claude\n*.local.md\n";
            std::fs::write(root.0.join(".gitignore"), rules).unwrap();
            root
        }
    }

    impl Drop for Scratch {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.0);
        }
    }

    #[test]
    fn a_project_watch_leaves_out_what_git_ignores_but_keeps_the_prompt_folders() {
        let root = Scratch::project();
        let found: BTreeMap<_, _> = project_folders(&root.0, &index::Settings::default())
            .into_iter()
            .map(|(path, reach)| {
                let path = path.strip_prefix(&root.0).unwrap();
                (path.to_str().unwrap().replace('\\', "/"), reach)
            })
            .collect();
        let expected = [
            ("", Reach::Folder),
            (".vis", Reach::Folder),
            (".vis/skills", Reach::Tree),
            ("src", Reach::Folder),
            ("src/.agents", Reach::Folder),
            ("src/deep", Reach::Folder),
        ];
        assert_eq!(
            found,
            expected
                .map(|(path, reach)| (path.to_owned(), reach))
                .into()
        );
    }

    #[test]
    fn a_session_in_an_ignored_folder_is_a_project_of_its_own() {
        let top = Scratch::project();
        let root = top.0.join("target/debug");
        let found = folders(Some(&root), Path::new("/no/user"), []).unwrap();
        for entry in [
            (top.0.clone(), Reach::Project),
            (top.0.join("target"), Reach::Folder),
            (root, Reach::Project),
            (top.0.parent().unwrap().to_owned(), Reach::Folder),
        ] {
            assert!(found.contains(&entry), "{entry:?}");
        }
    }

    #[cfg(unix)]
    #[test]
    fn a_linked_skill_counts_at_its_real_path() {
        let root = Scratch::project();
        let real = root.0.join("node_modules/pkg/.claude/skills/two");
        let link = root.0.join(".vis/skills/two");
        std::os::unix::fs::symlink(&real, link).unwrap();
        let found = project_folders(&root.0, &index::Settings::default());
        assert_eq!(found.get(&real), Some(&Reach::Tree));
    }

    /// The paths of a project at `/w/p` with an ordinary folder and a skill folder.
    fn paths() -> Paths {
        let project = Project {
            folders: Folders::from([
                ("/w/p".into(), Reach::Folder),
                ("/w/p/src".into(), Reach::Folder),
                ("/w/p/src/.claude".into(), Reach::Folder),
                ("/w/p/src/.claude/skills".into(), Reach::Tree),
                ("/w/p/tests".into(), Reach::Folder),
            ]),
            is_complete: true,
            ..Default::default()
        };
        Paths {
            projects: BTreeMap::from([("/w/p".into(), project)]),
            others: Folders::from([("/w".into(), Reach::Folder)]),
        }
    }

    fn change(paths: &mut Paths, kind: notify::EventKind, path: &str) -> (bool, bool) {
        let event = Ok(notify::Event::new(kind).add_path(path.into()));
        let change = paths.notice(&event, Path::new("/h/vis/extensions"));
        (change.is_input, change.is_folder)
    }

    #[test]
    fn a_folder_that_goes_away_takes_its_watches_with_it() {
        use notify::event::{EventKind, ModifyKind, RemoveKind, RenameMode};
        let removed = EventKind::Remove(RemoveKind::Folder);
        let moved = EventKind::Modify(ModifyKind::Name(RenameMode::From));
        for kind in [removed, moved] {
            let mut paths = paths();
            assert_eq!(change(&mut paths, kind, "/w/p/tests"), (false, false));
            assert_eq!(change(&mut paths, kind, "/w/p/src"), (true, false));
            let folders: Vec<_> = paths.projects[Path::new("/w/p")].folders.keys().collect();
            assert_eq!(folders, [Path::new("/w/p")]);
            // A new project at the same path needs new watches.
            assert_eq!(change(&mut paths, kind, "/w/p"), (true, false));
            assert!(paths.projects.is_empty());
            assert_eq!(paths.others.len(), 1);
        }
    }

    #[test]
    fn a_lost_event_does_not_list_the_folders_again() {
        let mut paths = paths();
        let lost = Err(notify::Error::generic("a link loop"));
        let change = paths.notice(&lost, Path::new("/h/vis/extensions"));
        assert!(change.is_input && !change.is_folder);
    }

    #[test]
    fn a_rescan_counts_only_where_an_input_can_be() {
        use notify::event::{EventKind, Flag};
        for (path, is_wanted) in [
            (None, true),
            (Some("/w"), true),
            (Some("/w/p/src"), true),
            (Some("/w/p/node_modules/pkg"), false),
        ] {
            let mut event = notify::Event::new(EventKind::Other).set_flag(Flag::Rescan);
            event.paths.extend(path.map(PathBuf::from));
            let change = paths().notice(&Ok(event), Path::new("/h/vis/extensions"));
            let wanted = Change {
                is_input: is_wanted,
                is_folder: is_wanted,
            };
            assert_eq!(change, wanted, "{path:?}");
        }
    }

    type Signals = tokio::sync::mpsc::UnboundedReceiver<()>;

    async fn registered(paths: &[(PathBuf, Reach)], each_folder: bool) -> (Watch, Signals) {
        let (kick, changed) = tokio::sync::mpsc::unbounded_channel();
        let watch = Watch::new(kick);
        watch.state.lock().await.each_folder = each_folder;
        ready(&watch, paths).await;
        (watch, changed)
    }

    async fn ready(watch: &Watch, paths: &[(PathBuf, Reach)]) {
        tokio::time::timeout(Duration::from_secs(15), async {
            while !watch.ensure(paths, Path::new("/h/vis/extensions")) {
                drop(watch.state.lock().await);
            }
        })
        .await
        .unwrap();
    }

    #[tokio::test]
    async fn what_git_ignores_changes_no_prompt_on_any_system() {
        let root = Scratch::project();
        for each_folder in [false, true] {
            let paths = [(root.0.clone(), Reach::Project)];
            let (watch, _changed) = registered(&paths, each_folder).await;
            let scope = watch.scope.lock();
            for path in [
                "AGENTS.md",
                "src/AGENTS.local.md",
                "src/deep/.claude",
                ".vis/config.yml",
                ".vis/skills/one/scripts/run.sh",
            ] {
                assert!(scope.holds(&root.0.join(path)), "{path}");
            }
            for path in [
                ".git/index",
                "node_modules/pkg/AGENTS.md",
                "node_modules/pkg/.claude/skills/two/SKILL.md",
                "target/debug/.gitignore",
            ] {
                assert!(!scope.holds(&root.0.join(path)), "{path}");
            }
        }
    }

    #[tokio::test]
    async fn a_watch_of_a_folder_alone_keeps_the_watch_of_its_tree() {
        use notify::Watcher;
        let root = Scratch::project();
        for (each_folder, reach) in [
            (false, Reach::Project),
            (false, Reach::Tree),
            (true, Reach::Tree),
        ] {
            let (watch, _changed) = registered(&[(root.0.clone(), reach)], each_folder).await;
            ready(&watch, &[(root.0.clone(), Reach::Folder)]).await;
            let state = watch.state.lock().await;
            let watched = state.watcher.as_ref().unwrap().watched_paths().unwrap();
            let modes: Vec<_> = watched.iter().map(|one| one.recursive_mode).collect();
            assert_eq!(modes, [notify::RecursiveMode::Recursive]);
        }
    }

    #[tokio::test]
    async fn a_new_folder_of_a_project_counts_on_any_system() {
        for each_folder in [false, true] {
            let root = Scratch::project();
            let paths = [(root.0.clone(), Reach::Project)];
            let (watch, mut changed) = registered(&paths, each_folder).await;
            let skills = root.0.join("pkg/.claude/skills");
            std::fs::create_dir_all(skills.join("three")).unwrap();
            let is_found = || {
                let scope = watch.scope.lock();
                scope.projects[&root.0].folders.get(&skills) == Some(&Reach::Tree)
            };
            tokio::time::timeout(Duration::from_secs(15), async {
                while !is_found() {
                    changed.recv().await.unwrap();
                }
            })
            .await
            .unwrap();
        }
    }

    #[tokio::test]
    async fn a_failed_watch_keeps_the_short_lifetime_without_skipping_other_paths() {
        let root = Scratch::new();
        let global = root.0.join("extensions");
        let before = (root.0.join("before"), Reach::Tree);
        let missing = (root.0.join("missing"), Reach::Folder);
        let after = (root.0.join("after"), Reach::Tree);
        for (path, _) in [&before, &after] {
            std::fs::create_dir_all(path).unwrap();
        }
        let working = [before.clone(), after.clone()];
        let all = [before, missing.clone(), after];
        let (kick, _) = tokio::sync::mpsc::unbounded_channel();
        let watch = Watch::new(kick);

        assert!(!watch.ensure(&all, &global));
        drop(watch.state.lock().await);
        assert!(watch.ensure(&working, &global));
        assert!(!watch.ensure(&all, &global));
        drop(watch.state.lock().await);
        assert!(watch.ensure(&working, &global));

        std::fs::create_dir(&missing.0).unwrap();
        assert!(!watch.ensure(&all, &global));
        drop(watch.state.lock().await);
        assert!(watch.ensure(&all, &global));
    }

    #[test]
    fn only_prompt_inputs_count_as_changes() {
        let global = Path::new("/h/custom/packages");
        for path in [
            "/r/AGENTS.md",
            "/r/apps/web/.claude/skills/check/SKILL.md",
            "/r/.vis/skills/one/scripts/run.sh",
            "/r/.vis/config.yml",
            "/h/.vis/extensions/tool/extension.py",
            "/r/apps/a/.vis/extensions",
            "/r/apps/a/.vis/extensions/loose.py",
            "/h/custom/packages",
            "/h/custom/packages/tool.py",
            "/r/apps/.agents",
        ] {
            assert!(counts(Path::new(path), global), "{path}");
        }
        for path in [
            "/r/src/main.rs",
            "/r/extensions/tool.py",
            "/r/.vis/other/extensions/file.py",
            "/r/.vis/extensions-old/tool.py",
            "/r/.vis/extensions/tool/.git/objects/id",
            "/h/custom/packages-other/tool.py",
            "/r/crates/server/src/host/extensions/package/session.rs",
            "/r/src/extensions/.vis-edit-123.tmp",
            "/r/target/debug/build/out.o",
            "/r/.git/objects/ab/cd",
            "/r/.git/index",
            "/r/.git/skills/one/SKILL.md",
            "/h/.vis/vis.db-wal",
            "/",
        ] {
            assert!(!counts(Path::new(path), global), "{path}");
        }
    }
}
