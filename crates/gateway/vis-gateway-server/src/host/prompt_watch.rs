//! Tell the prompt cache when an input of a session prompt changes.
//!
//! A change of a skill, a guidance file, a configuration file, an extension or
//! a setting increments one generation. The cache builds a kept prompt part of
//! an older generation again.

use std::{
    collections::BTreeSet,
    path::{Component, Path, PathBuf},
    sync::{
        Arc,
        atomic::{AtomicU64, Ordering},
    },
};
use tokio::sync::mpsc::UnboundedSender;

static GENERATION: AtomicU64 = AtomicU64::new(1);
// Finishing a nested project scan changes only the skill list. The runtime
// and its reviewed extension packages still belong to the same revision.
static PACKAGE_GENERATION: AtomicU64 = AtomicU64::new(1);
/// The background task of the prompt cache that builds the recent parts again.
static LISTENERS: std::sync::Mutex<Vec<UnboundedSender<()>>> = std::sync::Mutex::new(Vec::new());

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
        .unwrap_or_else(std::sync::PoisonError::into_inner)
        .retain(|sender| sender.send(()).is_ok());
}

/// The current generation of the prompt inputs.
pub(crate) fn generation() -> u64 {
    GENERATION.load(Ordering::Acquire)
}

/// Whether a change of this path can change a prompt. In a `.git` folder only
/// the index counts: it changes the list of nested projects.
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
            return path.ends_with(".git/index");
        }
        relevant |= folder(parent) || (parent == ".vis" && child == "extensions");
        child = parent;
    }
    relevant
}

/// Whether a watcher event can change a prompt. A lost event can hide a change.
fn changes(event: &notify::Result<notify::Event>, global_extensions: &Path) -> bool {
    event.as_ref().map_or(true, |event| {
        !matches!(event.kind, notify::EventKind::Access(_))
            && event
                .paths
                .iter()
                .any(|path| counts(path, global_extensions))
    })
}

/// Invalidate prompt inputs and wake their background builder after a change.
fn watcher(global_extensions: PathBuf) -> Option<notify::RecommendedWatcher> {
    notify::recommended_watcher(move |event: notify::Result<notify::Event>| {
        if changes(&event, &global_extensions) {
            if let Ok(event) = &event {
                // A new skill parent folder can add a nested project.
                event
                    .paths
                    .iter()
                    .for_each(|path| vis_tools::native::nested_changed(path));
            }
            bump();
        }
    })
    .ok()
}

/// The file system watcher of the prompt cache. It is made at the first watch.
pub(crate) struct Watch {
    state: Arc<tokio::sync::Mutex<Registration>>,
}

#[derive(Default)]
struct Registration {
    watcher: Option<notify::RecommendedWatcher>,
    watched: BTreeSet<(PathBuf, bool)>,
}

impl Watch {
    /// A changed input increments the generation and sends to `kick`.
    pub(crate) fn new(kick: UnboundedSender<()>) -> Self {
        let mut listeners = LISTENERS
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        listeners.retain(|sender| !sender.is_closed());
        listeners.push(kick);
        Self {
            state: Arc::default(),
        }
    }

    /// Watch each folder, with its subfolders when the flag is set. False when
    /// a folder cannot be watched: then the cache must not keep its parts long.
    pub(crate) fn ensure(&self, paths: &[(PathBuf, bool)], global_extensions: &Path) -> bool {
        // A registration already in progress must not stall a session route.
        let Ok(mut state) = self.state.clone().try_lock_owned() else {
            return false;
        };
        let pending: Vec<_> = paths
            .iter()
            .filter(|entry| !state.watched.contains(*entry))
            .cloned()
            .collect();
        if pending.is_empty() {
            return true;
        }
        if pending.len() <= WATCH_LIMIT.saturating_sub(state.watched.len()) {
            // Until commit succeeds the caller uses the short, unwatched lifetime.
            let global_extensions = global_extensions.to_owned();
            drop(super::spawn_blocking(move || {
                state.register(pending, global_extensions)
            }));
        }
        false
    }
}

fn watch_path(path: PathBuf, recursive: bool) -> notify::PathOp {
    if recursive {
        notify::PathOp::watch_recursive(path)
    } else {
        notify::PathOp::watch_non_recursive(path)
    }
}

impl Registration {
    fn register(&mut self, pending: Vec<(PathBuf, bool)>, global_extensions: PathBuf) {
        use notify::Watcher;
        if self.watcher.is_none() {
            self.watcher = watcher(global_extensions);
        }
        let Some(active) = self.watcher.as_mut() else {
            return;
        };
        // FSEvents rebuilds its stream once per batch, not once per path.
        let mut batch = pending
            .iter()
            .map(|(path, recursive)| watch_path(path.clone(), *recursive))
            .collect();
        let mut pending = pending.into_iter();
        loop {
            let Err(error) = active.update_paths(batch) else {
                self.watched.extend(pending);
                return;
            };
            if error.origin.is_none() {
                break;
            }
            // Keep the applied prefix, skip the failed path and try the suffix.
            let Some(applied) = pending
                .len()
                .checked_sub(error.remaining.len())
                .and_then(|n| n.checked_sub(1))
            else {
                break;
            };
            self.watched.extend(pending.by_ref().take(applied));
            pending.next();
            batch = error.remaining;
            if !batch.is_empty() {
                continue;
            }
            // FSEvents can mask a stream restart failure behind a path
            // error. A repeat watch only rebuilds a stopped stream.
            #[cfg(target_os = "macos")]
            if let Some((path, recursive)) = self.watched.last()
                && active
                    .update_paths(vec![watch_path(path.clone(), *recursive)])
                    .is_err()
            {
                break;
            }
            return;
        }
        self.watcher = None;
        self.watched.clear();
        bump();
    }
}

/// The folders to watch for one session root: the Git work tree with its
/// subfolders, each folder above it alone, and each other folder with its
/// subfolders. A folder that does not exist yet is watched by its nearest
/// existing parent, without subfolders. Never watch the user home or the file
/// system root with subfolders. Their trees are too large.
pub(crate) fn folders(
    root: Option<&Path>,
    user: &Path,
    others: impl IntoIterator<Item = PathBuf>,
) -> Option<Vec<(PathBuf, bool)>> {
    let mut out = Vec::new();
    if let Some(root) = root {
        let top = root
            .ancestors()
            .find(|dir| dir.join(".git").exists())
            .unwrap_or(root);
        if top == user || top.parent().is_none() {
            return None;
        }
        out.push((top.to_owned(), true));
        out.extend(
            top.ancestors()
                .skip(1)
                .filter(|dir| dir.parent().is_some())
                .map(|dir| (dir.to_owned(), false)),
        );
    }
    for path in others {
        if path.is_dir() {
            out.push((path, true));
        } else if let Some(parent) = path
            .ancestors()
            .skip(1)
            .find(|dir| dir.is_dir() && dir.starts_with(user))
        {
            out.push((parent.to_owned(), false));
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
        let paths = [(std::env::current_dir().unwrap(), false)];
        let global = Path::new("/h/vis/extensions");
        // Use the short cache lifetime until registration completes.
        assert!(!watch.ensure(&paths, global));
        tokio::time::timeout(std::time::Duration::from_secs(15), async {
            while !watch.ensure(&paths, global) {
                tokio::time::sleep(std::time::Duration::from_millis(10)).await;
            }
        })
        .await
        .unwrap();
        assert!(watch.ensure(&paths, global));
    }

    #[tokio::test]
    async fn a_failed_watch_keeps_the_short_lifetime_without_skipping_other_paths() {
        use crate::server::NativeRandom;
        use vis_gateway_core::ports::Random;

        struct Scratch(PathBuf);
        impl Drop for Scratch {
            fn drop(&mut self) {
                let _ = std::fs::remove_dir_all(&self.0);
            }
        }

        let root = Scratch(
            std::env::temp_dir().join(format!("vis-prompt-watch-{}", NativeRandom.uuid().unwrap())),
        );
        let global = root.0.join("extensions");
        let before = (root.0.join("before"), true);
        let missing = (root.0.join("missing"), false);
        let after = (root.0.join("after"), true);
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
            "/r/.git/index",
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
            "/r/.git/index.lock",
            "/h/.vis/vis.db-wal",
            "/",
        ] {
            assert!(!counts(Path::new(path), global), "{path}");
        }
    }
}
