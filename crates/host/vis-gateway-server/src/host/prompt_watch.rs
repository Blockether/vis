//! Tell the prompt cache when an input of a session prompt changes.
//!
//! A change of a skill, a guidance file, a configuration file, an extension or
//! a setting increments one generation. The cache builds a kept prompt part of
//! an older generation again.

use std::{
    cell::RefCell,
    collections::BTreeSet,
    path::{Component, Path, PathBuf},
    sync::atomic::{AtomicU64, Ordering},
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
const FOLDERS: &[&str] = &["skills", "skill", "extensions", "plugins"];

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
pub(crate) fn counts(path: &Path) -> bool {
    let parts: Vec<_> = path
        .components()
        .filter_map(|part| match part {
            Component::Normal(name) => name.to_str(),
            Component::Prefix(_)
            | Component::RootDir
            | Component::CurDir
            | Component::ParentDir => None,
        })
        .collect();
    let Some((last, parents)) = parts.split_last() else {
        return false;
    };
    if parents.contains(&".git") {
        return parents.last() == Some(&".git") && *last == "index";
    }
    NAMES.contains(last) || parts.iter().any(|part| FOLDERS.contains(part))
}

/// Whether a watcher event can change a prompt. A lost event can hide a change.
fn changes(event: &notify::Result<notify::Event>) -> bool {
    event.as_ref().map_or(true, |event| {
        !matches!(event.kind, notify::EventKind::Access(_))
            && event.paths.iter().any(|path| counts(path))
    })
}

/// Invalidate prompt inputs and wake their background builder after a change.
fn watcher() -> Option<notify::RecommendedWatcher> {
    notify::recommended_watcher(move |event: notify::Result<notify::Event>| {
        if changes(&event) {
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
    watcher: RefCell<Option<notify::RecommendedWatcher>>,
    watched: RefCell<BTreeSet<(PathBuf, bool)>>,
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
            watcher: RefCell::default(),
            watched: RefCell::default(),
        }
    }

    /// Watch each folder, with its subfolders when the flag is set. False when
    /// a folder cannot be watched: then the cache must not keep its parts long.
    pub(crate) fn ensure(&self, paths: &[(PathBuf, bool)]) -> bool {
        use notify::{RecursiveMode, Watcher};
        let mut watched = self.watched.borrow_mut();
        let mut slot = self.watcher.borrow_mut();
        if slot.is_none() {
            let Some(made) = watcher() else {
                return false;
            };
            *slot = Some(made);
        }
        let Some(watcher) = slot.as_mut() else {
            return false;
        };
        let mut complete = true;
        for (path, recursive) in paths {
            if watched.contains(&(path.clone(), *recursive)) {
                continue;
            }
            if watched.len() >= WATCH_LIMIT {
                return false;
            }
            let mode = if *recursive {
                RecursiveMode::Recursive
            } else {
                RecursiveMode::NonRecursive
            };
            if watcher.watch(path, mode).is_ok() {
                watched.insert((path.clone(), *recursive));
            } else {
                complete = false;
            }
        }
        complete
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

    #[test]
    fn only_prompt_inputs_count_as_changes() {
        for path in [
            "/r/AGENTS.md",
            "/r/apps/web/.claude/skills/check/SKILL.md",
            "/r/.vis/skills/one/scripts/run.sh",
            "/r/.vis/config.yml",
            "/r/.git/index",
            "/h/.vis/extensions/tool/extension.py",
            "/r/apps/.agents",
        ] {
            assert!(counts(Path::new(path)), "{path}");
        }
        for path in [
            "/r/src/main.rs",
            "/r/target/debug/build/out.o",
            "/r/.git/objects/ab/cd",
            "/r/.git/index.lock",
            "/h/.vis/vis.db-wal",
            "/",
        ] {
            assert!(!counts(Path::new(path)), "{path}");
        }
    }
}
