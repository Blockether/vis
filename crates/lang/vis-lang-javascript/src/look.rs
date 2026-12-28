//! The files that an answer depends on. Compare them to use the answer again.
use crate::json::Manifest;
use std::{
    collections::{BTreeMap, HashMap},
    hash::Hash,
    path::{Path, PathBuf},
    sync::{Mutex, PoisonError},
    time::SystemTime,
};
use vis_lang::fs::PathExt as _;

/// The time and the size of a file, or `None` when it is absent. A folder has no size.
pub(crate) type Mark = Option<(SystemTime, u64)>;

pub(crate) fn mark(path: &Path) -> Mark {
    let meta = path.meta().ok()?;
    let size = if meta.is_dir() { 0 } else { meta.len() };
    Some((meta.modified().ok()?, size))
}

/// Each file is marked before it is read, so a later change is always seen.
#[derive(Clone, Debug, Default)]
pub(crate) struct Look(BTreeMap<PathBuf, Mark>);

impl Look {
    pub(crate) fn see(&mut self, path: &Path) -> bool {
        let known = self.0.entry(path.to_owned());
        known.or_insert_with(|| mark(path)).is_some()
    }

    pub(crate) fn manifest(&mut self, dir: &Path) -> Option<Manifest> {
        self.see(&dir.join("package.json"))
            .then(|| Manifest::of(dir))
    }

    pub(crate) fn text(&mut self, path: &Path) -> Option<String> {
        self.see(path)
            .then(|| vis_lang::fs::read_to_string(path).ok())?
    }

    pub(crate) fn entries(&mut self, dir: &Path) -> Vec<PathBuf> {
        if !self.see(dir) {
            return Vec::new();
        }
        let entries = vis_lang::fs::read_dir(dir).into_iter().flatten().flatten();
        let mut entries: Vec<_> = entries.map(|entry| entry.path()).collect();
        entries.sort();
        entries
    }

    pub(crate) fn extend(&mut self, other: Self) {
        self.0.extend(other.0);
    }

    #[cfg(test)]
    pub(crate) fn len(&self) -> usize {
        self.0.len()
    }

    fn is_same(&self) -> bool {
        self.0.iter().all(|(path, old)| mark(path) == *old)
    }
}

/// Answers that stay right until one of their files changes.
pub(crate) struct Known<K, T>(Mutex<Option<HashMap<K, (Look, T)>>>);

impl<K: Eq + Hash, T: Clone> Known<K, T> {
    pub(crate) const fn new() -> Self {
        Self(Mutex::new(None))
    }

    pub(crate) fn get(&self, key: &K) -> Option<(Look, T)> {
        let known = self
            .0
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .as_ref()?
            .get(key)
            .cloned();
        known.filter(|(look, _)| look.is_same())
    }

    pub(crate) fn put(&self, key: K, look: Look, answer: T) {
        self.0
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .get_or_insert_default()
            .insert(key, (look, answer));
    }
}
