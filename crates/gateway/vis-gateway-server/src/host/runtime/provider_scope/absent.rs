//! Folders whose extensions declare no provider.
//!
//! The review that finds this copies each package, and each open of a session asks. Only
//! "none" is kept: a scope with a provider always gets a full review before it starts.
use std::{
    cell::RefCell,
    collections::VecDeque,
    fs,
    hash::{DefaultHasher, Hash, Hasher},
    path::{Path, PathBuf},
    time::{Duration, Instant, SystemTime},
};
use vis_config::ConfigSources;

const MAX_ROWS: usize = 64;
/// A folder with more files gets a review each time: the check must stay cheap.
const MAX_FILES: usize = 512;
/// The longest time that a change outside the watched files can stay unseen.
const MAX_AGE: Duration = Duration::from_mins(1);

#[derive(Clone, PartialEq, Eq)]
pub(super) struct Scope {
    pub(super) root: Option<PathBuf>,
    pub(super) sources: ConfigSources,
    pub(super) runtime: PathBuf,
}

/// The state of the files that a review reads.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) struct Stamp(u64);

impl Stamp {
    /// `None` when there are too many files to check each time.
    pub(super) fn of(paths: impl IntoIterator<Item = PathBuf>) -> Option<Self> {
        let mut hash = DefaultHasher::new();
        let mut left = MAX_FILES;
        for path in paths {
            stamp(&path, &mut hash, &mut left)?;
        }
        Some(Self(hash.finish()))
    }
}

fn stamp(path: &Path, hash: &mut DefaultHasher, left: &mut usize) -> Option<()> {
    *left = left.checked_sub(1)?;
    path.hash(hash);
    // Follow links: a review reads the file behind one.
    let Ok(meta) = fs::metadata(path) else {
        false.hash(hash);
        return Some(());
    };
    true.hash(hash);
    meta.modified().unwrap_or(SystemTime::UNIX_EPOCH).hash(hash);
    if !meta.is_dir() {
        meta.len().hash(hash);
        return Some(());
    }
    let mut names: Vec<_> = fs::read_dir(path)
        .ok()?
        .map(|entry| entry.map(|entry| entry.path()))
        .collect::<Result<_, _>>()
        .ok()?;
    names.sort();
    names.iter().try_for_each(|name| stamp(name, hash, left))
}

#[derive(Default)]
pub(super) struct Absent(RefCell<VecDeque<(Scope, Stamp, Instant)>>);

impl Absent {
    pub(super) fn holds(&self, scope: &Scope, stamp: Stamp) -> bool {
        self.0
            .borrow()
            .iter()
            .any(|(held, seen, at)| held == scope && *seen == stamp && at.elapsed() < MAX_AGE)
    }

    pub(super) fn note(&self, scope: Scope, stamp: Stamp) {
        let mut rows = self.0.borrow_mut();
        rows.retain(|(held, _, _)| *held != scope);
        if rows.len() >= MAX_ROWS {
            rows.pop_front();
        }
        rows.push_back((scope, stamp, Instant::now()));
    }

    pub(super) fn clear(&self) {
        self.0.borrow_mut().clear();
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_change_in_the_files_asks_for_a_new_review() {
        let id = vis_gateway_core::ports::Random::uuid(&crate::server::NativeRandom).unwrap();
        let base = std::env::temp_dir().join(id);
        let extensions = base.join("extensions");
        fs::create_dir_all(extensions.join("one")).unwrap();
        fs::write(extensions.join("one/main.py"), "a").unwrap();
        let config = base.join("config.yml");
        let now = || Stamp::of([extensions.clone(), config.clone()]).unwrap();
        let scope = Scope {
            root: Some(base.clone()),
            sources: ConfigSources::default(),
            runtime: "runtime".into(),
        };
        let absent = Absent::default();
        let first = now();
        assert!(!absent.holds(&scope, first));
        absent.note(scope.clone(), first);
        assert!(absent.holds(&scope, now()));
        let other = Scope {
            root: None,
            ..scope.clone()
        };
        assert!(!absent.holds(&other, first));

        fs::write(extensions.join("one/main.py"), "longer").unwrap();
        let edited = now();
        assert!(!absent.holds(&scope, edited));
        fs::write(&config, "x: 1").unwrap();
        let configured = now();
        assert!(configured != edited);
        fs::create_dir(extensions.join("two")).unwrap();
        assert!(now() != configured);

        absent.note(scope.clone(), now());
        absent.clear();
        assert!(!absent.holds(&scope, now()));

        for index in 0..MAX_FILES {
            fs::write(extensions.join(index.to_string()), "").unwrap();
        }
        assert!(Stamp::of([extensions]).is_none());
        fs::remove_dir_all(base).unwrap();
    }
}
