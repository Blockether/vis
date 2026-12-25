//! The cache of mypy, kept between checks and sessions.
//!
//! mypy locks nothing, so two runs must never share a cache. Each run works on its own copy
//! and publishes the whole copy when it ends. mypy itself finds stale entries: it compares
//! its version, its options, its plugins and each source file.

use std::{
    hash::{DefaultHasher, Hash as _, Hasher as _},
    io,
    path::{Path, PathBuf},
    time::{Duration, SystemTime, UNIX_EPOCH},
};
use vis_lang::fs::PathExt as _;

use crate::project;

/// How long the cache of a project that nobody checks stays.
const MAX_AGE: Duration = Duration::from_secs(30 * 24 * 3600);

/// The cache that one run reads and writes. The working copy goes away with it.
pub(crate) struct MypyCache {
    /// The caches of all projects.
    dir: PathBuf,
    /// The start of each name in `dir` that belongs to this project.
    project: String,
    used: PathBuf,
    started: SystemTime,
}

impl MypyCache {
    /// Copy the newest cache of the project at `root` into a new folder in `scratch`.
    pub(crate) fn take(state: &Path, scratch: &Path, root: &Path) -> io::Result<Self> {
        let started = SystemTime::now();
        let mut hash = DefaultHasher::new();
        root.hash(&mut hash);
        let taken = Self {
            dir: state.join("mypy"),
            project: format!("{:016x}-", hash.finish()),
            used: scratch.join(format!(
                "mypy-{}-{}",
                std::process::id(),
                since_epoch(started).as_nanos()
            )),
            started,
        };
        vis_lang::fs::create_dir(&taken.used)?;
        // Without an earlier cache the check is slower, not wrong.
        if let Some(newest) = taken.of_project().into_iter().max()
            && copy_all(&newest, &taken.used).is_err()
        {
            vis_lang::fs::remove_dir_all(&taken.used)?;
            vis_lang::fs::create_dir(&taken.used)?;
        }
        Ok(taken)
    }

    /// The folder for `--cache-dir`.
    pub(crate) fn path(&self) -> &Path {
        &self.used
    }

    /// Publish the cache of a run that ended, for `root` and the `files` it checked.
    ///
    /// mypy takes a file as unchanged when its size and its time in whole seconds are equal.
    /// So a cache with a file that can still change within its second stays unpublished,
    /// and the next check starts from the cache before it.
    pub(crate) fn keep(&self, root: &Path, files: &[PathBuf]) {
        let now = SystemTime::now();
        let is_settled = vis_lang::source_files(&[root], &project::PYTHON_SUFFIXES, usize::MAX)
            .is_ok_and(|all| all.iter().chain(files).all(|file| self.settled(file, now)));
        if !is_settled {
            return;
        }
        let Self { dir, project, .. } = self;
        let earlier = self.of_project();
        let stamp = since_epoch(now).as_nanos();
        // Nobody reads a name that starts with a dot.
        let staged = dir.join(format!(".{project}{}-{stamp}", std::process::id()));
        let published = vis_lang::fs::create_dir_all(&staged)
            .and_then(|()| copy_all(&self.used, &staged))
            .and_then(|()| vis_lang::fs::rename(&staged, dir.join(format!("{project}{stamp}"))));
        if published.is_err() {
            vis_lang::fs::remove_dir_all(&staged).ok();
            return;
        }
        remove(earlier);
        let old = |path: &PathBuf| {
            let at = path.link_meta().and_then(|meta| meta.modified());
            at.is_ok_and(|at| now.duration_since(at).is_ok_and(|age| age > MAX_AGE))
        };
        remove(entries(dir).into_iter().filter(old).collect());
    }

    /// Drop the caches of the project after a run that could not use its copy.
    pub(crate) fn forget(&self) {
        remove(self.of_project());
    }

    fn of_project(&self) -> Vec<PathBuf> {
        let is_ours = |path: &PathBuf| {
            let name = path.file_name().and_then(|name| name.to_str());
            name.is_some_and(|name| name.starts_with(&self.project))
        };
        entries(&self.dir).into_iter().filter(is_ours).collect()
    }

    /// Whether no later change of `file` can look like the text that this run read.
    fn settled(&self, file: &Path, now: SystemTime) -> bool {
        // A coarse file clock runs up to 10 ms behind.
        let slack = Duration::from_millis(50);
        let second = Duration::from_secs(since_epoch(now).saturating_sub(slack).as_secs());
        let limit = second.min(since_epoch(self.started).saturating_sub(slack));
        file.meta()
            .and_then(|meta| meta.modified())
            .is_ok_and(|at| since_epoch(at) < limit)
    }
}

impl Drop for MypyCache {
    fn drop(&mut self) {
        vis_lang::fs::remove_dir_all(&self.used).ok();
    }
}

fn since_epoch(at: SystemTime) -> Duration {
    at.duration_since(UNIX_EPOCH).unwrap_or_default()
}

fn entries(dir: &Path) -> Vec<PathBuf> {
    let read = vis_lang::fs::read_dir(dir).into_iter().flatten().flatten();
    read.map(|entry| entry.path()).collect()
}

fn remove(folders: Vec<PathBuf>) {
    for folder in folders {
        vis_lang::fs::remove_dir_all(&folder).ok();
    }
}

/// Copy the files and folders in `from` into the folder `to`.
fn copy_all(from: &Path, to: &Path) -> io::Result<()> {
    for entry in vis_lang::fs::read_dir(from)? {
        let entry = entry?.path();
        let Some(name) = entry.file_name() else {
            continue;
        };
        let target = to.join(name);
        if entry.dir_exists() {
            vis_lang::fs::create_dir(&target)?;
            copy_all(&entry, &target)?;
        } else {
            vis_lang::fs::copy(&entry, &target)?;
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    struct Place(PathBuf);

    impl Drop for Place {
        fn drop(&mut self) {
            std::fs::remove_dir_all(&self.0).ok();
        }
    }

    /// A project with one source, a state folder and a scratch folder.
    fn place(name: &str) -> Place {
        let dir = std::env::temp_dir().join(format!("vis-mypy-{name}-{}", std::process::id()));
        std::fs::remove_dir_all(&dir).ok();
        for part in ["project", "state", "scratch"] {
            std::fs::create_dir_all(dir.join(part)).unwrap();
        }
        let place = Place(std::fs::canonicalize(&dir).unwrap());
        edit(&place, Duration::from_secs(60));
        place
    }

    fn project(place: &Place) -> PathBuf {
        place.0.join("project")
    }

    fn edit(place: &Place, ago: Duration) {
        let source = std::fs::File::create(project(place).join("a.py")).unwrap();
        source.set_modified(SystemTime::now() - ago).unwrap();
    }

    fn take(place: &Place) -> MypyCache {
        let (state, scratch) = (place.0.join("state"), place.0.join("scratch"));
        MypyCache::take(&state, &scratch, &project(place)).unwrap()
    }

    fn database(cache: &MypyCache) -> PathBuf {
        cache.path().join("3.12/cache.db")
    }

    fn read(cache: &MypyCache) -> Option<String> {
        std::fs::read_to_string(database(cache)).ok()
    }

    /// A run that writes `text` as its cache and ends.
    fn run(place: &Place, text: &str) {
        let cache = take(place);
        std::fs::create_dir_all(cache.path().join("3.12")).unwrap();
        std::fs::write(database(&cache), text).unwrap();
        cache.keep(&project(place), &[]);
    }

    #[test]
    fn runs_at_the_same_time_read_the_newest_cache_and_never_share_it() {
        let place = place("copies");
        assert_eq!(read(&take(&place)), None);
        run(&place, "one");
        run(&place, "two");
        let (first, second) = (take(&place), take(&place));
        std::fs::write(database(&first), "in work").unwrap();
        assert_eq!(read(&second).as_deref(), Some("two"));
        assert_eq!(read(&take(&place)).as_deref(), Some("two"));
        first.keep(&project(&place), &[]);
        second.keep(&project(&place), &[]);
        drop((first, second));
        let count = |part: &str| std::fs::read_dir(place.0.join(part)).unwrap().count();
        assert_eq!((count("state/mypy"), count("scratch")), (1, 0));
    }

    #[test]
    fn a_file_that_can_change_within_its_second_keeps_the_cache_before_it() {
        let place = place("settled");
        run(&place, "before");
        edit(&place, Duration::ZERO);
        run(&place, "fresh edit");
        assert_eq!(read(&take(&place)).as_deref(), Some("before"));
        edit(&place, Duration::from_secs(2));
        run(&place, "after");
        assert_eq!(read(&take(&place)).as_deref(), Some("after"));
        let outside = place.0.join("scratch/b.py");
        std::fs::write(&outside, "").unwrap();
        let cache = take(&place);
        std::fs::write(database(&cache), "file outside of the project").unwrap();
        cache.keep(&project(&place), &[outside]);
        assert_eq!(read(&take(&place)).as_deref(), Some("after"));
    }

    #[test]
    fn a_forgotten_cache_and_the_cache_of_another_project_are_not_read() {
        let place = place("forget");
        run(&place, "one");
        let (state, scratch) = (place.0.join("state"), place.0.join("scratch"));
        let other = MypyCache::take(&state, &scratch, &place.0).unwrap();
        assert_eq!(read(&other), None);
        other.forget();
        assert_eq!(read(&take(&place)).as_deref(), Some("one"));
        take(&place).forget();
        assert_eq!(read(&take(&place)), None);
    }
}
