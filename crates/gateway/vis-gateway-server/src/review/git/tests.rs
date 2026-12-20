#![cfg(unix)]

use std::{
    fs,
    os::unix::fs::{PermissionsExt, symlink},
    path::{Path, PathBuf},
    process::Command,
};

use serde_json::{Value, json};
use vis_gateway_core::ports::Random;

use super::file_badges;
use crate::server::NativeRandom;

struct Repo(PathBuf);

impl Repo {
    fn new() -> Self {
        let path =
            std::env::temp_dir().join(format!("vis-review-git-{}", NativeRandom.uuid().unwrap()));
        fs::create_dir(&path).unwrap();
        let repo = Self(path.canonicalize().unwrap());
        repo.git(&["init", "--initial-branch=main", "--template="]);
        repo.git(&["config", "user.name", "Review Test"]);
        repo.git(&["config", "user.email", "review@example.org"]);
        repo
    }

    fn git(&self, args: &[&str]) -> String {
        let output = Command::new("git")
            .env_clear()
            .env("PATH", std::env::var_os("PATH").unwrap())
            .env("GIT_CONFIG_GLOBAL", "/dev/null")
            .env("GIT_CONFIG_NOSYSTEM", "1")
            .current_dir(&self.0)
            .args(args)
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "{args:?}: {}",
            String::from_utf8_lossy(&output.stderr)
        );
        String::from_utf8(output.stdout)
            .unwrap()
            .trim_end()
            .to_owned()
    }

    fn write(&self, path: &str, data: &str) {
        fs::write(self.0.join(path), data).unwrap();
    }

    fn commit(&self) {
        self.git(&["add", "--all"]);
        self.git(&["commit", "-m", "test setup"]);
    }
}

#[test]
fn file_badges_match_only_listed_paths_under_the_session_root() {
    let repo = Repo::new();
    let root = repo.0.join("project");
    fs::create_dir(&root).unwrap();
    repo.write("project/.gitignore", "cache/\n*.log\n");
    repo.write("project/main.rs", "old");
    repo.commit();
    repo.write("project/main.rs", "new");
    repo.write("project/new file", "");
    fs::create_dir(root.join("cache")).unwrap();
    repo.write("project/cache/info", "");
    repo.write("project/test.log", "");
    let mut rows = json!([{"name":"main.rs"},{"name":"new file"},{"name":"cache/"},{"name":"test.log"},{"name":".gitignore","status":"clean"}]);
    file_badges(&root, &mut rows);
    assert_eq!(rows[0]["status"], "modified");
    assert_eq!(rows[1]["status"], "untracked");
    assert_eq!(rows[2]["status"], "ignored");
    assert_eq!(rows[3]["status"], "ignored");
    assert_eq!(rows[4]["status"], "clean");
}

impl Drop for Repo {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn file_status(root: &Path) -> Value {
    let mut rows = json!([{"name":"file.txt"}]);
    file_badges(root, &mut rows);
    rows[0]["status"].clone()
}

#[test]
fn config_include_and_filter_fail_closed() {
    let repo = Repo::new();
    repo.write("file.txt", "old\n");
    repo.commit();
    repo.write("file.txt", "new\n");
    assert_eq!(file_status(&repo.0), "modified");
    repo.git(&["config", "include.path", "missing-settings"]);
    assert_eq!(file_status(&repo.0), Value::Null);
    repo.git(&["config", "--unset", "include.path"]);
    repo.git(&["config", "filter.review.clean", "false"]);
    assert_eq!(file_status(&repo.0), Value::Null);
}

#[test]
fn configured_hook_and_fsmonitor_are_not_started() {
    let repo = Repo::new();
    repo.write("file.txt", "old\n");
    repo.commit();
    fs::create_dir(repo.0.join("hooks")).unwrap();
    for path in ["hooks/post-index-change", "monitor"] {
        repo.write(path, "#!/bin/sh\ntouch unexpected\nexit 1\n");
        fs::set_permissions(repo.0.join(path), fs::Permissions::from_mode(0o700)).unwrap();
    }
    repo.git(&["config", "core.hooksPath", "hooks"]);
    repo.git(&["config", "core.fsmonitor", "./monitor"]);
    repo.write("file.txt", "reviewed\n");
    assert_eq!(file_status(&repo.0), "modified");
    assert!(!repo.0.join("unexpected").exists());
}

#[test]
fn redirected_metadata_is_refused() {
    let repo = Repo::new();
    let other = Repo::new();
    repo.write("file.txt", "text");
    assert_eq!(file_status(&repo.0), "untracked");
    symlink(other.0.join(".git/refs"), repo.0.join(".git/refs/redirect")).unwrap();
    assert_eq!(file_status(&repo.0), Value::Null);
}

#[test]
fn linked_worktree_shows_its_own_changes() {
    let repo = Repo::new();
    repo.write("file.txt", "old\n");
    repo.commit();
    let other = Repo::new();
    let worktree = other.0.join("linked");
    repo.git(&[
        "worktree",
        "add",
        "-b",
        "linked-review",
        worktree.to_str().unwrap(),
    ]);
    fs::write(worktree.join("file.txt"), "new\n").unwrap();
    assert_eq!(file_status(&worktree), "modified");
    assert_eq!(file_status(&repo.0), Value::Null);
}
