#![cfg(unix)]

use std::{
    fs,
    os::unix::fs::{PermissionsExt, symlink},
    path::{Path, PathBuf},
    process::Command,
};

use serde_json::{Value, json};
use vis_gateway_core::ports::Random;

use super::apply;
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
    super::file_badges(&root, &mut rows);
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

#[test]
fn language_revision_detects_equal_length_edits_with_preserved_mtime() {
    let repo = Repo::new();
    repo.write("sample.py", "x=1");
    repo.commit();
    repo.write("sample.py", "x=2");
    let path = repo.0.join("sample.py");
    let time = fs::metadata(&path).unwrap().modified().unwrap();
    let first = super::language_changes(&repo.0);
    repo.write("sample.py", "x=3");
    fs::File::options()
        .write(true)
        .open(path)
        .unwrap()
        .set_modified(time)
        .unwrap();
    let second = super::language_changes(&repo.0);
    assert!(first["complete"] == true && second["complete"] == true);
    assert_ne!(first["revision"], second["revision"]);
}

#[test]
fn language_wait_detects_other_sessions_and_honors_cancel() {
    use vis_guest::native::CallbackCancel;
    let repo = Repo::new();
    repo.write("a.py", "one");
    repo.commit();
    let journal = super::affected::Journal::default();
    let initial = journal.changes(&repo.0, None);
    let token = initial["revision"].as_str().unwrap();
    let cancel = CallbackCancel::default();
    std::thread::scope(|s| {
        let pending = s.spawn(|| journal.wait(&repo.0, token, 5000, &cancel));
        repo.write("a.py", "two");
        journal.changes(&repo.0, None);
        let changed = pending.join().unwrap().unwrap();
        assert_eq!(changed["paths"], json!(["a.py"]));
        vis_testkit::assert_schema(
            "extension-host",
            "language-affected_service",
            &json!({"payload":{"since":token,"wait_ms":5000},"result":changed}),
        );
    });
    cancel.cancel();
    assert!(journal.wait(&repo.0, token, 5000, &cancel).is_none());
}

#[test]
fn language_aba_invalidates_a_run_even_after_contents_return() {
    let repo = Repo::new();
    let journal = super::affected::Journal::default();
    repo.write("a.py", "one");
    repo.commit();
    let before = journal.changes(&repo.0, None);
    repo.write("a.py", "two");
    let middle = journal.changes(&repo.0, None);
    repo.write("a.py", "one");
    let after = journal.changes(&repo.0, before["revision"].as_str());
    assert_ne!(before["revision"], after["revision"]);
    assert!(after["sequence"].as_u64().unwrap() > middle["sequence"].as_u64().unwrap());
    assert_eq!(after["paths"], json!(["a.py"]));
}

#[test]
fn language_aba_between_scans_invalidates_tracked_and_dirty_inputs() {
    let repo = Repo::new();
    let journal = super::affected::Journal::default();
    repo.write("a.py", "one");
    repo.commit();
    for value in ["one", "two"] {
        repo.write("a.py", value);
        let before = journal.changes(&repo.0, None);
        std::thread::sleep(std::time::Duration::from_millis(10));
        repo.write("a.py", "transient");
        repo.write("a.py", value);
        let after = journal.changes(&repo.0, before["revision"].as_str());
        assert_ne!(before["revision"], after["revision"]);
        assert_eq!(after["paths"], json!(["a.py"]));
    }
}

#[test]
fn language_history_tracks_restores_commits_and_gaps() {
    let repo = Repo::new();
    let journal = super::affected::Journal::default();
    let changes = |since| journal.changes(&repo.0, since);
    repo.write("a.py", "one");
    repo.commit();
    repo.write("a.py", "two");
    let dirty = changes(None);
    let token = dirty["revision"].as_str().unwrap();
    assert_eq!(changes(Some(token))["paths"], json!([]));
    repo.git(&["restore", "a.py"]);
    let restored = changes(Some(token));
    assert_eq!(restored["paths"], json!(["a.py"]));
    repo.git(&["mv", "a.py", "b.py"]);
    repo.commit();
    let moved = changes(restored["revision"].as_str());
    assert_eq!(moved["paths"], json!(["a.py", "b.py"]));
    assert_eq!(changes(Some("lost"))["complete"], false);
    assert_eq!(changes(None)["paths"], json!([]));
}

#[test]
fn language_changes_respect_scope_and_keep_both_sides_of_moves() {
    let repo = Repo::new();
    let root = repo.0.join("project");
    fs::create_dir(&root).unwrap();
    repo.write("project/before.rs", "old");
    repo.write("project/deleted.rs", "obsolete");
    repo.write("outside.rs", "not shared");
    repo.commit();
    let clean = super::language_changes(&root);
    assert_eq!(clean["complete"], true);
    assert_eq!(clean["paths"], json!([]));
    repo.git(&["mv", "project/before.rs", "project/after.rs"]);
    fs::remove_file(root.join("deleted.rs")).unwrap();
    repo.write("outside.rs", "edited");
    repo.write("project/new name.rs", "untracked");
    let changed = super::language_changes(&root);
    assert_eq!(
        changed["paths"],
        json!(["after.rs", "before.rs", "deleted.rs", "new name.rs"])
    );
    assert_ne!(clean["revision"], changed["revision"]);
    assert_eq!(changed, super::language_changes(&root));
    repo.write("project/new name.rs", "changed again");
    assert_ne!(
        changed["revision"],
        super::language_changes(&root)["revision"]
    );
    vis_testkit::assert_schema(
        "extension-host",
        "language-affected_service",
        &json!({"payload":null,"result":changed}),
    );
}

#[test]
fn language_changes_widen_when_git_cannot_cover_the_tree() {
    let repo = Repo::new();
    repo.write(".gitmodules", "");
    assert_eq!(
        super::language_changes(&repo.0),
        json!({"complete":false,"revision":"","sequence":0,"paths":[]})
    );
}

fn view(paths: &[&str]) -> Value {
    json!({"revision": "journal", "files": paths.iter().map(|path| json!({"path":path})).collect::<Vec<_>>()})
}

fn revision(root: &Path) -> Value {
    let mut snapshot = view(&[]);
    apply(root, &json!({"action":"read"}), &mut snapshot).unwrap();
    snapshot["revision"].clone()
}

#[test]
fn repo_read_at_subdirectory_uses_relative_paths() {
    let repo = Repo::new();
    fs::create_dir(repo.0.join("src")).unwrap();
    repo.write("src/existing.txt", "old\n");
    repo.write("outside.txt", "old\n");
    repo.commit();
    repo.write("src/existing.txt", "new\n");
    repo.write("src/new.txt", "new file\n");
    repo.write("outside.txt", "new\n");
    let mut snapshot = view(&[]);
    apply(
        &repo.0.join("src"),
        &json!({"action":"read", "scope":"head"}),
        &mut snapshot,
    )
    .unwrap();
    let files = snapshot["files"].as_array().unwrap();
    assert_eq!(
        files
            .iter()
            .map(|file| file["path"].as_str().unwrap())
            .collect::<Vec<_>>(),
        ["existing.txt", "new.txt"]
    );
    assert_eq!(files[1]["added"], 1);
    assert!(files[1]["diff"].as_str().unwrap().contains("+new file"));
}

#[test]
fn commit_is_literal_and_keeps_unrelated_staged_changes() {
    let repo = Repo::new();
    repo.write("other.txt", "old\n");
    repo.commit();
    repo.write("other.txt", "staged\n");
    repo.git(&["add", "other.txt"]);
    repo.write("a[bc]", "selected\n");
    repo.write("ab", "not selected\n");
    let rev = revision(&repo.0);
    let mut snapshot = view(&["a[bc]"]);
    apply(
        &repo.0,
        &json!({"action":"commit", "revision":rev, "message":"Review commit"}),
        &mut snapshot,
    )
    .unwrap();
    assert_eq!(
        repo.git(&["diff-tree", "--no-commit-id", "--name-only", "-r", "HEAD"]),
        "a[bc]"
    );
    assert_eq!(repo.git(&["diff", "--cached", "--name-only"]), "other.txt");
}

#[test]
fn commit_refuses_old_git_revision_after_head_changes() {
    let repo = Repo::new();
    repo.write("file.txt", "old\n");
    repo.commit();
    repo.write("file.txt", "new\n");
    let rev = revision(&repo.0);
    repo.git(&["commit", "--allow-empty", "-m", "other session"]);
    let mut snapshot = view(&["file.txt"]);
    let error = apply(
        &repo.0,
        &json!({"action":"commit", "revision":rev, "message":"Must not commit"}),
        &mut snapshot,
    )
    .unwrap_err();
    assert!(error.contains("Refresh"));
    assert_eq!(repo.git(&["log", "-1", "--format=%s"]), "other session");
}

#[test]
fn config_include_and_filter_fail_closed() {
    let repo = Repo::new();
    repo.write("file.txt", "old\n");
    repo.commit();
    repo.git(&["config", "include.path", "missing-settings"]);
    assert!(
        apply(&repo.0, &json!({"scope":"head"}), &mut view(&[]))
            .unwrap_err()
            .contains("configuration")
    );
    repo.git(&["config", "--unset", "include.path"]);
    repo.git(&["config", "filter.review.clean", "false"]);
    assert!(
        apply(&repo.0, &json!({"scope":"head"}), &mut view(&[]))
            .unwrap_err()
            .contains("configuration")
    );
}

#[test]
fn configured_hook_and_fsmonitor_are_not_started() {
    let repo = Repo::new();
    repo.write("file.txt", "old\n");
    repo.commit();
    fs::create_dir(repo.0.join("hooks")).unwrap();
    for path in ["hooks/pre-commit", "monitor"] {
        repo.write(path, "#!/bin/sh\ntouch unexpected\nexit 1\n");
        fs::set_permissions(repo.0.join(path), fs::Permissions::from_mode(0o700)).unwrap();
    }
    repo.git(&["config", "core.hooksPath", "hooks"]);
    repo.git(&["config", "core.fsmonitor", "./monitor"]);
    repo.write("file.txt", "reviewed\n");
    let rev = revision(&repo.0);
    let mut snapshot = view(&["file.txt"]);
    apply(
        &repo.0,
        &json!({"action":"commit", "revision":rev, "message":"Review commit"}),
        &mut snapshot,
    )
    .unwrap();
    assert!(!repo.0.join("unexpected").exists());
}

#[test]
fn redirected_metadata_and_symlink_path_components_are_refused() {
    let repo = Repo::new();
    let other = Repo::new();
    other.write("outside.txt", "outside\n");
    symlink(&other.0, repo.0.join("link")).unwrap();
    assert!(!super::actions::is_file_path(&repo.0, "link/outside.txt"));
    symlink(other.0.join(".git/refs"), repo.0.join(".git/refs/redirect")).unwrap();
    assert!(
        apply(&repo.0, &json!({"scope":"head"}), &mut view(&[]))
            .unwrap_err()
            .contains("metadata")
    );
}

#[test]
fn linked_worktree_reads_its_own_head() {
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
    let mut snapshot = view(&[]);
    apply(&worktree, &json!({"scope":"head"}), &mut snapshot).unwrap();
    assert_eq!(snapshot["git"]["branch"], "linked-review");
}

#[test]
fn local_transport_is_refused_without_writing_the_remote() {
    let repo = Repo::new();
    let other = Repo::new();
    repo.write("local.txt", "local\n");
    repo.commit();
    repo.git(&["remote", "add", "origin", other.0.to_str().unwrap()]);
    let rev = revision(&repo.0);
    let error = apply(
        &repo.0,
        &json!({"action":"push_branch", "revision":rev, "branch":"review"}),
        &mut view(&[]),
    )
    .unwrap_err();
    assert!(error.contains("HTTPS or SSH"));
    assert!(other.git(&["for-each-ref", "refs/heads/"]).is_empty());
}
