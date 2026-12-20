use std::{
    fs,
    os::unix::fs::symlink,
    path::{Path, PathBuf},
};

use serde_json::{Value, json};

use super::{Step, apply, named_paths};

#[test]
fn volatile_state_is_not_checkpointed() {
    let ws = Workspace::new();
    let store = super::Store::open(&ws.home, &ws.root).unwrap();
    for path in [
        ".todos/issues.db",
        ".todos/command_usage.jsonl",
        "db.sqlite-wal",
        "nested/.cpcache/a",
        "nested/ops.db-journal",
        "x.sqlite3-shm",
        "app/__pycache__/a.pyc",
    ] {
        assert!(!store.allowed(path), "{path}");
    }
    for path in ["src/main.rs", "fixtures/example.sql", "db/schema.json"] {
        assert!(store.allowed(path));
    }
}

#[test]
fn unpublished_snapshots_leave_no_objects() {
    let ws = Workspace::new();
    ws.write("a", "unique");
    let store = super::Store::open(&ws.home, &ws.root).unwrap();
    let snapshot = store.snapshot(None).unwrap();
    let objects = ws.home.join("review/objects");
    assert_eq!(fs::read_dir(&objects).unwrap().count(), 0);
    fs::create_dir(ws.home.join("review/journals").join(store.key("s"))).unwrap();
    assert!(store.save("s", &super::Journal::new(snapshot)).is_err());
    assert_eq!(fs::read_dir(objects).unwrap().count(), 0);
}

#[test]
fn collection_protects_active_steps_history_and_unreadable_journals() {
    let ws = Workspace::new();
    ws.write("a", "baseline");
    let step = ws.step("s", None, "");
    let objects = ws.home.join("review/objects");
    let orphan = objects.join("a".repeat(64));
    fs::write(&orphan, "unused").unwrap();
    super::collect(&ws.home).unwrap();
    assert!(orphan.exists());
    ws.write("a", "intermediate");
    step.finish().unwrap();
    let step = ws.step("s", None, "");
    ws.write("a", "latest");
    // A concurrent fork can retain this descriptor until exec.
    let _inherited = step.store.clone_objects().unwrap();
    step.finish().unwrap();
    let invalid = ws.home.join("review/journals").join("b".repeat(64));
    fs::write(&invalid, "bad").unwrap();
    // A fork can also inherit the collector's exclusive lock on a failed scan.
    let root = ws.home.join("review");
    let review = fs::File::open(&root).unwrap();
    let pool = fs::File::open(&objects).unwrap();
    let _inherited_pool = pool.try_clone().unwrap();
    assert!(super::state::collect_pool(&root, &review, &pool).is_err());
    drop(pool);
    assert!(orphan.exists());
    fs::remove_file(invalid).unwrap();
    super::collect(&ws.home).unwrap();
    assert!(!orphan.exists());
    for value in ["baseline", "intermediate", "latest"] {
        let digest = vis_codec::etag::sha256_hex(value.as_bytes());
        assert_eq!(fs::read(objects.join(digest)).unwrap(), value.as_bytes());
    }
}

struct Workspace {
    temp: PathBuf,
    home: PathBuf,
    root: PathBuf,
}

impl Workspace {
    fn new() -> Self {
        let mut nonce = [0; 16];
        getrandom::fill(&mut nonce).unwrap();
        let temp =
            std::env::temp_dir().join(format!("vis-review-{:032x}", u128::from_ne_bytes(nonce)));
        fs::create_dir(&temp).unwrap();
        let root = temp.join("workspace");
        let home = temp.join("home");
        fs::create_dir(&root).unwrap();
        fs::create_dir(&home).unwrap();
        Self { temp, home, root }
    }

    fn write(&self, path: &str, text: &str) {
        fs::write(self.root.join(path), text).unwrap();
    }

    fn read(&self, path: &str) -> String {
        fs::read_to_string(self.root.join(path)).unwrap()
    }

    fn step(&self, sid: &str, leader: Option<&str>, source: &str) -> Step {
        Step::begin(
            &self.home,
            &self.root,
            sid.into(),
            leader.map(str::to_owned),
            "Block".into(),
            named_paths(source),
        )
        .unwrap()
    }

    fn view(&self, sid: &str, scope: &str) -> Value {
        self.request(sid, &json!({"action":"read", "scope":scope}))
            .unwrap()
    }

    fn request(&self, sid: &str, request: &Value) -> Result<Value, String> {
        apply(&self.home, &self.root, sid, request)
    }
}

impl Drop for Workspace {
    fn drop(&mut self) {
        drop(fs::remove_dir_all(&self.temp));
    }
}

fn paths(view: &Value) -> Vec<&str> {
    view["files"]
        .as_array()
        .unwrap()
        .iter()
        .map(|file| file["path"].as_str().unwrap())
        .collect()
}

#[test]
fn captures_block_patch_and_leader_but_not_idle_edits() {
    let ws = Workspace::new();
    ws.write("fix.txt", "old\n");
    let _ = ws.view("leader", "session");
    ws.write("idle.txt", "from the user\n");
    let block = ws.step("child", Some("leader"), "'fix.txt'");
    let patch = Step::patch("child", "fix.txt").unwrap().unwrap();
    ws.write("fix.txt", "new\n");
    patch.finish().unwrap();
    ws.write("other.txt", "from the child\n");
    block.finish().unwrap();
    let child = ws.view("child", "session");
    assert_eq!(paths(&child), ["fix.txt", "other.txt"]);
    assert_eq!(child["files"][0]["added"], 1);
    assert_eq!(child["files"][0]["removed"], 1);
    assert_eq!(child["checkpoints"][1]["label"], "Patch");
    let leader = ws.view("leader", "session");
    assert_eq!(paths(&leader), ["fix.txt", "other.txt"]);
    assert_eq!(leader["checkpoints"][2]["label"], "Changes of subagents");
    assert_eq!(
        paths(&ws.view("leader", "all")),
        ["fix.txt", "idle.txt", "other.txt"]
    );
}

#[test]
fn concurrent_steps_claim_unnamed_changes_once() {
    let ws = Workspace::new();
    let outer = ws.step("slow", None, "explicit.txt");
    let inner = ws.step("fast", None, "");
    ws.write("new.txt", "fast\n");
    ws.write("explicit.txt", "also fast\n");
    inner.finish().unwrap();
    ws.write("later.txt", "slow\n");
    outer.finish().unwrap();
    assert_eq!(
        paths(&ws.view("fast", "session")),
        ["explicit.txt", "new.txt"]
    );
    assert_eq!(
        paths(&ws.view("slow", "session")),
        ["explicit.txt", "later.txt"]
    );
    assert_eq!(
        paths(&ws.view("slow", "all")),
        ["explicit.txt", "later.txt", "new.txt"]
    );
}

#[test]
fn slow_snapshot_does_not_block_another_workspace() {
    use std::{sync::mpsc, thread, time::Duration};

    let (scanning_tx, scanning_rx) = mpsc::channel();
    let (release_tx, release_rx) = mpsc::channel();
    let (completed_tx, completed_rx) = mpsc::channel();
    thread::scope(|scope| {
        scope.spawn(move || {
            let ws = Workspace::new();
            super::state::BEFORE_SCAN.with(|hook| {
                hook.set(Some(Box::new(move || {
                    scanning_tx.send(()).unwrap();
                    let _ = release_rx.recv_timeout(Duration::from_secs(8));
                })));
            });
            let _ = ws.step("slow workspace", None, "").finish();
        });
        scanning_rx.recv_timeout(Duration::from_secs(5)).unwrap();
        scope.spawn(move || {
            let ws = Workspace::new();
            let step = ws.step("independent workspace", None, "");
            ws.write("new.txt", "independent change\n");
            step.finish().unwrap();
            assert_eq!(
                paths(&ws.view("independent workspace", "session")),
                ["new.txt"]
            );
            completed_tx.send(()).unwrap();
        });
        let completed = completed_rx.recv_timeout(Duration::from_secs(2));
        release_tx.send(()).unwrap();
        assert!(
            completed.is_ok(),
            "a snapshot stalled an independent workspace"
        );
    });
}

#[test]
fn expired_snapshot_leaves_the_saved_checkpoint_intact() {
    use std::{io::ErrorKind, time::Instant};

    let ws = Workspace::new();
    ws.write("file.txt", "before\n");
    let step = ws.step("session", None, "");
    ws.write("file.txt", "after\n");
    let store = super::Store::open(&ws.home, &ws.root).unwrap();
    let before = store.load("session").unwrap().unwrap().latest();
    let error = store.scan(Some(&before), Instant::now()).unwrap_err();
    assert_eq!(error.kind(), ErrorKind::TimedOut);
    assert_eq!(store.load("session").unwrap().unwrap().latest(), before);
    step.finish().unwrap();
    assert_eq!(paths(&ws.view("session", "session")), ["file.txt"]);
}

#[test]
fn undo_is_revision_checked_and_records_a_reversible_checkpoint() {
    let ws = Workspace::new();
    ws.write("fix", "old\n");
    let block = ws.step("s", None, "");
    ws.write("fix", "new\n");
    block.finish().unwrap();
    let view = ws.view("s", "session");
    let undo = |view: &Value, id| json!({"action":"undo_checkpoint", "scope":"session", "checkpoint":id, "revision":view["revision"]});
    let request = undo(&view, "1");
    let restored = ws.request("s", &request).unwrap();
    assert_eq!(ws.read("fix"), "old\n");
    assert!(paths(&restored).is_empty());
    assert!(ws.request("s", &request).is_err());
    let redone = ws.request("s", &undo(&restored, "2")).unwrap();
    assert_eq!(ws.read("fix"), "new\n");
    assert_eq!(paths(&redone), ["fix"]);
}

#[test]
fn undo_refuses_a_later_edit_and_never_follows_a_symlink() {
    let ws = Workspace::new();
    ws.write("fix", "old");
    let block = ws.step("s", None, "");
    ws.write("fix", "new");
    block.finish().unwrap();
    let outside = ws.temp.join("outside");
    fs::write(&outside, "secret").unwrap();
    let undo = || {
        let view = ws.view("s", "session");
        ws.request(
            "s",
            &json!({"action":"undo_checkpoint", "checkpoint":"1", "revision":view["revision"]}),
        )
        .unwrap()
    };
    ws.write("fix", "later");
    assert!(undo()["message"].is_string());
    assert_eq!(ws.read("fix"), "later");
    fs::remove_file(ws.root.join("fix")).unwrap();
    symlink(&outside, ws.root.join("fix")).unwrap();
    assert!(undo()["message"].is_string());
    assert_eq!(fs::read_to_string(outside).unwrap(), "secret");
    assert!(Path::new(&ws.root.join("fix")).is_symlink());
}

#[test]
fn diff_limits_context_and_counts_unterminated_lines() {
    let ws = Workspace::new();
    ws.write("x", "one\ntwo\nthree\nfour\nfive\nold");
    let block = ws.step("s", None, "");
    ws.write("x", "one\ntwo\nthree\nfour\nfive\nnew\n");
    block.finish().unwrap();
    let compact = ws.view("s", "session");
    let full = ws
        .request("s", &json!({"action":"read", "full":true}))
        .unwrap();
    let diff = |view: &Value| view["files"][0]["diff"].as_str().unwrap().to_owned();
    assert!(diff(&compact).contains("@@ -3,4 +3,4 @@"));
    assert!(diff(&compact).contains("-old\n\\ No newline at end of file\n+new\n"));
    assert!(!diff(&compact).contains(" one\n"));
    assert!(diff(&full).contains(" one\n"));
}

#[test]
fn git_ignores_untracked_files_but_keeps_tracked_files() {
    use std::process::Command;

    let ws = Workspace::new();
    let git = |args: &[&str]| {
        let output = Command::new("git")
            .env_remove("GIT_DIR")
            .env_remove("GIT_WORK_TREE")
            .current_dir(&ws.root)
            .args(args)
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
    };
    git(&["init", "-q"]);
    ws.write("tracked.log", "old\n");
    git(&["add", "--", "tracked.log"]);
    ws.write(".gitignore", "*.log\n");
    let block = ws.step("s", None, "");
    ws.write("tracked.log", "new\n");
    ws.write("scratch.log", "ignored\n");
    ws.write("notes.txt", "included\n");
    block.finish().unwrap();
    assert_eq!(
        paths(&ws.view("s", "session")),
        ["notes.txt", "tracked.log"]
    );
}

fn owners_of(
    ws: &Workspace,
    sessions: &[&str],
    paths: Option<&[&str]>,
    revision: Option<&str>,
) -> Value {
    let root = ws.root.to_str().unwrap().to_owned();
    let sessions: Vec<_> = sessions
        .iter()
        .map(|sid| ((*sid).to_owned(), root.clone()))
        .collect();
    let paths: Option<Vec<String>> =
        paths.map(|paths| paths.iter().map(|p| (*p).to_owned()).collect());
    super::owners(&ws.home, &ws.root, &sessions, paths.as_deref(), revision).unwrap()
}

fn rows(owners: &Value) -> Vec<(Option<&str>, &str, Vec<&str>)> {
    owners
        .as_array()
        .unwrap()
        .iter()
        .map(|row| {
            (
                row["session_id"].as_str(),
                row["source"].as_str().unwrap(),
                row["paths"]
                    .as_array()
                    .unwrap()
                    .iter()
                    .map(|p| p.as_str().unwrap())
                    .collect(),
            )
        })
        .collect()
}

#[test]
fn owners_name_the_session_that_changed_each_file_without_git() {
    let ws = Workspace::new();
    ws.write("a.txt", "a\n");
    ws.write("b.txt", "b\n");
    let first = ws.step("first", None, "a.txt");
    ws.write("a.txt", "first\n");
    first.finish().unwrap();
    // Steps record milliseconds: keep the second one strictly later.
    std::thread::sleep(std::time::Duration::from_millis(5));
    let second = ws.step("second", None, "b.txt");
    ws.write("b.txt", "second\n");
    second.finish().unwrap();
    let owners = owners_of(
        &ws,
        &["first", "second"],
        Some(&["a.txt", "./b.txt", "c.txt"]),
        None,
    );
    assert_eq!(
        rows(&owners),
        [
            (Some("second"), "journal", vec!["b.txt"]),
            (Some("first"), "journal", vec!["a.txt"]),
            (None, "unknown", vec!["c.txt"]),
        ]
    );
    assert_eq!(owners[0]["confidence"], 0.9);
    assert!(
        owners[0]["last_change_at"].as_i64().unwrap()
            >= owners[1]["last_change_at"].as_i64().unwrap()
    );
    assert_eq!(
        rows(&owners_of(&ws, &["first", "second"], None, None)).len(),
        2
    );
    // A session outside the given scope is never named.
    assert_eq!(
        rows(&owners_of(&ws, &["first"], Some(&["b.txt"]), None)),
        [(None, "unknown", vec!["b.txt"])]
    );
    ws.write("a.txt", "the user\n");
    let later = owners_of(&ws, &["first"], Some(&["a.txt"]), None);
    assert_eq!(later[0]["confidence"], 0.5);
}

#[test]
fn owners_find_uncommitted_changes_and_read_git_signals() {
    use std::process::Command;

    let ws = Workspace::new();
    let git = |args: &[&str]| {
        let output = Command::new("git")
            .env_remove("GIT_DIR")
            .env_remove("GIT_WORK_TREE")
            .current_dir(&ws.root)
            .args(["-c", "user.name=Vis", "-c", "user.email=vis@example.com"])
            .args(args)
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
    };
    git(&["init", "-q"]);
    ws.write("kept.txt", "old\n");
    ws.write("done.txt", "old\n");
    git(&["add", "--", "kept.txt", "done.txt"]);
    git(&["commit", "-q", "-m", "init"]);
    let edit = ws.step("editor", None, "kept.txt done.txt");
    ws.write("kept.txt", "uncommitted\n");
    ws.write("done.txt", "committed\n");
    edit.finish().unwrap();
    git(&["add", "--", "done.txt"]);
    git(&["commit", "-q", "-m", "fix: done\n\nVis-Session: committer"]);
    ws.write("loose.txt", "nobody\n");
    let owners = owners_of(&ws, &["editor", "committer"], None, None);
    assert_eq!(
        rows(&owners),
        [
            (Some("editor"), "journal", vec!["done.txt", "kept.txt"]),
            (Some("editor"), "revision", vec!["done.txt"]),
            (Some("committer"), "metadata", vec!["done.txt"]),
            (None, "unknown", vec!["loose.txt"]),
        ]
    );
    let before = owners_of(
        &ws,
        &["editor", "committer"],
        Some(&["done.txt"]),
        Some("HEAD~1"),
    );
    assert!(
        rows(&before)
            .iter()
            .all(|(_, source, _)| *source == "journal")
    );
    let root = ws.root.to_str().unwrap().to_owned();
    assert!(
        super::owners(
            &ws.home,
            &ws.root,
            &[("editor".into(), root)],
            None,
            Some("missing")
        )
        .unwrap_err()
        .contains("Unknown Git revision")
    );
}

#[test]
fn stamps_reuse_a_parent_and_recheck_each_file() {
    let ws = Workspace::new();
    let dir = ws.root.join("items");
    fs::create_dir(&dir).unwrap();
    fs::write(dir.join("a"), "one").unwrap();
    fs::write(dir.join("b"), "two").unwrap();
    symlink("a", dir.join("link")).unwrap();
    let mut stamp = super::file_stamps(&ws.root.canonicalize().unwrap()).unwrap();
    let a = stamp("items/a").unwrap();
    assert_ne!(a, stamp("items/b").unwrap());
    assert!(stamp("items/link").is_err());
    assert!(stamp("../items/a").is_err());
    assert!(stamp("missing/file").is_err());
    fs::write(dir.join("a"), "changed").unwrap();
    assert_ne!(a, stamp("items/a").unwrap());
}

#[test]
fn journal_decode_reads_in_blocks() {
    struct Source(std::io::Cursor<Vec<u8>>, usize);
    impl std::io::Read for Source {
        fn read(&mut self, buf: &mut [u8]) -> std::io::Result<usize> {
            self.1 += 1;
            self.0.read(buf)
        }
    }
    let mut bytes = vec![b' '; 32 * 1024];
    bytes.extend_from_slice(br#"{"baseline":{},"steps":[]}"#);
    let mut source = Source(std::io::Cursor::new(bytes), 0);
    let journal = super::state::read_journal(&mut source).unwrap();
    assert!(journal.steps.is_empty());
    assert!(source.1 < 64, "{} reads", source.1);
}
