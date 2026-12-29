use super::*;
use std::io::Read;
use std::process::{Command, Stdio};
use std::thread;
use std::time::{Duration, Instant};
use vis_store::{NewSession, NewTurn, RestoreSnapshot, SessionStore as _, TurnStore as _};
use vis_store_sqlite::SqliteStore;

struct Root(PathBuf);
impl Drop for Root {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn test_root() -> Root {
    let home = std::env::temp_dir().join(id().unwrap());
    fs::DirBuilder::new().mode(0o700).create(&home).unwrap();
    Root(home)
}

fn session(db: &SqliteStore) -> (CheckpointIdentity, String) {
    let session = db
        .session_create(&NewSession {
            root: "/work".into(),
            runtime_id: Some("toy".into()),
            ..Default::default()
        })
        .unwrap();
    let turn = db
        .turn_create(&NewTurn {
            session_id: session.clone(),
            user_request: Some("Saved request".into()),
            ..Default::default()
        })
        .unwrap();
    (
        CheckpointIdentity {
            owner: "local".into(),
            runtime: "toy".into(),
            session,
        },
        turn,
    )
}

fn codec() -> CheckpointCodec {
    CheckpointCodec {
        id: "toy-data".into(),
        version: 1,
    }
}

fn approved() -> ApprovedCodec {
    ApprovedCodec {
        runtime: "toy".into(),
        codec: codec(),
    }
}

fn capture_bytes(sink: &mut (dyn Write + Send)) -> io::Result<Report> {
    sink.write_all(b"tagged data")?;
    sink.flush()?;
    Ok(Report {
        bytes: 11,
        sha256: vis_codec::etag::sha256_hex(b"tagged data"),
        omissions: vec![],
    })
}

#[tokio::test]
async fn old_checkpoint_does_not_block_the_transcript_or_peer() {
    use vis_gateway_core::store::{ForkOutcome, Store};

    let home = test_root();
    let db = SqliteStore::open(&home.0).unwrap();
    let (key, turn) = session(&db);
    let old = home
        .0
        .join("sandbox")
        .join(&key.session)
        .with_extension("py.snapshot");
    fs::create_dir_all(old.parent().unwrap()).unwrap();
    fs::write(&old, b"unreadable old checkpoint").unwrap();
    let (store, opened, worker) =
        NativeStore::start(home.0.to_string_lossy().into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let mut generation = Generation::claim(&store, &home.0, key.clone(), approved())
        .await
        .unwrap();
    generation
        .restore(false, |_, _| panic!("Old state must not reach the peer"))
        .await
        .unwrap();
    let fork = store
        .session_fork(key.session.clone(), Some(turn))
        .await
        .unwrap();
    let ForkOutcome::Created(fork) = fork else {
        panic!("Old state blocked the fork: {fork:?}");
    };
    for sid in [&key.session, &fork.session.id] {
        let history = db.session_turns(sid).unwrap();
        assert_eq!(history.len(), 1);
        assert_eq!(history[0].user_request.as_deref(), Some("Saved request"));
    }
    assert!(
        old.is_file(),
        "The old checkpoint is ignored, not read or moved"
    );
    drop(generation);
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn generation_captures_only_settled_state_and_restore_is_one_shot() {
    let home = test_root();
    let (key, turn) = session(&SqliteStore::open(&home.0).unwrap());
    let (store, opened, worker) =
        NativeStore::start(home.0.to_string_lossy().into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let mut generation = Generation::claim(&store, &home.0, key.clone(), approved())
        .await
        .unwrap();
    assert!(generation.before_eval().is_err());
    assert!(
        generation
            .capture(&store, turn.clone(), None, |_| panic!(
                "capture before a settled eval"
            ))
            .await
            .is_err()
    );
    generation
        .restore(false, |_, _| panic!("there is no checkpoint yet"))
        .await
        .unwrap();
    generation.before_eval().unwrap();
    generation.settled(true).unwrap();
    assert!(generation.before_eval().is_err());
    generation
        .capture(&store, turn.clone(), None, capture_bytes)
        .await
        .unwrap();
    generation.before_eval().unwrap();
    generation.settled(true).unwrap();
    assert!(
        generation
            .capture(&store, turn, None, |sink| {
                sink.write_all(b"unsaved progress")?;
                Err(io::Error::other("capture failed after writing"))
            })
            .await
            .is_err()
    );
    generation.before_eval().unwrap();
    generation.settled(false).unwrap();
    assert!(generation.before_eval().is_err());
    drop(generation);
    let mut fresh = Generation::claim(&store, &home.0, key, approved())
        .await
        .unwrap();
    fresh
        .restore(true, |mut file, row| {
            let mut bytes = [0; 11];
            file.read_exact(&mut bytes)?;
            assert_eq!(&bytes, b"tagged data");
            assert_eq!(row.bytes, 11);
            assert_eq!(row.codec, codec());
            Ok(())
        })
        .await
        .unwrap();
    assert!(
        fresh
            .restore(true, |_, _| panic!("restore was already attempted"))
            .await
            .is_err()
    );
    fresh.before_eval().unwrap();
    fresh.settled(false).unwrap();
    assert!(fresh.before_eval().is_err());
    drop(fresh);
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn checkpoint_artifacts_stay_bounded_across_captures() {
    let home = test_root();
    let (key, turn) = session(&SqliteStore::open(&home.0).unwrap());
    let (store, opened, worker) =
        NativeStore::start(home.0.to_string_lossy().into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    for _ in 0..2 {
        let mut generation = Generation::claim(&store, &home.0, key.clone(), approved())
            .await
            .unwrap();
        generation.restore(false, |_, _| Ok(())).await.unwrap();
        for _ in 0..10 {
            generation.before_eval().unwrap();
            generation.settled(true).unwrap();
            generation
                .capture(&store, turn.clone(), None, capture_bytes)
                .await
                .unwrap();
        }
        assert_eq!(fs::read_dir(&generation.dir).unwrap().count(), 1);
    }
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn unchanged_capture_requires_a_verified_head_and_the_same_writer() {
    let home = test_root();
    let (key, turn) = session(&SqliteStore::open(&home.0).unwrap());
    let (store, opened, worker) =
        NativeStore::start(home.0.to_string_lossy().into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let mut generation = Generation::claim(&store, &home.0, key.clone(), approved())
        .await
        .unwrap();
    generation.restore(false, |_, _| Ok(())).await.unwrap();
    async fn save(
        g: &mut Generation,
        store: &NativeStore,
        turn: &str,
    ) -> io::Result<RuntimeCheckpoint> {
        g.before_eval()?;
        g.settled(true)?;
        g.capture(store, turn.into(), None, capture_bytes).await?;
        Ok(g.current.clone().unwrap())
    }
    let original = save(&mut generation, &store, &turn).await.unwrap();
    assert_eq!(
        save(&mut generation, &store, &turn).await.unwrap(),
        original
    );
    fs::remove_file(generation.dir.join(&original.artifact)).unwrap();
    let repaired = save(&mut generation, &store, &turn).await.unwrap();
    assert_ne!(original.artifact, repaired.artifact);
    let manual = save(&mut generation, &store, "").await.unwrap();
    assert_ne!(manual.artifact, repaired.artifact);
    store
        .claim_runtime_checkpoint(key, "replacement".into())
        .await
        .unwrap()
        .unwrap();
    assert!(save(&mut generation, &store, "").await.is_err());
    assert!(open_verified(&generation.dir, &manual).is_ok());
    drop(generation);
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn cancelled_capture_discards_the_stage_without_retiring_a_responsive_peer() {
    let home = test_root();
    let (key, turn) = session(&SqliteStore::open(&home.0).unwrap());
    let (store, opened, worker) =
        NativeStore::start(home.0.to_string_lossy().into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let mut generation = Generation::claim(&store, &home.0, key, approved())
        .await
        .unwrap();
    generation.restore(false, |_, _| Ok(())).await.unwrap();
    generation.before_eval().unwrap();
    generation.settled(true).unwrap();
    generation
        .capture(&store, turn.clone(), None, capture_bytes)
        .await
        .unwrap();
    let head = generation.current.clone().unwrap();
    generation.before_eval().unwrap();
    generation.settled(true).unwrap();
    let signal = Notify::new();
    signal.notify_one();
    let interrupt = CaptureInterrupt {
        signal: &signal,
        abort: &|| panic!("the peer settled before the grace period ended"),
    };
    let error = generation
        .capture(&store, turn, Some(interrupt), capture_bytes)
        .await
        .unwrap_err();
    assert_eq!(error.kind(), io::ErrorKind::Interrupted);
    assert_eq!(generation.current.as_ref(), Some(&head));
    assert_eq!(fs::read_dir(&generation.dir).unwrap().count(), 1);
    assert!(generation.before_eval().is_ok());
    drop(generation);
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn rejected_publication_discards_only_the_staged_artifact() {
    let home = test_root();
    let (key, turn) = session(&SqliteStore::open(&home.0).unwrap());
    let (store, opened, worker) =
        NativeStore::start(home.0.to_string_lossy().into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let mut generation = Generation::claim(&store, &home.0, key, approved())
        .await
        .unwrap();
    generation.restore(false, |_, _| Ok(())).await.unwrap();
    generation.before_eval().unwrap();
    generation.settled(true).unwrap();
    generation
        .capture(&store, turn, None, capture_bytes)
        .await
        .unwrap();
    let head = generation.current.clone().unwrap();
    for _ in 0..3 {
        generation.before_eval().unwrap();
        generation.settled(true).unwrap();
        assert!(
            generation
                .capture(&store, id().unwrap(), None, capture_bytes)
                .await
                .is_err()
        );
        assert_eq!(generation.current.as_ref(), Some(&head));
        assert_eq!(fs::read_dir(&generation.dir).unwrap().count(), 1);
        assert!(open_verified(&generation.dir, &head).is_ok());
    }
    let row = generation
        .row(head.turn.clone(), CheckpointProvenance::LocalCapture)
        .unwrap();
    let (mut row, _) = stage(&generation.dir, row, None, capture_bytes).unwrap();
    row.sha256 = "rejected by SQLite".into();
    let pending = PendingCheckpoint {
        dir: generation.dir.clone(),
        row,
        discard_on_drop: true,
    };
    let error = generation.publish(&store, pending).await.unwrap_err();
    assert!(
        error.to_string().contains("Cannot publish checkpoint:"),
        "{error}"
    );
    assert_eq!(generation.current.as_ref(), Some(&head));
    assert_eq!(fs::read_dir(&generation.dir).unwrap().count(), 1);
    assert!(open_verified(&generation.dir, &head).is_ok());
    drop(generation);
    drop(store);
    worker.join().unwrap();
}

#[test]
fn checkpoint_spills_without_losing_the_prefix() {
    let home = test_root();
    let target = home.0.join("checkpoint");
    let mut stage = Stage {
        path: &target,
        bytes: Vec::new(),
        output: None,
    };
    let prefix = vec![3; BUFFER_BYTES];
    stage.write_all(&prefix).unwrap();
    stage.flush().unwrap();
    assert!(stage.output.is_none());
    stage.write_all(b"more").unwrap();
    stage.write_all(b" data").unwrap();
    let (temp, file) = stage.output.unwrap();
    drop(file);
    let bytes = fs::read(&temp.0).unwrap();
    assert_eq!(
        bytes.split_at(BUFFER_BYTES),
        (prefix.as_slice(), b"more data".as_slice())
    );
}

#[test]
fn checkpoint_rejects_bad_seals_oversized_writes_and_wrong_codec() {
    let home = test_root();
    let (key, turn) = session(&SqliteStore::memory().unwrap());
    let dir = artifact_dir(&home.0, &key.session).unwrap();
    let row = || RuntimeCheckpoint {
        identity: key.clone(),
        turn: turn.clone(),
        generation: "one".into(),
        codec: codec(),
        bytes: 0,
        sha256: String::new(),
        artifact: id().unwrap(),
        provenance: CheckpointProvenance::LocalCapture,
    };
    assert!(
        stage(&dir, row(), None, |sink| {
            let mut report = capture_bytes(sink)?;
            report.sha256 = "a".repeat(64);
            Ok(report)
        })
        .is_err()
    );
    let (_unused, mut file) = temp(&dir.join("oversize")).unwrap();
    let mut sink = Sealing {
        file: &mut file,
        hash: Default::default(),
        len: u64::from(STATE_BYTES),
    };
    assert!(sink.write_all(b"x").is_err());
    assert_eq!(file.metadata().unwrap().len(), 0);
    assert!(
        validate_omissions(&[Omission {
            name: "value".into(),
            reason: "\n".repeat(32 * 1024)
        }])
        .is_err()
    );
    let mut invalid = approved();
    invalid.codec.version = 0;
    assert!(approve_codec(&key, &invalid).is_err());
    let (row, _) = stage(&dir, row(), None, capture_bytes).unwrap();
    let path = dir.join(&row.artifact);
    #[cfg(unix)]
    fs::set_permissions(&path, fs::Permissions::from_mode(0o600)).unwrap();
    fs::write(&path, b"other bytes").unwrap();
    #[cfg(unix)]
    fs::set_permissions(&path, fs::Permissions::from_mode(0o400)).unwrap();
    assert!(open_verified(&dir, &row).is_err());
    fs::remove_file(path).unwrap();
    assert!(open_verified(&dir, &row).is_err());
}

#[test]
fn crash_after_artifact_before_checkpoint_row() {
    const STAGE_ROOT: &str = "VIS_TEST_CHECKPOINT_CRASH_ROOT";
    const SESSION: &str = "VIS_TEST_CHECKPOINT_CRASH_SESSION";
    if let Some(home) = std::env::var_os(STAGE_ROOT) {
        let home = PathBuf::from(home);
        let key = CheckpointIdentity {
            owner: "local".into(),
            runtime: "toy".into(),
            session: std::env::var(SESSION).unwrap(),
        };
        let dir = artifact_dir(&home, &key.session).unwrap();
        let row = RuntimeCheckpoint {
            identity: key,
            turn: "unused".into(),
            generation: "crash".into(),
            codec: codec(),
            bytes: 0,
            sha256: String::new(),
            artifact: id().unwrap(),
            provenance: CheckpointProvenance::LocalConversion,
        };
        let (row, _) = stage(&dir, row, None, capture_bytes).unwrap();
        let ready = home.join("ready");
        let staged = ready.with_extension("tmp");
        fs::write(&staged, row.artifact).unwrap();
        fs::rename(staged, ready).unwrap();
        loop {
            thread::park();
        }
    }
    let home = test_root();
    let db = SqliteStore::open(&home.0).unwrap();
    let (key, turn) = session(&db);
    let dir = artifact_dir(&home.0, &key.session).unwrap();
    db.session_claim_checkpoint(&key, "before")
        .unwrap()
        .unwrap();
    let (row, _) = stage(
        &dir,
        RuntimeCheckpoint {
            identity: key.clone(),
            turn,
            generation: "before".into(),
            codec: codec(),
            bytes: 0,
            sha256: String::new(),
            artifact: id().unwrap(),
            provenance: CheckpointProvenance::LocalCapture,
        },
        None,
        capture_bytes,
    )
    .unwrap();
    assert!(db.session_commit_checkpoint(None, &row).unwrap().is_some());
    drop(db);
    // Select just this test in the child, then kill it after the stage is durable.
    let mut child = Command::new(std::env::current_exe().unwrap())
        .arg("crash_after_artifact_before_checkpoint_row")
        .env(STAGE_ROOT, &home.0)
        .env(SESSION, &key.session)
        .stdout(Stdio::null())
        .spawn()
        .unwrap();
    let start = Instant::now();
    let ready = home.0.join("ready");
    while !ready.exists() && start.elapsed() < Duration::from_secs(10) {
        assert!(
            child.try_wait().unwrap().is_none(),
            "crash child exited before sealing"
        );
        thread::sleep(Duration::from_millis(10));
    }
    child.kill().unwrap();
    assert!(!child.wait().unwrap().success());
    let orphan = dir.join(fs::read_to_string(ready).unwrap());
    assert!(orphan.is_file());
    // Leave a stage as if the gateway crashed before sealing it.
    let partial = dir.join(format!(".state-{}", id().unwrap()));
    fs::write(&partial, b"unfinished").unwrap();
    let db = SqliteStore::open(&home.0).unwrap();
    let active = open_lock(&dir.with_extension("migration.lock")).unwrap();
    active.lock().unwrap();
    reap_startup(&home.0, &db).unwrap();
    assert!(orphan.is_file(), "startup must skip an active writer");
    drop(active);
    drop(db);
    let (store, opened, worker) =
        NativeStore::start(home.0.to_string_lossy().into(), home.0.clone()).unwrap();
    opened.blocking_recv().unwrap().unwrap();
    assert!(!orphan.exists());
    assert!(!partial.exists());
    assert!(dir.join(&row.artifact).is_file());
    drop(store);
    worker.join().unwrap();
    let db = SqliteStore::open(&home.0).unwrap();
    assert_eq!(
        db.session_get(&key.session).unwrap().unwrap().runtime_id,
        key.runtime
    );
    let head = db
        .session_claim_checkpoint(&key, "reopen")
        .unwrap()
        .unwrap();
    assert_eq!(head.current, Some(row));
}

#[test]
fn snapshot_cannot_export_or_import_checkpoint_state() {
    let db = SqliteStore::memory().unwrap();
    let (key, turn) = session(&db);
    db.session_claim_checkpoint(&key, "one").unwrap().unwrap();
    let row = RuntimeCheckpoint {
        identity: key.clone(),
        turn,
        generation: "one".into(),
        codec: codec(),
        bytes: 11,
        sha256: "a".repeat(64),
        artifact: "must-not-export".into(),
        provenance: CheckpointProvenance::LocalCapture,
    };
    assert!(db.session_commit_checkpoint(None, &row).unwrap().is_some());
    let mut tree = db.snapshot_tree(&key.session, 1024).unwrap().unwrap();
    assert!(!format!("{tree:?}").contains(&row.artifact));
    let soul = &mut tree.sessions[0].soul;
    soul.insert("runtime_artifact_digest".into(), "must-not-import".into());
    let source = serde_json::json!({"artifact":row.artifact,"source":"not executed"});
    soul.insert("checkpoint".into(), source);
    let (session, _) = db
        .restore_snapshot(
            tree,
            &RestoreSnapshot {
                root: "/new".into(),
                sha256: "b".repeat(64),
                space_id: None,
                key: None,
                is_atif: false,
            },
        )
        .unwrap();
    assert_eq!(
        db.session_get(&session).unwrap().unwrap().runtime_id,
        key.runtime
    );
    let destination = CheckpointIdentity { session, ..key };
    let head = db
        .session_claim_checkpoint(&destination, "new")
        .unwrap()
        .unwrap();
    assert!(head.current.is_none());
    assert!(!head.local_origin);
}
