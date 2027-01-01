use super::*;
use std::fs;
use std::path::PathBuf;
use vis_store::{
    CheckpointId, NewSession, NewTurn, RestoreSnapshot, SessionStore as _, TurnStore as _,
};
use vis_store_sqlite::SqliteStore;

struct Root(PathBuf);
impl Drop for Root {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn test_root() -> Root {
    let home = std::env::temp_dir().join(NativeRandom.uuid().unwrap());
    fs::create_dir(&home).unwrap();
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

async fn opened(home: &Root) -> (NativeStore, std::thread::JoinHandle<()>) {
    let (store, opened, worker) =
        NativeStore::start(home.0.to_string_lossy().into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    (store, worker)
}

async fn claimed(store: &NativeStore, home: &Root, key: &CheckpointIdentity) -> Generation {
    Generation::claim(store, &home.0, key.clone(), approved())
        .await
        .unwrap()
}

/// Run a block that leaves `state`, and save it.
async fn save(
    generation: &mut Generation,
    store: &NativeStore,
    turn: &str,
    state: &'static [u8],
) -> io::Result<RuntimeCheckpoint> {
    generation.before_eval()?;
    generation.settled(true)?;
    let sent = move |sink: &mut (dyn Write + Send)| {
        // A line can arrive in pieces, and a piece can have many lines.
        state
            .chunks(5)
            .try_for_each(|piece| sink.write_all(piece))?;
        Ok(vec![])
    };
    generation.capture(store, turn.into(), None, sent).await?;
    Ok(generation.current.clone().unwrap())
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
    let (store, worker) = opened(&home).await;
    let mut generation = claimed(&store, &home, &key).await;
    generation
        .restore(&store, |_| panic!("Old state must not reach the peer"))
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
    let (store, worker) = opened(&home).await;
    let mut generation = claimed(&store, &home, &key).await;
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
        .restore(&store, |_| panic!("there is no checkpoint yet"))
        .await
        .unwrap();
    generation.before_eval().unwrap();
    generation.settled(true).unwrap();
    assert!(generation.before_eval().is_err());
    generation
        .capture(&store, turn.clone(), None, |sink| {
            sink.write_all(b"tagged data")?;
            Ok(vec![])
        })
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
    let mut fresh = claimed(&store, &home, &key).await;
    let (seen, restored) = std::sync::mpsc::channel();
    fresh
        .restore(&store, move |state| {
            seen.send(state.to_vec()).map_err(io::Error::other)
        })
        .await
        .unwrap();
    assert_eq!(restored.recv().unwrap(), b"tagged data");
    assert!(
        fresh
            .restore(&store, |_| panic!("restore was already attempted"))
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
async fn a_step_stores_only_the_lines_that_it_changed() {
    let home = test_root();
    let (key, turn) = session(&SqliteStore::open(&home.0).unwrap());
    let (store, worker) = opened(&home).await;
    let mut generation = claimed(&store, &home, &key).await;
    generation.restore(&store, |_| Ok(())).await.unwrap();
    let first = save(&mut generation, &store, &turn, b"head\none\nlong value\n")
        .await
        .unwrap();
    let same = save(&mut generation, &store, &turn, b"head\none\nlong value\n")
        .await
        .unwrap();
    assert_eq!(same, first, "The same state of a turn adds nothing");
    let next = save(
        &mut generation,
        &store,
        &turn,
        b"head\ntwo\nlong value\nnew",
    )
    .await
    .unwrap();
    assert_ne!(next.id, first.id);
    assert_eq!(next.lines.len(), 4);
    assert_eq!(
        [next.lines[0], next.lines[2]],
        [first.lines[0], first.lines[2]]
    );
    let manual = save(&mut generation, &store, "", b"head\ntwo\nlong value\nnew")
        .await
        .unwrap();
    assert_ne!(manual.id, next.id, "A manual block has a state of its own");
    assert_eq!(manual.lines, next.lines);
    drop(generation);

    let mut fresh = claimed(&store, &home, &key).await;
    fresh
        .restore(&store, |state| {
            assert_eq!(state, b"head\ntwo\nlong value\nnew");
            Ok(())
        })
        .await
        .unwrap();
    let after = save(&mut fresh, &store, &turn, b"head\nthree\nlong value\nnew")
        .await
        .unwrap();
    assert_eq!(
        [after.lines[0], after.lines[2], after.lines[3]],
        [next.lines[0], next.lines[2], next.lines[3]],
        "A new worker sends all lines, but the store has them"
    );
    drop(fresh);
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn a_replaced_or_unknown_writer_saves_nothing() {
    let home = test_root();
    let (key, turn) = session(&SqliteStore::open(&home.0).unwrap());
    let (store, worker) = opened(&home).await;
    let mut generation = claimed(&store, &home, &key).await;
    generation.restore(&store, |_| Ok(())).await.unwrap();
    let head = save(&mut generation, &store, &turn, b"saved\n")
        .await
        .unwrap();
    let unknown = NativeRandom.uuid().unwrap();
    for _ in 0..3 {
        assert!(
            save(&mut generation, &store, &unknown, b"of no turn\n")
                .await
                .is_err()
        );
        assert_eq!(generation.current.as_ref(), Some(&head));
    }
    let replaced = store
        .claim_runtime_checkpoint(key, "replacement".into())
        .await
        .unwrap()
        .unwrap();
    assert_eq!(replaced.current, Some(head));
    let error = save(&mut generation, &store, &turn, b"late\n")
        .await
        .unwrap_err();
    assert!(error.to_string().contains("lost its session"), "{error}");
    drop(generation);
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn cancelled_capture_keeps_the_saved_state_and_a_responsive_peer() {
    let home = test_root();
    let (key, turn) = session(&SqliteStore::open(&home.0).unwrap());
    let (store, worker) = opened(&home).await;
    let mut generation = claimed(&store, &home, &key).await;
    generation.restore(&store, |_| Ok(())).await.unwrap();
    let head = save(&mut generation, &store, &turn, b"saved\n")
        .await
        .unwrap();
    generation.before_eval().unwrap();
    generation.settled(true).unwrap();
    let signal = Notify::new();
    signal.notify_one();
    let interrupt = CaptureInterrupt {
        signal: &signal,
        abort: &|| panic!("the peer settled before the grace period ended"),
    };
    let error = generation
        .capture(&store, turn, Some(interrupt), |sink| {
            sink.write_all(b"cancelled\n")?;
            Ok(vec![])
        })
        .await
        .unwrap_err();
    assert_eq!(error.kind(), io::ErrorKind::Interrupted);
    assert_eq!(generation.current.as_ref(), Some(&head));
    assert!(generation.before_eval().is_ok());
    drop(generation);
    drop(store);
    worker.join().unwrap();
}

#[test]
fn a_long_value_that_grows_stores_only_its_end() {
    let rows = |state: &[u8], saved: HashMap<LineHash, LineId>, piece: usize| {
        let mut cutter = Cutter {
            saved,
            ..Cutter::default()
        };
        let mut pieces = state.chunks(piece);
        pieces
            .try_for_each(|piece| cutter.write_all(piece))
            .unwrap();
        cutter.finish().unwrap()
    };
    let mut state: Vec<u8> = b"head\n".into();
    state.extend((0..ROW_BYTES * 5 / 2).map(|at| b'a' + u8::try_from(at % 23).unwrap()));
    let (lines, hashes) = rows(&state, HashMap::new(), 64 * 1024);
    assert_eq!(lines.len(), 4);
    for piece in [1000, ROW_BYTES, state.len()] {
        assert_eq!(rows(&state, HashMap::new(), piece).1, hashes);
    }
    let frames: Vec<_> = lines
        .into_iter()
        .filter_map(|line| match line {
            CapturedLine::New(frame) => Some(frame),
            CapturedLine::Kept(_) => None,
        })
        .collect();
    assert_eq!(unpack(frames).unwrap(), (state.clone(), hashes.clone()));
    let saved = hashes.into_iter().zip((1..).map(LineId)).collect();
    state.extend_from_slice(b" and more\n");
    let (grown, _) = rows(&state, saved, 64 * 1024);
    let kept = |line: &CapturedLine| matches!(line, CapturedLine::Kept(_));
    assert!(grown[..3].iter().all(kept) && !kept(&grown[3]) && grown.len() == 4);
}

#[test]
fn a_state_has_a_limit_both_ways() {
    let mut cutter = Cutter {
        bytes: STATE_LIMIT,
        ..Cutter::default()
    };
    assert!(cutter.write_all(b"x").is_err());
    assert!(cutter.finish().unwrap().0.is_empty());
    let frame = compression::compress(&vec![0; STATE_LIMIT / 2 + 1]).unwrap();
    assert!(unpack(vec![frame.clone()]).is_ok());
    assert!(unpack(vec![frame.clone(), frame]).is_err());
    // The code of a session can send many short lines.
    let mut cutter = Cutter::default();
    cutter.write_all(&vec![b'\n'; MAX_ROWS]).unwrap();
    assert!(cutter.write_all(b"\n").is_err());
}

#[test]
fn a_damaged_line_or_another_codec_does_not_reach_the_peer() {
    let (key, _) = session(&SqliteStore::memory().unwrap());
    let mut frame = compression::compress(b"a saved line that is long enough\n").unwrap();
    let middle = frame.len() / 2;
    frame[middle] ^= 1;
    assert!(unpack(vec![frame]).is_err());
    let mut invalid = approved();
    invalid.codec.version = 0;
    assert!(approve_codec(&key, &invalid).is_err());
}

#[test]
fn snapshot_cannot_export_or_import_checkpoint_state() {
    const PRIVATE: &[u8] = b"must-not-export";
    let db = SqliteStore::memory().unwrap();
    let (key, turn) = session(&db);
    db.session_claim_checkpoint(&key, "one").unwrap().unwrap();
    let new = NewCheckpoint {
        identity: key.clone(),
        turn,
        generation: "one".into(),
        codec: codec(),
        lines: vec![CapturedLine::New(PRIVATE.into())],
    };
    let saved = db.session_commit_checkpoint(None, &new).unwrap().unwrap();
    assert_eq!(saved.id, CheckpointId(1));
    let mut tree = db.snapshot_tree(&key.session, 1024).unwrap().unwrap();
    let text = format!("{tree:?}");
    assert!(!text.contains("must-not-export") && !text.contains(&format!("{PRIVATE:?}")));
    let soul = &mut tree.sessions[0].soul;
    soul.insert("runtime_artifact_digest".into(), "must-not-import".into());
    let source = serde_json::json!({"line_ids":[1],"source":"not executed"});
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
}
