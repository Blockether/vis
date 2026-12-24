use serde_json::json;
use std::{
    fs,
    path::PathBuf,
    sync::atomic::{AtomicU64, Ordering},
};
use vis_events::{
    Event, Kind, Payload,
    journal::{JournalCursor, JournalRecord, MAX_JOURNAL_BYTES},
    native::FileJournal,
};
use vis_testkit::assert_schema;

const SID: &str = "00000000-0000-0000-0000-000000000001";
const ROW: &str = "{\"_store\":true,\"seq\":41,\"ts\":9,\"schema\":1,\"started_at\":9,\"request\":\"\\u017c\\u00f3\\u0142\\u0107\",\"type\":\"turn.started\",\"_producer\":\"worker\",\"session_id\":\"00000000-0000-0000-0000-000000000001\",\"turn_id\":\"t\",\"_pid\":42}\n";

struct Home(PathBuf);

impl Home {
    fn new() -> Self {
        static ID: AtomicU64 = AtomicU64::new(0);
        let path = std::env::temp_dir().join(format!(
            "vis-event-test-{}-{}",
            std::process::id(),
            ID.fetch_add(1, Ordering::Relaxed)
        ));
        fs::create_dir(&path).unwrap();
        Self(path)
    }

    fn file(&self, ext: &str) -> PathBuf {
        self.0.join("gateway/events").join(format!("{SID}.{ext}"))
    }
}

impl Drop for Home {
    fn drop(&mut self) {
        fs::remove_dir_all(&self.0).unwrap();
    }
}

fn event(kind: Kind, seq: u64, ts: u64, payload: &serde_json::Value) -> Event {
    Event::new(SID, seq, ts, &Payload::read(kind, payload).unwrap())
}

fn start() -> Event {
    event(
        Kind::TurnStarted,
        41,
        9,
        &json!({"turn_id":"t", "request":"żółć", "started_at":9}),
    )
}

// An earlier Vis version wrote this row from the journal-stamped string-key map.
#[tokio::test]
async fn writes_canonical_rows_and_ignores_partial_tails() {
    let home = Home::new();
    let adapter = FileJournal::new(&home.0, "worker".into(), 42);
    assert!(adapter.append(start(), true).await.unwrap());
    assert_eq!(fs::read(home.file("ndjson")).unwrap(), ROW.as_bytes());
    let line: serde_json::Value = serde_json::from_str(ROW).unwrap();
    assert_schema("gateway.json", "journal_metadata", &line);
    let record = JournalRecord::from_line(ROW.as_bytes()).unwrap();
    assert_eq!(record.event, start());
    assert_eq!(record.producer.as_deref(), Some("worker"));
    assert_eq!(record.pid, Some(42));
    assert!(record.stored);
    fs::write(home.file("ndjson"), format!("{ROW}{{\"seq\":900}}")).unwrap();
    assert_eq!(adapter.high_water(SID).await.unwrap(), 41);
    // A row with no usable sequence never hides the rows around it.
    let odd = "{\"seq\":-1}\n{\"seq\":\"99\"}\n{\"type\":\"x\"}\nbroken\n";
    fs::write(home.file("ndjson"), format!("{odd}{ROW}{odd}")).unwrap();
    assert_eq!(adapter.high_water(SID).await.unwrap(), 41);
    fs::write(home.file("ndjson"), format!("{ROW}{{\"seq\":900}}")).unwrap();
    let mut cursor = JournalCursor::default();
    let snapshot = adapter.read(SID).await.unwrap();
    assert!(
        snapshot
            .after(&mut JournalCursor::default(), SID, "worker")
            .is_empty()
    );
    assert_eq!(snapshot.after(&mut cursor, SID, "other"), vec![record]);
    assert!(snapshot.after(&mut cursor, SID, "other").is_empty());
    let end = event(
        Kind::TurnCompleted,
        42,
        10,
        &json!({"turn_id":"t", "status":"completed"}),
    );
    assert!(adapter.append(end.clone(), true).await.unwrap());
    let next = adapter
        .read(SID)
        .await
        .unwrap()
        .after(&mut cursor, SID, "other");
    assert_eq!(next.len(), 1);
    assert_eq!(next[0].event, end);
    assert!(
        !fs::read_to_string(home.file("ndjson"))
            .unwrap()
            .contains("900")
    );
}

#[tokio::test]
async fn a_ready_burst_is_written_in_order_before_receipts() {
    let home = Home::new();
    let adapter = FileJournal::new(&home.0, "worker".into(), 42);
    let mut receipts = vec![adapter.submit(start(), true)];
    for seq in 42..=82 {
        let progress = event(
            Kind::TurnProgress,
            seq,
            9,
            &json!({"turn_id":"t", "progress":"p"}),
        );
        receipts.push(adapter.submit(progress, true));
    }
    for receipt in receipts {
        assert!(receipt.await.unwrap().unwrap().await.unwrap());
    }
    let rows = adapter
        .read(SID)
        .await
        .unwrap()
        .after(&mut JournalCursor::default(), SID, "other");
    assert_eq!(
        rows.iter().map(|row| row.event.seq()).collect::<Vec<_>>(),
        (41..=82).collect::<Vec<_>>()
    );
    assert!(
        home.0
            .join("gateway/live")
            .join(format!("{SID}.json"))
            .exists()
    );
    let end = event(
        Kind::TurnCompleted,
        83,
        10,
        &json!({"turn_id":"t", "status":"completed"}),
    );
    assert!(adapter.append(end, true).await.unwrap());
    assert!(
        !home
            .0
            .join("gateway/live")
            .join(format!("{SID}.json"))
            .exists()
    );
}

#[tokio::test]
async fn restart_and_other_adapters_reserve_disjoint_sequence_ranges() {
    let home = Home::new();
    let first = FileJournal::new(&home.0, "first".into(), 42);
    let other = FileJournal::new(&home.0, "other".into(), 43);
    assert_eq!(first.reserve(SID, 15).await.unwrap(), 16);
    assert_eq!(fs::read_to_string(home.file("seq")).unwrap(), "100015");
    assert_eq!(first.reserve(SID, 16).await.unwrap(), 17);
    assert_eq!(other.high_water(SID).await.unwrap(), 100015);
    assert_eq!(other.reserve(SID, 0).await.unwrap(), 100016);
    assert_eq!(first.reserve(SID, 17).await.unwrap(), 18);
    drop(first);
    let again = FileJournal::new(&home.0, "again".into(), 44);
    assert_eq!(again.high_water(SID).await.unwrap(), 200015);
    assert_eq!(again.reserve(SID, 200015).await.unwrap(), 200016);
    // A power cut can bring an old floor back. The last journal rows are newer.
    let row = |seq: u64, pad: usize| format!("{{\"seq\":{seq},\"pad\":\"{}\"}}\n", "x".repeat(pad));
    fs::write(home.file("ndjson"), row(7, 400_000) + &row(900_000, 10)).unwrap();
    assert_eq!(again.high_water(SID).await.unwrap(), 900_000);
    // Without a floor, each row counts.
    fs::remove_file(home.file("seq")).unwrap();
    fs::write(home.file("ndjson"), row(9, 400_000) + &row(8, 400_000)).unwrap();
    assert_eq!(again.high_water(SID).await.unwrap(), 9);
    fs::write(home.file("seq"), "not a number").unwrap();
    assert!(again.reserve(SID, 500000).await.is_err());
    assert!(again.reserve("../../wrong", 0).await.is_err());
}

#[test]
fn a_warm_sequence_reservation_does_not_need_a_blocking_worker() {
    use std::task::{Context, Poll, Waker};

    tokio::runtime::Builder::new_current_thread()
        .max_blocking_threads(1)
        .build()
        .unwrap()
        .block_on(async {
            let home = Home::new();
            let journal = FileJournal::new(&home.0, "worker".into(), 42);
            let first = journal.reserve(SID, 15).await.unwrap();
            let (started, ready) = tokio::sync::oneshot::channel();
            let (release, blocked) = std::sync::mpsc::channel::<()>();
            let busy = tokio::task::spawn_blocking(move || {
                started.send(()).unwrap();
                let _ = blocked.recv();
            });
            ready.await.unwrap();

            let result = journal
                .reserve(SID, first)
                .as_mut()
                .poll(&mut Context::from_waker(Waker::noop()));
            drop(release);
            busy.await.unwrap();
            assert!(matches!(result, Poll::Ready(Ok(17))));
        });
}

#[tokio::test]
async fn size_rotation_keeps_the_first_row_without_redelivering_it() {
    let home = Home::new();
    let adapter = FileJournal::new(&home.0, "worker".into(), 42);
    assert!(adapter.append(start(), true).await.unwrap());
    let mut cursor = JournalCursor::default();
    assert_eq!(
        adapter
            .read(SID)
            .await
            .unwrap()
            .after(&mut cursor, SID, "other")
            .len(),
        1
    );
    fs::OpenOptions::new()
        .write(true)
        .open(home.file("ndjson"))
        .unwrap()
        .set_len(MAX_JOURNAL_BYTES + 1)
        .unwrap();
    let next = event(
        Kind::TurnProgress,
        42,
        10,
        &json!({"turn_id":"t", "progress":"text"}),
    );
    assert!(adapter.append(next.clone(), true).await.unwrap());
    assert!(
        fs::read(home.file("ndjson"))
            .unwrap()
            .starts_with(ROW.as_bytes())
    );
    let foreign = adapter
        .read(SID)
        .await
        .unwrap()
        .after(&mut cursor, SID, "other");
    assert_eq!(foreign.len(), 1);
    assert_eq!(foreign[0].event, next);
}

#[tokio::test]
async fn the_first_of_several_failed_rows_is_reported() {
    static FAILED: std::sync::Mutex<Vec<u64>> = std::sync::Mutex::new(Vec::new());
    let home = Home::new();
    let report = |event: &Event, _: &std::io::Error| FAILED.lock().unwrap().push(event.seq());
    let adapter = FileJournal::with_host(&home.0, "worker".into(), 42, |_| true, report);
    let progress = |seq| {
        event(
            Kind::TurnProgress,
            seq,
            9,
            &json!({"turn_id":"t", "progress":"p"}),
        )
    };
    // A folder in the place of the journal: no row can be written.
    fs::create_dir_all(home.file("ndjson")).unwrap();
    for seq in 41..44 {
        assert!(!adapter.append(progress(seq), true).await.unwrap());
    }
    fs::remove_dir(home.file("ndjson")).unwrap();
    assert!(adapter.append(progress(44), true).await.unwrap());
    fs::remove_file(home.file("ndjson")).unwrap();
    fs::create_dir(home.file("ndjson")).unwrap();
    assert!(!adapter.append(progress(45), true).await.unwrap());
    assert_eq!(*FAILED.lock().unwrap(), [41, 45]);
}

#[tokio::test]
async fn a_kept_journal_sees_outside_changes_and_removal() {
    let home = Home::new();
    let adapter = FileJournal::new(&home.0, "worker".into(), 42);
    let progress = |seq| {
        event(
            Kind::TurnProgress,
            seq,
            9,
            &json!({"turn_id":"t", "progress":"p"}),
        )
    };
    assert!(adapter.append(start(), true).await.unwrap());
    assert!(adapter.append(progress(42), true).await.unwrap());
    // Another writer leaves a partial row after the kept length.
    let mut bytes = fs::read(home.file("ndjson")).unwrap();
    bytes.extend_from_slice(b"{\"seq\":900");
    fs::write(home.file("ndjson"), bytes).unwrap();
    assert!(adapter.append(progress(43), true).await.unwrap());
    assert_eq!(seqs(&adapter).await, vec![41, 42, 43]);
    assert!(
        !fs::read_to_string(home.file("ndjson"))
            .unwrap()
            .contains("900")
    );
    // A removed journal starts again with the next row.
    fs::remove_file(home.file("ndjson")).unwrap();
    assert!(adapter.append(progress(44), true).await.unwrap());
    assert_eq!(seqs(&adapter).await, vec![44]);
}

async fn seqs(adapter: &FileJournal) -> Vec<u64> {
    adapter
        .read(SID)
        .await
        .unwrap()
        .after(&mut JournalCursor::default(), SID, "other")
        .iter()
        .map(|row| row.event.seq())
        .collect()
}
