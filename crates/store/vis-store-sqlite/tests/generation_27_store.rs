//! A store of generation 27, written by an earlier Vis version, must open and upgrade in place.
//!
//! The fixture is compressed with zstd. It has two sessions with turns, an empty session, a
//! Council turn and an in-flight retry. Vis upgrades it to generation 28, 29 and 30.

use rusqlite::Connection;
use serde_json::json;
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};
use vis_store::*;
use vis_store_sqlite::SqliteStore;

const FIXTURE: &[u8] = include_bytes!("fixtures/generation-27.db.zst");

struct Temp(PathBuf);
impl Drop for Temp {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

fn copy_old_store(name: &str) -> Temp {
    let dir = std::env::temp_dir().join(format!("vis-gen27-store-{}-{name}", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    let bytes = vis_codec::compression::decompress(FIXTURE, 1 << 21).unwrap();
    std::fs::write(dir.join("store.db"), bytes).unwrap();
    Temp(dir)
}

fn raw(dir: &Path) -> Connection {
    let conn = Connection::open(dir.join("store.db")).unwrap();
    // The schema calls this function in a view; reads in this test do not use it.
    conn.create_scalar_function("vis_text", 1, Default::default(), |_| Ok(None::<String>))
        .unwrap();
    conn
}

fn rows(conn: &Connection, sql: &str) -> Vec<String> {
    let mut stmt = conn.prepare(sql).unwrap();
    let width = stmt.column_count();
    let mut out: Vec<String> = stmt
        .query_map([], |r| {
            let mut row = Vec::new();
            for i in 0..width {
                row.push(format!("{:?}", r.get_ref(i)?));
            }
            Ok(row.join("|"))
        })
        .unwrap()
        .map(|row| row.unwrap())
        .collect();
    out.sort();
    out
}

/// The schema without SQL comments, quotes and layout. An in-place upgrade keeps
/// the comments of an old table text and quotes a renamed name.
fn schema(conn: &Connection) -> Vec<String> {
    let mut stmt = conn
        .prepare("SELECT type, name, tbl_name, coalesce(sql, '') FROM sqlite_schema WHERE name <> 'sqlite_sequence'")
        .unwrap();
    let mut out: Vec<String> = stmt
        .query_map([], |r| {
            let sql: String = r.get(3)?;
            let text = sql
                .lines()
                .map(|line| line.split("--").next().unwrap_or_default())
                .collect::<Vec<_>>()
                .join(" ")
                .replace('"', "");
            let words = text.split_whitespace().collect::<Vec<_>>().join(" ");
            let sql = words
                .replace("( ", "(")
                .replace(" )", ")")
                .replace(" ,", ",");
            Ok(format!(
                "{}|{}|{}|{sql}",
                r.get::<_, String>(0)?,
                r.get::<_, String>(1)?,
                r.get::<_, String>(2)?
            ))
        })
        .unwrap()
        .map(|row| row.unwrap())
        .collect();
    out.sort();
    out
}

fn stats(conn: &Connection) -> Vec<String> {
    rows(
        conn,
        "SELECT * FROM session_turn_stats ORDER BY session_soul_id",
    )
}

/// The generation-27 refresh query, grouped for every session (Vis turn_stats_test).
fn full_stats(conn: &Connection) -> Vec<String> {
    rows(
        conn,
        "SELECT ss.session_soul_id, COUNT(*) AS turn_count,
           COALESCE(SUM(CASE WHEN ts.request_kind = 'user'
             AND f.status IN ('done', 'error', 'interrupted') THEN 1 ELSE 0 END), 0) AS answer_count,
           json_extract(json_group_array(f.status ORDER BY ts.created_at DESC, ts.position DESC, ts.id)
             FILTER (WHERE ts.request_kind = 'user' AND f.status IS NOT NULL), '$[0]') AS last_status,
           MAX(CASE WHEN f.status <> 'running' THEN (
             SELECT MAX(i.created_at) FROM session_turn_iteration i WHERE i.session_turn_state_id = f.id
           ) END) AS latest_turn_at
         FROM session_state ss
         JOIN session_turn_soul ts ON ts.session_state_id = ss.id
         LEFT JOIN session_turn_state f ON f.session_turn_soul_id = ts.id AND f.version = (
           SELECT MAX(fs.version) FROM session_turn_state fs WHERE fs.session_turn_soul_id = ts.id
         )
         GROUP BY ss.session_soul_id ORDER BY ss.session_soul_id",
    )
}

fn table_rows(conn: &Connection) -> BTreeMap<String, Vec<String>> {
    let mut stmt = conn
        .prepare(
            "SELECT name FROM pragma_table_list WHERE schema = 'main'
               AND type IN ('table', 'virtual', 'shadow')
               AND name NOT IN ('sqlite_schema', 'vis_schema', 'session_turn_stats',
                                'session_turn_contribution')",
        )
        .unwrap();
    let names: Vec<String> = stmt
        .query_map([], |r| r.get(0))
        .unwrap()
        .map(|row| row.unwrap())
        .collect();
    names
        .into_iter()
        .map(|name| {
            let all = rows(conn, &format!("SELECT * FROM \"{name}\""));
            (name, all)
        })
        .collect()
}

/// The rows of generation 27 as generation 30 keeps them: the workspace rows
/// become session roots with only their ID, root and time.
fn as_generation_30(
    mut tables: BTreeMap<String, Vec<String>>,
    conn: &Connection,
) -> BTreeMap<String, Vec<String>> {
    tables.remove("repo_focus");
    if tables.remove("workspace").is_some() {
        tables.insert(
            "session_root".into(),
            rows(conn, "SELECT id, root, created_at FROM workspace"),
        );
    }
    tables
}

fn generation(conn: &Connection) -> i64 {
    conn.query_row("SELECT generation FROM vis_schema WHERE id = 1", [], |r| {
        r.get(0)
    })
    .unwrap()
}

#[test]
fn upgrades_a_generation_27_store_and_keeps_every_row() {
    let temp = copy_old_store("upgrade");
    let (before, old_stats) = {
        let conn = raw(&temp.0);
        assert_eq!(generation(&conn), 27);
        let old_stats = stats(&conn);
        assert_eq!(old_stats.len(), 2);
        assert_eq!(old_stats, full_stats(&conn));
        let mut before = as_generation_30(table_rows(&conn), &conn);
        // Generation 29 has no log table. Its rows go to log files.
        assert_eq!(before.remove("llm_routing_event"), Some(vec![]));
        (before, old_stats)
    };
    for _ in 0..2 {
        let mut store = SqliteStore::open(&temp.0).unwrap();
        store.close();
    }
    let conn = raw(&temp.0);
    assert_eq!(generation(&conn), 30);
    assert_eq!(table_rows(&conn), before);
    assert_eq!(stats(&conn), old_stats);
    assert!(rows(&conn, "PRAGMA foreign_key_check").is_empty());
    assert_eq!(
        rows(
            &conn,
            "SELECT name FROM sqlite_schema WHERE name = 'idx_session_turn_state_running'"
        )
        .len(),
        1
    );
    conn.execute(
        "UPDATE session_turn_state SET status = 'done' WHERE id = 'retry'",
        [],
    )
    .unwrap();
    assert_eq!(stats(&conn), full_stats(&conn));
    assert_ne!(stats(&conn), old_stats);
}

#[test]
fn reads_and_writes_old_sessions_after_the_upgrade() {
    let temp = copy_old_store("roundtrip");
    let store = SqliteStore::open(&temp.0).unwrap();
    for id in ["empty", "main", "other"] {
        let session = store.session_get(id).unwrap().unwrap();
        assert_eq!(session.id, id);
    }
    // The fixture sessions are not claimed, so the list shows them after a claim.
    assert!(store.session_claim("main").unwrap());
    let listed: Vec<String> = store
        .session_list(None)
        .unwrap()
        .into_iter()
        .map(|s| s.id)
        .collect();
    assert_eq!(listed, ["main"]);
    let turns: Vec<String> = store
        .session_turns("main")
        .unwrap()
        .into_iter()
        .map(|t| t.meta.id)
        .collect();
    assert!(turns.contains(&"fork-turn-2".to_owned()), "{turns:?}");
    let main = store.session_turn_stats("main").unwrap().unwrap();
    assert_eq!((main.turn_count, main.answer_count), (4, 2));
    let other = store.session_turn_stats("other").unwrap().unwrap();
    assert_eq!((other.turn_count, other.answer_count), (1, 1));

    store
        .set_scoped_setting(
            SettingScope::Session,
            "main",
            "reasoning_level",
            Some(&json!("deep")),
        )
        .unwrap();
    assert_eq!(
        store
            .scoped_settings(SettingScope::Session, "main")
            .unwrap()
            .get("reasoning_level"),
        Some(&json!("deep"))
    );
    let turn = store
        .turn_create(&NewTurn {
            session_id: "other".into(),
            user_request: Some("Next".into()),
            ..Default::default()
        })
        .unwrap();
    assert!(store.turn_finish(&turn, &FinishTurn::default()).unwrap());
    let other = store.session_turn_stats("other").unwrap().unwrap();
    assert_eq!((other.turn_count, other.answer_count), (2, 2));
}

#[test]
fn a_new_store_has_the_schema_of_an_upgraded_generation_27_store() {
    let old = copy_old_store("schema-old");
    let new = Temp(
        old.0
            .with_file_name(format!("vis-gen27-store-{}-schema-new", std::process::id())),
    );
    let _ = std::fs::remove_dir_all(&new.0);
    for dir in [&old.0, &new.0] {
        let mut store = SqliteStore::open(dir).unwrap();
        store.close();
    }
    let (old, new) = (raw(&old.0), raw(&new.0));
    assert_eq!(schema(&old), schema(&new));
    assert_eq!(generation(&new), 30);
}

const TRACE: &str = r#"{"event/type":"llm.routing/provider-retry","provider":"p","status":429,"error":"Too many requests"}"#;

/// A populated generation-28 store: the fixture after the generation-28 upgrade, with a
/// routing trace on two steps of two sessions.
fn generation_28_store(name: &str) -> Temp {
    let temp = copy_old_store(name);
    let conn = raw(&temp.0);
    conn.execute_batch(include_str!("../src/turn_stats_28.sql"))
        .unwrap();
    assert_eq!(generation(&conn), 28);
    for (n, id) in ["base-turn-1", "base-turn-1", "other-state-turn-1"]
        .into_iter()
        .enumerate()
    {
        conn.execute(
            "INSERT INTO llm_routing_event(id,session_turn_iteration_id,position,event_type,event_json,created_at)
             VALUES(?1,?2,?3,'llm.routing/provider-retry',?4,1796601600000)",
            rusqlite::params![format!("e{n}"), id, n, TRACE],
        )
        .unwrap();
    }
    temp
}

#[test]
fn upgrade_moves_the_routing_trace_to_log_files_and_keeps_session_data() {
    let temp = generation_28_store("routing-log");
    let logs = temp.0.join("logs");
    let before = {
        let conn = raw(&temp.0);
        let mut before = as_generation_30(table_rows(&conn), &conn);
        assert_eq!(before.remove("llm_routing_event").unwrap().len(), 3);
        before
    };
    let mut store = SqliteStore::open_with_logs(&temp.0, &logs).unwrap();
    let main = store.session_turn_stats("main").unwrap().unwrap();
    store.close();
    let conn = raw(&temp.0);
    assert_eq!(generation(&conn), 30);
    assert_eq!(table_rows(&conn), before);
    assert!(
        rows(
            &conn,
            "SELECT name FROM sqlite_schema WHERE sql LIKE '%llm_routing_event%'"
        )
        .is_empty()
    );
    assert!(rows(&conn, "PRAGMA foreign_key_check").is_empty());
    assert_eq!(rows(&conn, "PRAGMA freelist_count"), ["Integer(0)"]);
    assert_eq!(rows(&conn, "PRAGMA auto_vacuum"), ["Integer(2)"]);
    assert_eq!((main.turn_count, main.answer_count), (4, 2));
    let read = |session: &str| {
        std::fs::read_to_string(logs.join(format!("2026-12-07/routing/{session}.jsonl"))).unwrap()
    };
    let (main, other) = (read("main"), read("other"));
    assert_eq!(main.lines().count(), 2);
    assert_eq!(other.lines().count(), 1);
    let line: serde_json::Value = serde_json::from_str(main.lines().next().unwrap()).unwrap();
    assert_eq!(line["session_id"], "main");
    assert_eq!(line["position"], 0);
    assert_eq!(
        line["event"],
        serde_json::from_str::<serde_json::Value>(TRACE).unwrap()
    );
    let ids: std::collections::BTreeSet<String> =
        [line["iteration_id"].as_str().unwrap().to_owned()]
            .into_iter()
            .collect();
    let events = logs::read_routing(&logs, "main", &ids);
    assert_eq!(events.values().flatten().count(), 2);
}

#[test]
fn a_failed_log_write_leaves_the_generation_28_store_unchanged() {
    let temp = generation_28_store("routing-log-fail");
    let logs = temp.0.join("logs");
    std::fs::write(&logs, "not a folder").unwrap();
    let before = table_rows(&raw(&temp.0));
    assert!(SqliteStore::open_with_logs(&temp.0, &logs).is_err());
    let conn = raw(&temp.0);
    assert_eq!(generation(&conn), 28);
    assert_eq!(table_rows(&conn), before);
}
