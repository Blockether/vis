//! A store of generation 28 must open and upgrade in place through generation 29 to 30.
//!
//! The fixture is compressed with zstd. It is the generation-27 fixture after
//! its upgrade, with more rows that the generation-28 code wrote: two projects
//! bound to directories, a session that changed its root and moved to the
//! second project, a fork with its own root, a repo_focus row, a workspace
//! label, and session and group settings under the old filesystem-roots key.

use rusqlite::Connection;
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};
use vis_store::*;
use vis_store_sqlite::SqliteStore;

const FIXTURE: &[u8] = include_bytes!("fixtures/generation-28.db.zst");

struct Temp(PathBuf);
impl Drop for Temp {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

fn copy_old_store(name: &str) -> Temp {
    let dir = std::env::temp_dir().join(format!("vis-gen28-store-{}-{name}", std::process::id()));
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

fn texts(conn: &Connection, sql: &str) -> Vec<String> {
    let mut stmt = conn.prepare(sql).unwrap();
    let width = stmt.column_count();
    let mut out: Vec<String> = stmt
        .query_map([], |r| {
            (0..width)
                .map(|i| {
                    use rusqlite::types::Value;
                    Ok(match r.get::<_, Value>(i)? {
                        Value::Null => "NULL".into(),
                        Value::Integer(n) => n.to_string(),
                        Value::Real(n) => n.to_string(),
                        Value::Text(text) => text,
                        Value::Blob(bytes) => format!("{bytes:?}"),
                    })
                })
                .collect::<rusqlite::Result<Vec<_>>>()
                .map(|row| row.join("|"))
        })
        .unwrap()
        .map(|row| row.unwrap())
        .collect();
    out.sort();
    out
}

fn generation(conn: &Connection) -> i64 {
    conn.query_row("SELECT generation FROM vis_schema WHERE id = 1", [], |r| {
        r.get(0)
    })
    .unwrap()
}

fn tables(conn: &Connection) -> Vec<String> {
    texts(
        conn,
        "SELECT name FROM sqlite_schema WHERE type = 'table' AND name NOT LIKE 'sqlite_%'",
    )
}

/// The rows that the upgrade must keep, read with the column names of each generation.
fn kept(conn: &Connection, roots: &str, root_id: &str, project_root: &str) -> Vec<Vec<String>> {
    vec![
        texts(
            conn,
            "SELECT id, channel, project_id, group_id, created_at FROM session_soul",
        ),
        texts(
            conn,
            "SELECT id, session_state_id, position, created_at FROM session_turn_soul",
        ),
        texts(
            conn,
            "SELECT id, session_turn_soul_id, version, status FROM session_turn_state",
        ),
        texts(
            conn,
            "SELECT id, session_turn_state_id, created_at FROM session_turn_iteration",
        ),
        texts(
            conn,
            &format!("SELECT id, owner_id, name, position, {project_root} FROM project"),
        ),
        texts(conn, &format!("SELECT id, root, created_at FROM {roots}")),
        texts(
            conn,
            &format!(
                "SELECT s.id, s.session_soul_id, s.version, s.title, r.root FROM session_state s
                 JOIN {roots} r ON r.id = s.{root_id}"
            ),
        ),
        texts(conn, "SELECT owner_id, value FROM group_setting"),
    ]
}

#[test]
fn upgrades_a_generation_28_store_and_keeps_sessions_turns_projects_and_roots() {
    let temp = copy_old_store("upgrade");
    let (before, settings, turns) = {
        let conn = raw(&temp.0);
        assert_eq!(generation(&conn), 28);
        assert!(tables(&conn).contains(&"workspace".to_owned()));
        assert_eq!(texts(&conn, "SELECT count(*) FROM repo_focus"), ["1"]);
        let turns = texts(&conn, "SELECT id FROM session_turn_soul");
        assert_eq!(turns.len(), 8);
        let settings = texts(
            &conn,
            "SELECT owner_id, setting_id, value FROM session_setting",
        );
        (
            kept(&conn, "workspace", "workspace_id", "workspace_root"),
            settings,
            turns,
        )
    };
    // The fixture has the cases that the upgrade must keep.
    assert_eq!(before[0].len(), 5, "sessions: {:?}", before[0]);
    assert_eq!(before[4].len(), 2, "projects: {:?}", before[4]);
    assert_eq!(before[5].len(), 7, "roots: {:?}", before[5]);
    assert!(
        settings
            .iter()
            .any(|row| row.contains("config:workspace:filesystem"))
    );

    for _ in 0..2 {
        let mut store = SqliteStore::open(&temp.0).unwrap();
        store.close();
    }
    let conn = raw(&temp.0);
    assert_eq!(generation(&conn), 30);
    assert!(texts(&conn, "PRAGMA foreign_key_check").is_empty());
    let names = tables(&conn);
    for gone in ["workspace", "repo_focus", "llm_routing_event"] {
        assert!(!names.contains(&gone.to_owned()), "{gone}: {names:?}");
    }
    // Every session, turn, project and root row survives, and each state keeps its root.
    assert_eq!(kept(&conn, "session_root", "root_id", "root"), before);
    assert_eq!(texts(&conn, "SELECT id FROM session_turn_soul"), turns);
    let columns = texts(&conn, "SELECT name FROM pragma_table_info('session_root')");
    assert_eq!(columns, ["created_at", "id", "root"]);
    // The old setting key moves. A value under the new key wins.
    assert_eq!(
        texts(
            &conn,
            "SELECT owner_id, setting_id, value FROM session_setting"
        ),
        [
            r#"main|config:filesystem:roots|[{"id":"lib","path":"/lib"}]"#,
            r#"other|config:filesystem:roots|[{"id":"new","path":"/new"}]"#,
        ]
    );
    assert_eq!(
        texts(&conn, "SELECT setting_id FROM group_setting"),
        ["config:filesystem:roots"]
    );
}

#[test]
fn the_upgraded_store_reads_and_changes_roots_and_projects() {
    let temp = copy_old_store("api");
    let store = SqliteStore::open(&temp.0).unwrap();
    let roots = store.session_roots().unwrap();
    assert_eq!(roots["alpha"], "/work/beta");
    assert_eq!(roots["main"], "/test");
    let forked = roots
        .iter()
        .find(|(_, root)| *root == "/work/fork")
        .map(|(id, _)| id.clone())
        .unwrap();
    assert_eq!(store.session_turns(&forked).unwrap().len(), 2);
    let state = store.session_latest_state_id("alpha").unwrap().unwrap();
    assert_eq!(
        store.state_root(&state).unwrap().as_deref(),
        Some("/work/beta")
    );
    let beta = store
        .project_get_by_root(None, "/work/beta")
        .unwrap()
        .unwrap();
    assert_eq!(beta.name, "Beta");
    assert_eq!(
        store
            .session_get("alpha")
            .unwrap()
            .unwrap()
            .project_id
            .as_deref(),
        Some(beta.id.as_str())
    );
    // A root change after the upgrade files the session in the project of the new root.
    let alpha = store
        .project_get_by_root(None, "/work/alpha")
        .unwrap()
        .unwrap();
    store.session_change_root("alpha", "/work/alpha").unwrap();
    assert_eq!(store.session_roots().unwrap()["alpha"], "/work/alpha");
    assert_eq!(
        store
            .session_get("alpha")
            .unwrap()
            .unwrap()
            .project_id
            .as_deref(),
        Some(alpha.id.as_str())
    );
    let settings: BTreeMap<_, _> = store
        .scoped_settings(SettingScope::Session, "main")
        .unwrap()
        .into_iter()
        .collect();
    assert_eq!(
        settings["config:filesystem:roots"],
        serde_json::json!([{"id":"lib","path":"/lib"}])
    );
}
