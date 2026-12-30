//! Read only the new turns after a verified model history prefix.
use crate::types::*;

use crate::columns::{Cells, Select, select};
use crate::iterations::replay_iterations_on;
use crate::sql::TURN_JOIN;
use crate::turns::{HISTORY, turn_history_on};
use crate::{Result, SqliteStore, TurnHistory, TurnStatus, one};
use rusqlite::{Connection, params};
use std::sync::atomic::{AtomicI64, Ordering};

static NEXT_TIP: AtomicI64 = AtomicI64::new(1);

fn slice(
    db: &Connection,
    mut rows: Vec<TurnHistory>,
    cursor: Option<HistoryCursor>,
    appended: bool,
) -> Result<HistorySlice> {
    rows.retain(|row| {
        row.status != TurnStatus::Running
            && !row.is_hidden_from_model()
            && row
                .user_request
                .as_ref()
                .is_some_and(|request| !request.trim().is_empty())
    });
    // A stopped turn can have a step without a saved model call. The step of a goal command
    // is not from the model: its request and reply say all.
    let ids = rows
        .iter()
        .filter(|row| !row.is_local_command)
        .map(|row| row.session_turn_id.clone())
        .collect::<Vec<_>>();
    let iterations = replay_iterations_on(db, &ids)?;
    Ok(HistorySlice {
        rows,
        iterations,
        cursor,
        appended,
    })
}

const CURRENT_ROOT: &str = "SELECT q.session_state_id,q.position FROM session_turn_soul q
    JOIN session_state x ON x.id=q.session_state_id
    WHERE q.id=?2 AND x.parent_state_id IS NULL
      AND x.id=(SELECT id FROM session_state WHERE session_soul_id=?1 ORDER BY version DESC LIMIT 1)
      AND EXISTS(SELECT 1 FROM session_turn_state WHERE session_turn_soul_id=q.id)";

const HISTORY_FROM: Select<TurnHistory> = select!(
    HISTORY,
    "FROM session_turn_soul q ",
    TURN_JOIN,
    " WHERE q.session_state_id=?1 AND q.position>=?2 AND q.position<?3 ORDER BY q.position"
);

fn repack_guard(table: &str, trigger: &str) -> &'static str {
    if table == "session_turn_iteration" && trigger == "au" {
        "WHEN typeof(OLD.tool_calls) <> 'text' OR typeof(NEW.tool_calls) <> 'blob' OR NOT EXISTS (
            SELECT 1 FROM main.vis_json_payload_progress WHERE name='repacking-tool-calls') "
    } else {
        ""
    }
}

/// The tables and columns that a cached history reads.
const GUARDED: [(&str, &str); 5] = [
    (
        "session_turn_soul",
        "id,session_state_id,position,created_at,from_space",
    ),
    (
        "session_message",
        "turn_id,position,iteration_id,content,council_entry_id",
    ),
    (
        "session_turn_state",
        "id,session_turn_soul_id,version,status,content_json",
    ),
    (
        "session_turn_iteration",
        "id,session_turn_state_id,position,code,tool_calls,llm_assistant_prose",
    ),
    (
        "session_turn_step",
        "session_turn_state_id,position,view,iteration_id",
    ),
];

fn install_guards(db: &Connection) -> Result<()> {
    if one(
        db,
        "SELECT 1 FROM temp.sqlite_schema WHERE name='vis_history_tip'",
        [],
        |r| r.get::<_, i64>(0),
    )?
    .is_some()
    {
        return Ok(());
    }
    db.execute_batch(
        "CREATE TEMP TABLE vis_history_tip (
        ticket INTEGER PRIMARY KEY, state TEXT NOT NULL UNIQUE, before INTEGER NOT NULL
    );",
    )?;
    for (table, columns) in GUARDED {
        for (event, name, changed) in [
            ("INSERT".to_owned(), "ai", &["NEW"][..]),
            ("DELETE".to_owned(), "ad", &["OLD"][..]),
            (format!("UPDATE OF {columns}"), "au", &["OLD", "NEW"][..]),
        ] {
            let guard = repack_guard(table, name);
            let mut sql = format!(
                "CREATE TEMP TRIGGER vis_history_{table}_{name} AFTER {event} ON main.{table} {guard}BEGIN "
            );
            for row in changed {
                let predicate = match table {
                    "session_turn_soul" => format!("state={row}.session_state_id AND before>{row}.position"),
                    "session_message" => format!("EXISTS(SELECT 1 FROM session_turn_soul q
                        WHERE q.id={row}.turn_id AND state=q.session_state_id AND before>q.position)"),
                    "session_turn_state" => format!("EXISTS(SELECT 1 FROM session_turn_soul q
                        WHERE q.id={row}.session_turn_soul_id AND state=q.session_state_id AND before>q.position)"),
                    _ => format!("EXISTS(SELECT 1 FROM session_turn_state s
                        JOIN session_turn_soul q ON q.id=s.session_turn_soul_id
                        WHERE s.id={row}.session_turn_state_id AND state=q.session_state_id AND before>q.position)"),
                };
                sql.push_str(&format!("DELETE FROM vis_history_tip WHERE {predicate}; "));
            }
            sql.push_str("END;");
            db.execute_batch(&sql)?;
        }
    }
    Ok(())
}

impl SqliteStore {
    /// A tip is reusable only for the same root branch and SQLite snapshot.
    /// Local writes invalidate a touched prefix through TEMP triggers. A write
    /// through another connection changes the writer's main data version.
    pub(crate) fn model_history_slice(
        &self,
        sid: &str,
        current: &str,
        old: Option<&HistoryCursor>,
    ) -> vis_store::Result<HistorySlice> {
        self.writer_snapshot(|db| {
            let Some((state, before)) = one(db, CURRENT_ROOT, params![sid, current], |r| {
                let mut cells = Cells::new(r);
                Ok((cells.id::<SessionStateId>()?, cells.get::<i64>()?))
            })?
            else {
                let rows = turn_history_on(db, sid)?
                    .into_iter()
                    .take_while(|r| r.session_turn_id != current)
                    .collect();
                return slice(db, rows, None, false);
            };
            let version = crate::value(db, "PRAGMA data_version", [], |r| r.get(0))?;
            install_guards(db)?;
            let warm = match old {
                Some(tip)
                    if tip.state == state && tip.before <= before && tip.version == version =>
                {
                    one(
                        db,
                        "SELECT ticket FROM vis_history_tip WHERE ticket=?1",
                        [tip.ticket],
                        |r| r.get::<_, i64>(0),
                    )?
                    .map(|_| tip)
                }
                _ => None,
            };
            let (first, ordinal) = warm.map_or((i64::MIN, 0), |tip| (tip.before, tip.ordinal));
            let mut suffix = HISTORY_FROM.all(db, params![state.as_str(), first, before])?;
            for (i, row) in suffix.iter_mut().enumerate() {
                row.turn_pos = ordinal.saturating_add(i);
            }
            let ticket = NEXT_TIP.fetch_add(1, Ordering::Relaxed);
            crate::execute_cached(
                db,
                "INSERT INTO vis_history_tip VALUES(?1,?2,?3)
                ON CONFLICT(state) DO UPDATE SET ticket=excluded.ticket,before=excluded.before",
                params![ticket, state.as_str(), before],
            )?;
            crate::execute_cached(
                db,
                "DELETE FROM vis_history_tip WHERE ticket IN (
                SELECT ticket FROM vis_history_tip ORDER BY ticket DESC LIMIT -1 OFFSET 8)",
                [],
            )?;
            let cursor = HistoryCursor {
                ticket,
                state,
                before,
                ordinal: ordinal.saturating_add(suffix.len()),
                version,
            };
            slice(db, suffix, Some(cursor), warm.is_some())
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{FinishTurn, NewTurn, turns::create_on};
    use vis_contract::content::Block;
    use vis_store::{RestoreSnapshot, TurnStore};

    pub(crate) fn seed(store: &SqliteStore) {
        store
            .write(|db| {
                db.execute_batch(
                    "INSERT INTO session_soul(id,created_at) VALUES('session',0);
                INSERT INTO session_root(id,root,created_at) VALUES('work','/',0);
                INSERT INTO session_state(id,session_soul_id,root_id,version,created_at)
                VALUES('branch','session','work',0,0);",
                )?;
                Ok(())
            })
            .unwrap();
    }

    pub(crate) fn append(store: &SqliteStore, ids: std::ops::RangeInclusive<i64>) {
        store
            .write(|db| {
                for i in ids.clone() {
                    create_on(
                        db,
                        &NewTurn {
                            id: Some(format!("turn-{i}")),
                            session_id: "session".into(),
                            user_request: Some(format!("Question {i}")),
                            status: Some(TurnStatus::Done),
                            ..Default::default()
                        },
                        i,
                    )?;
                }
                Ok(())
            })
            .unwrap();
    }

    #[test]
    fn a_goal_and_a_path_stay_in_the_history_but_a_local_command_does_not() {
        let store = SqliteStore::memory().unwrap();
        seed(&store);
        append(&store, 1..=5);
        let requests = [
            "/goal fix the build",
            "/tmp/a.txt is wrong",
            "/goal --cancel",
            "/usage",
        ];
        store
            .write(|db| {
                for (at, request) in requests.iter().enumerate() {
                    db.execute(
                        "UPDATE session_message SET content=?2 WHERE turn_id=?1 AND position=1",
                        params![format!("turn-{}", at + 1), request],
                    )?;
                }
                Ok(())
            })
            .unwrap();
        // Vis ran these two itself. The model must still know that the goal ended.
        for (turn, code) in [("turn-3", "/goal --cancel"), ("turn-4", "/usage")] {
            store
                .iteration_append(&NewIteration {
                    turn_id: turn.into(),
                    code: code.into(),
                    ..Default::default()
                })
                .unwrap();
        }
        let history = store
            .model_history_slice("session", "turn-5", None)
            .unwrap();
        assert!(history.iterations.is_empty());
        let seen: Vec<_> = history
            .rows
            .iter()
            .filter_map(|r| r.user_request.as_deref())
            .collect();
        assert_eq!(seen, requests[..3]);
    }

    #[test]
    fn a_space_request_is_not_classified_as_a_local_command() {
        let store = SqliteStore::memory().unwrap();
        seed(&store);
        let request = "/goal Check the build.";
        for from_space in [false, true] {
            let id = store
                .turn_create(&NewTurn {
                    session_id: "session".into(),
                    user_request: Some(request.into()),
                    from_space,
                    ..Default::default()
                })
                .unwrap();
            store
                .iteration_append(&NewIteration {
                    turn_id: id,
                    code: request.into(),
                    ..Default::default()
                })
                .unwrap();
        }
        let rows = store.turn_history("session").unwrap();
        assert!(rows[0].is_local_command);
        assert!(rows[1].from_space);
        assert!(!rows[1].is_local_command);
    }

    #[test]
    fn space_turn_stays_in_transcript_but_never_replays() {
        let store = SqliteStore::memory().unwrap();
        seed(&store);
        append(&store, 1..=2);
        let warm = store
            .model_history_slice("session", "turn-2", None)
            .unwrap();
        let request = "/goal change the build";
        let shared = store
            .turn_create(&NewTurn {
                session_id: "session".into(),
                user_request: Some(request.into()),
                from_space: true,
                ..Default::default()
            })
            .unwrap();
        let answer = Block::Prose {
            id: "answer".into(),
            markdown: "A reply for the Space".into(),
        };
        store
            .iteration_append(&NewIteration {
                turn_id: shared.clone(),
                assistant_prose: Some("A Space step".into()),
                ..Default::default()
            })
            .unwrap();
        assert!(
            store
                .turn_finish(
                    &shared,
                    &FinishTurn {
                        status: Some(TurnStatus::Done),
                        content: Some(vec![answer.clone()]),
                        ..Default::default()
                    }
                )
                .unwrap()
        );
        append(&store, 4..=4);
        let transcript = store.session_turn("session", &shared).unwrap().unwrap();
        assert_eq!(transcript.user_request.as_deref(), Some(request));
        assert_eq!(transcript.content, [answer]);
        for cursor in [warm.cursor.as_ref(), None] {
            let history = store
                .model_history_slice("session", "turn-4", cursor)
                .unwrap();
            assert_eq!(history.appended, cursor.is_some());
            assert!(history.iterations.is_empty());
            let seen: Vec<_> = history
                .rows
                .iter()
                .map(|row| row.session_turn_id.as_str())
                .collect();
            if cursor.is_some() {
                assert_eq!(seen, ["turn-2"]);
            } else {
                assert_eq!(seen, ["turn-1", "turn-2"]);
            }
        }

        let fork = store
            .session_fork_with_state("session", "turn-4", "/fork", &mut |_, _| Ok(()))
            .unwrap()
            .unwrap();
        let snapshot = store.snapshot_tree("session", 1024).unwrap().unwrap();
        let (restored, _) = store
            .restore_snapshot(
                snapshot,
                &RestoreSnapshot {
                    root: "/restored".into(),
                    space_id: None,
                    key: None,
                    sha256: "fixture".into(),
                    is_atif: false,
                },
            )
            .unwrap();
        for sid in [fork, restored] {
            let rows = store.turn_history(&sid).unwrap();
            assert_eq!(rows[2].user_request.as_deref(), Some(request));
            assert!(rows[2].from_space);
            let history = store
                .model_history_slice(&sid, &rows[3].session_turn_id, None)
                .unwrap();
            assert_eq!(history.rows.len(), 2);
            assert!(history.iterations.is_empty());
        }
    }

    #[test]
    pub(crate) fn replays_only_the_new_suffix_after_two_thousand_turns() {
        let store = SqliteStore::memory().unwrap();
        seed(&store);
        append(&store, 1..=20);
        let warm = store
            .model_history_slice("session", "turn-20", None)
            .unwrap();
        assert_eq!(warm.rows.len(), 19);
        append(&store, 21..=21);
        let early = store
            .model_history_slice("session", "turn-21", warm.cursor.as_ref())
            .unwrap();
        assert!(early.appended);
        assert_eq!(early.rows.len(), 1);
        let mut tip = early.cursor;
        for n in 22..=2001 {
            append(&store, n..=n);
            let next = store
                .model_history_slice("session", &format!("turn-{n}"), tip.as_ref())
                .unwrap();
            assert!(next.appended);
            assert_eq!(next.rows.len(), 1);
            assert_eq!(next.rows[0].turn_pos, (n - 2) as usize);
            tip = next.cursor;
        }
        store
            .turn_retry("turn-10", Some(TurnStatus::Error), None, None)
            .unwrap();
        let rebuilt = store
            .model_history_slice("session", "turn-2001", tip.as_ref())
            .unwrap();
        assert!(!rebuilt.appended);
        assert_eq!(rebuilt.rows.len(), 2000);
        assert!(
            rebuilt
                .rows
                .iter()
                .any(|row| row.session_turn_id == "turn-10" && row.status == TurnStatus::Error)
        );
    }

    #[test]
    pub(crate) fn discards_a_prefix_after_another_connection_writes() {
        let path = std::env::temp_dir().join(format!(
            "vis-history-{}-{}",
            std::process::id(),
            NEXT_TIP.fetch_add(1, Ordering::Relaxed)
        ));
        let store = SqliteStore::open(&path).unwrap();
        seed(&store);
        append(&store, 1..=2);
        let first = store
            .model_history_slice("session", "turn-2", None)
            .unwrap();
        let outside = Connection::open(path.join("store.db")).unwrap();
        outside.execute("UPDATE session_turn_state SET status='interrupted' WHERE session_turn_soul_id='turn-1'", []).unwrap();
        let second = store
            .model_history_slice("session", "turn-2", first.cursor.as_ref())
            .unwrap();
        assert!(!second.appended);
        assert_eq!(second.rows.len(), 1);
        assert_eq!(second.rows[0].status, TurnStatus::Interrupted);
        drop(outside);
        drop(store);
        std::fs::remove_dir_all(path).unwrap();
    }
}
