//! Cache the latest saved context on the writer connection.

use super::*;

// A turn without context does not change this answer. A change to a branch
// or to the position of a turn with context can select a different answer.
fn install(db: &Connection) -> Result<()> {
    if one(
        db,
        "SELECT 1 FROM temp.sqlite_schema WHERE name='vis_latest_context'",
        [],
        |row| row.get::<_, i64>(0),
    )?
    .is_some()
    {
        return Ok(());
    }
    db.execute_batch(
        "CREATE TEMP TABLE vis_latest_context (
            branch TEXT PRIMARY KEY NOT NULL, data_version INTEGER NOT NULL, ctx BLOB
        );
        CREATE TEMP TRIGGER vis_latest_context_state_ai AFTER INSERT ON main.session_turn_state
        WHEN NEW.ctx IS NOT NULL
        BEGIN DELETE FROM vis_latest_context; END;
        CREATE TEMP TRIGGER vis_latest_context_state_ad AFTER DELETE ON main.session_turn_state
        WHEN OLD.ctx IS NOT NULL
        BEGIN DELETE FROM vis_latest_context; END;
        CREATE TEMP TRIGGER vis_latest_context_state_au
        AFTER UPDATE OF ctx, session_turn_soul_id, version ON main.session_turn_state
        WHEN OLD.ctx IS NOT NEW.ctx OR (NEW.ctx IS NOT NULL AND
            (OLD.session_turn_soul_id IS NOT NEW.session_turn_soul_id OR OLD.version IS NOT NEW.version))
        BEGIN DELETE FROM vis_latest_context; END;
        CREATE TEMP TRIGGER vis_latest_context_turn_au
        AFTER UPDATE OF id, position, session_state_id ON main.session_turn_soul
        WHEN EXISTS (SELECT 1 FROM session_turn_state WHERE session_turn_soul_id=NEW.id AND ctx IS NOT NULL)
        BEGIN DELETE FROM vis_latest_context; END;
        CREATE TEMP TRIGGER vis_latest_context_branch_au
        AFTER UPDATE OF id, parent_state_id, session_soul_id, version ON main.session_state
        BEGIN DELETE FROM vis_latest_context; END;",
    )?;
    Ok(())
}

pub(super) fn latest(db: &Connection, sid: &str) -> Result<Option<Value>> {
    // Open a read snapshot of the main database before checking its version.
    // The branch ID also changes when a branch is added or deleted.
    let Some(state) = latest_state(db, sid)? else {
        return Ok(None);
    };
    let version: i64 = db.pragma_query_value(None, "data_version", |row| row.get(0))?;
    install(db)?;
    if let Some(ctx) = one(
        db,
        "SELECT ctx FROM vis_latest_context WHERE branch=?1 AND data_version=?2",
        params![state, version],
        |row| blob_json(row, "ctx"),
    )? {
        return Ok(ctx);
    }
    let ctx = one(db, &format!("{CHAIN}, {LATEST_CONTEXT}"), [sid], |row| {
        row.get::<_, Option<Vec<u8>>>("ctx")
    })?
    .flatten();
    let value = ctx.as_deref().map(payload::json).transpose()?;
    // Retain small checkpoints for recent branches, including empty results.
    if ctx.as_ref().is_none_or(|ctx| ctx.len() <= 1_048_576) {
        db.execute(
            "INSERT OR REPLACE INTO vis_latest_context VALUES(?1,?2,?3)",
            params![state, version, ctx],
        )?;
        db.execute(
            "DELETE FROM vis_latest_context WHERE rowid IN
             (SELECT rowid FROM vis_latest_context ORDER BY rowid DESC LIMIT -1 OFFSET 8)",
            [],
        )?;
    }
    Ok(value)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reuses_empty_and_saved_context_across_turns_without_context() {
        let dir = std::env::temp_dir().join(format!("vis-latest-context-{}", std::process::id()));
        let store = SqliteStore::open(&dir).unwrap();
        store
            .write(|db| {
                db.execute_batch(
                    "INSERT INTO session_soul(id,created_at) VALUES('session',0);
                    INSERT INTO workspace(id,repo_id,root,created_at) VALUES('work','repo','/',0);
                    INSERT INTO session_state(id,session_soul_id,workspace_id,version,created_at)
                    VALUES('branch','session','work',0,0);",
                )?;
                Ok(())
            })
            .unwrap();
        let append = |n| {
            store
                .turn_create(&NewTurn {
                    id: Some(format!("turn-{n}")),
                    session_id: "session".into(),
                    ..Default::default()
                })
                .unwrap()
        };
        let finish = |turn: &str, ctx| {
            assert!(
                store
                    .turn_finish(
                        turn,
                        &FinishTurn {
                            status: Some(TurnStatus::Done),
                            ctx,
                            ..Default::default()
                        }
                    )
                    .unwrap()
            );
        };
        let has_cached_row = || {
            store
                .writer_snapshot(|db| {
                    Ok(one(
                        db,
                        "SELECT 1 FROM vis_latest_context WHERE branch='branch'",
                        [],
                        |r| r.get::<_, i64>(0),
                    )?
                    .is_some())
                })
                .unwrap()
        };
        let first = append(1);
        assert_eq!(store.session_latest_ctx("session").unwrap(), None);
        let second = append(2);
        finish(&second, None);
        assert!(has_cached_row());
        let value = serde_json::json!({"value": 1});
        finish(&first, Some(value.clone()));
        assert!(!has_cached_row());
        assert_eq!(
            store.session_latest_ctx("session").unwrap(),
            Some(value.clone())
        );
        for n in 3..=40 {
            finish(&append(n), None);
        }
        assert!(has_cached_row());
        assert_eq!(store.session_latest_ctx("session").unwrap(), Some(value));
        let external = SqliteStore::open(&dir).unwrap();
        external
            .write(|db| {
                db.execute(
                    "UPDATE session_turn_state SET ctx=NULL WHERE session_turn_soul_id=?1",
                    [&first],
                )?;
                Ok(())
            })
            .unwrap();
        assert_eq!(store.session_latest_ctx("session").unwrap(), None);
        drop(external);
        drop(store);
        std::fs::remove_dir_all(dir).unwrap();
    }
}
