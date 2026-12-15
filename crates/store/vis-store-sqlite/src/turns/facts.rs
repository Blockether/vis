//! Folds and pressure inherit across retries. Image scopes belong to one run.

use super::*;

pub(super) fn active_session(db: &Connection, turn: &str, state: &str) -> Result<Option<String>> {
    one(
        db,
        &format!(
            "SELECT st.session_soul_id FROM session_turn_state ts
             JOIN session_turn_soul q ON q.id=ts.session_turn_soul_id
             JOIN session_state st ON st.id=q.session_state_id
             WHERE ts.id=({LATEST_TURN}) AND ts.id=?2 AND ts.status='running'
               AND NOT EXISTS (SELECT 1 FROM session_state newer
                   WHERE newer.session_soul_id=st.session_soul_id AND newer.version>st.version)
               AND NOT EXISTS (SELECT 1 FROM session_turn_soul later
                   WHERE later.session_state_id=st.id AND later.position>q.position)"
        ),
        params![turn, state],
        |r| r.get(0),
    )
}

// Keep only the nearest hit while walking the chain. Read its payload last.
pub(super) fn latest_sql(column: &str) -> String {
    format!(
        "{CHAIN} SELECT {column} FROM session_turn_state WHERE rowid=(
           SELECT (SELECT s.rowid FROM session_turn_state s
             INDEXED BY idx_turn_fact_{column}
             WHERE s.fact_branch=c.id AND s.{column} IS NOT NULL
             ORDER BY s.fact_position DESC,s.version DESC LIMIT 1) AS candidate FROM chain c
           WHERE candidate IS NOT NULL ORDER BY depth LIMIT 1)"
    )
}

fn json(db: &Connection, sid: &str, column: &str) -> Result<Option<Value>> {
    one(db, &latest_sql(column), [sid], |r| json_col(r, column)).map(Option::flatten)
}

pub(super) fn revision(db: &Connection, sid: &str) -> Result<u64> {
    Ok(one(db, &latest_sql("fold_revision"), [sid], |r| r.get(0))?.unwrap_or_default())
}

pub(crate) fn pressure_stale(db: &Connection, sid: &str) -> Result<bool> {
    Ok(one(db, &latest_sql("pressure_stale"), [sid], |r| r.get(0))?.unwrap_or_default())
}

pub(super) fn pressure(db: &Connection, sid: &str) -> Result<PressureFacts> {
    Ok(PressureFacts {
        measurement: json(db, sid, "pressure_measurement")?,
        stale: pressure_stale(db, sid)?,
    })
}

type Reinspections = serde_json::Map<String, Value>;

fn decode_shown(row: &Row<'_>) -> rusqlite::Result<Reinspections> {
    let text: String = row.get("image_reinspections")?;
    serde_json::from_str(&text)
        .map_err(|error| crate::column_error(row, "image_reinspections", error))
}

pub(super) fn local_reinspections(db: &Connection, state: &str) -> Result<Reinspections> {
    Ok(one(
        db,
        "SELECT image_reinspections FROM session_turn_state
         WHERE id=?1 AND image_reinspections IS NOT NULL",
        [state],
        decode_shown,
    )?
    .unwrap_or_default())
}

pub(super) fn owned_iteration(scope: &Value, turn: &str, state: &str) -> Option<u64> {
    if scope["turn_id"] != turn || scope["state_id"] != state {
        return None;
    }
    scope["iteration"].as_u64()
}

fn iteration_done(db: &Connection, state: &str, position: u64) -> Result<Option<bool>> {
    one(
        db,
        "SELECT status='done' FROM session_turn_iteration
         WHERE session_turn_state_id=?1 AND position=?2",
        params![state, position],
        |r| r.get(0),
    )
}

pub(super) enum Show {
    Done(u64),
    Pending(u64),
    Unavailable,
}

pub(super) fn resolve_show(
    db: &Connection,
    scope: &Value,
    turn: &str,
    state: &str,
) -> Result<Show> {
    let Some(position) = owned_iteration(scope, turn, state) else {
        return Ok(Show::Unavailable);
    };
    let done = iteration_done(db, state, position)?;
    if done == Some(true) {
        return Ok(Show::Done(position));
    }
    if let Some(previous) = scope
        .get("previous")
        .and_then(|old| owned_iteration(old, turn, state))
        && iteration_done(db, state, previous)? == Some(true)
    {
        return Ok(Show::Done(previous));
    }
    Ok(if done.is_none() {
        Show::Pending(position)
    } else {
        Show::Unavailable
    })
}

fn pending_position(db: &Connection, turn: &str, state: &str) -> Result<Option<u64>> {
    if active_session(db, turn, state)?.is_none() {
        return Ok(None);
    }
    one(
        db,
        "SELECT coalesce(max(position)+1,1) FROM session_turn_iteration
         WHERE session_turn_state_id=?1",
        [state],
        |r| r.get(0),
    )
}

fn reinspection_sql() -> String {
    format!(
        "{CHAIN}
         SELECT s.id,s.session_turn_soul_id,s.image_reinspections
         FROM chain c CROSS JOIN session_turn_state s INDEXED BY idx_turn_fact_image_reinspections
         WHERE s.fact_branch=c.id AND s.image_reinspections IS NOT NULL
           AND s.id=(SELECT latest.id FROM session_turn_state latest
                     WHERE latest.session_turn_soul_id=s.session_turn_soul_id
                     ORDER BY latest.version DESC LIMIT 1)
         ORDER BY c.depth,s.fact_position DESC,s.version DESC"
    )
}

pub(super) fn reinspections(db: &Connection, sid: &str) -> Result<Reinspections> {
    let mut shown = Reinspections::new();
    let mut pending = Reinspections::new();
    let mut statement = db.prepare_cached(&reinspection_sql())?;
    let mut cursor = statement.query([sid])?;
    while let Some(row) = cursor.next()? {
        let state: String = row.get(0)?;
        let turn: String = row.get(1)?;
        for (id, scope) in decode_shown(row)? {
            if shown.contains_key(&id) {
                continue;
            }
            let (target, position) = match resolve_show(db, &scope, &turn, &state)? {
                Show::Done(position) => (&mut shown, position),
                Show::Pending(position)
                    if pending_position(db, &turn, &state)? == Some(position) =>
                {
                    (&mut pending, position)
                }
                Show::Pending(_) | Show::Unavailable => continue,
            };
            target
                .entry(id)
                .or_insert_with(|| serde_json::json!({"turn_id":turn,"iteration":position}));
        }
    }
    // A show precedes its iteration. Never hide an older success while it runs.
    for (id, scope) in pending {
        shown.entry(id).or_insert(scope);
    }
    Ok(shown)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn repeated_pending_show_keeps_the_completed_iteration_until_success() {
        let store = SqliteStore::memory().unwrap();
        let sid = store
            .session_create(&NewSession {
                root: "/work".into(),
                ..Default::default()
            })
            .unwrap();
        let turn = store
            .turn_create(&NewTurn {
                session_id: sid.clone(),
                ..Default::default()
            })
            .unwrap();
        let state = store.turn_states(&turn).unwrap()[0].state_id.clone();
        let append = || {
            store
                .iteration_append(&NewIteration {
                    turn_id: turn.clone(),
                    ..Default::default()
                })
                .unwrap()
        };
        assert!(store.save_reinspection(&turn, &state, "photo", 1).unwrap());
        append();
        for _ in 0..2 {
            assert!(store.save_reinspection(&turn, &state, "photo", 2).unwrap());
        }
        assert!(store.save_reinspection(&turn, &state, "future", 3).unwrap());
        let shown = store.session_reinspections(&sid).unwrap();
        assert_eq!(shown.len(), 1);
        assert_eq!(shown["photo"]["iteration"], 1);
        append();
        let shown = store.session_reinspections(&sid).unwrap();
        assert_eq!(shown["photo"]["iteration"], 2);
        assert_eq!(shown["future"]["iteration"], 3);
    }

    #[test]
    fn only_the_row_owner_can_claim_an_iteration() {
        let store = SqliteStore::memory().unwrap();
        let sid = store
            .session_create(&NewSession {
                root: "/work".into(),
                ..Default::default()
            })
            .unwrap();
        let turn = store
            .turn_create(&NewTurn {
                session_id: sid.clone(),
                ..Default::default()
            })
            .unwrap();
        let state = store.turn_states(&turn).unwrap()[0].state_id.clone();
        store
            .iteration_append(&NewIteration {
                turn_id: turn.clone(),
                ..Default::default()
            })
            .unwrap();
        let shown = serde_json::json!({
            "missing":{"turn_id":turn,"iteration":1},
            "invalid":{"turn_id":turn,"iteration":2,
                "previous":{"turn_id":turn,"state_id":state,"iteration":1}},
            "other":{"turn_id":turn,"state_id":"other","iteration":2},
            "wrong_turn":{"turn_id":"other","state_id":state,"iteration":1},
            "previous":{"turn_id":turn,"state_id":state,"iteration":2,
                "previous":{"turn_id":turn,"state_id":"other","iteration":1}}
        });
        store
            .write(|db| {
                db.execute(
                    "UPDATE session_turn_state SET image_reinspections=?1 WHERE id=?2",
                    params![payload::pack(&shown)?, state],
                )?;
                Ok(())
            })
            .unwrap();
        let actual = store.session_reinspections(&sid).unwrap();
        assert_eq!(actual.len(), 1);
        assert_eq!(
            actual["previous"],
            serde_json::json!({"turn_id":turn,"iteration":2})
        );
    }

    #[test]
    fn each_fact_seeks_by_branch_without_visiting_empty_turns() {
        use rusqlite::StatementStatus::{FullscanStep, VmStep};

        let store = SqliteStore::memory().unwrap();
        store
            .write(|db| {
                db.execute_batch(
                    "INSERT INTO session_soul(id,created_at) VALUES('session',0),('other',0);
                     INSERT INTO session_root(id,root,created_at) VALUES('work','/',0),('else','/',0);
                     INSERT INTO session_state(id,session_soul_id,root_id,version,created_at)
                     VALUES('branch','session','work',0,0),('foreign','other','else',0,0);",
                )?;
                let grow = |start, end| -> Result<()> {
                    db.execute(
                        "WITH RECURSIVE n(i) AS (SELECT ?1 UNION ALL SELECT i+1 FROM n WHERE i<?2)
                         INSERT INTO session_turn_soul(id,session_state_id,position,created_at)
                         SELECT id||i,id,i,0 FROM session_state CROSS JOIN n",
                        params![start, end],
                    )?;
                    db.execute(
                        "INSERT INTO session_turn_state(id,session_turn_soul_id,version,status,created_at)
                         SELECT id,id,0,'done',0 FROM session_turn_soul WHERE position>=?1",
                        [start],
                    )?;
                    db.execute(
                        "UPDATE session_turn_state SET fold_revision=1,
                         pressure_measurement='{}',pressure_stale=0,image_reinspections='{}'
                         WHERE id='branch1' OR id LIKE 'foreign%'",
                        [],
                    )?;
                    Ok(())
                };
                grow(1, 10)?;
                assert_eq!(events::latest(db, "session")?, (0, 0));
                db.execute(
                    "INSERT INTO session_fold_event(state_id,removed,added,result_count)
                     VALUES('branch1','[]','[{}]',1)",
                    [],
                )?;
                assert_eq!(events::latest(db, "session")?, (1, 1));
                let measure = |query: &str| -> Result<i32> {
                    let mut stmt = db.prepare(query)?;
                    let hits = stmt
                        .query_map(["session"], |_| Ok(1_usize))?
                        .sum::<rusqlite::Result<usize>>()?;
                    assert_eq!(hits, 1, "{query}");
                    assert_eq!(stmt.get_status(FullscanStep), 0, "{query}");
                    Ok(stmt.get_status(VmStep))
                };
                let head = events::latest_event_sql();
                let mut baseline = vec![(measure(&head)?, head)];
                // SQLITE_OMIT_EXPLAIN runs the underlying SELECT without emitting a plan.
                let explains = db
                    .prepare("EXPLAIN QUERY PLAN SELECT 1 WHERE 0")?
                    .exists([])?;
                for column in [
                    "fold_revision",
                    "pressure_measurement",
                    "pressure_stale",
                    "image_reinspections",
                ] {
                    let query = if column == "image_reinspections" {
                        reinspection_sql()
                    } else {
                        latest_sql(column)
                    };
                    assert!(query.contains(&format!("INDEXED BY idx_turn_fact_{column}")));
                    assert!(!query.split_whitespace().any(|word| word == "session_turn_soul"));
                    let sql = format!("EXPLAIN QUERY PLAN {query}");
                    baseline.push((measure(&query)?, query));
                    if !explains {
                        continue;
                    }
                    let plan = db
                        .prepare(&sql)?
                        .query_map(["session"], |r| r.get::<_, String>(3))?
                        .collect::<rusqlite::Result<Vec<_>>>()?;
                    let seek = format!("idx_turn_fact_{column} (fact_branch=?)");
                    assert!(
                        plan.iter().any(|line| line.contains(&seek)),
                        "{column}: {plan:?}"
                    );
                    assert!(
                        !plan.iter().any(|line| {
                            line.split_whitespace().any(|part| part == "session_turn_soul")
                                || line.starts_with("SCAN latest")
                        }),
                        "{column}: {plan:?}"
                    );
                }
                grow(11, 500)?;
                for (steps, query) in baseline {
                    assert_eq!(measure(&query)?, steps, "{query}");
                }
                Ok(())
            })
            .unwrap();
    }
}
