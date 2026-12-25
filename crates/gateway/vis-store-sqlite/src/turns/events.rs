//! Branch-local fold changes. A retry inherits every earlier change.

use super::*;

mod replay;

// A replacement can advance the revision without changing the array.
pub(super) fn latest_event_sql() -> String {
    format!(
        "{CHAIN}
         SELECT id,result_count FROM session_fold_event WHERE state_id=(
             SELECT (SELECT s.id FROM session_turn_state s INDEXED BY idx_turn_fact_fold_revision
                     WHERE s.fact_branch=c.id AND s.fold_revision IS NOT NULL
                       AND EXISTS (SELECT 1 FROM session_fold_event WHERE state_id=s.id)
                     ORDER BY s.fact_position DESC,s.version DESC LIMIT 1) AS candidate
             FROM chain c WHERE candidate IS NOT NULL ORDER BY c.depth LIMIT 1)
         ORDER BY id DESC LIMIT 1"
    )
}

pub(super) fn latest(db: &Connection, sid: &str) -> Result<(u64, usize)> {
    Ok(one(db, &latest_event_sql(), [sid], |r| {
        Ok((r.get(0)?, r.get(1)?))
    })?
    .unwrap_or_default())
}

fn validate(removed: &[usize], count: usize) -> Result<()> {
    if !removed.is_sorted_by(|a, b| a < b) {
        return Err(Error::Invalid("Fold removals must be strictly increasing."));
    }
    if removed.last().is_some_and(|&last| last >= count) {
        return Err(Error::Invalid("Fold removal out of range."));
    }
    Ok(())
}

fn result_count(count: usize, removed: &[usize], added: &[Value]) -> Result<usize> {
    count
        .checked_sub(removed.len())
        .and_then(|n| n.checked_add(added.len()))
        .ok_or(Error::Invalid("Fold count overflow."))
}

pub(super) fn replay(db: &Connection, sid: &str) -> Result<Vec<Value>> {
    let mut statement = db.prepare_cached(&format!(
        "{CHAIN}
         SELECT e.removed,e.added,e.result_count FROM chain c
         CROSS JOIN session_turn_state s INDEXED BY idx_turn_fact_fold_revision
         CROSS JOIN session_fold_event e INDEXED BY idx_fold_event_state
         WHERE s.fact_branch=c.id AND s.fold_revision IS NOT NULL AND e.state_id=s.id
         ORDER BY c.depth DESC,s.fact_position,s.version,e.id"
    ))?;
    let mut rows = statement.query([sid])?;
    let mut intents = replay::Replay::default();
    let mut count = 0;
    while let Some(row) = rows.next()? {
        let removed: Vec<usize> = serde_json::from_str(&row.get::<_, String>(0)?)?;
        let added: Vec<Value> = serde_json::from_str(&row.get::<_, String>(1)?)?;
        count = result_count(count, &removed, &added)?;
        intents.apply(&removed, added)?;
        if count != row.get::<_, usize>(2)? {
            return Err(Error::Invalid("Inconsistent fold count."));
        }
    }
    Ok(intents.finish())
}

pub(super) fn record(
    db: &Connection,
    state: &TurnStateId,
    prior: u64,
    count: usize,
    removed: &[usize],
    added: &[Value],
) -> Result<bool> {
    validate(removed, count)?;
    let result_count = result_count(count, removed, added)?;
    let revision = prior
        .checked_add(1)
        .ok_or(Error::Invalid("Fold revision overflow."))?;
    crate::execute_cached(
        db,
        "UPDATE session_turn_state SET fold_revision=?2,pressure_stale=1 WHERE id=?1",
        params![state.as_str(), revision],
    )?;
    if !removed.is_empty() || !added.is_empty() {
        crate::execute_cached(
            db,
            "INSERT INTO session_fold_event(state_id,removed,added,result_count) VALUES(?1,?2,?3,?4)",
            params![
                state.as_str(),
                serde_json::to_string(removed)?,
                serde_json::to_string(added)?,
                result_count
            ],
        )?;
    }
    Ok(true)
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn running() -> (SqliteStore, String, String, TurnStateId) {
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
        (store, sid, turn, state)
    }

    #[test]
    fn same_revision_with_another_event_cannot_replace_the_snapshot() {
        let (db, sid, turn, state) = running();
        let intent = json!({"gist":"first"});
        let head = db
            .append_fold(&turn, &state, (0, 0), &[], &intent)
            .unwrap()
            .unwrap();
        let (read_head, saved) = db.fold_snapshot(&sid).unwrap();
        assert_eq!(read_head, head);
        assert_eq!(saved.revision, head.0);
        assert_eq!(saved.intents, json!([intent]));
        assert_ne!(head.1, 0);
        assert!(
            db.save_pressure(&turn, &state, &json!({"tokens":1}))
                .unwrap()
        );
        let stale = (head.0, 0);
        assert_eq!(
            db.append_fold(&turn, &state, stale, &[0], &json!({}))
                .unwrap(),
            None
        );
        assert_eq!(db.fold_snapshot(&sid).unwrap(), (head, saved));
        assert!(!db.session_pressure(&sid).unwrap().stale);
    }

    #[test]
    fn replay_rejects_corrupt_intermediate_and_final_counts() -> Result<()> {
        for (first, last) in [(3, 1), (2, 0)] {
            let (db, sid, turn, state) = running();
            assert!(db.save_folds(&turn, &state, 0, &json!([1, 2]))?);
            assert!(db.save_folds(&turn, &state, 1, &json!([2]))?);
            db.write(|conn| {
                conn.execute("DROP TRIGGER trg_fold_event_immutable", [])?;
                conn.execute(
                    "UPDATE session_fold_event SET result_count =
                     CASE WHEN id=(SELECT min(id) FROM session_fold_event) THEN ?1 ELSE ?2 END",
                    [first, last],
                )?;
                Ok(())
            })?;
            assert!(db.session_folds(&sid).is_err());
        }
        Ok(())
    }

    #[test]
    fn replay_rejects_invalid_stored_removals() -> Result<()> {
        let (db, sid, turn, state) = running();
        assert!(db.save_folds(&turn, &state, 0, &json!([1, 2]))?);
        let head = db.fold_head(&sid)?;
        assert!(
            db.append_fold(&turn, &state, head, &[0], &json!({"gist":"new"}))?
                .is_some()
        );
        db.write(|conn| {
            conn.execute("DROP TRIGGER trg_fold_event_immutable", [])?;
            Ok(())
        })?;
        for removed in ["[1,0]", "[0,0]", "[0,2]"] {
            db.write(|conn| {
                conn.execute(
                    "UPDATE session_fold_event SET removed=?1 WHERE id=(SELECT max(id) FROM session_fold_event)",
                    [removed],
                )?;
                Ok(())
            })?;
            assert!(db.session_folds(&sid).is_err());
        }
        Ok(())
    }

    #[test]
    fn replay_keeps_retry_order_and_skips_unchanged_snapshots() {
        let (db, sid, turn, state) = running();
        assert_eq!(db.fold_head(&sid).unwrap(), (0, 0));
        let initial = json!([1, 2, 1, 3]);
        assert!(db.save_folds(&turn, &state, 0, &initial).unwrap());
        let next = json!([2, 3, 1]);
        let (removed, added) = fold_diff(initial.as_array().unwrap(), next.as_array().unwrap());
        assert_eq!(removed, [0, 2]);
        assert_eq!(added, [json!(1)]);
        assert!(db.save_folds(&turn, &state, 1, &next).unwrap());
        let (revision, head) = db.fold_head(&sid).unwrap();
        assert_eq!(revision, 2);
        assert!(head > 0);
        let retry = db.turn_retry(&turn, None, None, None).unwrap().unwrap();
        assert!(db.save_folds(&turn, &retry, 2, &next).unwrap());
        assert_eq!(db.fold_head(&sid).unwrap(), (3, head));
        let intent = json!({"gist":"new"});
        assert!(
            db.append_fold(&turn, &state, (3, head), &[], &intent)
                .unwrap()
                .is_none()
        );
        assert!(
            db.append_fold(&turn, &retry, (2, head), &[], &intent)
                .unwrap()
                .is_none()
        );
        assert!(
            db.append_fold(&turn, &retry, (3, head), &[1, 1], &intent)
                .is_err()
        );
        assert!(
            db.append_fold(&turn, &retry, (3, head), &[0, 2], &intent)
                .unwrap()
                .is_some()
        );
        assert!(db.fold_head(&sid).unwrap().1 > head);
        let folds = db.session_folds(&sid).unwrap();
        assert_eq!(folds.revision, 4);
        assert_eq!(folds.intents, json!([3, intent]));
    }

    #[test]
    fn out_of_range_removal_preserves_head_and_pressure() {
        let (db, sid, turn, state) = running();
        let intent = json!({"gist":"new"});
        assert!(
            db.append_fold(&turn, &state, (0, 0), &[0], &intent)
                .is_err()
        );
        assert!(db.save_folds(&turn, &state, 0, &json!([1, 2])).unwrap());
        let retry = db.turn_retry(&turn, None, None, None).unwrap().unwrap();
        assert!(
            db.save_pressure(&turn, &retry, &json!({"tokens":1}))
                .unwrap()
        );
        let head = db.fold_head(&sid).unwrap();
        let pressure = db.session_pressure(&sid).unwrap();
        assert!(!pressure.stale);
        assert!(
            db.append_fold(&turn, &retry, head, &[0, 2], &intent)
                .is_err()
        );
        assert_eq!(db.fold_head(&sid).unwrap(), head);
        assert_eq!(db.session_pressure(&sid).unwrap(), pressure);
        let next = db
            .append_fold(&turn, &retry, head, &[0, 1], &intent)
            .unwrap()
            .unwrap();
        assert!(db.append_fold(&turn, &retry, next, &[1], &intent).is_err());
    }

    #[test]
    fn failed_event_insert_rolls_back_revision_and_pressure() {
        let (db, sid, turn, state) = running();
        let intent = json!({"gist":"new"});
        assert!(
            db.save_pressure(&turn, &state, &json!({"tokens":1}))
                .unwrap()
        );
        db.write(|conn| {
            conn.execute_batch(
                "CREATE TRIGGER reject_fold BEFORE INSERT ON session_fold_event
                 BEGIN SELECT raise(FAIL,'reject'); END;",
            )?;
            Ok(())
        })
        .unwrap();
        assert!(db.append_fold(&turn, &state, (0, 0), &[], &intent).is_err());
        assert_eq!(db.fold_head(&sid).unwrap(), (0, 0));
        assert!(!db.session_pressure(&sid).unwrap().stale);
    }
}
