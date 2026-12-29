//! Branch-local fold changes. A retry inherits every earlier change.

use super::*;

mod replay;

// A replacement can advance the revision without changing the array.
pub(super) const LATEST: &str = text!(
    CHAIN,
    " SELECT id,result_count FROM session_fold_event WHERE state_id=(
         SELECT (SELECT s.id FROM session_turn_state s INDEXED BY idx_turn_fact_fold_revision
                 WHERE s.fact_branch=c.id AND s.fold_revision IS NOT NULL
                   AND EXISTS (SELECT 1 FROM session_fold_event WHERE state_id=s.id)
                 ORDER BY s.fact_position DESC,s.version DESC LIMIT 1) AS candidate
         FROM chain c WHERE candidate IS NOT NULL ORDER BY c.depth LIMIT 1)
     ORDER BY id DESC LIMIT 1"
);
const EVENTS: &str = text!(
    CHAIN,
    " SELECT e.removed,e.added,e.result_count FROM chain c
     CROSS JOIN session_turn_state s INDEXED BY idx_turn_fact_fold_revision
     CROSS JOIN session_fold_event e INDEXED BY idx_fold_event_state
     WHERE s.fact_branch=c.id AND s.fold_revision IS NOT NULL AND e.state_id=s.id
     ORDER BY c.depth DESC,s.fact_position,s.version,e.id"
);

pub(super) fn latest(db: &Connection, sid: &str) -> Result<(u64, usize)> {
    let latest = one(db, LATEST, [sid], |r| Ok((r.get(0)?, r.get(1)?)))?;
    Ok(latest.unwrap_or_default())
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

fn result_count(count: usize, removed: &[usize], added: usize) -> Result<usize> {
    count
        .checked_sub(removed.len())
        .and_then(|n| n.checked_add(added))
        .ok_or(Error::Invalid("Fold count overflow."))
}

/// The added intents of an event. Each one in another form is `None`: a later event can remove it.
fn added(cells: &mut Cells<'_>) -> rusqlite::Result<Vec<Option<Intent>>> {
    let added = cells.json_or(|rows| {
        let rows = rows.as_array()?.iter();
        Some(rows.map(|row| Intent::deserialize(row).ok()).collect())
    });
    Ok(added?.unwrap_or_default())
}

pub(super) fn replay(db: &Connection, sid: &str) -> Result<Vec<Option<Intent>>> {
    let mut statement = db.prepare_cached(EVENTS)?;
    let mut rows = statement.query([sid])?;
    let mut intents = replay::Replay::default();
    let mut count = 0;
    while let Some(row) = rows.next()? {
        let mut cells = Cells::new(row);
        let removed: Vec<usize> = cells.list()?;
        let added = added(&mut cells)?;
        count = result_count(count, &removed, added.len())?;
        intents.apply(&removed, added)?;
        if count != cells.get::<usize>()? {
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
    intent: &Intent,
) -> Result<u64> {
    validate(removed, count)?;
    let result_count = result_count(count, removed, 1)?;
    let revision = prior
        .checked_add(1)
        .ok_or(Error::Invalid("Fold revision overflow."))?;
    crate::execute_cached(
        db,
        "UPDATE session_turn_state SET fold_revision=?2,pressure_stale=1 WHERE id=?1",
        params![state.as_str(), revision],
    )?;
    crate::execute_cached(
        db,
        "INSERT INTO session_fold_event(state_id,removed,added,result_count) VALUES(?1,?2,?3,?4)",
        params![
            state.as_str(),
            vis_codec::json::to_string(removed)?,
            vis_codec::json::to_string(&[intent])?,
            result_count
        ],
    )?;
    Ok(revision)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::turns::prompt_queries::measured;

    fn intent(gist: &str) -> Intent {
        Intent {
            gist: Some(gist.into()),
            ..Intent::default()
        }
    }

    /// Fold on the newest head.
    fn fold(
        db: &SqliteStore,
        sid: &str,
        (turn, state): (&str, &TurnStateId),
        removed: &[usize],
        gist: &str,
    ) -> FoldHead {
        let head = db.fold_head(sid).unwrap();
        let saved = db.append_fold(turn, state, head, removed, &intent(gist));
        saved.unwrap().unwrap()
    }

    fn gists(db: &SqliteStore, sid: &str) -> Vec<Option<String>> {
        let saved = db.session_folds(sid).unwrap().intents;
        saved.into_iter().map(|fold| fold?.gist).collect()
    }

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
        let head = fold(&db, &sid, (&turn, &state), &[], "first");
        let (read_head, saved) = db.fold_snapshot(&sid).unwrap();
        assert_eq!(read_head, head);
        assert_eq!(saved.revision, head.0);
        assert_eq!(saved.intents, [Some(intent("first"))]);
        assert_ne!(head.1, 0);
        assert!(db.save_pressure(&turn, &state, &measured(1)).unwrap());
        let stale = (head.0, 0);
        assert_eq!(
            db.append_fold(&turn, &state, stale, &[0], &intent("second"))
                .unwrap(),
            None
        );
        assert_eq!(db.fold_snapshot(&sid).unwrap(), (head, saved));
        assert!(!db.session_pressure(&sid).unwrap().stale);
    }

    #[test]
    fn replay_rejects_corrupt_intermediate_and_final_counts() -> Result<()> {
        for (first, last) in [(3, 1), (1, 0)] {
            let (db, sid, turn, state) = running();
            fold(&db, &sid, (&turn, &state), &[], "a");
            fold(&db, &sid, (&turn, &state), &[0], "b");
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
        fold(&db, &sid, (&turn, &state), &[], "a");
        fold(&db, &sid, (&turn, &state), &[], "b");
        fold(&db, &sid, (&turn, &state), &[0], "new");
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
    fn replay_keeps_retry_order() {
        let (db, sid, turn, state) = running();
        assert_eq!(db.fold_head(&sid).unwrap(), (0, 0));
        for gist in ["a", "b", "c"] {
            fold(&db, &sid, (&turn, &state), &[], gist);
        }
        let (revision, head) = db.fold_head(&sid).unwrap();
        assert_eq!(revision, 3);
        assert!(head > 0);
        let retry = db.turn_retry(&turn, None, None, None).unwrap().unwrap();
        let intent = intent("new");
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
        assert_eq!(db.session_folds(&sid).unwrap().revision, 4);
        assert_eq!(gists(&db, &sid), [Some("b".into()), Some("new".into())]);
    }

    #[test]
    fn out_of_range_removal_preserves_head_and_pressure() {
        let (db, sid, turn, state) = running();
        let intent = intent("new");
        assert!(
            db.append_fold(&turn, &state, (0, 0), &[0], &intent)
                .is_err()
        );
        fold(&db, &sid, (&turn, &state), &[], "a");
        fold(&db, &sid, (&turn, &state), &[], "b");
        let retry = db.turn_retry(&turn, None, None, None).unwrap().unwrap();
        assert!(db.save_pressure(&turn, &retry, &measured(1)).unwrap());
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
    fn a_fold_in_an_old_form_stays_until_a_later_fold_removes_it() {
        let (db, sid, turn, state) = running();
        fold(&db, &sid, (&turn, &state), &[], "a");
        fold(&db, &sid, (&turn, &state), &[], "b");
        db.write(|conn| {
            conn.execute("DROP TRIGGER trg_fold_event_immutable", [])?;
            conn.execute(
                "UPDATE session_fold_event SET added='[\"old\"]'
                 WHERE id=(SELECT min(id) FROM session_fold_event)",
                [],
            )?;
            Ok(())
        })
        .unwrap();
        assert_eq!(gists(&db, &sid), [None, Some("b".into())]);
        fold(&db, &sid, (&turn, &state), &[0], "c");
        assert_eq!(gists(&db, &sid), [Some("b".into()), Some("c".into())]);
    }

    #[test]
    fn failed_event_insert_rolls_back_revision_and_pressure() {
        let (db, sid, turn, state) = running();
        let intent = intent("new");
        assert!(db.save_pressure(&turn, &state, &measured(1)).unwrap());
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
