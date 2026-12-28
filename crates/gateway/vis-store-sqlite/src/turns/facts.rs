//! Folds and pressure inherit across retries. Image scopes belong to one run.

use super::*;
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;
use vis_contract::foreign;

pub(super) fn active_session(
    db: &Connection,
    turn: &str,
    state: &TurnStateId,
) -> Result<Option<String>> {
    const ACTIVE: &str = text!(
        "SELECT st.session_soul_id FROM session_turn_state ts
         JOIN session_turn_soul q ON q.id=ts.session_turn_soul_id
         JOIN session_state st ON st.id=q.session_state_id
         WHERE ts.id=(",
        LATEST_TURN,
        ") AND ts.id=?2 AND ts.status='running'
           AND NOT EXISTS (SELECT 1 FROM session_state newer
               WHERE newer.session_soul_id=st.session_soul_id AND newer.version>st.version)
           AND NOT EXISTS (SELECT 1 FROM session_turn_soul later
               WHERE later.session_state_id=st.id AND later.position>q.position)"
    );
    one(db, ACTIVE, params![turn, state.as_str()], |r| r.get(0))
}

// Keep only the nearest hit while walking the chain. Read its payload last.
macro_rules! latest {
    ($column:literal) => {
        text!(
            CHAIN,
            " SELECT ",
            $column,
            " FROM session_turn_state WHERE rowid=(
           SELECT (SELECT s.rowid FROM session_turn_state s
             INDEXED BY idx_turn_fact_",
            $column,
            " WHERE s.fact_branch=c.id AND s.",
            $column,
            " IS NOT NULL ORDER BY s.fact_position DESC,s.version DESC LIMIT 1) AS candidate FROM chain c
           WHERE candidate IS NOT NULL ORDER BY depth LIMIT 1)"
        )
    };
}
const FOLD_REVISION: &str = latest!("fold_revision");
pub(super) const PRESSURE_MEASUREMENT: &str = latest!("pressure_measurement");
const PRESSURE_STALE: &str = latest!("pressure_stale");

pub(super) fn revision(db: &Connection, sid: &str) -> Result<u64> {
    Ok(one(db, FOLD_REVISION, [sid], |r| r.get(0))?.unwrap_or_default())
}

pub(crate) fn pressure_stale(db: &Connection, sid: &str) -> Result<bool> {
    Ok(one(db, PRESSURE_STALE, [sid], |r| r.get(0))?.unwrap_or_default())
}

pub(super) fn pressure(db: &Connection, sid: &str) -> Result<PressureFacts> {
    Ok(PressureFacts {
        measurement: one(db, PRESSURE_MEASUREMENT, [sid], |r| {
            Cells::new(r).json_or(|old| serde_json::from_value(old).ok())
        })?
        .flatten(),
        stale: pressure_stale(db, sid)?,
    })
}

/// The stored steps by the id of their image, in their stored order.
type Stored = serde_json::Map<String, Value>;

fn decode_shown(cells: &mut Cells<'_>) -> rusqlite::Result<Stored> {
    Ok(cells.json()?.unwrap_or_default())
}

pub(super) fn local_reinspections(db: &Connection, state: &TurnStateId) -> Result<Stored> {
    Ok(one(
        db,
        "SELECT image_reinspections FROM session_turn_state
         WHERE id=?1 AND image_reinspections IS NOT NULL",
        [state.as_str()],
        |r| decode_shown(&mut Cells::new(r)),
    )?
    .unwrap_or_default())
}

/// The step that showed an image again: a value of `image_reinspections`. A stored value of
/// another shape belongs to no run.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
#[serde(default)]
pub(crate) struct Shown {
    #[serde(deserialize_with = "foreign::filled")]
    turn_id: Option<String>,
    #[serde(deserialize_with = "foreign::filled")]
    state_id: Option<String>,
    #[serde(deserialize_with = "foreign::count")]
    iteration: Option<u64>,
    /// The last step that showed it before, while this one is not done.
    #[serde(
        deserialize_with = "foreign::maybe",
        skip_serializing_if = "Option::is_none"
    )]
    pub(crate) previous: Option<Box<Self>>,
}

impl Shown {
    pub(crate) fn new(turn: &str, state: &TurnStateId, iteration: u64) -> Self {
        Self {
            turn_id: Some(turn.to_owned()),
            state_id: Some(state.as_str().to_owned()),
            iteration: Some(iteration),
            previous: None,
        }
    }

    /// The position of the step, when it is a step of this run.
    pub(crate) fn owned_iteration(&self, turn: &str, state: &TurnStateId) -> Option<u64> {
        let is_owned = self.turn_id.as_deref() == Some(turn)
            && self.state_id.as_deref() == Some(state.as_str());
        self.iteration.filter(|_| is_owned)
    }
}

fn iteration_done(db: &Connection, state: &TurnStateId, position: u64) -> Result<Option<bool>> {
    one(
        db,
        "SELECT status='done' FROM session_turn_iteration
         WHERE session_turn_state_id=?1 AND position=?2",
        params![state.as_str(), position],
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
    scope: &Shown,
    turn: &str,
    state: &TurnStateId,
) -> Result<Show> {
    let Some(position) = scope.owned_iteration(turn, state) else {
        return Ok(Show::Unavailable);
    };
    let done = iteration_done(db, state, position)?;
    if done == Some(true) {
        return Ok(Show::Done(position));
    }
    let previous = scope.previous.as_deref();
    if let Some(previous) = previous.and_then(|old| old.owned_iteration(turn, state))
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

fn pending_position(db: &Connection, turn: &str, state: &TurnStateId) -> Result<Option<u64>> {
    if active_session(db, turn, state)?.is_none() {
        return Ok(None);
    }
    one(
        db,
        "SELECT coalesce(max(position)+1,1) FROM session_turn_iteration
         WHERE session_turn_state_id=?1",
        [state.as_str()],
        |r| r.get(0),
    )
}

const REINSPECTIONS: &str = text!(
    CHAIN,
    " SELECT s.id,s.session_turn_soul_id,s.image_reinspections
     FROM chain c CROSS JOIN session_turn_state s INDEXED BY idx_turn_fact_image_reinspections
     WHERE s.fact_branch=c.id AND s.image_reinspections IS NOT NULL
       AND s.id=(SELECT latest.id FROM session_turn_state latest
                 WHERE latest.session_turn_soul_id=s.session_turn_soul_id
                 ORDER BY latest.version DESC LIMIT 1)
     ORDER BY c.depth,s.fact_position DESC,s.version DESC"
);

pub(super) fn reinspections(db: &Connection, sid: &str) -> Result<BTreeMap<String, Reinspection>> {
    let mut shown = BTreeMap::new();
    let mut pending = BTreeMap::new();
    let mut statement = db.prepare_cached(REINSPECTIONS)?;
    let mut cursor = statement.query([sid])?;
    while let Some(row) = cursor.next()? {
        let mut cells = Cells::new(row);
        let state: TurnStateId = cells.id()?;
        let turn: String = cells.get()?;
        for (id, scope) in decode_shown(&mut cells)? {
            if shown.contains_key(&id) {
                continue;
            }
            let (target, iteration) = match resolve_show(db, &foreign::view(&scope), &turn, &state)?
            {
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
                .or_insert_with(|| Reinspection::new(turn.as_str(), iteration));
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
                    params![payload::pack(&shown)?, state.as_str()],
                )?;
                Ok(())
            })
            .unwrap();
        let actual = store.session_reinspections(&sid).unwrap();
        assert_eq!(actual.len(), 1);
        assert_eq!(actual["previous"], Reinspection::new(turn, 2));
    }

    #[test]
    fn a_measurement_of_another_shape_counts_as_none() {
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
        for (saved, tokens) in [
            (
                r#"{"latest_measured_input_tokens":7,"hint":"old"}"#,
                Some(Some(7)),
            ),
            ("{}", Some(None)),
            (r#"{"latest_measured_input_tokens":"many"}"#, None),
            ("null", None),
            ("7", None),
        ] {
            store
                .write(|db| {
                    db.execute(
                        "UPDATE session_turn_state SET pressure_measurement=?1,pressure_stale=1
                         WHERE session_turn_soul_id=?2",
                        [saved, &turn],
                    )?;
                    Ok(())
                })
                .unwrap();
            let facts = store.session_pressure(&sid).unwrap();
            assert!(facts.stale);
            let read = facts
                .measurement
                .map(|found| found.latest_measured_input_tokens);
            assert_eq!(read, tokens, "{saved}");
        }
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
                let head = events::LATEST;
                let mut baseline = vec![(measure(head)?, head)];
                // SQLITE_OMIT_EXPLAIN runs the underlying SELECT without emitting a plan.
                let explains = db
                    .prepare("EXPLAIN QUERY PLAN SELECT 1 WHERE 0")?
                    .exists([])?;
                for (column, query) in [
                    ("fold_revision", FOLD_REVISION),
                    ("pressure_measurement", PRESSURE_MEASUREMENT),
                    ("pressure_stale", PRESSURE_STALE),
                    ("image_reinspections", REINSPECTIONS),
                ] {
                    assert!(query.contains(&format!("INDEXED BY idx_turn_fact_{column}")));
                    assert!(!query.split_whitespace().any(|word| word == "session_turn_soul"));
                    let sql = format!("EXPLAIN QUERY PLAN {query}");
                    baseline.push((measure(query)?, query));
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
                    assert_eq!(measure(query)?, steps, "{query}");
                }
                Ok(())
            })
            .unwrap();
    }
}
