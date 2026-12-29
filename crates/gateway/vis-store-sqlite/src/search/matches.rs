//! The matches that a session search shows.
//!
//! A common word matches thousands of steps, and each step is a row in a table of a gigabyte.
//! So a search with many matches reads none of these rows: small indexes name their owners.
use super::{REPLY, REQUEST, VISIBLE};
use crate::{Result, one, rows, select_rows};
use rusqlite::{Connection, params};
use std::collections::HashMap;

/// The newest matches that a search reads on each side.
const LIMIT: usize = 20_000;
/// One read of a matched row takes as long as about 20 entries of an index. It takes much longer
/// when the row is not in memory.
const SCAN_FROM: usize = 20;

/// The highest row number, which is near the count of the rows.
const REQUEST_SIZE: &str = "SELECT coalesce(max(rowid),0) FROM session_message";
const REPLY_SIZE: &str = "SELECT coalesce(max(rowid),0) FROM session_turn_iteration";
/// The branch of one matched row.
const REQUEST_BRANCH: &str = "SELECT q.session_state_id FROM session_message m JOIN session_turn_soul q ON q.id=m.turn_id WHERE m.rowid=?1";
const REPLY_BRANCH: &str = "SELECT q.session_state_id FROM session_turn_iteration i JOIN session_turn_state st ON st.id=i.session_turn_state_id JOIN session_turn_soul q ON q.id=st.session_turn_soul_id WHERE i.rowid=?1";
/// Each request with its branch, each reply with its attempt and each attempt with its branch.
/// Indexes alone answer these.
const REQUESTS: &str = "SELECT m.rowid,q.session_state_id FROM session_turn_soul q INDEXED BY idx_session_turn_soul_summary CROSS JOIN session_message m ON m.turn_id=q.id";
const REPLIES: &str = "SELECT rowid,session_turn_state_id FROM session_turn_iteration";
const ATTEMPTS: &str = "SELECT st.id,q.session_state_id FROM session_turn_soul q CROSS JOIN session_turn_state st ON st.session_turn_soul_id=q.id";

/// The session of a match.
#[derive(Clone, Copy)]
struct Owner {
    session: i64,
    /// Not for a subagent, a session that nobody claimed or a session of another channel.
    is_shown: bool,
}

/// The owner of each branch that the search names.
fn branches(
    db: &Connection,
    ids: Option<&str>,
    channel: Option<&str>,
) -> Result<HashMap<String, Owner>> {
    let sql = format!(
        "SELECT s.id,cs.rowid,{VISIBLE} FROM session_state s JOIN session_soul cs ON cs.id=s.session_soul_id
        WHERE ?2 IS NULL OR cs.id IN (SELECT value FROM json_each(?2))"
    );
    let owners = rows(db, &sql, params![None::<String>, ids, channel], |r| {
        let (session, is_shown) = (r.get(1)?, r.get(2)?);
        Ok((r.get(0)?, Owner { session, is_shown }))
    })?;
    Ok(owners.into_iter().collect())
}

/// The owner of each of `rids`, which go from the newest row to the oldest.
fn owners(
    db: &Connection,
    reply: bool,
    rids: &[i64],
    branches: &HashMap<String, Owner>,
) -> Result<Vec<Option<Owner>>> {
    let (size, branch, source) = if reply {
        (REPLY_SIZE, REPLY_BRANCH, REPLIES)
    } else {
        (REQUEST_SIZE, REQUEST_BRANCH, REQUESTS)
    };
    let size: usize = one(db, size, [], |r| r.get(0))?.unwrap_or_default();
    if rids.len().saturating_mul(SCAN_FROM) < size {
        let owner = |rid| {
            let id = one(db, branch, [rid], |r| r.get::<_, String>(0))?;
            Ok(id.and_then(|id| branches.get(&id).copied()))
        };
        return rids.iter().map(owner).collect();
    }
    let mut attempts = HashMap::new();
    if reply {
        select_rows(db, ATTEMPTS, [], &mut |r| {
            if let Some(owner) =
                branches.get(r.get_ref(1)?.as_str().map_err(rusqlite::Error::from)?)
            {
                attempts.insert(r.get(0)?, *owner);
            }
            Ok(())
        })?;
    }
    let by_id = if reply { &attempts } else { branches };
    let mut found = vec![None; rids.len()];
    select_rows(db, source, [], &mut |r| {
        let rid: i64 = r.get(0)?;
        let at = rids.binary_search_by(|other| rid.cmp(other));
        if let Some(owner) = at.ok().and_then(|at| found.get_mut(at)) {
            *owner = by_id
                .get(r.get_ref(1)?.as_str().map_err(rusqlite::Error::from)?)
                .copied();
        }
        Ok(())
    })?;
    Ok(found)
}

/// The rows of the newest 6 matches in each of the 200 sessions with the newest matches.
pub(super) fn newest(
    db: &Connection,
    reply: bool,
    query: &str,
    ids: Option<&str>,
    channel: Option<&str>,
) -> Result<Vec<i64>> {
    let fts = if reply { REPLY } else { REQUEST };
    let sql = format!(
        "SELECT rowid FROM {fts} WHERE {fts} MATCH ?1 ORDER BY rowid DESC LIMIT coalesce(?2,-1)"
    );
    // Only the matches of the named sessions count for the limit.
    let limit = ids.is_none().then_some(LIMIT);
    let rids: Vec<i64> = rows(db, &sql, params![query, limit], |r| r.get(0))?;
    let owners = owners(db, reply, &rids, &branches(db, ids, channel)?)?;
    let found = rids.into_iter().zip(owners);
    let found = found.filter_map(|(rid, owner)| Some((rid, owner?)));
    let mut counts = HashMap::<i64, usize>::new();
    let mut kept = Vec::new();
    for (rid, Owner { session, is_shown }) in found.take(LIMIT) {
        if !is_shown || (counts.len() == 200 && !counts.contains_key(&session)) {
            continue;
        }
        let count = counts.entry(session).or_default();
        if *count < 6 {
            *count += 1;
            kept.push(rid);
        }
    }
    Ok(kept)
}

#[cfg(test)]
mod tests {
    use super::super::ACTIVITY;
    use crate::SqliteStore;
    use rusqlite::StatementStatus::{self, Run, VmStep};
    use vis_store::*;

    /// A session with `turns` turns of `steps` steps. Each request and each reply says "needle".
    fn add_session(store: &SqliteStore, channel: &str, turns: usize, steps: usize) -> String {
        let id = store
            .session_create(&NewSession {
                root: "/work".into(),
                channel: Some(channel.into()),
                ..Default::default()
            })
            .unwrap();
        for _ in 0..turns {
            let turn = store
                .turn_create(&NewTurn {
                    session_id: id.clone(),
                    user_request: Some("find the needle".into()),
                    ..Default::default()
                })
                .unwrap();
            for step in 0..steps {
                store
                    .iteration_append(&NewIteration {
                        turn_id: turn.clone(),
                        assistant_prose: Some(format!("needle number {step}")),
                        ..Default::default()
                    })
                    .unwrap();
            }
        }
        id
    }

    /// What SQLite counted for `sql` since the store opened.
    fn count(store: &SqliteStore, sql: &str, what: StatementStatus) -> i32 {
        store
            .read(|db| Ok(db.prepare_cached(sql)?.get_status(what)))
            .unwrap()
    }

    fn search(store: &SqliteStore, query: &str, ids: Option<&[String]>) -> Vec<SearchSession> {
        store.session_search(None, query, ids).unwrap()
    }

    /// The matched rows of a common word are all over a large table. A search that read each of
    /// them took seconds when they were not in memory.
    #[test]
    fn many_matches_are_found_from_indexes_alone() {
        let store = SqliteStore::memory().unwrap();
        for _ in 0..2 {
            add_session(&store, "api", 3, 20);
        }
        let found = search(&store, "needle", None);
        assert_eq!(found.len(), 2);
        // The number of named sessions does not matter.
        let mut names: Vec<_> = (0..300).map(|n| format!("unknown {n}")).collect();
        names.extend(found.iter().map(|session| session.id.clone()));
        assert_eq!(search(&store, "needle", Some(&names)), found);
        for (each, all) in [
            (super::REQUEST_BRANCH, super::REQUESTS),
            (super::REPLY_BRANCH, super::REPLIES),
        ] {
            assert_eq!(count(&store, each, Run), 0);
            assert_eq!(count(&store, all, Run), 2);
        }
        // The table has the order of its rows. Only an index has the order of the owners.
        // The request query names its index.
        let owners: Vec<String> = store
            .read(|db| crate::rows(db, super::REPLIES, [], |r| r.get(1)))
            .unwrap();
        assert!(owners.is_sorted());
    }

    #[test]
    fn few_matches_do_not_read_the_other_rows() {
        let store = SqliteStore::memory().unwrap();
        let session = add_session(&store, "api", 1, 60);
        let found = search(&store, "number 59", None);
        assert_eq!(found[0].id, session);
        assert_eq!(found[0].found.hits.len(), 1);
        assert_eq!(count(&store, super::REPLY_BRANCH, Run), 1);
        assert_eq!(count(&store, super::REPLIES, Run), 0);
    }

    #[test]
    fn the_time_of_a_found_session_does_not_read_its_turns() {
        let steps = |turns| {
            let store = SqliteStore::memory().unwrap();
            add_session(&store, "api", turns, 2);
            assert_eq!(search(&store, "needle", None).len(), 1);
            count(&store, ACTIVITY, VmStep)
        };
        let (short, long) = (steps(1), steps(30));
        assert!(long < short + 20, "{short} steps, then {long}");
    }

    #[test]
    fn a_search_shows_the_newest_hits_of_the_sessions_that_it_can_show() {
        let store = SqliteStore::memory().unwrap();
        let old = add_session(&store, "api", 2, 5);
        let other = add_session(&store, "tui", 1, 2);
        let agent = add_session(&store, "api", 1, 3);
        store
            .write(|db| {
                db.execute(
                    "UPDATE session_soul SET parent_state_id=(SELECT id FROM session_state WHERE session_soul_id=?1) WHERE id=?2",
                    [&old, &agent],
                )?;
                Ok(())
            })
            .unwrap();
        let ids = |channel, names: Option<&[String]>| {
            let found = store.session_search(channel, "needle", names).unwrap();
            let mut ids: Vec<_> = found.into_iter().map(|session| session.id).collect();
            ids.sort();
            ids
        };
        let mut both = vec![old.clone(), other.clone()];
        both.sort();
        assert_eq!(ids(None, None), both);
        assert_eq!(ids(Some("all"), None), both);
        assert_eq!(ids(Some("tui"), None), std::slice::from_ref(&other));
        assert_eq!(ids(None, Some(std::slice::from_ref(&other))), [other]);
        assert!(ids(None, Some(&[agent])).is_empty());
        let prose = "llm_assistant_prose : (needle)";
        let kept = store
            .read(|db| {
                let kept = super::newest(db, true, prose, None, Some("api"))?;
                let last = super::newest(db, true, "number AND 4", None, Some("api"))?;
                Ok((kept, last))
            })
            .unwrap();
        // The 6 newest of 10 replies, from the last step of each of the 2 turns down.
        assert_eq!(kept.0.len(), 6);
        assert!(kept.0.is_sorted_by(|a, b| a > b));
        assert_eq!([kept.0[0], kept.0[5]], kept.1[..]);
    }
}
