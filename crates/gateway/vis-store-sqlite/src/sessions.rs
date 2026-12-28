pub(crate) use crate::sql::LATEST_STATE;
use crate::sql::{self, CREATE_SOUL, CREATE_STATE, ROOTS};
use crate::types::*;
use crate::{Error, Result, SqliteStore, json_col, new_id, now_ms, one, payload, rows};
use rusqlite::{Connection, Row, params};
use serde_json::Value;
use std::collections::{BTreeMap, BTreeSet};
use vis_codec::id::is_uuid;
use vis_contract::sessions::SessionGoal;

pub(crate) fn latest_state(db: &Connection, sid: &str) -> Result<Option<SessionStateId>> {
    one(db, LATEST_STATE, [sid], |r| {
        Ok(SessionStateId::new(r.get::<_, String>(0)?))
    })
}

/// How many goals of a session a client can read.
const PAST_GOALS: i64 = 50;

fn map_goal(r: &Row<'_>) -> rusqlite::Result<Option<Value>> {
    let mut goal = json_col(r, "goal")?;
    if let Some(obj) = goal.as_mut().and_then(Value::as_object_mut) {
        obj.remove("reason");
    }
    Ok(goal)
}

/// The goal of a session row. A row of an older gateway can hold one that no client can read.
fn row_goal(r: &Row<'_>) -> rusqlite::Result<Option<SessionGoal>> {
    Ok(json_col(r, "goal")?.and_then(SessionGoal::read))
}

/// A model without its provider is no choice: the router cannot use it.
fn model_pref(r: &Row<'_>) -> rusqlite::Result<Option<ModelPref>> {
    let provider: Option<String> = r.get("llm_pref_provider")?;
    let model: Option<String> = r.get("llm_pref_model")?;
    let account = r.get("llm_pref_account")?;
    let pair = provider.zip(model.filter(|model| !model.is_empty()));
    Ok(pair.map(|(provider, model)| ModelPref {
        provider,
        model,
        account,
    }))
}

/// Read a JSON array of IDs.
pub(crate) fn id_list(r: &Row<'_>, column: &str) -> rusqlite::Result<Vec<String>> {
    let text: String = r.get(column)?;
    serde_json::from_str(&text).map_err(|e| {
        rusqlite::Error::FromSqlConversionFailure(0, rusqlite::types::Type::Text, Box::new(e))
    })
}

fn session_row(r: &Row<'_>) -> rusqlite::Result<SessionRecord> {
    let from: Option<String> = r.get("forked_from_session_id")?;
    let turn_id = r.get("forked_from_turn_id")?;
    Ok(SessionRecord {
        id: r.get("id")?,
        kind: "session".into(),
        channel: r.get("channel")?,
        runtime_id: r.get("runtime_id")?,
        external_id: r.get("external_id")?,
        title: r.get("title")?,
        goal: row_goal(r)?,
        model: r.get("llm_root_model")?,
        version: r.get::<_, Option<i64>>("version")?.unwrap_or_default(),
        created_at: r.get("created_at")?,
        owner_id: r.get("owner_id")?,
        project_id: r.get("project_id")?,
        project_position: r.get("project_position")?,
        space_ids: id_list(r, "space_ids")?,
        favorite_rank: r.get("favorite_rank")?,
        archived_at: r.get("archived_at")?,
        origin: json_col(r, "origin")?.and_then(|origin| serde_json::from_value(origin).ok()),
        imported_from: json_col(r, "imported_from")?,
        provider: r.get("llm_root_provider")?,
        project_name: r.get("project_name")?,
        model_pref: model_pref(r)?,
        forked_from: from.map(|session_id| ForkedFrom {
            session_id,
            turn_id,
        }),
    })
}

pub(crate) fn get_session(db: &Connection, id: &str) -> Result<Option<SessionRecord>> {
    one(db, &sql::session_by_id(), [id], session_row)
}

impl SqliteStore {
    pub fn session_claim(&self, id: &str) -> vis_store::Result<bool> {
        self.write_session_metadata(id, |db| {
            Ok(db.execute(
                "UPDATE session_soul SET claimed_at=?2 WHERE id=?1 AND claimed_at IS NULL",
                params![id, now_ms()],
            )? > 0)
        })
    }

    pub fn session_latest_state_id(&self, id: &str) -> vis_store::Result<Option<SessionStateId>> {
        self.read(|db| latest_state(db, id))
    }

    pub fn session_roots(&self) -> vis_store::Result<BTreeMap<String, String>> {
        self.read(|db| Ok(rows(db,"SELECT s.session_soul_id,r.root FROM session_state s JOIN session_root r ON r.id=s.root_id
            WHERE s.version=(SELECT max(x.version) FROM session_state x WHERE x.session_soul_id=s.session_soul_id) AND r.root<>''",[],|r| Ok((r.get(0)?,r.get(1)?)))?.into_iter().collect()))
    }
}

impl SessionStore for SqliteStore {
    fn recent_root_sessions(&self, limit: u32) -> vis_store::Result<Vec<String>> {
        self.read(|db| rows(db,
            "WITH recent AS (
                SELECT s.id, r.root, COALESCE(t.latest_turn_at, s.created_at) AS active
                FROM session_soul s
                JOIN session_state st ON st.id=(SELECT id FROM session_state
                    WHERE session_soul_id=s.id ORDER BY version DESC LIMIT 1)
                JOIN session_root r ON r.id=st.root_id
                LEFT JOIN session_turn_stats t ON t.session_soul_id=s.id
                WHERE s.archived_at IS NULL AND s.parent_state_id IS NULL
            ), ranked AS (
                SELECT *, row_number() OVER (PARTITION BY root ORDER BY active DESC,id) AS position FROM recent
            ) SELECT id FROM ranked ORDER BY position,active DESC,id LIMIT ?1",
            [limit], |row| row.get(0)))
    }

    fn next_task_number(&self, sid: &str) -> vis_store::Result<i64> {
        SqliteStore::next_task_number(self, sid)
    }

    fn restore_snapshot(
        &self,
        tree: &Value,
        input: &RestoreSnapshot,
    ) -> vis_store::Result<(String, bool)> {
        SqliteStore::restore_snapshot(self, tree, input)
    }

    fn snapshot_tree(&self, sid: &str, limit: usize) -> vis_store::Result<Option<Value>> {
        SqliteStore::snapshot_tree(self, sid, limit)
    }

    fn session_search(
        &self,
        channel: Option<&str>,
        query: &str,
        session_ids: Option<&[String]>,
    ) -> vis_store::Result<Vec<SearchSession>> {
        SqliteStore::session_search(self, channel, query, session_ids)
    }

    fn session_change_root(&self, session: &str, root: &str) -> vis_store::Result<()> {
        SqliteStore::session_change_root(self, session, root)
    }

    fn state_root(&self, state: &SessionStateId) -> vis_store::Result<Option<String>> {
        SqliteStore::state_root(self, state)
    }

    fn session_fork_with_state(
        &self,
        sid: &str,
        through: &str,
        root: &str,
        before_commit: &mut BeforeCommit<'_>,
    ) -> vis_store::Result<Option<String>> {
        SqliteStore::session_fork_with_state(self, sid, through, root, before_commit)
    }

    fn transcript_search(
        &self,
        id: &str,
        query: &str,
        mode: FindMode,
        offset: usize,
        limit: usize,
    ) -> vis_store::Result<TranscriptSearchPage> {
        SqliteStore::transcript_search(self, id, query, mode, offset, limit)
    }
    fn session_create(&self, input: &NewSession) -> vis_store::Result<String> {
        if input.root.is_empty() {
            return Err(vis_store::Error::Invalid("persistance/missing-root"));
        }
        let origin = input
            .origin
            .as_ref()
            .map(serde_json::to_string)
            .transpose()?;
        self.write(|db| {
            let id = input.id.clone().map_or_else(|| new_id(db), Ok)?;
            let state_id = new_id(db)?;
            let now = now_ms();
            let parent = match &input.parent_session_id {
                Some(sid) => {
                    Some(latest_state(db, sid)?.ok_or(Error::Invalid("session-not-found"))?)
                }
                None => input.parent_state_id.clone(),
            };
            db.execute(
                CREATE_SOUL,
                params![
                    id,
                    input.channel,
                    input.runtime_id,
                    input.external_id,
                    input.owner_id,
                    parent.as_ref().map(SessionStateId::as_str),
                    now,
                    input.claimed.unwrap_or(true).then_some(now),
                    origin
                ],
            )?;
            let root_id = crate::roots::insert_root(db, &input.root)?;
            db.execute(
                CREATE_STATE,
                params![
                    state_id,
                    id,
                    root_id,
                    input.title,
                    input.model,
                    input.provider,
                    now
                ],
            )?;
            Ok(id)
        })
    }

    fn session_get(&self, id: &str) -> vis_store::Result<Option<SessionRecord>> {
        self.read(|db| get_session(db, id))
    }

    fn sessions_known(&self, ids: &[String]) -> vis_store::Result<BTreeSet<String>> {
        let ids = serde_json::to_string(ids)?;
        self.read(|db| {
            Ok(rows(
                db,
                "SELECT id FROM session_soul WHERE id IN (SELECT value FROM json_each(?1))",
                [&ids],
                |r| r.get(0),
            )?
            .into_iter()
            .collect())
        })
    }

    fn session_page_facts(
        &self,
        ids: &[String],
    ) -> vis_store::Result<BTreeMap<String, SessionPageFacts>> {
        if ids.is_empty() {
            return Ok(BTreeMap::new());
        }
        let ids = serde_json::to_string(ids)?;
        self.read(|db| {
            let sessions = rows(db, &sql::session_page(), [&ids], |r| {
                Ok((
                    session_row(r)?,
                    r.get::<_, Option<String>>("state_id")?
                        .map(SessionStateId::new),
                    r.get::<_, Option<String>>("root_id")?,
                ))
            })?;
            let root_ids = serde_json::to_string(
                &sessions
                    .iter()
                    .filter_map(|(_, _, r)| r.as_ref())
                    .collect::<Vec<_>>(),
            )?;
            let roots = rows(db, ROOTS, [root_ids], |r| {
                Ok((r.get::<_, String>(0)?, r.get::<_, String>(1)?))
            })?
            .into_iter()
            .collect::<BTreeMap<_, _>>();
            let mut agents = crate::agents::agent_many(db, &ids)?;
            let mut teams = crate::agents::team_counts(db, &ids)?;
            Ok(sessions
                .into_iter()
                .map(|(session, state_id, root_id)| {
                    let id = session.id.clone();
                    let facts = SessionPageFacts {
                        session,
                        state_id,
                        root: root_id.as_ref().and_then(|id| roots.get(id).cloned()),
                        root_id,
                        agent: agents.remove(&id),
                        // The count of the same read has no group for a session without agents.
                        team: teams.remove(&id).unwrap_or_default(),
                    };
                    (id, facts)
                })
                .collect())
        })
    }

    fn session_resolve_id(&self, selector: &str) -> vis_store::Result<Option<String>> {
        if selector == "latest" {
            self.read(|db| {
                one(
                    db,
                    "SELECT id FROM session_soul ORDER BY created_at DESC LIMIT 1",
                    [],
                    |r| r.get(0),
                )
            })
        } else {
            Ok(is_uuid(selector).then(|| selector.to_ascii_lowercase()))
        }
    }

    fn session_list_filtered(
        &self,
        f: &SessionListFilter,
    ) -> vis_store::Result<Vec<SessionListRow>> {
        self.read(|db| {
            rows(
                db,
                &sql::session_list(),
                params![
                    f.channel,
                    f.project_id,
                    f.space_id,
                    f.archived,
                    f.limit.map_or(-1, i64::from),
                    f.offset,
                    f.owner_id
                ],
                |r| {
                    Ok(SessionListRow {
                        id: r.get("id")?,
                        channel: r.get("channel")?,
                        external_id: r.get("external_id")?,
                        title: r.get("title")?,
                        goal: row_goal(r)?,
                        version: r.get("version")?,
                        fork_count: r.get("fork_count")?,
                        created_at: r.get("created_at")?,
                        runtime_id: r.get("runtime_id")?,
                        claimed_at: r.get("claimed_at")?,
                        owner_id: r.get("owner_id")?,
                        project_id: r.get("project_id")?,
                        project_position: r.get("project_position")?,
                        project_name: r.get("project_name")?,
                        space_ids: id_list(r, "space_ids")?,
                        favorite_rank: r.get("favorite_rank")?,
                        archived_at: r.get("archived_at")?,
                    })
                },
            )
        })
    }

    fn session_is_owned(&self, id: &str, owner: &str) -> vis_store::Result<bool> {
        self.read(|db| {
            Ok(db.query_row(
                "SELECT EXISTS(SELECT 1 FROM session_soul WHERE id=?1 AND owner_id=?2)",
                params![id, owner],
                |row| row.get(0),
            )?)
        })
    }

    fn session_count(&self, owner: &str) -> vis_store::Result<u64> {
        self.read(|db| {
            let count = db.query_row(
                "SELECT count(*) FROM session_soul s WHERE owner_id=?1 AND NOT EXISTS \
                 (SELECT 1 FROM session_agent a WHERE a.session_id=s.id)",
                [owner],
                |row| row.get::<_, i64>(0),
            )?;
            Ok(count.unsigned_abs())
        })
    }

    fn session_list(&self, channel: Option<&str>) -> vis_store::Result<Vec<SessionListRow>> {
        self.session_list_filtered(&SessionListFilter {
            channel: channel.map(str::to_owned),
            ..Default::default()
        })
    }

    fn session_update_title(&self, id: &str, title: Option<&str>) -> vis_store::Result<bool> {
        self.write_session_metadata(id, |db| {
            Ok(db.execute(&sql::session_title(), params![id, title])? > 0)
        })
    }

    fn session_delete_scope(&self, roots: &[String]) -> vis_store::Result<Vec<String>> {
        self.read(|db| {
            let roots = serde_json::to_string(roots)?;
            rows(db, sql::SESSION_DELETE_SCOPE, [roots], |r| r.get(0))
        })
    }

    fn session_delete_tree(&self, id: &str) -> vis_store::Result<DeletedSessionTree> {
        self.write(|db| {
            let tree=rows(db,"WITH RECURSIVE tree(id) AS (SELECT id FROM session_soul WHERE id=?1 UNION
                SELECT s.id FROM tree t JOIN session_state st ON st.session_soul_id=t.id JOIN session_soul s ON s.parent_state_id=st.id)
                SELECT t.id,t.id<>?1 AND a.session_id IS NULL FROM tree t LEFT JOIN session_agent a ON a.session_id=t.id",[id],|r| Ok((r.get::<_,String>(0)?,r.get::<_,bool>(1)?)))?;
            let leader=one(db,"SELECT leader_id FROM session_agent WHERE session_id=?1",[id],|r|r.get::<_,String>(0))?;
            db.execute("DELETE FROM session_soul WHERE id=?1",[id])?;
            // Subagents below the root have their leader in the tree. Only the root can leave one.
            if let Some(leader)=leader {crate::agents::refresh_teams(db,&leader)?;}
            Ok(DeletedSessionTree { extension_session_ids:tree.iter().filter(|(_,ext)| *ext).map(|(id,_)|id.clone()).collect(),deleted_session_ids:tree.into_iter().map(|(id,_)|id).collect() })
        })
    }

    fn session_fork(
        &self,
        id: &str,
        input: &ForkSession,
    ) -> vis_store::Result<Option<SessionStateId>> {
        if input.root.is_empty() {
            return Err(vis_store::Error::Invalid("persistance/missing-root"));
        }
        self.write(|db| {
            let Some(parent)=latest_state(db,id)? else {return Ok(None)};
            let state=SessionStateId::new(new_id(db)?);
            let root_id=crate::roots::insert_root(db,&input.root)?;
            db.execute("INSERT INTO session_state (id,session_soul_id,parent_state_id,root_id,title,version,llm_root_model,llm_root_provider,created_at)
                SELECT ?1,session_soul_id,id,?2,coalesce(?3,coalesce(title,'')||' (fork)'),version+1,coalesce(?4,llm_root_model),coalesce(?5,llm_root_provider),?6 FROM session_state WHERE id=?7",
                params![state.as_str(),root_id,input.title,input.model,input.provider,now_ms(),parent.as_str()])?;
            db.execute("UPDATE session_state SET title=title||' [forked]' WHERE id=?1 AND instr(title,'[forked]')=0",[parent.as_str()])?;
            Ok(Some(state))
        })
    }

    fn session_states(&self, id: &str) -> vis_store::Result<Vec<SessionState>> {
        self.read(|db| rows(db,"SELECT id,version,parent_state_id,title,llm_root_provider,llm_root_model,created_at,
            (SELECT count(*) FROM session_turn_soul t WHERE t.session_state_id=s.id) FROM session_state s
            WHERE session_soul_id=?1 ORDER BY version",[id],|r| Ok(SessionState {state_id:SessionStateId::new(r.get::<_, String>(0)?),version:r.get(1)?,parent_state_id:r.get::<_, Option<String>>(2)?.map(SessionStateId::new),title:r.get(3)?,provider:r.get(4)?,model:r.get(5)?,created_at:r.get(6)?,turn_count:r.get(7)?})))
    }

    fn session_goal(&self, id: &str) -> vis_store::Result<Option<Value>> {
        self.read(|db| {
            Ok(one(
                db,
                "SELECT goal FROM session_soul WHERE id=?1",
                [id],
                map_goal,
            )?
            .flatten())
        })
    }

    fn session_compare_goal(
        &self,
        id: &str,
        revision: i64,
        goal: &Value,
        ended: Option<&Value>,
    ) -> vis_store::Result<bool> {
        let goal = serde_json::to_string(goal)?;
        let ended = ended.map(serde_json::to_string).transpose()?;
        self.write_session_metadata(id, |db| {
            let saved = db.execute("UPDATE session_soul SET goal=?3 WHERE id=?1 AND coalesce(json_extract(goal,'$.revision'),0)=?2", params![id,revision,goal])? > 0;
            if saved && ended.is_some() {
                db.execute(
                    "INSERT INTO session_past_goal(session_soul_id,position,goal)
                     SELECT ?1,coalesce(max(position),0)+1,?2 FROM session_past_goal WHERE session_soul_id=?1",
                    params![id, ended],
                )?;
            }
            Ok(saved)
        })
    }

    fn session_goals(&self, id: &str) -> vis_store::Result<Vec<SessionGoal>> {
        self.read(|db| {
            let mut goals = rows(
                db,
                "SELECT goal FROM (SELECT goal,1 AS is_present,0 AS position FROM session_soul WHERE id=?1 AND goal IS NOT NULL
                   UNION ALL SELECT goal,0,position FROM session_past_goal WHERE session_soul_id=?1)
                 ORDER BY is_present DESC,position DESC LIMIT ?2",
                params![id, PAST_GOALS],
                row_goal,
            )?;
            goals.reverse();
            Ok(goals.into_iter().flatten().collect())
        })
    }

    fn session_claim_checkpoint(
        &self,
        identity: &CheckpointIdentity,
        generation: &str,
    ) -> vis_store::Result<Option<CheckpointHead>> {
        self.write(|db| crate::checkpoints::claim(db, identity, generation))
    }

    fn session_commit_checkpoint(
        &self,
        artifact: Option<&str>,
        row: &RuntimeCheckpoint,
    ) -> vis_store::Result<Option<Vec<String>>> {
        self.write(|db| crate::checkpoints::commit(db, artifact, row))
    }

    fn session_reap_checkpoints(&self, session: &str) -> vis_store::Result<Vec<String>> {
        self.write(|db| crate::checkpoints::reap(db, session))
    }

    fn session_set_model_pref(
        &self,
        id: &str,
        provider: Option<&str>,
        model: Option<&str>,
        account: Option<&str>,
    ) -> vis_store::Result<()> {
        let model = model.map(str::trim).filter(|m| !m.is_empty());
        let provider = model.and(provider).map(str::trim).filter(|p| !p.is_empty());
        let account = provider.and(account);
        self.write_session_metadata(id, |db| {
            db.execute(
                "UPDATE session_soul SET llm_pref_provider=?2,llm_pref_model=?3,llm_pref_at=?4,llm_pref_account=?5 WHERE id=?1",
                params![id, provider, model, now_ms(), account],
            )?;
            Ok(())
        })
    }

    fn session_set_favorite(&self, id: &str, enabled: bool) -> vis_store::Result<Option<i64>> {
        self.write_session_metadata(id, |db| {
            Ok(one(
                db,
                "UPDATE session_soul SET favorite_rank=CASE WHEN ?2 THEN
            coalesce(favorite_rank,(SELECT coalesce(max(favorite_rank),0)+1 FROM session_soul)) END
            WHERE id=?1 RETURNING favorite_rank",
                params![id, enabled],
                |r| r.get(0),
            )?
            .flatten())
        })
    }

    fn session_set_archived(&self, id: &str, enabled: bool) -> vis_store::Result<Option<i64>> {
        self.write_session_metadata(id, |db| {
            Ok(one(
                db,
                "UPDATE session_soul SET archived_at=CASE WHEN ?2 THEN coalesce(archived_at,?3) END
            WHERE id=?1 RETURNING archived_at",
                params![id, enabled, now_ms()],
                |r| r.get(0),
            )?
            .flatten())
        })
    }

    fn session_prompt_cache(&self, state: &SessionStateId) -> vis_store::Result<Option<Value>> {
        self.read(|db| crate::request_data::prompt_cache_at(db, state, now_ms()))
    }

    /// The caller supplies the provider TTL. This store does not own provider policy.
    fn session_set_prompt_cache(
        &self,
        state: &SessionStateId,
        value: &Value,
        expires_at: i64,
    ) -> vis_store::Result<()> {
        let bytes = payload::pack(value)?;
        self.write(|db| { db.execute("UPDATE session_state SET prompt_cache_state=?2,prompt_cache_expires_at=?3 WHERE id=?1",params![state.as_str(),bytes,expires_at])?; Ok(()) })
    }
}

#[cfg(test)]
mod prompt_cache_tests {
    use super::*;

    #[test]
    fn reads_the_saved_request_until_it_expires() {
        let db = SqliteStore::memory().unwrap();
        let sid = db
            .session_create(&NewSession {
                root: "/fixture".into(),
                ..Default::default()
            })
            .unwrap();
        let state = db.session_latest_state_id(&sid).unwrap().unwrap();
        let row = serde_json::json!({"any":["shape"]});
        db.session_set_prompt_cache(&state, &row, now_ms() + 60_000)
            .unwrap();
        assert_eq!(db.session_prompt_cache(&state).unwrap(), Some(row.clone()));
        db.session_set_prompt_cache(&state, &row, now_ms()).unwrap();
        assert_eq!(db.session_prompt_cache(&state).unwrap(), None);
    }
}
