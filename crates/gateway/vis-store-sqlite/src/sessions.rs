use crate::columns::{Cells, Columns, Select, columns, select, text};
pub(crate) use crate::sql::LATEST_STATE;
use crate::sql::{self, CREATE_SOUL, CREATE_STATE, SPACE_IDS};
use crate::types::*;
use crate::{Error, Result, SqliteStore, new_id, now_ms, one, rows};
use rusqlite::{Connection, Params, params};
use std::collections::{BTreeMap, BTreeSet};
use vis_codec::id::is_uuid;
use vis_contract::{agents::TeamCounts, sessions::SessionGoal, snapshot::Tree};

pub(crate) fn latest_state(db: &Connection, sid: &str) -> Result<Option<SessionStateId>> {
    one(db, LATEST_STATE, [sid], |r| {
        Ok(SessionStateId::new(r.get::<_, String>(0)?))
    })
}

/// How many goals of a session a client can read.
const PAST_GOALS: i64 = 50;

const SESSION: Columns<SessionRecord> = columns!(SessionRecord {
    id: "s.id",
    channel: "s.channel",
    runtime_id: "s.runtime_id",
    external_id: "s.external_id",
    title: "st.title",
    goal: "s.goal" => Cells::json,
    model: "st.llm_root_model",
    version: "coalesce(st.version,0)",
    created_at: "s.created_at",
    owner_id: "s.owner_id",
    project_id: "s.project_id",
    project_position: "s.project_position",
    space_ids: SPACE_IDS => Cells::list,
    favorite_rank: "s.favorite_rank",
    archived_at: "s.archived_at",
    origin: "s.origin" => Cells::json,
    imported_from: "s.imported_from" => Cells::json,
    provider: "st.llm_root_provider",
    project_name: "p.name",
    model_pref: "s.llm_pref_provider,s.llm_pref_model,s.llm_pref_account" => model_pref,
    forked_from: "s.forked_from_session_id,s.forked_from_turn_id" => forked_from,
} with { kind: "session".into() });
const SESSION_FROM: &str = " FROM session_soul s
    LEFT JOIN session_state st ON st.id=(SELECT id FROM session_state
        WHERE session_soul_id=s.id ORDER BY version DESC LIMIT 1)
    LEFT JOIN project p ON p.id=s.project_id";
const SESSION_BY_ID: Select<SessionRecord> = select!(SESSION, SESSION_FROM, " WHERE s.id=?1");

/// The page of a session. Its agent and its team come from other rows.
const PAGE: Columns<SessionPageFacts> = columns!(SessionPageFacts {
    session: SESSION.list => SESSION.read,
    state_id: "st.id" => Cells::id_or_none,
    root: "r.root",
    root_id: "st.root_id",
} with { agent: None, team: TeamCounts::default() });
const PAGE_ROOT: &str = " LEFT JOIN session_root r ON r.id=st.root_id";
const PAGE_BY_ID: Select<SessionPageFacts> =
    select!(PAGE, SESSION_FROM, PAGE_ROOT, " WHERE s.id=?1");
const PAGE_LIST: Select<SessionPageFacts> = select!(PAGE, LIST_FROM, PAGE_ROOT, LIST_WHERE);

const SCOPE: Columns<SessionScope> = columns!(SessionScope {
    state_id: "st.id" => Cells::id_or_none,
    root_id: "st.root_id",
    root: "r.root",
    owner_id: "s.owner_id",
    project_id: "s.project_id",
    runtime_id: "s.runtime_id",
    title: "st.title",
    provider: "CASE WHEN s.llm_pref_model<>'' THEN s.llm_pref_provider END",
    is_archived: "s.archived_at IS NOT NULL",
    project: "p.archived_at IS NOT NULL,
        p.id IS NOT NULL AND p.owner_id IS s.owner_id AND p.root IS r.root" => session_project,
});
const SCOPE_BY_ID: Select<SessionScope> = select!(SCOPE, SESSION_FROM, PAGE_ROOT, " WHERE s.id=?1");

const LISTED: Columns<SessionListRow> = columns!(SessionListRow {
    id: "s.id",
    channel: "s.channel",
    external_id: "s.external_id",
    title: "st.title",
    goal: "s.goal" => Cells::json,
    version: "st.version",
    fork_count: "(SELECT count(*) FROM session_state child
        WHERE child.session_soul_id=s.id AND child.parent_state_id IS NOT NULL)",
    created_at: "s.created_at",
    runtime_id: "s.runtime_id",
    claimed_at: "s.claimed_at",
    owner_id: "s.owner_id",
    project_id: "s.project_id",
    project_position: "s.project_position",
    project_name: "p.name",
    space_ids: SPACE_IDS => Cells::list,
    favorite_rank: "s.favorite_rank",
    archived_at: "s.archived_at",
});
const LIST_FROM: &str = " FROM session_soul s
    JOIN session_state st ON st.id=(SELECT id FROM session_state
        WHERE session_soul_id=s.id ORDER BY version DESC LIMIT 1)
    LEFT JOIN project p ON p.id=s.project_id";
/// The parameters are in `list_params`.
const LIST_WHERE: &str = " WHERE s.parent_state_id IS NULL AND s.claimed_at IS NOT NULL
    AND coalesce(s.owner_id,'local')=coalesce(?7,'local')
    AND (?1 IS NULL OR ?1='all' OR s.channel=?1) AND (?2 IS NULL OR s.project_id=?2)
    AND (?3 IS NULL OR EXISTS(SELECT 1 FROM space_member m WHERE m.session_id=s.id AND m.space_id=?3))
    AND (?4 IS NULL OR (s.archived_at IS NOT NULL)=?4)
    ORDER BY s.project_position ASC,s.created_at DESC LIMIT ?5 OFFSET ?6";
const LIST: Select<SessionListRow> = select!(LISTED, LIST_FROM, LIST_WHERE);

fn list_params(f: &SessionListFilter) -> impl Params + '_ {
    (
        &f.channel,
        &f.project_id,
        &f.space_id,
        f.archived,
        f.limit.map_or(-1, i64::from),
        f.offset,
        &f.owner_id,
    )
}

const SET_TITLE: &str = text!(
    "UPDATE session_state SET title=?2 WHERE id=(",
    LATEST_STATE,
    ")"
);

fn session_project(cells: &mut Cells<'_>) -> rusqlite::Result<SessionProject> {
    Ok(SessionProject::new(cells.get()?, cells.get()?))
}

/// A model without its provider is no choice: the router cannot use it.
fn model_pref(cells: &mut Cells<'_>) -> rusqlite::Result<Option<ModelPref>> {
    let (provider, model): (Option<String>, Option<String>) = (cells.get()?, cells.get()?);
    let account = cells.get()?;
    let pair = provider.zip(model.filter(|model| !model.is_empty()));
    Ok(pair.map(|(provider, model)| ModelPref {
        provider,
        model,
        account,
    }))
}

fn forked_from(cells: &mut Cells<'_>) -> rusqlite::Result<Option<ForkedFrom>> {
    let from: Option<String> = cells.get()?;
    let turn_id = cells.get()?;
    Ok(from.map(|session_id| ForkedFrom {
        session_id,
        turn_id,
    }))
}

pub(crate) fn get_session(db: &Connection, id: &str) -> Result<Option<SessionRecord>> {
    SESSION_BY_ID.one(db, [id])
}

impl SqliteStore {
    pub fn session_claim(&self, id: &str) -> vis_store::Result<bool> {
        self.write_session_metadata(id, |db| {
            Ok(crate::execute_cached(
                db,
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
        tree: Tree,
        input: &RestoreSnapshot,
    ) -> vis_store::Result<(String, bool)> {
        SqliteStore::restore_snapshot(self, tree, input)
    }

    fn snapshot_tree(&self, sid: &str, limit: usize) -> vis_store::Result<Option<Tree>> {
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
    ) -> vis_store::Result<Option<String>> {
        SqliteStore::session_fork_with_state(self, sid, through, root)
    }

    fn transcript_search(
        &self,
        id: &str,
        query: &str,
        mode: FindMode,
        offset: usize,
        limit: usize,
    ) -> vis_store::Result<TranscriptSearch> {
        SqliteStore::transcript_search(self, id, query, mode, offset, limit)
    }
    fn session_create(&self, input: &NewSession) -> vis_store::Result<String> {
        if input.root.is_empty() {
            return Err(vis_store::Error::Invalid("persistance/missing-root"));
        }
        let origin = input
            .origin
            .as_ref()
            .map(vis_codec::json::to_string)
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
            crate::execute_cached(
                db,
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
            crate::execute_cached(
                db,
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
        let ids = vis_codec::json::to_string(ids)?;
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

    fn session_page(&self, id: &str) -> vis_store::Result<Option<SessionPageFacts>> {
        self.read(|db| {
            let Some(mut page) = PAGE_BY_ID.one(db, [id])? else {
                return Ok(None);
            };
            page.agent = crate::agents::agent_info(db, id)?;
            page.team = crate::agents::team_count(db, id)?;
            Ok(Some(page))
        })
    }

    fn session_scope(&self, id: &str) -> vis_store::Result<Option<SessionScope>> {
        self.read(|db| SCOPE_BY_ID.one(db, [id]))
    }

    fn session_pages(
        &self,
        filter: &SessionListFilter,
    ) -> vis_store::Result<Vec<SessionPageFacts>> {
        self.read(|db| {
            let mut pages = PAGE_LIST.all(db, list_params(filter))?;
            crate::agents::add_agents(db, &mut pages)?;
            Ok(pages)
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

    fn session_is_owned(&self, id: &str, owner: &str) -> vis_store::Result<bool> {
        self.read(|db| {
            crate::value(
                db,
                "SELECT EXISTS(SELECT 1 FROM session_soul WHERE id=?1 AND owner_id=?2)",
                params![id, owner],
                |row| row.get(0),
            )
        })
    }

    fn session_count(&self, owner: &str) -> vis_store::Result<u64> {
        self.read(|db| {
            let count = crate::value(
                db,
                "SELECT count(*) FROM session_soul s WHERE owner_id=?1 AND NOT EXISTS \
                 (SELECT 1 FROM session_agent a WHERE a.session_id=s.id)",
                [owner],
                |row| row.get::<_, i64>(0),
            )?;
            Ok(count.unsigned_abs())
        })
    }

    fn session_list(&self, channel: Option<&str>) -> vis_store::Result<Vec<SessionListRow>> {
        let filter = SessionListFilter {
            channel: channel.map(str::to_owned),
            ..Default::default()
        };
        self.read(|db| LIST.all(db, list_params(&filter)))
    }

    fn session_update_title(&self, id: &str, title: Option<&str>) -> vis_store::Result<bool> {
        self.write_session_metadata(id, |db| {
            Ok(crate::execute_cached(db, SET_TITLE, params![id, title])? > 0)
        })
    }

    fn session_delete_scope(&self, roots: &[String]) -> vis_store::Result<Vec<String>> {
        self.read(|db| {
            let roots = vis_codec::json::to_string(roots)?;
            rows(db, sql::SESSION_DELETE_SCOPE, [roots], |r| r.get(0))
        })
    }

    fn session_delete_tree(&self, id: &str) -> vis_store::Result<DeletedSessionTree> {
        #[cfg(feature = "authority")]
        let _tree = self.session_tree()?.write().map_err(|_| Error::Closed)?;
        self.write(|db| {
            let tree=rows(db,"WITH RECURSIVE tree(id) AS (SELECT id FROM session_soul WHERE id=?1 UNION
                SELECT s.id FROM tree t JOIN session_state st ON st.session_soul_id=t.id JOIN session_soul s ON s.parent_state_id=st.id)
                SELECT t.id,t.id<>?1 AND a.session_id IS NULL FROM tree t LEFT JOIN session_agent a ON a.session_id=t.id",[id],|r| Ok((r.get::<_,String>(0)?,r.get::<_,bool>(1)?)))?;
            #[cfg(feature="authority")]
            for (child,_) in &tree {self.invalidate_assignment(child)?;let gate=self.session_gate(child)?;drop(crate::handoff::changing(&gate)?);}
            let leader=one(db,"SELECT leader_id FROM session_agent WHERE session_id=?1",[id],|r|r.get::<_,String>(0))?;
            crate::execute_cached(db, "DELETE FROM session_soul WHERE id=?1",[id])?;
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
        #[cfg(feature = "authority")]
        let _tree = self
            .session_tree()?
            .read()
            .map_err(|_| crate::Error::Closed)?;
        #[cfg(feature = "authority")]
        let gate = self.session_gate(id)?;
        #[cfg(feature = "authority")]
        let _change = crate::handoff::changing(&gate)?;
        if input.root.is_empty() {
            return Err(vis_store::Error::Invalid("persistance/missing-root"));
        }
        self.write(|db| {
            let Some(parent)=latest_state(db,id)? else {return Ok(None)};
            #[cfg(feature="authority")]
            self.invalidate_assignment(id)?;
            let state=SessionStateId::new(new_id(db)?);
            let root_id=crate::roots::insert_root(db,&input.root)?;
            crate::execute_cached(db, "INSERT INTO session_state (id,session_soul_id,parent_state_id,root_id,title,version,llm_root_model,llm_root_provider,created_at)
                SELECT ?1,session_soul_id,id,?2,coalesce(?3,coalesce(title,'')||' (fork)'),version+1,coalesce(?4,llm_root_model),coalesce(?5,llm_root_provider),?6 FROM session_state WHERE id=?7",
                params![state.as_str(),root_id,input.title,input.model,input.provider,now_ms(),parent.as_str()])?;
            crate::execute_cached(db, "UPDATE session_state SET title=title||' [forked]' WHERE id=?1 AND instr(title,'[forked]')=0",[parent.as_str()])?;
            Ok(Some(state))
        })
    }

    fn session_states(&self, id: &str) -> vis_store::Result<Vec<SessionState>> {
        const STATE: Columns<SessionState> = columns!(SessionState {
            state_id: "s.id" => Cells::id,
            version: "s.version",
            parent_state_id: "s.parent_state_id" => Cells::id_or_none,
            title: "s.title",
            provider: "s.llm_root_provider",
            model: "s.llm_root_model",
            created_at: "s.created_at",
            turn_count: "(SELECT count(*) FROM session_turn_soul t WHERE t.session_state_id=s.id)",
        });
        const STATES: Select<SessionState> = select!(
            STATE,
            "FROM session_state s WHERE s.session_soul_id=?1 ORDER BY s.version"
        );
        self.read(|db| STATES.all(db, [id]))
    }

    fn session_goal(&self, id: &str) -> vis_store::Result<Option<SessionGoal>> {
        const GOAL: &str = "SELECT goal FROM session_soul WHERE id=?1";
        self.read(|db| Ok(one(db, GOAL, [id], |r| Cells::new(r).json())?.flatten()))
    }

    fn session_compare_goal(
        &self,
        id: &str,
        revision: i64,
        goal: &SessionGoal,
        ended: Option<&SessionGoal>,
    ) -> vis_store::Result<bool> {
        let goal = vis_codec::json::to_string(goal)?;
        let ended = ended.map(vis_codec::json::to_string).transpose()?;
        self.write_session_metadata(id, |db| {
            let saved = crate::execute_cached(db, "UPDATE session_soul SET goal=?3 WHERE id=?1 AND coalesce(json_extract(goal,'$.revision'),0)=?2", params![id,revision,goal])? > 0;
            if saved && ended.is_some() {
                crate::execute_cached(db,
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
                |r| Cells::new(r).needed_json(),
            )?;
            goals.reverse();
            Ok(goals)
        })
    }

    fn session_claim_checkpoint(
        &self,
        identity: &CheckpointIdentity,
        generation: &str,
    ) -> vis_store::Result<Option<CheckpointHead>> {
        self.write_session_metadata(&identity.session, |db| {
            crate::checkpoints::claim(db, identity, generation)
        })
    }

    fn session_commit_checkpoint(
        &self,
        expected: Option<CheckpointId>,
        new: &NewCheckpoint,
    ) -> vis_store::Result<Option<RuntimeCheckpoint>> {
        self.write_session_metadata(&new.identity.session, |db| {
            crate::checkpoints::commit(db, expected, new)
        })
    }

    fn session_checkpoint_lines(
        &self,
        session: &str,
        id: CheckpointId,
    ) -> vis_store::Result<Vec<Vec<u8>>> {
        self.read(|db| crate::checkpoints::lines(db, session, id))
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
        #[cfg(feature = "authority")]
        let _tree = self
            .session_tree()?
            .read()
            .map_err(|_| crate::Error::Closed)?;
        #[cfg(feature = "authority")]
        let gate = self.session_gate(id)?;
        #[cfg(feature = "authority")]
        let _change = crate::handoff::changing(&gate)?;
        let account = provider.and(account);
        self.write_session_metadata(id, |db| {
            crate::execute_cached(db,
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
        #[cfg(feature = "authority")]
        let _tree = self
            .session_tree()?
            .read()
            .map_err(|_| crate::Error::Closed)?;
        #[cfg(feature = "authority")]
        let gate = self.session_gate(id)?;
        #[cfg(feature = "authority")]
        let _change = crate::handoff::changing(&gate)?;

        self.write_session_metadata(id, |db| {
            #[cfg(feature = "authority")]
            let changed = db.query_row(
                "SELECT EXISTS(SELECT 1 FROM session_soul WHERE id=?1 AND (archived_at IS NOT NULL)<>?2)",
                params![id, enabled],
                |r| r.get::<_, bool>(0),
            )?;
            let archived = one(
                db,
                "UPDATE session_soul SET archived_at=CASE WHEN ?2 THEN coalesce(archived_at,?3) END
            WHERE id=?1 RETURNING archived_at",
                params![id, enabled, now_ms()],
                |r| r.get(0),
            )?
            .flatten();
            // Restoring a session must not revive grants from before archival.
            #[cfg(feature = "authority")]
            if changed {
                self.invalidate_assignment(id)?;
            }
            Ok(archived)
        })
    }

    fn session_prompt_cache(&self, state: &SessionStateId) -> vis_store::Result<Option<String>> {
        self.read(|db| crate::request_data::prompt_cache_at(db, state, now_ms()))
    }

    /// The caller supplies the provider TTL. This store does not own provider policy.
    fn session_set_prompt_cache(
        &self,
        state: &SessionStateId,
        sent: &str,
        expires_at: i64,
    ) -> vis_store::Result<()> {
        self.write(|db| { crate::execute_cached(db, "UPDATE session_state SET prompt_cache_state=?2,prompt_cache_expires_at=?3 WHERE id=?1",params![state.as_str(),sent,expires_at])?; Ok(()) })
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
        let row = r#"{"any":["shape"]}"#;
        db.session_set_prompt_cache(&state, row, now_ms() + 60_000)
            .unwrap();
        assert_eq!(
            db.session_prompt_cache(&state).unwrap().as_deref(),
            Some(row)
        );
        db.session_set_prompt_cache(&state, row, now_ms()).unwrap();
        assert_eq!(db.session_prompt_cache(&state).unwrap(), None);
    }
}
