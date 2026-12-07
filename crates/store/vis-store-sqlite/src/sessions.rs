pub(crate) use crate::sql::LATEST_STATE;
use crate::sql::{self, CREATE_SOUL, CREATE_STATE, LOCKED, SESSION_LIST, WORKSPACES};
use crate::{Error, Result, SqliteStore, json_col, new_id, now_ms, one, payload, rows};
use rusqlite::{Connection, Row, params};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::collections::BTreeMap;
use vis_codec::id::is_uuid;

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct NewSession {
    pub id: Option<String>,
    pub workspace_id: String,
    pub channel: Option<String>,
    pub runtime_id: Option<String>,
    pub runtime_artifact_digest: Option<String>,
    pub external_id: Option<String>,
    pub owner_id: Option<String>,
    pub parent_state_id: Option<String>,
    pub parent_session_id: Option<String>,
    pub title: Option<String>,
    pub provider: Option<String>,
    pub model: Option<String>,
    pub claimed: Option<bool>,
    pub origin: Option<Value>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct Session {
    pub id: String,
    #[serde(rename = "type")]
    pub kind: String,
    pub channel: String,
    pub runtime_id: String,
    pub runtime_artifact_digest: Option<String>,
    pub external_id: Option<String>,
    pub title: Option<String>,
    pub goal: Option<Value>,
    pub model: Option<String>,
    pub version: i64,
    pub created_at: i64,
    pub owner_id: Option<String>,
    pub project_id: Option<String>,
    pub project_position: i64,
    pub group_id: Option<String>,
    pub favorite_rank: Option<i64>,
    pub archived_at: Option<i64>,
    pub origin: Option<Value>,
    pub imported_from: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub provider: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub project_name: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub model_pref: Option<ModelPref>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub forked_from: Option<ForkedFrom>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct SessionListRow {
    pub id: String,
    pub channel: String,
    pub external_id: Option<String>,
    pub title: Option<String>,
    pub goal: Option<Value>,
    pub version: i64,
    pub fork_count: i64,
    pub created_at: i64,
    pub runtime_id: String,
    pub claimed_at: i64,
    pub owner_id: Option<String>,
    pub project_id: Option<String>,
    pub project_position: i64,
    pub project_name: Option<String>,
    pub group_id: Option<String>,
    pub favorite_rank: Option<i64>,
    pub archived_at: Option<i64>,
}

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct SessionListFilter {
    pub channel: Option<String>,
    pub project_id: Option<String>,
    pub group_id: Option<String>,
    pub archived: Option<bool>,
    pub limit: Option<u32>,
    pub offset: u32,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct ForkedFrom {
    pub session_id: String,
    pub turn_id: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct ModelPref {
    pub provider: Option<String>,
    pub model: String,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct SessionState {
    pub state_id: String,
    pub version: i64,
    pub parent_state_id: Option<String>,
    pub title: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub provider: Option<String>,
    pub model: String,
    pub created_at: i64,
    pub turn_count: i64,
}

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct ForkSession {
    pub workspace_id: String,
    pub title: Option<String>,
    pub provider: Option<String>,
    pub model: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct DeletedSessionTree {
    pub deleted_session_ids: Vec<String>,
    pub extension_session_ids: Vec<String>,
}

pub(crate) fn latest_state(db: &Connection, sid: &str) -> Result<Option<String>> {
    one(db, LATEST_STATE, [sid], |r| r.get(0))
}

fn map_goal(r: &Row<'_>) -> rusqlite::Result<Option<Value>> {
    let mut goal = json_col(r, "goal")?;
    if let Some(obj) = goal.as_mut().and_then(Value::as_object_mut) {
        obj.remove("reason");
    }
    Ok(goal)
}

fn model_pref(r: &Row<'_>) -> rusqlite::Result<Option<ModelPref>> {
    let model: Option<String> = r.get("llm_pref_model")?;
    let provider = r.get("llm_pref_provider")?;
    Ok(model
        .filter(|m| !m.is_empty())
        .map(|model| ModelPref { provider, model }))
}

fn session_row(r: &Row<'_>) -> rusqlite::Result<Session> {
    let from: Option<String> = r.get("forked_from_session_id")?;
    let turn_id = r.get("forked_from_turn_id")?;
    Ok(Session {
        id: r.get("id")?,
        kind: "session".into(),
        channel: r.get("channel")?,
        runtime_id: r.get("runtime_id")?,
        runtime_artifact_digest: r.get("runtime_artifact_digest")?,
        external_id: r.get("external_id")?,
        title: r.get("title")?,
        goal: map_goal(r)?,
        model: r.get("llm_root_model")?,
        version: r.get::<_, Option<i64>>("version")?.unwrap_or_default(),
        created_at: r.get("created_at")?,
        owner_id: r.get("owner_id")?,
        project_id: r.get("project_id")?,
        project_position: r.get("project_position")?,
        group_id: r.get("group_id")?,
        favorite_rank: r.get("favorite_rank")?,
        archived_at: r.get("archived_at")?,
        origin: json_col(r, "origin")?,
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

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct SessionPageFacts {
    pub session: Session,
    pub state_id: Option<String>,
    pub workspace: Option<crate::Workspace>,
    pub agent: Option<crate::Agent>,
    pub team: Option<crate::AgentTeamCounts>,
    pub is_routing_locked: bool,
}

pub(crate) fn get_session(db: &Connection, id: &str) -> Result<Option<Session>> {
    one(db, &sql::session_by_id(), [id], session_row)
}

impl SqliteStore {
    pub fn session_create(&self, input: &NewSession) -> Result<String> {
        if input.workspace_id.is_empty() {
            return Err(Error::Invalid("persistance/missing-workspace-id"));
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
                    input.runtime_artifact_digest,
                    input.external_id,
                    input.owner_id,
                    parent,
                    now,
                    input.claimed.unwrap_or(true).then_some(now),
                    origin
                ],
            )?;
            db.execute(
                CREATE_STATE,
                params![
                    state_id,
                    id,
                    input.workspace_id,
                    input.title,
                    input.model,
                    input.provider,
                    now
                ],
            )?;
            Ok(id)
        })
    }

    pub fn session_get(&self, id: &str) -> Result<Option<Session>> {
        self.read(|db| get_session(db, id))
    }

    pub fn session_page_facts(&self, ids: &[String]) -> Result<BTreeMap<String, SessionPageFacts>> {
        if ids.is_empty() {
            return Ok(BTreeMap::new());
        }
        let ids = serde_json::to_string(ids)?;
        self.read(|db| {
            let sessions = rows(db, &sql::session_page(), [&ids], |r| {
                Ok((
                    session_row(r)?,
                    r.get::<_, Option<String>>("state_id")?,
                    r.get::<_, Option<String>>("workspace_id")?,
                ))
            })?;
            let workspace_ids = serde_json::to_string(
                &sessions
                    .iter()
                    .filter_map(|(_, _, w)| w.as_ref())
                    .collect::<Vec<_>>(),
            )?;
            let workspaces = rows(db, WORKSPACES, [workspace_ids], crate::Workspace::row)?
                .into_iter()
                .map(|w| (w.id.clone(), w))
                .collect::<BTreeMap<_, _>>();
            let locked = rows(db, LOCKED, [&ids], |r| r.get::<_, String>(0))?
                .into_iter()
                .collect::<std::collections::BTreeSet<_>>();
            let mut agents = crate::agents::agent_many(db, &ids)?;
            let mut teams = crate::agents::team_counts(db, &ids)?;
            Ok(sessions
                .into_iter()
                .map(|(session, state_id, workspace_id)| {
                    let id = session.id.clone();
                    let facts = SessionPageFacts {
                        session,
                        state_id,
                        workspace: workspace_id.and_then(|id| workspaces.get(&id).cloned()),
                        agent: agents.remove(&id),
                        team: teams.remove(&id),
                        is_routing_locked: locked.contains(&id),
                    };
                    (id, facts)
                })
                .collect())
        })
    }

    pub fn session_resolve_id(&self, selector: &str) -> Result<Option<String>> {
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

    pub fn session_prefix_matches(&self, prefix: &str, limit: u32) -> Result<Vec<String>> {
        if prefix.is_empty() {
            return Ok(Vec::new());
        }
        self.read(|db| {
            rows(
                db,
                "SELECT id FROM session_soul WHERE claimed_at IS NOT NULL AND
            substr(id,1,length(?1))=lower(?1) ORDER BY created_at DESC,id LIMIT ?2",
                params![prefix, limit],
                |r| r.get(0),
            )
        })
    }

    pub fn session_list(&self, channel: Option<&str>) -> Result<Vec<SessionListRow>> {
        self.session_list_filtered(&SessionListFilter {
            channel: channel.map(str::to_owned),
            ..Default::default()
        })
    }

    pub fn session_list_filtered(&self, f: &SessionListFilter) -> Result<Vec<SessionListRow>> {
        self.read(|db| {
            rows(
                db,
                SESSION_LIST,
                params![
                    f.channel,
                    f.project_id,
                    f.group_id,
                    f.archived,
                    f.limit.map_or(-1, i64::from),
                    f.offset
                ],
                |r| {
                    Ok(SessionListRow {
                        id: r.get("id")?,
                        channel: r.get("channel")?,
                        external_id: r.get("external_id")?,
                        title: r.get("title")?,
                        goal: map_goal(r)?,
                        version: r.get("version")?,
                        fork_count: r.get("fork_count")?,
                        created_at: r.get("created_at")?,
                        runtime_id: r.get("runtime_id")?,
                        claimed_at: r.get("claimed_at")?,
                        owner_id: r.get("owner_id")?,
                        project_id: r.get("project_id")?,
                        project_position: r.get("project_position")?,
                        project_name: r.get("project_name")?,
                        group_id: r.get("group_id")?,
                        favorite_rank: r.get("favorite_rank")?,
                        archived_at: r.get("archived_at")?,
                    })
                },
            )
        })
    }

    pub fn session_find_by_external(
        &self,
        channel: &str,
        external_id: &str,
    ) -> Result<Option<String>> {
        self.read(|db| {
            one(
                db,
                "SELECT id FROM session_soul WHERE channel=?1 AND external_id=?2",
                params![channel, external_id],
                |r| r.get(0),
            )
        })
    }

    pub fn session_update_title(&self, id: &str, title: Option<&str>) -> Result<bool> {
        self.write(|db| Ok(db.execute(&sql::session_title(), params![id, title])? > 0))
    }

    pub fn session_claim(&self, id: &str) -> Result<bool> {
        self.write(|db| {
            Ok(db.execute(
                "UPDATE session_soul SET claimed_at=?2 WHERE id=?1 AND claimed_at IS NULL",
                params![id, now_ms()],
            )? > 0)
        })
    }

    pub fn session_delete_tree(&self, id: &str) -> Result<DeletedSessionTree> {
        self.write(|db| {
            let tree=rows(db,"WITH RECURSIVE tree(id) AS (SELECT id FROM session_soul WHERE id=?1 UNION
                SELECT s.id FROM tree t JOIN session_state st ON st.session_soul_id=t.id JOIN session_soul s ON s.parent_state_id=st.id)
                SELECT t.id,t.id<>?1 AND a.session_id IS NULL FROM tree t LEFT JOIN session_agent a ON a.session_id=t.id",[id],|r| Ok((r.get::<_,String>(0)?,r.get::<_,bool>(1)?)))?;
            db.execute("DELETE FROM session_soul WHERE id=?1",[id])?;
            Ok(DeletedSessionTree { extension_session_ids:tree.iter().filter(|(_,ext)| *ext).map(|(id,_)|id.clone()).collect(),deleted_session_ids:tree.into_iter().map(|(id,_)|id).collect() })
        })
    }

    pub fn session_fork(&self, id: &str, input: &ForkSession) -> Result<Option<String>> {
        if input.workspace_id.is_empty() {
            return Err(Error::Invalid("persistance/missing-workspace-id"));
        }
        self.write(|db| {
            let Some(parent)=latest_state(db,id)? else {return Ok(None)};
            let state=new_id(db)?;
            db.execute("INSERT INTO session_state (id,session_soul_id,parent_state_id,workspace_id,title,version,llm_root_model,llm_root_provider,created_at)
                SELECT ?1,session_soul_id,id,?2,coalesce(?3,coalesce(title,'')||' (fork)'),version+1,coalesce(?4,llm_root_model),coalesce(?5,llm_root_provider),?6 FROM session_state WHERE id=?7",
                params![state,input.workspace_id,input.title,input.model,input.provider,now_ms(),parent])?;
            db.execute("UPDATE session_state SET title=title||' [forked]' WHERE id=?1 AND instr(title,'[forked]')=0",[parent])?;
            Ok(Some(state))
        })
    }

    pub fn session_states(&self, id: &str) -> Result<Vec<SessionState>> {
        self.read(|db| rows(db,"SELECT id,version,parent_state_id,title,llm_root_provider,llm_root_model,created_at,
            (SELECT count(*) FROM session_turn_soul t WHERE t.session_state_id=s.id) FROM session_state s
            WHERE session_soul_id=?1 ORDER BY version",[id],|r| Ok(SessionState {state_id:r.get(0)?,version:r.get(1)?,parent_state_id:r.get(2)?,title:r.get(3)?,provider:r.get(4)?,model:r.get(5)?,created_at:r.get(6)?,turn_count:r.get(7)?})))
    }

    pub fn session_latest_state_id(&self, id: &str) -> Result<Option<String>> {
        self.read(|db| latest_state(db, id))
    }

    pub fn session_workspace_roots(&self) -> Result<BTreeMap<String, String>> {
        self.read(|db| Ok(rows(db,"SELECT s.session_soul_id,w.root FROM session_state s JOIN workspace w ON w.id=s.workspace_id
            WHERE s.version=(SELECT max(x.version) FROM session_state x WHERE x.session_soul_id=s.session_soul_id) AND w.root<>''",[],|r| Ok((r.get(0)?,r.get(1)?)))?.into_iter().collect()))
    }

    pub fn session_goal(&self, id: &str) -> Result<Option<Value>> {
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

    pub fn session_compare_goal(
        &self,
        id: &str,
        revision: i64,
        goal: Option<&Value>,
    ) -> Result<bool> {
        let goal = goal.map(serde_json::to_string).transpose()?;
        self.write(|db| Ok(db.execute("UPDATE session_soul SET goal=?3 WHERE id=?1 AND coalesce(json_extract(goal,'$.revision'),0)=?2", params![id,revision,goal])? > 0))
    }

    pub fn session_model_pref(&self, id: &str) -> Result<Option<ModelPref>> {
        self.read(|db| {
            Ok(one(
                db,
                "SELECT llm_pref_provider,llm_pref_model FROM session_soul WHERE id=?1",
                [id],
                model_pref,
            )?
            .flatten())
        })
    }

    /// Change the saved release only if no other migration has changed it.
    pub fn session_compare_runtime_pin(&self, id: &str, old: &str, new: &str) -> Result<bool> {
        self.write(|db| {
            Ok(db.execute(
                "UPDATE session_soul SET runtime_artifact_digest=?3
                 WHERE id=?1 AND runtime_artifact_digest IN (?2,?3)",
                params![id, old, new],
            )? == 1)
        })
    }

    pub fn session_set_model_pref(
        &self,
        id: &str,
        provider: Option<&str>,
        model: Option<&str>,
    ) -> Result<()> {
        let model = model.map(str::trim).filter(|m| !m.is_empty());
        let provider = model.and(provider).map(str::trim).filter(|p| !p.is_empty());
        self.write(|db| {
            db.execute(
                "UPDATE session_soul SET llm_pref_provider=?2,llm_pref_model=?3 WHERE id=?1",
                params![id, provider, model],
            )?;
            Ok(())
        })
    }

    pub fn session_set_favorite(&self, id: &str, enabled: bool) -> Result<Option<i64>> {
        self.write(|db| {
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

    pub fn session_set_archived(&self, id: &str, enabled: bool) -> Result<Option<i64>> {
        self.write(|db| {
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

    pub fn session_routing_locked(&self, id: &str) -> Result<bool> {
        self.read(|db| {
            Ok(one(
                db,
                "SELECT locked FROM session_routing_policy WHERE session_id=?1",
                [id],
                |r| r.get(0),
            )?
            .unwrap_or(false))
        })
    }

    pub fn session_lock_routing(&self, id: &str, locked: bool) -> Result<()> {
        self.write(|db| { db.execute("INSERT INTO session_routing_policy VALUES (?1,?2) ON CONFLICT(session_id) DO UPDATE SET locked=excluded.locked",params![id,locked])?; Ok(()) })
    }

    pub fn session_prompt_cache(&self, state: &str) -> Result<Option<Value>> {
        self.read(|db| {
            let bytes = one(
                db,
                "SELECT prompt_cache_state FROM session_state WHERE id=?1",
                [state],
                |r| r.get::<_, Option<Vec<u8>>>(0),
            )?
            .flatten();
            bytes.as_deref().map(payload::json).transpose()
        })
    }

    /// The caller supplies the provider TTL. This store does not own provider policy.
    pub fn session_set_prompt_cache(
        &self,
        state: &str,
        value: Option<&Value>,
        ttl_ms: i64,
    ) -> Result<()> {
        let expires = value.map(|value| {
            let provider = value
                .get("route")
                .and_then(Value::as_array)
                .and_then(|route| route.first())
                .and_then(Value::as_str);
            let at = value
                .get("entry")
                .and_then(|e| e.get("at-ms"))
                .and_then(Value::as_i64)
                .filter(|n| *n >= 0);
            provider
                .and(at)
                .map_or(0, |at| at.saturating_add(ttl_ms).saturating_add(1))
        });
        let bytes = value.map(payload::pack_prompt_cache).transpose()?;
        self.write(|db| { db.execute("UPDATE session_state SET prompt_cache_state=?2,prompt_cache_expires_at=?3 WHERE id=?1",params![state,bytes,expires])?; Ok(()) })
    }
}

#[cfg(test)]
mod prompt_cache_tests {
    use super::*;

    #[test]
    fn reads_and_writes_the_stored_prompt_cache_row() {
        let db = SqliteStore::memory().unwrap();
        let ws = db
            .workspace_insert(&crate::NewWorkspace {
                repo_id: "repo".into(),
                root: "/fixture".into(),
                ..Default::default()
            })
            .unwrap();
        let sid = db
            .session_create(&NewSession {
                workspace_id: ws.id,
                ..Default::default()
            })
            .unwrap();
        let state = db.session_latest_state_id(&sid).unwrap().unwrap();
        // A recorded sample from an earlier Vis version, not written by this store.
        let hex = include_str!("../tests/fixtures/stored-prompt-cache.hex").trim();
        let original: Vec<u8> = hex
            .as_bytes()
            .as_chunks::<2>()
            .0
            .iter()
            .map(|pair| u8::from_str_radix(std::str::from_utf8(pair).unwrap(), 16).unwrap())
            .collect();
        db.write(|sql| {
            sql.execute(
                "UPDATE session_state SET prompt_cache_state=?2 WHERE id=?1",
                params![state, original],
            )?;
            Ok(())
        })
        .unwrap();
        let row = db.session_prompt_cache(&state).unwrap().unwrap();
        assert_eq!(
            row["route"],
            serde_json::json!(["anthropic", "claude-opus-4-7"])
        );
        assert_eq!(
            row.pointer("/entry/messages/1/content/0/svar~1cache-ttl")
                .unwrap(),
            "1h"
        );
        assert_eq!(
            row.pointer("/standing-ctx/baseline/workspace/root")
                .unwrap(),
            "/fixture"
        );
        db.session_set_prompt_cache(&state, Some(&row), 3_600_000)
            .unwrap();
        db.read(|sql| {
            let (repacked, expiry): (Vec<u8>, i64) = sql.query_row(
                "SELECT prompt_cache_state,prompt_cache_expires_at FROM session_state WHERE id=?1",
                [state],
                |r| Ok((r.get(0)?, r.get(1)?)),
            )?;
            assert_eq!(payload::unpack(&repacked)?, payload::unpack(&original)?);
            assert_eq!(expiry, 3_601_001);
            Ok(())
        })
        .unwrap();
    }
}
