pub(crate) mod activity;
mod artifacts;
mod automation;
mod context;
pub(crate) mod turn_attachments;
pub(crate) mod turn_read;
use crate::{
    ports::{BrowserClock, BrowserRandom},
    sql,
};

mod agents;
mod council;
mod forks;
mod groups;
mod projects;
mod search;
#[cfg(feature = "browser-turns")]
mod sessions;
pub(crate) mod snapshot;
#[cfg(feature = "browser-turns")]
mod views;
use js_sys::{Function, Promise};
use serde_json::{Value, json};
use vis_core::automation::{Automation as Auto, Delivery, Run, RunFilter};
use vis_core::{
    ports::{Clock, Random},
    store::*,
};
use wasm_bindgen::JsValue;
use wasm_bindgen_futures::JsFuture;

/// The worker executes one complete call in one transaction.
#[derive(Clone, Debug)]
pub struct SqliteStore {
    call: Function,
    #[cfg(feature = "browser-turns")]
    creates: std::rc::Rc<sessions::Creates>,
    #[cfg(feature = "browser-turns")]
    pub(crate) cost: std::rc::Rc<std::cell::RefCell<turn_read::LiveCost>>,
}

pub(crate) fn statement(sql: &str, values: Value) -> Value {
    json!({"sql": sql, "values": values})
}

impl SqliteStore {
    pub fn new(call: Function) -> Self {
        Self {
            call,
            #[cfg(feature = "browser-turns")]
            creates: Default::default(),
            #[cfg(feature = "browser-turns")]
            cost: Default::default(),
        }
    }

    pub(crate) async fn rpc(&self, call: Value) -> StoreResult<Value> {
        let pending = self
            .call
            .call1(&JsValue::UNDEFINED, &call.to_string().into())
            .map_err(|_| StoreError::Unavailable)?;
        let answer = JsFuture::from(Promise::resolve(&pending))
            .await
            .map_err(|_| StoreError::Unavailable)?;
        let answer: Value = serde_json::from_str(&answer.as_string().ok_or(StoreError::Failed)?)
            .map_err(|_| StoreError::Failed)?;
        if let Some(result) = answer.get("ok") {
            Ok(result.clone())
        } else {
            Err(match answer["error"].as_str() {
                Some("conflict") => StoreError::Conflict,
                Some("unavailable") => StoreError::Unavailable,
                _ => StoreError::Failed,
            })
        }
    }

    pub(crate) async fn queries(&self, statements: &[Value]) -> StoreResult<Value> {
        self.rpc(json!({"op":"sql", "statements":statements})).await
    }

    pub(crate) async fn sidecar(&self, statements: &[Value]) -> StoreResult<Value> {
        self.rpc(json!({"op":"sidecar", "statements":statements}))
            .await
    }

    pub(crate) async fn session_sidecar(
        &self,
        sid: &str,
        statements: &[Value],
    ) -> StoreResult<Value> {
        self.rpc(json!({"op":"sidecar", "sid":sid, "statements":statements}))
            .await
    }

    #[cfg(feature = "browser-turns")]
    pub(crate) async fn has_session(&self, sid: &str) -> bool {
        self.query("SELECT 1 FROM session_soul WHERE id=?1", json!([sid]))
            .await
            .is_ok_and(|rows| !rows.is_empty())
    }

    async fn query(&self, sql: &str, values: Value) -> StoreResult<Vec<Value>> {
        let mut result = self.queries(&[statement(sql, values)]).await?;
        result[0]
            .as_array_mut()
            .map(std::mem::take)
            .ok_or(StoreError::Failed)
    }
}

fn text(v: &Value, key: &str) -> StoreResult<String> {
    string(v, key).ok_or(StoreError::Failed)
}

fn string(v: &Value, key: &str) -> Option<String> {
    v[key].as_str().map(str::to_owned)
}

fn integer(v: &Value, key: &str) -> StoreResult<i64> {
    v[key].as_i64().ok_or(StoreError::Failed)
}

fn json_column(v: &Value, key: &str) -> StoreResult<Option<Value>> {
    string(v, key)
        .map(|s| serde_json::from_str(&s).map_err(|_| StoreError::Failed))
        .transpose()
}

fn project(v: Value) -> StoreResult<Project> {
    Ok(Project {
        id: text(&v, "id")?,
        owner_id: text(&v, "owner_id")?,
        name: text(&v, "name")?,
        color: string(&v, "color"),
        position: integer(&v, "position")?,
        created_at: integer(&v, "created_at")?,
        archived_at: v["archived_at"].as_i64(),
        workspace_root: string(&v, "workspace_root"),
        session_count: integer(&v, "session_count")?,
    })
}

fn group(v: Value) -> StoreResult<Group> {
    Ok(Group {
        id: text(&v, "id")?,
        project_id: text(&v, "project_id")?,
        name: text(&v, "name")?,
        color: text(&v, "color")?,
        active_at: integer(&v, "active_at")?,
        created_at: integer(&v, "created_at")?,
        archived_at: v["archived_at"].as_i64(),
        session_count: integer(&v, "session_count")?,
    })
}

fn workspace(v: &Value) -> StoreResult<Workspace> {
    Ok(Workspace {
        id: text(v, "id")?,
        root: text(v, "root")?,
        repo_id: text(v, "repo_id")?,
        state: text(v, "state")?,
        label: string(v, "label"),
    })
}

fn session(v: &Value) -> StoreResult<Session> {
    let mut goal = json_column(v, "goal")?;
    if let Some(obj) = goal.as_mut().and_then(Value::as_object_mut) {
        obj.remove("reason");
    }
    Ok(Session {
        id: text(v, "id")?,
        kind: "session".into(),
        channel: text(v, "channel")?,
        runtime_id: text(v, "runtime_id")?,
        runtime_artifact_digest: string(v, "runtime_artifact_digest"),
        external_id: string(v, "external_id"),
        title: string(v, "title"),
        goal,
        model: string(v, "llm_root_model"),
        version: v["version"].as_i64().unwrap_or_default(),
        created_at: integer(v, "created_at")?,
        owner_id: string(v, "owner_id"),
        project_id: string(v, "project_id"),
        project_position: integer(v, "project_position")?,
        group_id: string(v, "group_id"),
        favorite_rank: v["favorite_rank"].as_i64(),
        archived_at: v["archived_at"].as_i64(),
        origin: json_column(v, "origin")?,
        imported_from: json_column(v, "imported_from")?,
        provider: string(v, "llm_root_provider"),
        project_name: string(v, "project_name"),
        model_pref: string(v, "llm_pref_model")
            .filter(|m| !m.is_empty())
            .map(|model| json!({"provider":v["llm_pref_provider"], "model":model})),
        forked_from: string(v, "forked_from_session_id")
            .map(|sid| json!({"session_id":sid, "turn_id":v["forked_from_turn_id"]})),
    })
}

fn archive(a: Archive) -> Option<bool> {
    match a {
        Archive::Include => None,
        Archive::Only => Some(true),
        Archive::Exclude => Some(false),
    }
}

fn array(value: &Value) -> StoreResult<&Vec<Value>> {
    value.as_array().ok_or(StoreError::Failed)
}

impl SqliteStore {
    async fn facts(&self, id: &str, claimed: bool) -> StoreResult<Option<SessionFacts>> {
        let ids = json!([id]).to_string();
        let first = self.query(&sql::session_by_id(), json!([id])).await?;
        let Some(row) = first.first() else {
            return Ok(None);
        };
        let session = session(row)?;
        let workspaces = json!([row["workspace_id"]]).to_string();
        let details = self
            .queries(&[
                statement(sql::WORKSPACES, json!([workspaces])),
                statement(sql::LOCKED, json!([ids])),
                statement(&sql::turn_meta(), json!([id])),
            ])
            .await?;
        let turns = array(&details[2])?;
        Ok(Some(SessionFacts {
            last_activity_ms: turns
                .iter()
                .filter_map(|t| t["created_at"].as_i64())
                .max()
                .unwrap_or(session.created_at),
            answer_count: turns.iter().filter(|t| t["status"] == "done").count() as i64,
            turn_count: turns.len() as i64,
            was_failed: turns.last().is_some_and(|t| t["status"] == "error"),
            was_interrupted: turns.last().is_some_and(|t| t["status"] == "interrupted"),
            workspace: array(&details[0])?.first().map(workspace).transpose()?,
            is_routing_locked: !array(&details[1])?.is_empty(),
            is_claimed: claimed,
            session,
        }))
    }
}

fn settings_call(owner: SettingOwner) -> Value {
    let (id, group) = match owner {
        SettingOwner::Global => return json!({"key":"global"}),
        SettingOwner::Project(id) => return json!({"key":format!("project:{id}")}),
        SettingOwner::Group(id) => (id, true),
        SettingOwner::Session(id) => (id, false),
    };
    json!({"id": id,"read":sql::scoped_read(group), "upsert":sql::scoped_upsert(group), "remove":sql::scoped_remove(group)})
}

impl Store for SqliteStore {
    fn automations(&self) -> StoreFuture<'_, Vec<Auto>> {
        self.autos(None)
    }
    fn automation_get(&self, id: String) -> StoreFuture<'_, Option<Auto>> {
        Box::pin(async move { Ok(self.autos(Some(id)).await?.pop()) })
    }
    fn automation_put(&self, row: Auto) -> StoreFuture<'_, ()> {
        self.auto_put(row)
    }
    fn automation_delete(&self, id: String) -> StoreFuture<'_, bool> {
        self.auto_delete(id)
    }
    fn automation_runs(&self, filter: RunFilter) -> StoreFuture<'_, Vec<Run>> {
        self.auto_runs(filter)
    }
    fn automation_run(&self, id: String) -> StoreFuture<'_, Option<Run>> {
        self.auto_run(id)
    }
    fn automation_claim(&self, run: Run) -> StoreFuture<'_, Option<Run>> {
        self.auto_claim(run)
    }
    fn automation_update(&self, run: Run, expected: String) -> StoreFuture<'_, bool> {
        self.auto_update(run, expected)
    }
    fn automation_delivery_put(&self, row: Delivery) -> StoreFuture<'_, bool> {
        self.auto_delivery_put(row)
    }
    fn automation_delivery_due(&self, now: i64, limit: i64) -> StoreFuture<'_, Vec<Delivery>> {
        self.auto_delivery_due(now, limit)
    }
    fn automation_delivery_update(&self, row: Delivery) -> StoreFuture<'_, bool> {
        self.auto_delivery_update(row)
    }

    fn agent_task_number(&self, id: String) -> StoreFuture<'_, i64> {
        Box::pin(async move {
            self.query(sql::NEXT_TASK_NUMBER, json!([id, 1]))
                .await?
                .first()
                .and_then(|row| row["host_task_number"].as_i64())
                .ok_or(StoreError::Failed)
        })
    }

    fn agent_get(&self, id: String) -> StoreFuture<'_, Option<Value>> {
        Box::pin(async move { agents::get(self, &id).await })
    }
    fn agent_list(&self, leader: String) -> StoreFuture<'_, Vec<Value>> {
        Box::pin(async move {
            self.query(sql::AGENT_LIST, json!([leader]))
                .await?
                .into_iter()
                .map(agents::read)
                .collect()
        })
    }
    fn agent_create(&self, input: vis_core::agents::NewAgent) -> StoreFuture<'_, Value> {
        agents::create(self, input)
    }
    fn agent_extend(&self, id: String, n: i64) -> StoreFuture<'_, Option<Value>> {
        Box::pin(async move { agents::mutate(self, sql::AGENT_EXTEND, json!([id, n]), &id).await })
    }
    fn agent_patch(&self, id: String, patch: Value) -> StoreFuture<'_, Option<Value>> {
        agents::patch(self, id, patch)
    }
    fn agent_claim(&self, id: String, at: i64) -> StoreFuture<'_, bool> {
        Box::pin(async move {
            Ok(!self
                .query(sql::AGENT_CLAIM, json!([id, at]))
                .await?
                .is_empty())
        })
    }
    fn agent_resume(&self, id: String, turns: i64, at: i64) -> StoreFuture<'_, Option<Value>> {
        Box::pin(async move {
            agents::mutate(self, sql::AGENT_RESUME, json!([id, turns, at]), &id).await
        })
    }
    fn agent_timeline(&self, id: String, since: i64) -> StoreFuture<'_, Vec<Value>> {
        agents::timeline(self, id, since)
    }
    fn agent_answer(&self, id: String, after: i64) -> StoreFuture<'_, Option<Value>> {
        Box::pin(async move {
            self.query(sql::AGENT_ANSWER, json!([id, after]))
                .await?
                .first()
                .map(|r| json_column(r, "answer"))
                .transpose()
                .map(Option::flatten)
        })
    }
    fn agent_checkpoint(&self, id: String) -> StoreFuture<'_, Option<Value>> {
        Box::pin(async move {
            self.query(sql::AGENT_CHECKPOINT_HEX, json!([id]))
                .await?
                .first()
                .map(|r| council::decode(r["ref_hex"].as_str().ok_or(StoreError::Failed)?))
                .transpose()
        })
    }

    fn council_deliver_reply(&self, sid: String, id: i64) -> StoreFuture<'_, ()> {
        Box::pin(async move {
            self.query(sql::COUNCIL_DELIVER_ONE, json!([sid, id]))
                .await
                .map(|_| ())
        })
    }
    fn council_skip_wake(&self, id: i64, session: String, required: bool) -> StoreFuture<'_, ()> {
        Box::pin(async move {
            self.query(sql::COUNCIL_SKIP_WAKE, json!([id, session, required]))
                .await
                .map(|_| ())
        })
    }
    fn council_get(&self, id: i64) -> StoreFuture<'_, Option<Value>> {
        council::get(self, id)
    }
    fn council_page(
        &self,
        group: String,
        thread: Option<i64>,
        roots: bool,
        after: i64,
        limit: i64,
    ) -> StoreFuture<'_, Vec<Value>> {
        council::page(self, group, thread, roots, after, limit)
    }
    fn council_replay(
        &self,
        session: String,
        key: String,
    ) -> StoreFuture<'_, Option<vis_core::council::Replay>> {
        council::replay(self, session, key)
    }
    fn council_insert(
        &self,
        input: vis_core::council::Publication,
        members: Vec<vis_core::council::Member>,
    ) -> StoreFuture<'_, vis_core::council::Replay> {
        council::insert(self, input, members)
    }

    fn project_get(&self, id: String) -> StoreFuture<'_, Option<Project>> {
        Box::pin(async move {
            self.query(&sql::project_get(), json!([id]))
                .await?
                .into_iter()
                .next()
                .map(project)
                .transpose()
        })
    }
    fn project_by_root(
        &self,
        owner: Option<String>,
        root: String,
    ) -> StoreFuture<'_, Option<Project>> {
        Box::pin(async move {
            if root.trim().is_empty() {
                return Ok(None);
            }
            self.query(&sql::project_root(), json!([owner, root]))
                .await?
                .into_iter()
                .next()
                .map(project)
                .transpose()
        })
    }
    fn project_list(&self, owner: Option<String>, a: Archive) -> StoreFuture<'_, Vec<Project>> {
        Box::pin(async move {
            self.query(&sql::project_list(), json!([owner, archive(a)]))
                .await?
                .into_iter()
                .map(project)
                .collect()
        })
    }
    fn project_ensure(
        &self,
        owner: Option<String>,
        root: String,
        name: String,
    ) -> StoreFuture<'_, Project> {
        Box::pin(async move {
            if let Some(found) = self.project_by_root(owner.clone(), root.clone()).await? {
                return Ok(found);
            }
            let id = BrowserRandom.uuid().ok_or(StoreError::Failed)?;
            let now = js_sys::Date::now() as i64;
            match self
                .query(
                    sql::CREATE_PROJECT,
                    json!([id, owner, name, null, null, root, now]),
                )
                .await
            {
                Ok(_) => self.project_get(id).await?.ok_or(StoreError::Failed),
                Err(StoreError::Conflict) => self
                    .project_by_root(owner, root)
                    .await?
                    .ok_or(StoreError::Conflict),
                Err(error) => Err(error),
            }
        })
    }
    fn project_create(&self, input: NewProject) -> StoreFuture<'_, Project> {
        Box::pin(projects::create(self, input))
    }
    fn project_patch(&self, id: String, patch: ProjectPatch) -> StoreFuture<'_, Option<Project>> {
        Box::pin(projects::patch(self, id, patch))
    }
    fn project_delete(&self, id: String) -> StoreFuture<'_, ()> {
        Box::pin(projects::delete(self, id))
    }
    fn project_members(&self, id: String) -> StoreFuture<'_, Vec<String>> {
        Box::pin(projects::members(self, id))
    }
    fn project_reorder(&self, id: String, order: Vec<String>) -> StoreFuture<'_, usize> {
        Box::pin(projects::reorder(self, id, order))
    }
    fn group_get(&self, id: String) -> StoreFuture<'_, Option<Group>> {
        Box::pin(async move {
            self.query(&sql::group_get(), json!([id]))
                .await?
                .into_iter()
                .next()
                .map(group)
                .transpose()
        })
    }
    fn group_list(&self, pid: Option<String>, a: Archive) -> StoreFuture<'_, Vec<Group>> {
        Box::pin(async move {
            self.query(&sql::group_list(), json!([pid, archive(a)]))
                .await?
                .into_iter()
                .map(group)
                .collect()
        })
    }
    fn group_create(
        &self,
        project: String,
        name: String,
        color: Option<String>,
    ) -> StoreFuture<'_, Group> {
        Box::pin(groups::create(self, project, name, color))
    }
    fn group_patch(&self, id: String, patch: GroupPatch) -> StoreFuture<'_, Option<Group>> {
        Box::pin(groups::patch(self, id, patch))
    }
    fn group_delete(&self, id: String, delete_sessions: bool) -> StoreFuture<'_, GroupDeletion> {
        Box::pin(groups::delete(self, id, delete_sessions))
    }
    fn group_members(&self, id: String) -> StoreFuture<'_, Vec<String>> {
        Box::pin(async move {
            self.query(sql::GROUP_MEMBERS, json!([id]))
                .await?
                .iter()
                .map(|row| text(row, "id"))
                .collect()
        })
    }
    fn session_get(&self, id: String) -> StoreFuture<'_, Option<SessionFacts>> {
        Box::pin(async move { self.facts(&id, true).await })
    }
    fn session_search(
        &self,
        channel: Option<String>,
        query: String,
        scope: Option<Vec<String>>,
    ) -> StoreFuture<'_, std::collections::BTreeMap<String, Value>> {
        Box::pin(search::search(self, channel, query, scope))
    }
    fn session_list(&self, filter: SessionLookup) -> StoreFuture<'_, Vec<SessionFacts>> {
        Box::pin(async move {
            let rows = self
                .query(
                    sql::SESSION_LIST,
                    json!([filter.channel, null, null, null, -1, 0]),
                )
                .await?;
            let mut list = Vec::new();
            for row in rows {
                if let Some(facts) = self
                    .facts(
                        &text(&row, "id")?,
                        row["claimed_at"].as_i64().is_some_and(|n| n != 0),
                    )
                    .await?
                {
                    list.push(facts);
                }
            }
            Ok(list)
        })
    }
    #[cfg(feature = "browser-turns")]
    fn session_create_replay(&self, key: String) -> StoreFuture<'_, Option<SessionFacts>> {
        Box::pin(async move { Ok(self.creates.lock().await.replay(&key)) })
    }
    #[cfg(feature = "browser-turns")]
    fn session_create(&self, input: NewSession) -> StoreFuture<'_, SessionCreation> {
        Box::pin(self.create(input))
    }
    #[cfg(not(feature = "browser-turns"))]
    fn session_create(&self, input: NewSession) -> StoreFuture<'_, SessionCreation> {
        Box::pin(async move {
            // No local workspace creation, guest bindings, or fake import hints.
            if input.root.is_some()
                || input.group_id.is_some()
                || input.idempotency_key.is_some()
                || input.model_pref.is_some()
                || input.sources.is_some()
                || input.extensions.is_some()
                || input.tools.is_some()
                || input.client_extensions.is_some()
            {
                return Err(StoreError::Unavailable);
            }
            let sid = BrowserRandom.uuid().ok_or(StoreError::Failed)?;
            let state = BrowserRandom.uuid().ok_or(StoreError::Failed)?;
            let now = js_sys::Date::now() as i64;
            let workspace = input.workspace_id.ok_or(StoreError::Unavailable)?;
            let (provider, model) = input
                .model
                .map_or((None, None), |m| (Some(m.provider), Some(m.model)));
            self.queries(&[
                statement(
                    sql::CREATE_SOUL,
                    json!([
                        sid,
                        input.channel,
                        input.runtime_id,
                        input.runtime_artifact_digest,
                        input.external_id,
                        null,
                        null,
                        now,
                        now,
                        null
                    ]),
                ),
                statement(
                    sql::CREATE_STATE,
                    json!([state, sid, workspace, input.title, model, provider, now]),
                ),
            ])
            .await?;
            let facts = self.facts(&sid, true).await?.ok_or(StoreError::Failed)?;
            Ok(SessionCreation {
                facts,
                is_new: true,
            })
        })
    }
    fn session_patch(
        &self,
        id: String,
        edit: SessionPatch,
    ) -> StoreFuture<'_, Option<SessionFacts>> {
        Box::pin(async move {
            match edit {
                SessionPatch::Title(title) => {
                    self.query(&sql::session_title(), json!([id, title]))
                        .await?;
                }
                SessionPatch::Group(group) => groups::assign(self, &id, group).await?,
                _ => return Err(StoreError::Unavailable),
            }
            self.facts(&id, true).await
        })
    }
    fn session_delete_scope(&self, roots: Vec<String>) -> StoreFuture<'_, Vec<String>> {
        Box::pin(async move {
            let roots = serde_json::to_string(&roots).map_err(|_| StoreError::Failed)?;
            self.query(sql::SESSION_DELETE_SCOPE, json!([roots]))
                .await?
                .iter()
                .map(|row| text(row, "id"))
                .collect()
        })
    }
    fn session_delete(&self, id: String) -> StoreFuture<'_, Vec<String>> {
        Box::pin(async move {
            let rows = self
                .queries(&[
                    statement(
                        "WITH RECURSIVE tree(id) AS (SELECT id FROM session_soul WHERE id=?1 UNION
                    SELECT s.id FROM tree t JOIN session_state st ON st.session_soul_id=t.id
                    JOIN session_soul s ON s.parent_state_id=st.id) SELECT id FROM tree",
                        json!([id]),
                    ),
                    statement("DELETE FROM session_soul WHERE id=?1", json!([id])),
                ])
                .await?;
            rows[0]
                .as_array()
                .ok_or(StoreError::Failed)?
                .iter()
                .map(|row| text(row, "id"))
                .collect()
        })
    }
    fn session_seed_read_marks(
        &self,
        reader: String,
        marks: std::collections::BTreeMap<String, i64>,
    ) -> StoreFuture<'_, Vec<String>> {
        Box::pin(async move {
            if reader.trim().is_empty() || marks.is_empty() {
                return Ok(Vec::new());
            }
            let rows = self
                .query(
                    "INSERT INTO session_read_mark SELECT ?1,key,max(value,0),?2 FROM json_each(?3)
                 WHERE true ON CONFLICT(reader_id,session_id) DO NOTHING RETURNING session_id",
                    json!([reader, BrowserClock.wall_ms(), json!(marks).to_string()]),
                )
                .await?;
            rows.iter().map(|row| text(row, "session_id")).collect()
        })
    }
    fn session_mark_read(
        &self,
        reader: String,
        id: String,
        seen: i64,
    ) -> StoreFuture<'_, Option<i64>> {
        Box::pin(async move {
            if reader.trim().is_empty() {
                return Ok(None);
            }
            let rows = self.query(
                "INSERT INTO session_read_mark VALUES(?1,?2,?3,?4) ON CONFLICT(reader_id,session_id)
                 DO UPDATE SET seen_answers=max(seen_answers,excluded.seen_answers),seen_at=excluded.seen_at
                 RETURNING seen_answers",
                json!([reader, id, seen.max(0), BrowserClock.wall_ms()]),
            ).await?;
            rows.first()
                .map(|row| integer(row, "seen_answers"))
                .transpose()
        })
    }
    fn session_read_marks(
        &self,
        reader: String,
    ) -> StoreFuture<'_, std::collections::BTreeMap<String, i64>> {
        Box::pin(async move {
            if reader.trim().is_empty() {
                return Ok(Default::default());
            }
            self.query(sql::READ_MARKS, json!([reader]))
                .await?
                .iter()
                .map(|row| Ok((text(row, "session_id")?, integer(row, "seen_answers")?)))
                .collect()
        })
    }
    fn session_artifacts(&self, sid: String) -> StoreFuture<'_, Vec<Value>> {
        Box::pin(artifacts::list(self, sid))
    }
    fn artifact_meta(
        &self,
        sid: String,
        iid: String,
        index: usize,
    ) -> StoreFuture<'_, Option<Value>> {
        Box::pin(artifacts::meta(self, sid, iid, index))
    }
    fn artifact_bytes(
        &self,
        sid: String,
        iid: String,
        index: usize,
    ) -> StoreFuture<'_, Option<ArtifactBytes>> {
        Box::pin(artifacts::bytes(self, sid, iid, index))
    }
    fn turn_attachments(
        &self,
        sid: String,
        tid: String,
        aid: Option<String>,
        descriptors: bool,
    ) -> StoreFuture<'_, Option<Vec<Value>>> {
        Box::pin(async move {
            let limit = descriptors.then_some(-1);
            Ok(turn_attachments::read(
                self,
                &sid,
                std::slice::from_ref(&tid),
                aid.as_deref(),
                limit,
            )
            .await?
            .remove(&tid))
        })
    }
    fn turn_attachment_bytes(
        &self,
        sid: String,
        tid: String,
        aid: String,
    ) -> StoreFuture<'_, Option<ArtifactBytes>> {
        Box::pin(turn_attachments::bytes(self, sid, tid, aid))
    }
    #[cfg(feature = "browser-turns")]
    fn view_get(
        &self,
        sid: Option<String>,
        id: String,
    ) -> StoreFuture<'_, Option<vis_core::views::ViewRecord>> {
        Box::pin(async move { Ok(views::read(self, sid, Some(id)).await?.pop()) })
    }
    #[cfg(feature = "browser-turns")]
    fn view_list(&self, sid: Option<String>) -> StoreFuture<'_, Vec<vis_core::views::ViewRecord>> {
        Box::pin(views::read(self, sid, None))
    }
    #[cfg(feature = "browser-turns")]
    fn view_put(&self, row: vis_core::views::ViewRecord) -> StoreFuture<'_, ()> {
        Box::pin(views::put(self, row))
    }
    fn session_usage(&self, sid: String) -> StoreFuture<'_, Option<Value>> {
        Box::pin(turn_read::usage(self, sid))
    }
    fn session_fork(&self, id: String, through: Option<String>) -> StoreFuture<'_, ForkOutcome> {
        Box::pin(forks::create(self, id, through))
    }
    fn session_context(&self, sid: String) -> StoreFuture<'_, Option<Value>> {
        Box::pin(context::read(self, sid))
    }
    fn activity_page(
        &self,
        sid: String,
        aid: String,
        query: ActivityQuery,
    ) -> StoreFuture<'_, Option<ActivityPage>> {
        Box::pin(activity::page(self, sid, aid, query))
    }
    fn transcript(&self, sid: String, query: TranscriptQuery) -> StoreFuture<'_, TranscriptPage> {
        Box::pin(turn_read::transcript(self, sid, query))
    }
    fn session_child_ids(&self, sid: String) -> StoreFuture<'_, Vec<String>> {
        Box::pin(async move {
            self.query(
                "SELECT session_id FROM session_agent WHERE leader_id=?1 ORDER BY created_at,ordinal,session_id",
                json!([sid]),
            )
            .await?
            .into_iter()
            .map(|row| row["session_id"].as_str().map(str::to_owned).ok_or(StoreError::Failed))
            .collect()
        })
    }
    fn session_turns(&self, sid: String) -> StoreFuture<'_, Vec<Value>> {
        Box::pin(async move {
            use turn_read::{public_turn, saved};
            Ok(saved(self, &sid, None)
                .await?
                .into_iter()
                .map(|row| public_turn(&sid, row))
                .collect())
        })
    }
    fn session_turn(&self, sid: String, tid: String) -> StoreFuture<'_, Option<Value>> {
        Box::pin(turn_read::detail(self, sid, tid))
    }
    fn turn_trace(
        &self,
        sid: String,
        tid: String,
        before: Option<usize>,
        revision: Option<String>,
    ) -> StoreFuture<'_, Value> {
        Box::pin(turn_read::trace(self, sid, tid, before.zip(revision)))
    }
    fn settings_read(&self, owner: SettingOwner) -> StoreFuture<'_, Settings> {
        Box::pin(async move {
            serde_json::from_value(
                self.rpc(json!({"op":"settings", "owner":settings_call(owner)}))
                    .await?,
            )
            .map_err(|_| StoreError::Failed)
        })
    }
    fn settings_write(
        &self,
        owner: SettingOwner,
        expected: Settings,
        changes: SettingChanges,
    ) -> StoreFuture<'_, Settings> {
        Box::pin(async move {
            // Some(null) and None have different meanings.
            let changes: Vec<_> = changes
                .into_iter()
                .map(|(key, value)| match value {
                    Some(value) => json!([key, value]),
                    None => json!([key]),
                })
                .collect();
            serde_json::from_value(self.rpc(json!({"op":"settings", "owner":settings_call(owner),"expected":expected,"changes":changes})).await?)
                .map_err(|_| StoreError::Failed)
        })
    }
}
