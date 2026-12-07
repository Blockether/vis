//! Browser sessions use virtual workspace labels, not host paths.
use super::{SqliteStore, statement};
use crate::{ports::BrowserRandom, sql};
use futures_util::lock::Mutex;
use serde_json::json;
use std::collections::BTreeMap;
use vis_core::{ports::Random, store::*};

#[derive(Debug, Default)]
pub(super) struct Receipts(BTreeMap<String, (f64, SessionFacts)>);

pub(super) type Creates = Mutex<Receipts>;

impl Receipts {
    pub(super) fn replay(&mut self, key: &str) -> Option<SessionFacts> {
        let now = js_sys::Date::now();
        self.0.retain(|_, (until, _)| *until > now);
        self.0.get(key).map(|(_, facts)| facts.clone())
    }
}

fn uuid() -> StoreResult<String> {
    BrowserRandom.uuid().ok_or(StoreError::Failed)
}

impl SqliteStore {
    pub(super) async fn create(&self, input: NewSession) -> StoreResult<SessionCreation> {
        if input.model_pref.is_some()
            || input.tools.is_some()
            || input.client_extensions.is_some()
            || input.extensions.as_ref().is_some_and(|ext| !ext.is_empty())
            || input.sources.is_some()
        {
            return Err(StoreError::Unavailable);
        }
        let mut receipts = self.creates.lock().await;
        if let Some(facts) = input
            .idempotency_key
            .as_deref()
            .and_then(|key| receipts.replay(key))
        {
            return Ok(SessionCreation {
                facts,
                is_new: false,
            });
        }
        let sid = uuid()?;
        let now = js_sys::Date::now() as i64;
        let mut statements = Vec::new();
        let explicit = input.root.is_some() || input.workspace_id.is_some();
        let (workspace, root) = match input.workspace_id {
            Some(id) => {
                let rows = self
                    .query(sql::WORKSPACES, json!([json!([id]).to_string()]))
                    .await?;
                let root = super::text(rows.first().ok_or(StoreError::Failed)?, "root")?;
                (id, root)
            }
            None => {
                let root = input.root.unwrap_or_else(|| "/browser".into());
                let id = uuid()?;
                statements.push(statement(
                    "INSERT INTO workspace(id,repo_id,root,created_at) VALUES (?1,?2,?3,?4)",
                    json!([id, vis_codec::etag::sha256_hex(root.as_bytes()), root, now]),
                ));
                (id, root)
            }
        };
        let (provider, model) = input
            .model
            .map_or((None, None), |m| (Some(m.provider), Some(m.model)));
        statements.extend([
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
                json!([uuid()?, sid, workspace, input.title, model, provider, now]),
            ),
        ]);
        let project = if let Some(gid) = input.group_id {
            Some((
                "SELECT project_id FROM session_group WHERE id=?2",
                gid.clone(),
                Some(gid),
            ))
        } else if explicit {
            // File virtual workspaces under a project without inspecting the local filesystem.
            let name = root.rsplit('/').find(|s| !s.is_empty()).unwrap_or("/");
            statements.push(statement(
                "INSERT INTO project (id,owner_id,name,position,workspace_root,created_at)
                SELECT ?1,'local',?3,coalesce((SELECT max(position)+1 FROM project WHERE owner_id='local'),0),?2,?4
                WHERE NOT EXISTS (SELECT 1 FROM project WHERE owner_id='local' AND workspace_root=?2)",
                json!([uuid()?,root,name,now])));
            Some((
                "SELECT id FROM project WHERE owner_id='local' AND workspace_root=?2",
                root,
                None,
            ))
        } else {
            None
        };
        if let Some((project, key, group)) = project {
            // Assign the project and its unique position in the same statement.
            statements.push(statement(
                &format!("UPDATE session_soul SET group_id=?3,project_id=({project}),
                    project_position=(SELECT coalesce(max(project_position)+1,0) FROM session_soul WHERE project_id=({project}))
                    WHERE id=?1"),
                json!([sid,key,group]),
            ));
        }
        self.queries(&statements).await?;
        let facts = self.facts(&sid, true).await?.ok_or(StoreError::Failed)?;
        if let Some(key) = input.idempotency_key {
            receipts
                .0
                .insert(key, (js_sys::Date::now() + 600_000.0, facts.clone()));
        }
        Ok(SessionCreation {
            facts,
            is_new: true,
        })
    }
}
