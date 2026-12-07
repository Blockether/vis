use crate::{
    Error, NewWorkspace, Result, SqliteStore, blob_text, new_id, now_ms, one, payload, rows,
    sessions::latest_state,
    turns::{CHAIN, latest_turn},
};
use rusqlite::{Connection, ToSql, params, types::Value as SqlValue};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::collections::BTreeMap;

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct ForkAtTurn {
    pub workspace_id: String,
    pub through_turn_id: String,
    pub title: Option<String>,
}

/// The DDL owns the copy columns. Override only identity and lifecycle fields.
fn copy(
    db: &Connection,
    table: &'static str,
    old: &str,
    changes: &[(&str, SqlValue)],
) -> Result<()> {
    let mut statement = db.prepare_cached(&format!("SELECT * FROM {table} WHERE id=?1"))?;
    let columns = statement
        .column_names()
        .map(str::to_owned)
        .collect::<Vec<_>>();
    let marks = vec!["?"; columns.len()].join(",");
    let values = statement.query_row([old], |row| {
        columns
            .iter()
            .enumerate()
            .map(|(i, name)| {
                changes
                    .iter()
                    .find(|(col, _)| col == name)
                    .map_or_else(|| row.get::<_, SqlValue>(i), |(_, value)| Ok(value.clone()))
            })
            .collect::<rusqlite::Result<Vec<_>>>()
    })?;
    let parameters = values
        .iter()
        .map(|value| value as &dyn ToSql)
        .collect::<Vec<_>>();
    db.execute(
        &format!(
            "INSERT INTO {table}({}) VALUES ({marks})",
            columns.join(",")
        ),
        parameters.as_slice(),
    )?;
    Ok(())
}

fn copy_turn(
    db: &Connection,
    old: &str,
    new_state: &str,
    position: i64,
    now: i64,
) -> Result<String> {
    let id = new_id(db)?;
    let state = new_id(db)?;
    let old_state = latest_turn(db, old)?.ok_or(Error::Invalid("Missing source turn"))?;
    db.execute("INSERT INTO session_turn_council_entry(session_turn_soul_id,position,council_entry_id)
        SELECT ?2,position,council_entry_id FROM session_turn_council_entry WHERE session_turn_soul_id=?1",params![old,id])?;
    db.execute("INSERT INTO session_turn_soul(id,session_state_id,position,user_request,request_kind,council_entry_id,created_at)
        SELECT ?2,?3,?4,user_request,request_kind,council_entry_id,min(created_at,?5-1) FROM session_turn_soul WHERE id=?1",params![old,id,new_state,position,now])?;
    let mut state_changes = vec![
        ("id", state.clone().into()),
        ("session_turn_soul_id", id.clone().into()),
        ("version", 0.into()),
        ("forked_from_session_turn_state_id", SqlValue::Null),
    ];
    if one(
        db,
        "SELECT 1 FROM session_turn_state WHERE id=?1 AND status='running'",
        [&old_state],
        |r| r.get::<_, i64>(0),
    )?
    .is_some()
    {
        let old_content = one(
            db,
            "SELECT content_json FROM session_turn_state WHERE id=?1",
            [&old_state],
            |r| blob_text(r, "content_json"),
        )?
        .flatten();
        let mut content = old_content
            .as_deref()
            .map(serde_json::from_str::<Vec<Value>>)
            .transpose()?
            .unwrap_or_default();
        content.push(serde_json::json!({"id":format!("{id}:forked"),"type":"notice","code":"turn_forked","message":"Forked from this point."}));
        state_changes.extend([
            ("status", "interrupted".to_owned().into()),
            ("prior_outcome", "cancelled".to_owned().into()),
            (
                "content_json",
                payload::pack(&serde_json::to_string(&content)?.into())?.into(),
            ),
        ]);
    }
    copy(db, "session_turn_state", &old_state, &state_changes)?;
    let source = rows(
        db,
        "SELECT id FROM session_turn_iteration WHERE session_turn_state_id=?1 ORDER BY id",
        [&old_state],
        |r| r.get::<_, String>(0),
    )?;
    // The gallery sorts by iteration ID within a turn. Keep the order when
    // assigning the fresh IDs, independently of the transcript step order.
    let mut copies = source
        .iter()
        .map(|_| new_id(db))
        .collect::<Result<Vec<_>>>()?;
    copies.sort_unstable();
    let iterations: BTreeMap<_, _> = source.into_iter().zip(copies).collect();
    let mut attachments = BTreeMap::new();
    for (from, owner) in rows(
        db,
        "SELECT id,session_turn_iteration_id FROM session_attachment WHERE session_turn_soul_id=?1",
        [old],
        |r| Ok((r.get::<_, String>(0)?, r.get::<_, Option<String>>(1)?)),
    )? {
        if owner
            .as_ref()
            .is_none_or(|key| iterations.contains_key(key))
        {
            attachments.insert(from, (new_id(db)?, owner));
        }
    }
    for from in rows(
        db,
        "SELECT id FROM session_turn_iteration WHERE session_turn_state_id=?1 ORDER BY position",
        [old_state],
        |r| r.get::<_, String>(0),
    )? {
        // The same query in this transaction built the map.
        let Some(to) = iterations.get(&from) else {
            continue;
        };
        let mut changes = vec![
            ("id", to.clone().into()),
            ("session_turn_state_id", state.clone().into()),
        ];
        if let Some(bytes) = one(
            db,
            "SELECT user_input FROM session_turn_iteration WHERE id=?1",
            [&from],
            |r| r.get::<_, Option<Vec<u8>>>(0),
        )?
        .flatten()
        {
            let mut input = payload::unpack(&bytes)?;
            if vis_codec::storage::remap_attachment_ids(&mut input, |id| {
                attachments.get(id).map(|(new, _)| new.as_str())
            }) {
                changes.push(("user_input", vis_codec::storage::pack(&input)?.into()));
            }
        }
        copy(db, "session_turn_iteration", &from, &changes)?;
    }
    for (from, (to, owner)) in attachments {
        copy(
            db,
            "session_attachment",
            &from,
            &[
                ("id", to.into()),
                ("session_turn_soul_id", id.clone().into()),
                (
                    "session_turn_iteration_id",
                    owner
                        .and_then(|key| iterations.get(&key))
                        .map_or(SqlValue::Null, |id| id.clone().into()),
                ),
            ],
        )?;
    }
    Ok(id)
}

enum ForkWorkspace<'a> {
    Existing(&'a str),
    New(&'a NewWorkspace),
}

type BeforeCommit<'a> = dyn FnMut(&str, &[(String, String)], bool) -> Result<()> + 'a;

impl SqliteStore {
    pub fn session_fork_at_turn(&self, sid: &str, input: &ForkAtTurn) -> Result<Option<String>> {
        if input.workspace_id.is_empty() {
            return Err(Error::Invalid("persistance/missing-workspace-id"));
        }
        self.fork_at_turn(
            sid,
            &input.through_turn_id,
            input.title.as_deref(),
            ForkWorkspace::Existing(&input.workspace_id),
            &mut |_, _, _| Ok(()),
        )
    }

    /// Copy the transcript and a new workspace in one transaction. The hook
    /// stages host state before commit and can run again with new IDs on retry.
    pub fn session_fork_with_state(
        &self,
        sid: &str,
        through: &str,
        workspace: &NewWorkspace,
        before_commit: &mut BeforeCommit<'_>,
    ) -> Result<Option<String>> {
        self.fork_at_turn(
            sid,
            through,
            None,
            ForkWorkspace::New(workspace),
            before_commit,
        )
    }

    fn fork_at_turn(
        &self,
        sid: &str,
        through: &str,
        title: Option<&str>,
        workspace: ForkWorkspace<'_>,
        before_commit: &mut BeforeCommit<'_>,
    ) -> Result<Option<String>> {
        if through.is_empty() {
            return Err(Error::Invalid("persistance/missing-through-turn-id"));
        }
        self.write(|db| {
            let Some(current)=latest_state(db,sid)? else{return Ok(None)};
            let turns=rows(db,&format!("{CHAIN} SELECT q.id FROM chain c CROSS JOIN session_turn_soul q ON q.session_state_id=c.id
                WHERE EXISTS(SELECT 1 FROM session_turn_state s WHERE s.session_turn_soul_id=q.id) ORDER BY c.depth DESC,q.position,q.created_at"),[sid],|r|r.get::<_,String>(0))?;
            let Some(last)=turns.iter().position(|id|id==through) else{return Ok(None)};
            let id=new_id(db)?;let state=new_id(db)?;let now=now_ms();
            let workspace_id = match workspace {
                ForkWorkspace::Existing(id) => id.to_owned(),
                ForkWorkspace::New(workspace) => {
                    let id = new_id(db)?;
                    db.execute("INSERT INTO workspace(id,repo_id,root,created_at) VALUES(?1,?2,?3,?4)",
                        params![id,workspace.repo_id,workspace.root,now])?;
                    id
                }
            };
            db.execute("INSERT INTO session_soul(id,channel,runtime_id,runtime_artifact_digest,owner_id,created_at,claimed_at,forked_from_session_id,forked_from_turn_id,llm_pref_provider,llm_pref_model)
                SELECT ?2,channel,runtime_id,runtime_artifact_digest,coalesce(owner_id,'local'),?3,?3,id,?4,llm_pref_provider,llm_pref_model FROM session_soul WHERE id=?1",params![sid,id,now,through])?;
            db.execute("INSERT INTO session_state(id,session_soul_id,workspace_id,title,version,llm_root_provider,llm_root_model,created_at)
                SELECT ?2,?3,?4,coalesce(?5,coalesce(title,'')||' (fork)'),0,llm_root_provider,llm_root_model,?6 FROM session_state WHERE id=?1",params![current,state,id,workspace_id,title,now])?;
            db.execute("INSERT INTO session_setting(owner_id,setting_id,value) SELECT ?2,setting_id,value FROM session_setting WHERE owner_id=?1",params![sid,id])?;
            db.execute("INSERT INTO session_routing_policy(session_id,locked) SELECT ?2,locked FROM session_routing_policy WHERE session_id=?1",params![sid,id])?;
            if matches!(workspace, ForkWorkspace::New(_)) {
                db.execute("UPDATE session_soul AS dest SET (group_id,project_id,project_position)=(
                    SELECT s.group_id,s.project_id,coalesce((SELECT max(member.project_position)+1
                    FROM session_soul member WHERE member.project_id=s.project_id),0) FROM session_soul s WHERE s.id=?1)
                    WHERE dest.id=?2",params![sid,id])?;
            }
            let mut remap = Vec::with_capacity(last + 1);
            for (position, turn) in turns.iter().take(last + 1).enumerate() {
                remap.push((turn.clone(), copy_turn(db,turn,&state,position as i64+1,now)?));
            }
            before_commit(&id, &remap, last + 1 == turns.len())?;
            Ok(Some(id))
        })
    }
}
