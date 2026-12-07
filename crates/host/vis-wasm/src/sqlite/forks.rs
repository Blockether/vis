//! Copy the saved turn prefix in one OPFS transaction.
use super::{SqliteStore, statement};
use crate::{
    ports::{BrowserClock, BrowserRandom},
    sql,
};
use serde_json::{Value, json};
use vis_core::{
    ports::{Clock, Random},
    store::{ForkOutcome, StoreError::Failed, StoreResult},
};

const ATTEMPT: &str = "session_turn_state";
const ITERATION: &str = "session_turn_iteration";
const ATTACHMENT: &str = "session_attachment";

// Keep the stored columns, including typed documents and blobs. Change only
// the identities and lifecycle fields that belong to the new session.
fn copy(table: &str, columns: &Value, scope: &str, changes: &[(&str, &str)]) -> StoreResult<Value> {
    let (keys, values) = columns
        .as_array()
        .ok_or(Failed)?
        .iter()
        .map(|column| {
            let key = column["name"].as_str().ok_or(Failed)?;
            if !key.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'_') || key.is_empty() {
                return Err(Failed);
            }
            let expr = changes
                .iter()
                .find(|(k, _)| *k == key)
                .map_or_else(|| format!("s.{key}"), |(_, expr)| (*expr).to_owned());
            Ok((key, expr))
        })
        .collect::<StoreResult<Vec<_>>>()?
        .into_iter()
        .unzip::<_, _, Vec<_>, Vec<_>>();
    Ok(statement(
        &format!(
            "INSERT INTO {table}({}) SELECT {} FROM {table} s {scope}",
            keys.join(","),
            values.join(",")
        ),
        json!([]),
    ))
}

pub(super) async fn create(
    store: &SqliteStore,
    sid: String,
    through: Option<String>,
) -> StoreResult<ForkOutcome> {
    let tables = [ATTEMPT, ITERATION, ATTACHMENT];
    let schema = store
        .queries(&tables.map(|name| {
            statement(
                "SELECT name FROM pragma_table_info(?1) ORDER BY cid",
                json!([name]),
            )
        }))
        .await?;
    let new_sid = BrowserRandom.uuid().ok_or(Failed)?;
    let state = BrowserRandom.uuid().ok_or(Failed)?;
    let workspace = BrowserRandom.uuid().ok_or(Failed)?;
    let now = BrowserClock.wall_ms();
    let plan = format!("CREATE TEMP TABLE vis_fork_turns AS {}, candidates AS (
        SELECT q.id source_turn,ts.id source_attempt,row_number() OVER ({}) position
        FROM chain c JOIN session_turn_soul q ON q.session_state_id=c.id {})
        SELECT *,vis_uuid() new_turn,vis_uuid() new_attempt FROM candidates WHERE position <= (
        SELECT position FROM candidates WHERE source_turn=coalesce(?2,(SELECT source_turn FROM candidates ORDER BY position DESC LIMIT 1)))",
        sql::CHAIN,sql::ORDER,sql::TURN_JOIN);
    let steps = [
        statement(&plan,json!([sid,through])),
        statement(&format!("{} SELECT (SELECT count(*) FROM vis_fork_turns) included,
            EXISTS(SELECT 1 FROM chain c JOIN session_turn_soul q ON q.session_state_id=c.id {}) has_turns",sql::CHAIN,sql::TURN_JOIN),json!([sid])),
        // Browser worker leases are ephemeral. Refuse a copied code prefix
        // inside this transaction, before allocating the new session.
        statement("DELETE FROM vis_fork_turns WHERE EXISTS (
            SELECT 1 FROM vis_fork_turns p JOIN session_turn_iteration i ON i.session_turn_state_id=p.source_attempt
            JOIN json_each(vis_doc(i.tool_calls),'$.value') f WHERE f.value->>'$.block_kind'='code'
            AND length(coalesce(vis_text(i.code),'')) > 0)",json!([])),
        statement("SELECT changes() refused",json!([])),
        // The gallery sorts iterations by ID within a turn. Assign fresh IDs in
        // that same order so copying a turn cannot shuffle its gallery.
        statement("CREATE TEMP TABLE vis_fork_iterations AS WITH ids AS MATERIALIZED (
            SELECT i.id source_iteration,p.source_turn,p.new_attempt,vis_uuid() new_iteration
            FROM vis_fork_turns p JOIN session_turn_iteration i ON i.session_turn_state_id=p.source_attempt
        ), ranked AS (
            SELECT *,row_number() OVER (PARTITION BY new_attempt ORDER BY source_iteration) source_rank,
                row_number() OVER (PARTITION BY new_attempt ORDER BY new_iteration) copy_rank FROM ids
        ) SELECT s.source_iteration,s.source_turn,s.new_attempt,c.new_iteration FROM ranked s JOIN ranked c
            ON c.new_attempt=s.new_attempt AND c.copy_rank=s.source_rank",json!([])),
        statement("CREATE TEMP TABLE vis_fork_attachments AS SELECT a.id source_attachment,p.source_turn,p.new_turn,i.new_iteration,vis_uuid() new_attachment
            FROM vis_fork_turns p JOIN session_attachment a ON a.session_turn_soul_id=p.source_turn
            LEFT JOIN vis_fork_iterations i ON i.source_iteration=a.session_turn_iteration_id
            WHERE a.session_turn_iteration_id IS NULL OR i.new_iteration IS NOT NULL",json!([])),
        statement(&format!("{} INSERT INTO workspace(id,repo_id,root,created_at)
            SELECT ?2,w.repo_id,w.root,?3 FROM chain c JOIN session_state st ON st.id=c.id JOIN workspace w ON w.id=st.workspace_id
            WHERE c.depth=0 AND EXISTS(SELECT 1 FROM vis_fork_turns)",sql::CHAIN),json!([sid,workspace,now])),
        statement("INSERT INTO session_soul(id,channel,runtime_id,runtime_artifact_digest,owner_id,created_at,claimed_at,
                forked_from_session_id,forked_from_turn_id,llm_pref_provider,llm_pref_model,group_id,project_id,project_position)
            SELECT ?2,s.channel,s.runtime_id,s.runtime_artifact_digest,coalesce(s.owner_id,'local'),?3,?3,s.id,
                (SELECT source_turn FROM vis_fork_turns ORDER BY position DESC LIMIT 1),s.llm_pref_provider,s.llm_pref_model,s.group_id,s.project_id,
                coalesce((SELECT max(member.project_position)+1 FROM session_soul member WHERE member.project_id=s.project_id),0)
            FROM session_soul s WHERE s.id=?1 AND EXISTS(SELECT 1 FROM vis_fork_turns)",json!([sid,new_sid,now])),
        statement(&format!("{} INSERT INTO session_state(id,session_soul_id,workspace_id,title,version,llm_root_provider,llm_root_model,created_at)
            SELECT ?2,?3,?4,coalesce(st.title,'')||' (fork)',0,st.llm_root_provider,st.llm_root_model,?5
            FROM chain c JOIN session_state st ON st.id=c.id WHERE c.depth=0 AND EXISTS(SELECT 1 FROM vis_fork_turns)",sql::CHAIN),json!([sid,state,new_sid,workspace,now])),
        statement("INSERT INTO session_setting(owner_id,setting_id,value)
            SELECT ?2,setting_id,value FROM session_setting WHERE owner_id=?1 AND EXISTS(SELECT 1 FROM vis_fork_turns)",json!([sid,new_sid])),
        statement("INSERT INTO session_routing_policy(session_id,locked)
            SELECT ?2,locked FROM session_routing_policy WHERE session_id=?1 AND EXISTS(SELECT 1 FROM vis_fork_turns)",json!([sid,new_sid])),
        statement("INSERT INTO session_turn_council_entry(session_turn_soul_id,position,council_entry_id)
            SELECT p.new_turn,e.position,e.council_entry_id FROM vis_fork_turns p JOIN session_turn_council_entry e ON e.session_turn_soul_id=p.source_turn",json!([])),
        statement("INSERT INTO session_turn_soul(id,session_state_id,position,user_request,request_kind,council_entry_id,created_at)
            SELECT p.new_turn,?1,p.position,q.user_request,q.request_kind,q.council_entry_id,min(q.created_at,?2-1)
            FROM vis_fork_turns p JOIN session_turn_soul q ON q.id=p.source_turn ORDER BY p.position",json!([state,now])),
        copy(ATTEMPT,&schema[0],"JOIN vis_fork_turns p ON p.source_attempt=s.id",&[
            ("id","p.new_attempt"),("session_turn_soul_id","p.new_turn"),("version","0"),("forked_from_session_turn_state_id","NULL"),
            ("status","CASE WHEN s.status='running' THEN 'interrupted' ELSE s.status END"),
            ("prior_outcome","CASE WHEN s.status='running' THEN 'cancelled' ELSE s.prior_outcome END"),
            ("content_json","CASE WHEN s.status='running' THEN vis_pack_text(json_insert(coalesce(vis_text(s.content_json),'[]'),'$[#]',
                json_object('id',p.new_turn||':forked','type','notice','code','turn_forked','message','Forked from this point.'))) ELSE s.content_json END"),
        ])?,
        copy(ITERATION,&schema[1],"JOIN vis_fork_iterations i ON i.source_iteration=s.id ORDER BY i.new_attempt,s.position",&[
            ("id","i.new_iteration"),("session_turn_state_id","i.new_attempt"),
            ("user_input","vis_fork_input(s.user_input,(SELECT json_group_object(a.source_attachment,a.new_attachment) FROM vis_fork_attachments a WHERE a.source_turn=i.source_turn))"),
        ])?,
        copy(ATTACHMENT,&schema[2],"JOIN vis_fork_attachments a ON a.source_attachment=s.id",&[
            ("id","a.new_attachment"),("session_turn_soul_id","a.new_turn"),("session_turn_iteration_id","a.new_iteration"),
        ])?,
        statement("DROP TABLE temp.vis_fork_attachments",json!([])),
        statement("DROP TABLE temp.vis_fork_iterations",json!([])),
        statement("DROP TABLE temp.vis_fork_turns",json!([])),
    ];
    let results = store.queries(&steps).await?;
    if results[3][0]["refused"].as_i64().ok_or(Failed)? > 0 {
        return Ok(ForkOutcome::RuntimeUnavailable);
    }
    if results[1][0]["included"].as_i64().ok_or(Failed)? == 0 {
        return Ok(if results[1][0]["has_turns"].as_i64() == Some(1) {
            ForkOutcome::UnknownTurn
        } else {
            ForkOutcome::NoTurns
        });
    }
    let facts = store.facts(&new_sid, true).await?.ok_or(Failed)?;
    Ok(ForkOutcome::Created(Box::new(facts)))
}
