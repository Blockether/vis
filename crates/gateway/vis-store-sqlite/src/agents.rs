use crate::sql;
use crate::types::*;
use crate::{Result, SqliteStore, column_error, json_col, new_id, now_ms, one, rows};
use rusqlite::{Connection, Row, params, types::ValueRef};
use serde::Serialize;
use serde_json::Value;
use std::collections::BTreeMap;
use vis_contract::{
    agents::{AgentRun, TeamClock, TeamCounts},
    vocab::{AgentOutcome, AgentRole, AgentRunStatus, AgentStatus},
};
use vis_store::Error as StoreError;

/// The clock of the host. The contract has no time before 1970.
fn now() -> u64 {
    u64::try_from(now_ms()).unwrap_or(0)
}

const COLUMNS: &str = "session_id,parent_id,leader_id,team_id,task,role,status,iterations_used,inherited_turns,spawn_key,spawn_fingerprint,created_at,resumed_turns,resumed_at,title,result,outcome,finished_at,ordinal,after,runs,worked_ms,turn_ids,started_at";

fn read_json<T: serde::de::DeserializeOwned>(
    r: &Row<'_>,
    col: &str,
) -> rusqlite::Result<Option<T>> {
    let raw: Option<String> = r.get(col)?;
    raw.as_deref()
        .map(serde_json::from_str)
        .transpose()
        .map_err(|e| column_error(r, col, e))
}

/// A status or an outcome. A word that the contract does not have is an error of the column.
fn read_word<T>(
    r: &Row<'_>,
    col: &str,
    from_wire: fn(&str) -> Option<T>,
) -> rusqlite::Result<Option<T>> {
    let text = r.get_ref(col)?.as_str_or_null();
    let Some(text) = text.map_err(|error| column_error(r, col, error))? else {
        return Ok(None);
    };
    from_wire(text).map(Some).ok_or_else(|| {
        let message = format!("Unknown word {text:?} in column {col}.");
        column_error(r, col, std::io::Error::other(message))
    })
}

fn read_status(r: &Row<'_>) -> rusqlite::Result<AgentStatus> {
    read_word(r, "status", AgentStatus::from_wire)?
        .ok_or_else(|| column_error(r, "status", rusqlite::types::FromSqlError::InvalidType))
}

/// The column has no check, so an old row can hold any text. Such a row has no role.
fn read_role(r: &Row<'_>) -> rusqlite::Result<Option<AgentRole>> {
    let text = r.get_ref("role")?.as_str_or_null();
    let text = text.map_err(|error| column_error(r, "role", error))?;
    Ok(text.and_then(AgentRole::from_wire))
}

fn encode_checkpoint(value: &Value) -> Result<Vec<u8>> {
    vis_codec::compression::compress(&serde_json::to_vec(value)?)
        .map_err(|error| StoreError::Codec(Box::new(error)).into())
}

fn read_checkpoint(row: &Row<'_>) -> rusqlite::Result<Option<Value>> {
    let ValueRef::Blob(data) = row.get_ref("checkpoint")? else {
        return json_col(row, "checkpoint");
    };
    if data.is_empty() {
        return Ok(None);
    }
    let bytes =
        vis_codec::compression::decompress(data, vis_codec::compression::MAX_EXPANDED_BYTES)
            .map_err(|error| column_error(row, "checkpoint", error))?;
    serde_json::from_slice(&bytes)
        .map(Some)
        .map_err(|error| column_error(row, "checkpoint", error))
}

fn compact_checkpoint(
    db: &Connection,
    id: i64,
    resumed: bool,
    project: fn(Value) -> Option<Value>,
) -> Result<()> {
    let packed = if resumed {
        Vec::new()
    } else {
        let legacy = db.query_row(
            "SELECT checkpoint FROM session_agent WHERE rowid=?1",
            [id],
            |r| r.get::<_, String>(0),
        )?;
        let Some(projected) = serde_json::from_str(&legacy).ok().and_then(project) else {
            // Leave unreadable legacy values untouched rather than destroying data.
            return Ok(());
        };
        encode_checkpoint(&projected)?
    };
    db.execute(
        "UPDATE session_agent SET checkpoint=?2 WHERE rowid=?1",
        params![id, packed],
    )?;
    Ok(())
}

fn busy_started_at(status: AgentStatus, start: Option<u64>, end: Option<u64>) -> Option<u64> {
    if status.is_active() && end.is_none() {
        start
    } else {
        None
    }
}

fn agent_row(r: &Row<'_>) -> rusqlite::Result<AgentRow> {
    let started_at = r.get("started_at")?;
    let finished_at = r.get("finished_at")?;
    let status = read_status(r)?;
    let worked_ms = r.get("worked_ms")?;
    let busy_started_at = busy_started_at(status, started_at, finished_at);
    Ok(AgentRow {
        session_id: r.get("session_id")?,
        parent_id: r.get("parent_id")?,
        leader_id: r.get("leader_id")?,
        team_id: r.get("team_id")?,
        task: r.get("task")?,
        role: read_role(r)?,
        iterations_used: r.get("iterations_used")?,
        inherited_turns: r.get("inherited_turns")?,
        spawn_key: r.get("spawn_key")?,
        spawn_fingerprint: r.get("spawn_fingerprint")?,
        created_at: r.get("created_at")?,
        resumed_turns: r.get("resumed_turns")?,
        resumed_at: r.get("resumed_at")?,
        title: r.get("title")?,
        result: r.get("result")?,
        outcome: read_word(r, "outcome", AgentOutcome::from_wire)?,
        id: r.get::<_, Option<i64>>("ordinal")?.map(|n| format!("a{n}")),
        after: read_json::<Vec<i64>>(r, "after")?
            .unwrap_or_default()
            .into_iter()
            .map(|n| format!("a{n}"))
            .collect(),
        runs: read_json(r, "runs")?.unwrap_or_default(),
        worked_ms,
        turn_ids: read_json(r, "turn_ids")?.unwrap_or_default(),
        started_at,
        finished_at,
        busy_started_at,
        elapsed_ms: elapsed_ms(worked_ms, busy_started_at, now()),
        status,
    })
}

fn agent_info(db: &Connection, sid: &str) -> Result<Option<AgentRow>> {
    one(db, sql::AGENT_INFO, [sid], agent_row)
}

pub(crate) fn agent_many(db: &Connection, ids: &str) -> Result<BTreeMap<String, AgentRow>> {
    Ok(rows(db,&format!("SELECT {COLUMNS} FROM session_agent WHERE session_id IN (SELECT value FROM json_each(?1))"),[ids],agent_row)?.into_iter().map(|a|(a.session_id.clone(),a)).collect())
}

pub(crate) fn team_counts(db: &Connection, ids: &str) -> Result<BTreeMap<String, TeamCounts>> {
    Ok(rows(db,"SELECT leader_id,count(*),sum(status IN (?2,?3)) FROM session_agent WHERE leader_id IN (SELECT value FROM json_each(?1)) GROUP BY leader_id",params![ids,AgentStatus::Queued.wire(),AgentStatus::Running.wire()],|r|Ok((r.get(0)?,TeamCounts{total:r.get(1)?,active:r.get(2)?})))?.into_iter().collect())
}

impl SqliteStore {
    pub fn agent_team_counts(
        &self,
        ids: &[String],
    ) -> vis_store::Result<BTreeMap<String, TeamCounts>> {
        let ids = serde_json::to_string(ids)?;
        self.read(|db| team_counts(db, &ids))
    }
}

impl SqliteStore {
    pub fn agent_end_orphan(&self, sid: &str) -> vis_store::Result<Option<AgentRow>> {
        const START: &str = "coalesce(started_at,resumed_at,created_at)";
        self.write(|db|{
            let end=format!("max({START},coalesce(claimed_at,0))");
            db.execute(&format!("UPDATE session_agent SET status=?2,finished_at=coalesce(finished_at,{end}),worked_ms=worked_ms+CASE WHEN finished_at IS NULL AND started_at IS NOT NULL THEN {end}-{START} ELSE 0 END WHERE session_id=?1 AND status IN (?3,?4)"),params![sid,AgentStatus::Failed.wire(),AgentStatus::Queued.wire(),AgentStatus::Running.wire()])?;
            let agent=agent_info(db,sid)?;
            if let Some(a)=&agent {refresh_teams(db,&a.leader_id)?;}
            Ok(agent)
        })
    }
}

fn as_nonempty_json<T: Serialize>(v: &[T]) -> Result<Option<String>> {
    Ok((!v.is_empty())
        .then(|| serde_json::to_string(v))
        .transpose()?)
}

fn team_clocks(db: &Connection, leader: &str) -> Result<BTreeMap<String, TeamClock>> {
    Ok(rows(
        db,
        "SELECT turn_id,worked_ms,busy_started_at FROM session_team WHERE leader_id=?1",
        [leader],
        |r| {
            let (worked_ms, busy_started_at) = (r.get(1)?, r.get(2)?);
            let turn: String = r.get(0)?;
            Ok((
                turn.clone(),
                TeamClock {
                    turn_id: turn.into(),
                    worked_ms,
                    busy_started_at,
                    elapsed_ms: Some(elapsed_ms(worked_ms, busy_started_at, now())),
                },
            ))
        },
    )?
    .into_iter()
    .collect())
}

type Span = (u64, Option<u64>);

/// The ended work of `spans`, and the start of the work that runs now.
fn merge_clock(spans: &mut [Span]) -> Option<Span> {
    spans.sort_unstable_by_key(|s| s.0);
    let (first, rest) = spans.split_first()?;
    let (mut from, mut to) = *first;
    let mut worked_ms = 0_u64;
    for &(start, end) in rest {
        match to {
            None => break,
            Some(prior) if start <= prior => to = end.map(|end| end.max(prior)),
            Some(prior) => {
                worked_ms += prior.saturating_sub(from);
                from = start;
                to = end;
            }
        }
    }
    if let Some(end) = to {
        worked_ms += end.saturating_sub(from);
    }
    Some((worked_ms, to.is_none().then_some(from)))
}

pub(crate) fn refresh_teams(db: &Connection, leader: &str) -> Result<()> {
    let mut teams = BTreeMap::<String, Vec<Span>>::new();
    for (team, turns, spans) in rows(
        db,
        "SELECT team_id,turn_ids,status,started_at,finished_at,runs FROM session_agent WHERE leader_id=?1",
        [leader],
        |r| {
            let status = read_status(r)?;
            let start: Option<u64> = r.get("started_at")?;
            let end: Option<u64> = r.get("finished_at")?;
            let runs: Vec<AgentRun> = read_json(r, "runs")?.unwrap_or_default();
            let mut spans = runs
                .into_iter()
                .map(|run| (run.start, Some(run.end)))
                .collect::<Vec<_>>();
            if let Some(from) = busy_started_at(status, start, end) {
                spans.push((from, None));
            } else if let (Some(from), Some(to)) = (start, end) {
                spans.push((from, Some(to.max(from))));
            }
            Ok((
                r.get::<_, String>("team_id")?,
                read_json::<Vec<String>>(r, "turn_ids")?.unwrap_or_default(),
                spans,
            ))
        },
    )? {
        if turns.is_empty() {
            teams.entry(team).or_default().extend(spans);
        } else {
            for turn in turns {
                teams.entry(turn).or_default().extend_from_slice(&spans);
            }
        }
    }
    let mut stale = team_clocks(db, leader)?;
    for (team, mut spans) in teams {
        if let Some((worked_ms, busy_started_at)) = merge_clock(&mut spans)
            && stale.remove(&team).is_none_or(|old| {
                (old.worked_ms, old.busy_started_at) != (worked_ms, busy_started_at)
            })
        {
            db.execute("INSERT INTO session_team(leader_id,turn_id,worked_ms,busy_started_at) VALUES(?1,?2,?3,?4)
                ON CONFLICT(leader_id,turn_id) DO UPDATE SET worked_ms=excluded.worked_ms,busy_started_at=excluded.busy_started_at",params![leader,team,worked_ms,busy_started_at])?;
        }
    }
    for team in stale.keys() {
        db.execute(
            "DELETE FROM session_team WHERE leader_id=?1 AND turn_id=?2",
            params![leader, team],
        )?;
    }
    Ok(())
}

impl AgentStore for SqliteStore {
    fn agent_info(&self, sid: &str) -> vis_store::Result<Option<AgentRow>> {
        self.read(|db| agent_info(db, sid))
    }

    fn agent_list(&self, leader: Option<&str>) -> vis_store::Result<Vec<AgentRow>> {
        self.read(|db| rows(db, sql::AGENT_LIST, [leader], agent_row))
    }

    fn agent_latest_notes(
        &self,
        children: &[String],
    ) -> vis_store::Result<BTreeMap<String, String>> {
        if children.is_empty() {
            return Ok(BTreeMap::new());
        }
        let ids = serde_json::to_string(children)?;
        self.read(|db| {
            let notes = rows(db, "SELECT a.session_id, (
                    SELECT substr(trim(i.llm_assistant_prose,char(9,10,11,12,13,32)),1,300)
                    FROM session_turn_iteration i WHERE i.session_turn_state_id=(
                        SELECT t.id FROM session_state s
                        JOIN session_turn_soul q ON q.session_state_id=s.id
                        JOIN session_turn_state t ON t.session_turn_soul_id=q.id
                        WHERE s.session_soul_id=a.session_id AND q.position>max(a.inherited_turns,a.resumed_turns)
                        ORDER BY s.version DESC,q.position DESC,t.version DESC LIMIT 1)
                    AND i.llm_assistant_prose IS NOT NULL AND trim(i.llm_assistant_prose,char(9,10,11,12,13,32))<>''
                    ORDER BY i.position DESC LIMIT 1)
                FROM session_agent a WHERE a.session_id IN (SELECT value FROM json_each(?1))",
                [ids], |r| Ok((r.get::<_,String>(0)?,r.get::<_,Option<String>>(1)?)))?;
            Ok(notes.into_iter().filter_map(|(id,note)|Some((id,note?))).collect())
        })
    }

    fn team_clocks(&self, leader: &str) -> vis_store::Result<BTreeMap<String, TeamClock>> {
        self.read(|db| team_clocks(db, leader))
    }

    fn agent_checkpoint(&self, sid: &str) -> vis_store::Result<Option<Value>> {
        self.read(|db| {
            Ok(one(
                db,
                "SELECT checkpoint FROM session_agent WHERE session_id=?1 AND resumed_at IS NULL",
                [sid],
                read_checkpoint,
            )?
            .flatten())
        })
    }

    fn maintain_agent_checkpoints(
        &self,
        cursor: &mut i64,
        project: fn(Value) -> Option<Value>,
    ) -> vis_store::Result<bool> {
        // Scan a small page and decode at most one large checkpoint per idle tick.
        const ROWS: usize = 32;
        let batch = self.try_write_maintenance(|db| {
            let page = rows(
                db,
                "SELECT rowid,typeof(checkpoint)='text',resumed_at IS NOT NULL
                 FROM session_agent WHERE rowid>?1 ORDER BY rowid LIMIT ?2",
                params![*cursor, ROWS],
                |r| {
                    Ok((
                        r.get::<_, i64>(0)?,
                        r.get::<_, bool>(1)?,
                        r.get::<_, bool>(2)?,
                    ))
                },
            )?;
            if let Some(&(id, _, resumed)) = page.iter().find(|row| row.1) {
                compact_checkpoint(db, id, resumed, project)?;
                return Ok((id, true));
            }
            Ok((page.last().map_or(*cursor, |r| r.0), page.len() == ROWS))
        })?;
        let Some((next, more)) = batch else {
            return Ok(true);
        };
        *cursor = next;
        Ok(more)
    }

    fn agent_update(&self, sid: &str, patch: &AgentPatch) -> vis_store::Result<Option<AgentRow>> {
        if *patch == AgentPatch::default() {
            return self.agent_info(sid);
        }
        self.write(|db| {
            let Some(before)=agent_info(db,sid)? else {return Ok(None)};
            if patch.expected_status.is_some_and(|status| status != before.status) {
                return Ok(Some(before));
            }
            let runs=patch.runs.as_ref().map(|items|as_nonempty_json(items.as_slice())).transpose()?.flatten();
            let turns=patch.turn_ids.as_ref().map(|items|as_nonempty_json(items.as_slice())).transpose()?.flatten();
            let end=if patch.worked_ms.is_none() {
                patch.finished_at.flatten().or_else(||patch.status.and_then(AgentRunStatus::of).map(|_|now()))
            } else {None};
            let accrual=if let (Some(end),None,Some(start))=(end,before.finished_at,before.started_at) {end.saturating_sub(start)} else {0};
            let finished_at=end.map(|end|before.finished_at.or(Some(end))).unwrap_or_else(||patch.finished_at.unwrap_or(before.finished_at));
            let worked_ms=patch.worked_ms.unwrap_or_else(||before.worked_ms.saturating_add(accrual));
            db.execute("UPDATE session_agent SET status=coalesce(?2,status),resumed_turns=coalesce(?3,resumed_turns),resumed_at=?4,started_at=?5,finished_at=?6,
                result=?7,outcome=?8,runs=CASE WHEN ?9 THEN ?10 ELSE runs END,turn_ids=CASE WHEN ?11 THEN ?12 ELSE turn_ids END,worked_ms=?13
                WHERE session_id=?1",params![sid,patch.status.map(AgentStatus::wire),patch.resumed_turns,patch.resumed_at.unwrap_or(before.resumed_at),patch.started_at.unwrap_or(before.started_at),finished_at,
                    patch.result.as_ref().unwrap_or(&before.result),patch.outcome.unwrap_or(before.outcome).map(AgentOutcome::wire),patch.runs.is_some(),runs,patch.turn_ids.is_some(),turns,worked_ms])?;
            if patch.status.is_some()||patch.resumed_at.is_some()||patch.started_at.is_some()||patch.finished_at.is_some()||patch.runs.is_some()||patch.turn_ids.is_some(){refresh_teams(db,&before.leader_id)?;}
            agent_info(db,sid)
        })
    }

    fn agent_claim_iteration(&self, sid: &str) -> vis_store::Result<AgentClaim> {
        self.write(|db| {
            let before=one(db,"SELECT leader_id,started_at,status FROM session_agent WHERE session_id=?1",[sid],|r|Ok((r.get::<_,String>(0)?,r.get::<_,Option<u64>>(1)?,read_status(r)?)))?;
            let Some((leader, start, status))=before else{return Ok(AgentClaim::Missing)};
            if status==AgentStatus::Cancelled {return Ok(AgentClaim::Cancelled)}
            let ended=AgentRunStatus::of(status).is_some();
            db.execute("UPDATE session_agent SET iterations_used=iterations_used+1,status=?4,claimed_at=?2,
               runs=CASE WHEN ?3 THEN json_insert(coalesce(runs,'[]'),'$[#]',json_object('start',coalesce(started_at,finished_at,resumed_at,created_at),'end',coalesce(finished_at,started_at,resumed_at,created_at),'status',status,'outcome',outcome)) ELSE runs END,
               started_at=CASE WHEN ?3 THEN ?2 ELSE coalesce(started_at,?2) END,
               finished_at=CASE WHEN ?3 THEN NULL ELSE finished_at END
               WHERE session_id=?1",params![sid,now(),ended,AgentStatus::Running.wire()])?;
            if start.is_none() || ended { refresh_teams(db,&leader)?; }
            Ok(AgentClaim::Granted)
        })
    }

    fn agent_resume(&self, sid: &str, turns: i64, now: i64) -> vis_store::Result<Option<AgentRow>> {
        self.write(|db|{
            let now=u64::try_from(now).map_err(|_|crate::Error::Invalid("The time of a follow-up is before 1970."))?;
            let Some(a)=agent_info(db,sid)? else{return Ok(None)};
            if a.status.is_active() {return Ok(None)}
            let marks=rows(db,&format!("{} SELECT q.id,q.created_at FROM chain c CROSS JOIN session_turn_soul q ON q.session_state_id=c.id WHERE EXISTS(SELECT 1 FROM session_turn_state s WHERE s.session_turn_soul_id=q.id) ORDER BY q.created_at,c.depth DESC,q.position",crate::turns::CHAIN),[&a.leader_id],|r|Ok((r.get::<_,String>(0)?,r.get::<_,u64>(1)?)))?;
            let after=|ms|marks.iter().take_while(|(_,at)|*at<=ms).last().map(|(id,_)|id.clone());
            let mut ids=a.turn_ids.clone();
            if ids.is_empty() {
                ids.push(a.team_id.clone());
                let starts=a.runs.iter().map(|run|run.start).chain(a.resumed_at).collect::<Vec<_>>();
                if starts.len()>1 {for time in starts {if let Some(id)=after(time) && !ids.contains(&id) { ids.push(id);}}}
            }
            if let Some(id)=after(now) && !ids.contains(&id) {ids.push(id);}
            let ids=if ids==[a.team_id.clone()] {None} else {Some(serde_json::to_string(&ids)?)};
            db.execute("UPDATE session_agent SET runs=CASE WHEN ?5 THEN json_insert(coalesce(runs,'[]'),'$[#]',json_object('start',coalesce(started_at,finished_at,resumed_at,created_at),'end',coalesce(finished_at,started_at,resumed_at,created_at),'status',status,'outcome',outcome)) ELSE runs END, status=?6,resumed_turns=?2,resumed_at=?3,checkpoint=X'',started_at=NULL,claimed_at=NULL,result=NULL,outcome=NULL,finished_at=NULL,turn_ids=?4 WHERE session_id=?1",params![sid,turns,now,ids,AgentRunStatus::of(a.status).is_some(),AgentStatus::Queued.wire()])?;
            refresh_teams(db,&a.leader_id)?;
            agent_info(db,sid)
        })
    }

    fn agent_create(&self, input: &AgentCreate) -> vis_store::Result<AgentRow> {
        let parent = &input.parent;
        let id = &input.id;
        let at = input.created_at;
        let after = input
            .after
            .as_ref()
            .map(serde_json::to_string)
            .transpose()?;
        let checkpoint = encode_checkpoint(&input.checkpoint)?;
        self.write(|db| {
            if let Some(previous) = one(
                db,
                sql::AGENT_SPAWN_KEY,
                params![parent, input.key],
                agent_row,
            )? {
                return Ok(previous);
            }
            let root_id = new_id(db)?;
            db.execute(sql::AGENT_ROOT, params![parent, root_id, at])?;
            db.execute(
                sql::AGENT_SOUL,
                params![parent, id, at, input.turn, input.provider, input.model],
            )?;
            db.execute(
                sql::CREATE_STATE,
                params![
                    input.state_id,
                    id,
                    root_id,
                    input.session_title,
                    input.model,
                    input.provider,
                    at
                ],
            )?;
            db.execute(
                sql::AGENT_ADD,
                params![
                    id,
                    parent,
                    input.turn,
                    input.task,
                    input.role.wire(),
                    input.title,
                    input.status.wire(),
                    input.inherited_turns,
                    input.key,
                    input.fingerprint,
                    checkpoint,
                    at,
                    after
                ],
            )?;
            agent_info(db, id)?.ok_or(crate::Error::Invalid("New subagent not found."))
        })
    }

    fn agent_timeline(&self, sid: &str, since: i64) -> vis_store::Result<Vec<Value>> {
        self.read(|db| {
            let turns = rows(db,sql::AGENT_TIMELINE,params![sid,since],|r|Ok((r.get::<_,i64>(1)?,r.get::<_,String>(2)?)))?;
            let mut out = Vec::new();
            for (index,(at,state)) in turns.into_iter().enumerate() {
                out.push(serde_json::json!({"at":at,"kind":if index == 0 { "started" } else { "continued" }}));
                let steps = rows(db,sql::AGENT_TIMELINE_STEPS,[state],|r|Ok((r.get::<_,i64>(0)?,r.get::<_,Option<i64>>(1)?,r.get::<_,Option<String>>(2)?,json_col(r,"council_publications")?)))?;
                for (start,end,note,published) in steps {
                    let at = end.unwrap_or(start);
                    if let Some(note) = note.filter(|s| !s.trim().is_empty()) {
                        out.push(serde_json::json!({"at":at,"kind":"note","text":note.chars().take(600).collect::<String>()}));
                    }
                    if let Some(Value::Array(entries)) = published {
                        for entry in entries {
                            let Some(id) = entry["entry_id"].as_i64() else { continue };
                            if let Some(content) = one(db,sql::COUNCIL_GET,[id],|r|crate::blob_text(r,"content"))?.flatten().filter(|s| !s.trim().is_empty()) {
                                out.push(serde_json::json!({"at":at,"kind":"message","text":content.chars().take(600).collect::<String>()}));
                            }
                        }
                    }
                }
            }
            Ok(out)
        })
    }

    fn agent_answer_content(&self, sid: &str, after: i64) -> vis_store::Result<Option<Value>> {
        self.read(|db| {
            one(db, sql::AGENT_ANSWER, params![sid, after], |r| {
                r.get::<_, Option<String>>(0)
            })
            .and_then(|v| {
                v.flatten()
                    .map(|text| Ok(serde_json::from_str(&text)?))
                    .transpose()
            })
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{NewProject, NewSession};
    use serde_json::json;

    fn sessions() -> (SqliteStore, String, String, String) {
        let db = SqliteStore::memory().unwrap();
        let create = |title: &str, channel: &str| {
            db.session_create(&NewSession {
                root: "/work".into(),
                channel: Some(channel.into()),
                title: Some(title.into()),
                ..Default::default()
            })
            .unwrap()
        };
        let leader = create("leader", "api");
        let child = create("child", "tui");
        let other = create("other", "api");
        db.write(|sql| {
            sql.execute("INSERT INTO session_agent(session_id,parent_id,leader_id,team_id,task,depth,inherited_turns,spawn_key,spawn_fingerprint,checkpoint,created_at)
            VALUES(?1,?2,?2,'team','check',1,0,'k','f',X'',1)",params![child,leader])?;
            Ok(())
        }).unwrap();
        (db, leader, child, other)
    }

    #[test]
    fn latest_progress_note_skips_empty_steps_and_previous_attempts() {
        let (db, _, child, _) = sessions();
        let turn = db
            .turn_create(&crate::NewTurn {
                session_id: child.clone(),
                ..Default::default()
            })
            .unwrap();
        for prose in [" Inspecting the worker. ", "\n\t"] {
            db.iteration_append(&crate::NewIteration {
                turn_id: turn.clone(),
                assistant_prose: Some(prose.into()),
                ..Default::default()
            })
            .unwrap();
        }
        let notes = || db.agent_latest_notes(std::slice::from_ref(&child)).unwrap();
        assert_eq!(notes()[&child], "Inspecting the worker.");
        db.agent_update(
            &child,
            &AgentPatch {
                resumed_turns: Some(1),
                ..Default::default()
            },
        )
        .unwrap();
        assert!(notes().is_empty());
    }

    #[test]
    fn page_facts_match_single_session_reads() {
        let (db, leader, child, _) = sessions();
        let p = db
            .project_create(&NewProject {
                name: "facts".into(),
                ..Default::default()
            })
            .unwrap();
        db.session_set_project(&leader, Some(&p.id)).unwrap();
        let facts = db
            .session_page_facts(&[
                leader.clone(),
                child.clone(),
                leader.clone(),
                "missing".into(),
            ])
            .unwrap();
        assert_eq!(facts.len(), 2);
        for id in [&leader, &child] {
            let row = &facts[id];
            assert_eq!(row.session, db.session_get(id).unwrap().unwrap());
            assert_eq!(row.state_id, db.session_latest_state_id(id).unwrap());
            assert_eq!(row.agent, db.agent_info(id).unwrap());
            assert_eq!(
                row.team,
                db.agent_team_counts(std::slice::from_ref(id))
                    .unwrap()
                    .remove(id)
                    .unwrap_or_default()
            );
        }
        assert_eq!(
            facts[&leader].session.project_name.as_deref(),
            Some("facts")
        );
        assert_eq!(
            facts[&leader].team,
            TeamCounts {
                active: 1,
                total: 1
            }
        );
        assert_eq!(facts[&child].root.as_deref(), Some("/work"));
        assert!(db.session_page_facts(&[]).unwrap().is_empty());
    }

    #[test]
    fn direct_retry_after_orphan_keeps_the_spawn_context() {
        let (db, _, child, _) = sessions();
        let checkpoint = json!([{"role":"system","parts":[]}, {"role":"user","parts":[]}]);
        db.write(|sql| {
            sql.execute(
                "UPDATE session_agent SET checkpoint=?2 WHERE session_id=?1",
                params![child, checkpoint.to_string()],
            )?;
            Ok(())
        })
        .unwrap();
        assert_eq!(
            db.agent_end_orphan(&child).unwrap().unwrap().status,
            AgentStatus::Failed
        );
        assert_eq!(
            db.agent_claim_iteration(&child).unwrap(),
            AgentClaim::Granted
        );
        let retried = db.agent_info(&child).unwrap().unwrap();
        assert_eq!(retried.status, AgentStatus::Running);
        assert_eq!(retried.resumed_at, None);
        assert_eq!(db.agent_checkpoint(&child).unwrap(), Some(checkpoint));
        assert!(db.agent_end_orphan(&child).unwrap().is_some());
        assert!(db.agent_resume(&child, 0, 100).unwrap().is_some());
        assert_eq!(db.agent_checkpoint(&child).unwrap(), None);
        let len = db
            .read(|sql| {
                Ok(sql.query_row(
                    "SELECT length(checkpoint) FROM session_agent WHERE session_id=?1",
                    [&child],
                    |r| r.get::<_, i64>(0),
                )?)
            })
            .unwrap();
        assert_eq!(len, 0);
    }

    #[test]
    fn legacy_checkpoint_batch_preserves_retries_and_pending_agents() {
        let (db, leader, child, _) = sessions();
        let legacy = json!(["rules", "large parent history"]);
        let mut ids = vec![child];
        for _ in 1..10 {
            let id = db
                .session_create(&NewSession {
                    root: "/work".into(),
                    ..Default::default()
                })
                .unwrap();
            db.write(|sql| {
                sql.execute("INSERT INTO session_agent(session_id,parent_id,leader_id,team_id,task,depth,inherited_turns,spawn_key,spawn_fingerprint,checkpoint,status,created_at)
                VALUES(?1,?2,?2,'team','check',1,0,?1,'f',?3,'completed',1)", params![id, leader, legacy.to_string()])?;
                Ok(())
            }).unwrap();
            ids.push(id);
        }
        db.write(|sql| {
            sql.execute(
                "UPDATE session_agent SET checkpoint=?2 WHERE session_id=?1",
                params![ids[0], legacy.to_string()],
            )?;
            sql.execute(
                "UPDATE session_agent SET resumed_at=2 WHERE session_id=?1",
                [&ids[1]],
            )?;
            Ok(())
        })
        .unwrap();
        let project = |value: Value| Some(json!([value[0]]));
        let mut cursor = 0;
        db.write(|_| {
            assert!(db.maintain_agent_checkpoints(&mut cursor, project)?);
            assert_eq!(cursor, 0);
            Ok(())
        })
        .unwrap();
        assert!(db.maintain_agent_checkpoints(&mut cursor, project).unwrap());
        assert_eq!(
            db.agent_checkpoint(&ids[0]).unwrap(),
            Some(json!(["rules"]))
        );
        assert_eq!(db.agent_checkpoint(&ids[1]).unwrap(), None);
        assert_eq!(db.agent_checkpoint(&ids[9]).unwrap(), Some(legacy));
        // Restarting the scan skips already migrated payloads rather than projecting twice.
        cursor = 0;
        while db.maintain_agent_checkpoints(&mut cursor, project).unwrap() {}
        assert_eq!(
            db.agent_claim_iteration(&ids[9]).unwrap(),
            AgentClaim::Granted
        );
        assert_eq!(
            db.agent_checkpoint(&ids[9]).unwrap(),
            Some(json!(["rules"]))
        );
    }

    #[test]
    fn orphan_ends_at_last_claim_and_follow_up_keeps_the_earlier_run() {
        let (db, leader, child, _) = sessions();
        let lead_turn = db
            .turn_create(&crate::NewTurn {
                session_id: leader.clone(),
                ..Default::default()
            })
            .unwrap();
        db.write(|sql| {
            sql.execute("UPDATE session_agent SET status='running',started_at=20,claimed_at=30,iterations_used=4 WHERE session_id=?1",[&child])?;
            Ok(())
        }).unwrap();
        let end = db.agent_end_orphan(&child).unwrap().unwrap();
        assert_eq!(end.finished_at, Some(30));
        assert_eq!(end.worked_ms, 10);
        assert_eq!(db.agent_end_orphan(&child).unwrap(), Some(end));
        let resumed = db.agent_resume(&child, 0, i64::MAX).unwrap().unwrap();
        assert_eq!(resumed.status, AgentStatus::Queued);
        assert_eq!(resumed.runs[0].start, 20);
        assert_eq!(resumed.runs[0].end, 30);
        assert_eq!(resumed.turn_ids, ["team", lead_turn.as_str()]);
        assert!(db.agent_resume(&child, 0, i64::MAX).unwrap().is_none());
        assert_eq!(
            db.latest_child_turn(&leader).unwrap().turn.unwrap().id,
            lead_turn
        );
        assert_eq!(db.latest_child_turn(&child).unwrap().total, 0);
    }

    #[test]
    fn only_a_cancelled_or_missing_child_is_refused_a_step() {
        let (db, _, child, other) = sessions();
        let set = |status: &str| {
            db.write(|sql| {
                sql.execute(
                    "UPDATE session_agent SET status=?2,iterations_used=4 WHERE session_id=?1",
                    params![child, status],
                )?;
                Ok(())
            })
            .unwrap();
        };
        for status in ["running", "failed"] {
            set(status);
            assert_eq!(
                db.agent_claim_iteration(&child).unwrap(),
                AgentClaim::Granted
            );
            let row = db.agent_info(&child).unwrap().unwrap();
            assert_eq!((row.status, row.iterations_used), (AgentStatus::Running, 5));
        }
        set("cancelled");
        let before = db.agent_info(&child).unwrap();
        assert_eq!(
            db.agent_claim_iteration(&child).unwrap(),
            AgentClaim::Cancelled
        );
        assert_eq!(db.agent_info(&child).unwrap(), before);
        assert_eq!(
            db.agent_claim_iteration(&other).unwrap(),
            AgentClaim::Missing
        );
    }

    #[test]
    fn dispatch_failure_does_not_replace_a_cancelled_status() {
        let (db, _, child, _) = sessions();
        let cancelled = db
            .agent_update(
                &child,
                &AgentPatch {
                    status: Some(AgentStatus::Cancelled),
                    ..Default::default()
                },
            )
            .unwrap();
        let attempted = db
            .agent_update(
                &child,
                &AgentPatch {
                    expected_status: Some(AgentStatus::Queued),
                    status: Some(AgentStatus::Failed),
                    ..Default::default()
                },
            )
            .unwrap();
        assert_eq!(attempted, cancelled);
    }

    #[test]
    fn running_agent_and_team_report_elapsed_time() {
        let (db, leader, child, _) = sessions();
        assert_eq!(
            db.agent_claim_iteration(&child).unwrap(),
            AgentClaim::Granted
        );
        let started = now() - 5_000;
        db.write(|sql| {
            sql.execute(
                "UPDATE session_agent SET started_at=?2,worked_ms=1000 WHERE session_id=?1",
                params![child, started],
            )?;
            refresh_teams(sql, &leader)
        })
        .unwrap();
        let agent = db.agent_info(&child).unwrap().unwrap();
        assert_eq!(agent.busy_started_at, Some(started));
        assert!(agent.elapsed_ms >= 6_000, "{}", agent.elapsed_ms);
        let wire = serde_json::to_value(&agent).unwrap();
        assert!(wire["elapsed_ms"].as_i64().unwrap() >= 6_000);
        assert!(wire.get("busy_since").is_none());
        let clock = db.team_clocks(&leader).unwrap()["team"].clone();
        assert_eq!(clock.busy_started_at, Some(started));
        assert!(clock.elapsed_ms.unwrap() >= 5_000, "{clock:?}");
    }

    #[test]
    fn clock_ignores_queue_time_and_accrues_each_end_once() {
        let (db, leader, child, _) = sessions();
        assert!(db.team_clocks(&leader).unwrap().is_empty());
        assert_eq!(
            db.agent_claim_iteration(&child).unwrap(),
            AgentClaim::Granted
        );
        let started = db.agent_info(&child).unwrap().unwrap().started_at.unwrap();
        let clock = db.team_clocks(&leader).unwrap()["team"].clone();
        assert_eq!((clock.worked_ms, clock.busy_started_at), (0, Some(started)));
        assert!(clock.elapsed_ms.is_some());
        let patch = AgentPatch {
            status: Some(AgentStatus::Completed),
            finished_at: Some(Some(started + 30)),
            ..Default::default()
        };
        let ended = db.agent_update(&child, &patch).unwrap().unwrap();
        assert_eq!(ended.worked_ms, 30);
        assert_eq!(db.agent_update(&child, &patch).unwrap(), Some(ended));
        assert_eq!(
            db.team_clocks(&leader).unwrap()["team"],
            TeamClock {
                turn_id: "team".into(),
                worked_ms: 30,
                busy_started_at: None,
                elapsed_ms: Some(30),
            }
        );
        assert_eq!(
            db.agent_team_counts(&[leader])
                .unwrap()
                .into_values()
                .next()
                .unwrap()
                .active,
            0
        );
        assert_eq!(
            merge_clock(&mut [(5, Some(14)), (7, Some(21)), (31, None)]),
            Some((16, Some(31)))
        );
    }

    /// The gateway core reads these rows as JSON.
    #[test]
    fn each_row_keeps_its_json() {
        let (db, leader, child, _) = sessions();
        let read = || {
            let mut row = json!(db.agent_info(&child).unwrap().unwrap());
            let elapsed = row.as_object_mut().unwrap().remove("elapsed_ms");
            assert!(elapsed.unwrap().is_u64());
            row
        };
        let mut row = json!({
            "session_id":child, "parent_id":leader, "leader_id":leader, "team_id":"team",
            "task":"check", "role":"research", "status":"queued", "iterations_used":0,
            "inherited_turns":0, "spawn_key":"k", "spawn_fingerprint":"f", "created_at":1,
            "resumed_turns":0, "resumed_at":null, "worked_ms":0
        });
        let set = |assignments: &str| {
            db.write(|sql| {
                sql.execute(
                    &format!("UPDATE session_agent SET {assignments} WHERE session_id=?1"),
                    [&child],
                )?;
                Ok(())
            })
            .unwrap();
        };
        set("role='research'");
        assert_eq!(read(), row);
        for status in ["waiting", "completed", "failed", "cancelled", "blocked"] {
            set(&format!("status='{status}',started_at=20"));
            row["status"] = json!(status);
            row["started_at"] = json!(20);
            assert_eq!(read(), row);
        }
        for status in ["queued", "running"] {
            set(&format!("status='{status}'"));
            row["status"] = json!(status);
            row["busy_started_at"] = json!(20);
            assert_eq!(read(), row);
        }
        for (role, outcome) in [("implement", "failed"), ("verify", "passed")] {
            set(&format!(
                "role='{role}',status='completed',iterations_used=529,resumed_turns=2,resumed_at=15,
                 title='Title',result='Done.',outcome='{outcome}',finished_at=30,ordinal=3,
                 after='[1,2]',worked_ms=40,turn_ids='[\"team\",\"t2\"]',
                 runs='[{{\"start\":1,\"end\":2,\"status\":\"failed\",\"outcome\":null}},
                        {{\"start\":3,\"end\":4,\"status\":\"completed\",\"outcome\":\"{outcome}\"}},
                        {{\"start\":5,\"end\":6,\"status\":\"cancelled\"}}]'"
            ));
            assert_eq!(
                read(),
                json!({
                    "session_id":child, "parent_id":leader, "leader_id":leader, "team_id":"team",
                    "task":"check", "role":role, "status":"completed", "iterations_used":529,
                    "inherited_turns":0, "spawn_key":"k", "spawn_fingerprint":"f", "created_at":1,
                    "resumed_turns":2, "resumed_at":15, "title":"Title", "result":"Done.",
                    "outcome":outcome, "started_at":20, "finished_at":30, "id":"a3",
                    "after":["a1","a2"], "worked_ms":40, "turn_ids":["team","t2"],
                    "runs":[
                        {"start":1, "end":2, "status":"failed"},
                        {"start":3, "end":4, "status":"completed", "outcome":outcome},
                        {"start":5, "end":6, "status":"cancelled"}
                    ]
                })
            );
        }
    }

    /// Only a changed table can hold such a status or outcome: a CHECK refuses it.
    #[test]
    fn a_word_outside_the_contract_is_no_panic() {
        let (db, leader, child, _) = sessions();
        let set = |column: &str, value: &str| {
            db.write(|sql| {
                sql.execute_batch("PRAGMA ignore_check_constraints=ON")?;
                sql.execute(
                    &format!("UPDATE session_agent SET {column}=?2 WHERE session_id=?1"),
                    params![child, value],
                )?;
                Ok(())
            })
            .unwrap();
        };
        set("role", "explorer");
        assert_eq!(db.agent_info(&child).unwrap().unwrap().role, None);
        for (column, wrong, right) in [
            ("status", "held", "queued"),
            ("outcome", "unknown", "passed"),
            ("runs", r#"[{"start":1,"end":2,"status":"held"}]"#, "[]"),
        ] {
            set(column, wrong);
            for error in [
                db.agent_info(&child).unwrap_err(),
                db.agent_list(Some(&leader)).unwrap_err(),
            ] {
                let error = format!("{error:?}");
                assert!(
                    error.contains(if column == "runs" { "held" } else { wrong }),
                    "{error}"
                );
            }
            set(column, right);
            assert!(db.agent_info(&child).is_ok());
        }
    }
}
