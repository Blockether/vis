use crate::sql;
use crate::types::*;
use crate::{Result, SqliteStore, column_error, json_col, new_id, now_ms, one, rows};
use rusqlite::{Connection, Row, params, types::ValueRef};
use serde::Serialize;
use serde_json::Value;
use std::collections::BTreeMap;
use vis_contract::agents::TeamCounts;
use vis_store::Error as StoreError;

fn terminal(status: &str) -> bool {
    matches!(
        status,
        "completed" | "failed" | "cancelled" | "budget_limited"
    )
}

const COLUMNS: &str = "session_id,parent_id,leader_id,team_id,task,role,status,iteration_budget,iterations_used,inherited_turns,files,spawn_key,spawn_fingerprint,created_at,resumed_turns,resumed_at,title,result,outcome,finished_at,ordinal,after,runs,worked_ms,turn_ids,started_at";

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

fn busy_started_at(status: &str, start: Option<i64>, end: Option<i64>) -> Option<i64> {
    if matches!(status, "queued" | "running") && end.is_none() {
        start
    } else {
        None
    }
}

fn agent_row(r: &Row<'_>) -> rusqlite::Result<Agent> {
    let files = json_col(r, "files")?;
    let mut files = files.and_then(|v| v.as_object().cloned());
    let spawn_files = files.as_mut().and_then(|v| v.remove("spawn_files"));
    let started_at = r.get("started_at")?;
    let finished_at = r.get("finished_at")?;
    let status: String = r.get("status")?;
    let worked_ms = r.get("worked_ms")?;
    let busy_started_at = busy_started_at(&status, started_at, finished_at);
    Ok(Agent {
        session_id: r.get("session_id")?,
        parent_id: r.get("parent_id")?,
        leader_id: r.get("leader_id")?,
        team_id: r.get("team_id")?,
        task: r.get("task")?,
        role: r.get("role")?,
        iteration_budget: r.get("iteration_budget")?,
        iterations_used: r.get("iterations_used")?,
        inherited_turns: r.get("inherited_turns")?,
        files: files.filter(|m| !m.is_empty()).map(Value::Object),
        spawn_files,
        spawn_key: r.get("spawn_key")?,
        spawn_fingerprint: r.get("spawn_fingerprint")?,
        created_at: r.get("created_at")?,
        resumed_turns: r.get("resumed_turns")?,
        resumed_at: r.get("resumed_at")?,
        title: r.get("title")?,
        result: r.get("result")?,
        outcome: r.get("outcome")?,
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
        elapsed_ms: elapsed_ms(worked_ms, busy_started_at, now_ms()),
        status,
    })
}

fn agent_info(db: &Connection, sid: &str) -> Result<Option<Agent>> {
    one(db, sql::AGENT_INFO, [sid], agent_row)
}

pub(crate) fn agent_many(db: &Connection, ids: &str) -> Result<BTreeMap<String, Agent>> {
    Ok(rows(db,&format!("SELECT {COLUMNS} FROM session_agent WHERE session_id IN (SELECT value FROM json_each(?1))"),[ids],agent_row)?.into_iter().map(|a|(a.session_id.clone(),a)).collect())
}

pub(crate) fn team_counts(db: &Connection, ids: &str) -> Result<BTreeMap<String, TeamCounts>> {
    Ok(rows(db,"SELECT leader_id,count(*),sum(status IN ('queued','running')) FROM session_agent WHERE leader_id IN (SELECT value FROM json_each(?1)) GROUP BY leader_id",[ids],|r|Ok((r.get(0)?,TeamCounts{total:r.get(1)?,active:r.get(2)?})))?.into_iter().collect())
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
    pub fn agent_end_orphan(&self, sid: &str) -> vis_store::Result<Option<Agent>> {
        const START: &str = "coalesce(started_at,resumed_at,created_at)";
        self.write(|db|{
            let end=format!("max({START},coalesce(claimed_at,0))");
            db.execute(&format!("UPDATE session_agent SET status='failed',finished_at=coalesce(finished_at,{end}),worked_ms=worked_ms+CASE WHEN finished_at IS NULL AND started_at IS NOT NULL THEN {end}-{START} ELSE 0 END WHERE session_id=?1 AND status IN ('queued','running')"),[sid])?;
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
            Ok((
                r.get(0)?,
                TeamClock {
                    worked_ms,
                    busy_started_at,
                    elapsed_ms: elapsed_ms(worked_ms, busy_started_at, now_ms()),
                },
            ))
        },
    )?
    .into_iter()
    .collect())
}

type Span = (i64, Option<i64>);
fn merge_clock(spans: &mut [Span]) -> Option<TeamClock> {
    spans.sort_unstable_by_key(|s| s.0);
    let (first, rest) = spans.split_first()?;
    let (mut from, mut to) = *first;
    let mut worked_ms = 0_i64;
    for &(start, end) in rest {
        match to {
            None => break,
            Some(prior) if start <= prior => to = end.map(|end| end.max(prior)),
            Some(prior) => {
                worked_ms += prior.saturating_sub(from).max(0);
                from = start;
                to = end;
            }
        }
    }
    if let Some(end) = to {
        worked_ms += end.saturating_sub(from).max(0);
    }
    let busy_started_at = to.is_none().then_some(from);
    Some(TeamClock {
        worked_ms,
        busy_started_at,
        elapsed_ms: worked_ms,
    })
}

pub(crate) fn refresh_teams(db: &Connection, leader: &str) -> Result<()> {
    let mut teams = BTreeMap::<String, Vec<Span>>::new();
    for (team, turns, spans) in rows(
        db,
        "SELECT team_id,turn_ids,status,started_at,finished_at,runs FROM session_agent WHERE leader_id=?1",
        [leader],
        |r| {
            let status: String = r.get("status")?;
            let start: Option<i64> = r.get("started_at")?;
            let end: Option<i64> = r.get("finished_at")?;
            let runs: Vec<AgentRun> = read_json(r, "runs")?.unwrap_or_default();
            let mut spans = runs
                .into_iter()
                .filter_map(|run| Some((run.start?, Some(run.end?))))
                .collect::<Vec<_>>();
            if let Some(from) = busy_started_at(&status, start, end) {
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
        if let Some(clock) = merge_clock(&mut spans)
            && stale.remove(&team).is_none_or(|old| {
                (old.worked_ms, old.busy_started_at) != (clock.worked_ms, clock.busy_started_at)
            })
        {
            db.execute("INSERT INTO session_team(leader_id,turn_id,worked_ms,busy_started_at) VALUES(?1,?2,?3,?4)
                ON CONFLICT(leader_id,turn_id) DO UPDATE SET worked_ms=excluded.worked_ms,busy_started_at=excluded.busy_started_at",params![leader,team,clock.worked_ms,clock.busy_started_at])?;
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
    fn agent_info(&self, sid: &str) -> vis_store::Result<Option<Agent>> {
        self.read(|db| agent_info(db, sid))
    }

    fn agent_list(&self, leader: Option<&str>) -> vis_store::Result<Vec<Agent>> {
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

    fn agent_update(&self, sid: &str, patch: &AgentPatch) -> vis_store::Result<Option<Agent>> {
        if *patch == AgentPatch::default() {
            return self.agent_info(sid);
        }
        self.write(|db| {
            let Some(before)=agent_info(db,sid)? else {return Ok(None)};
            if patch.expected_status.as_ref().is_some_and(|status| status != &before.status) {
                return Ok(Some(before));
            }
            if let Some(attempt)= &patch.budget_attempt && (before.iterations_used<before.iteration_budget
                || attempt.status!=before.status || attempt.resumed_at!=before.resumed_at || attempt.resumed_turns!=before.resumed_turns
                || attempt.started_at!=before.started_at || attempt.iterations_used!=before.iterations_used) {
                return Ok(Some(before));
            }
            let raw_files=patch.files.as_ref().map(|files|{
                let mut m=files.clone().unwrap_or_default();
                let spawn=before.spawn_files.clone().or_else(||before.files.clone()).unwrap_or(Value::Null);
                m.insert("spawn_files".into(),spawn);
                serde_json::to_string(&m)
            }).transpose()?;
            let runs=patch.runs.as_ref().map(|items|as_nonempty_json(items.as_slice())).transpose()?.flatten();
            let turns=patch.turn_ids.as_ref().map(|items|as_nonempty_json(items.as_slice())).transpose()?.flatten();
            let end=if patch.worked_ms.is_none() {
                patch.finished_at.flatten().or_else(||patch.status.as_deref().filter(|s|terminal(s)).map(|_|now_ms()))
            } else {None};
            let accrual=if let (Some(end),None,Some(start))=(end,before.finished_at,before.started_at) {end.saturating_sub(start).max(0)} else {0};
            let finished_at=end.map(|end|before.finished_at.or(Some(end))).unwrap_or_else(||patch.finished_at.unwrap_or(before.finished_at));
            let worked_ms=patch.worked_ms.unwrap_or_else(||before.worked_ms.saturating_add(accrual));
            db.execute("UPDATE session_agent SET status=coalesce(?2,status),resumed_turns=coalesce(?3,resumed_turns),resumed_at=?4,started_at=?5,finished_at=?6,
                result=?7,outcome=?8,files=coalesce(?9,files),runs=CASE WHEN ?10 THEN ?11 ELSE runs END,turn_ids=CASE WHEN ?12 THEN ?13 ELSE turn_ids END,worked_ms=?14
                WHERE session_id=?1",params![sid,patch.status,patch.resumed_turns,patch.resumed_at.unwrap_or(before.resumed_at),patch.started_at.unwrap_or(before.started_at),finished_at,
                    patch.result.as_ref().unwrap_or(&before.result),patch.outcome.as_ref().unwrap_or(&before.outcome),raw_files,patch.runs.is_some(),runs,patch.turn_ids.is_some(),turns,worked_ms])?;
            if patch.status.is_some()||patch.resumed_at.is_some()||patch.started_at.is_some()||patch.finished_at.is_some()||patch.runs.is_some()||patch.turn_ids.is_some(){refresh_teams(db,&before.leader_id)?;}
            agent_info(db,sid)
        })
    }

    fn agent_claim_iteration(&self, sid: &str) -> vis_store::Result<AgentClaim> {
        self.write(|db| {
            let before=one(db,"SELECT leader_id,started_at,status FROM session_agent WHERE session_id=?1",[sid],|r|Ok((r.get::<_,String>(0)?,r.get::<_,Option<i64>>(1)?,r.get::<_,String>(2)?)))?;
            let Some((leader, start, status))=before else{return Ok(AgentClaim::Missing)};
            if status=="cancelled" {return Ok(AgentClaim::Cancelled)}
            let ended=terminal(&status);
            db.execute("UPDATE session_agent SET iterations_used=iterations_used+1,status='running',claimed_at=?2,
               runs=CASE WHEN ?3 THEN json_insert(coalesce(runs,'[]'),'$[#]',json_object('start',coalesce(started_at,finished_at,resumed_at,created_at),'end',coalesce(finished_at,started_at,resumed_at,created_at),'status',status,'outcome',outcome)) ELSE runs END,
               started_at=CASE WHEN ?3 THEN ?2 ELSE coalesce(started_at,?2) END,
               finished_at=CASE WHEN ?3 THEN NULL ELSE finished_at END
               WHERE session_id=?1",params![sid,now_ms(),ended])?;
            if start.is_none() || ended { refresh_teams(db,&leader)?; }
            Ok(AgentClaim::Granted)
        })
    }

    fn agent_extend_budget(&self, sid: &str, iterations: i64) -> vis_store::Result<Option<Agent>> {
        self.write(|db| {
            if db.execute(sql::AGENT_EXTEND, params![sid, iterations])? > 0 {
                agent_info(db, sid)
            } else {
                Ok(None)
            }
        })
    }

    fn agent_resume(&self, sid: &str, turns: i64, now: i64) -> vis_store::Result<Option<Agent>> {
        self.write(|db|{
            let Some(a)=agent_info(db,sid)? else{return Ok(None)};
            if matches!(a.status.as_str(),"queued"|"running") {return Ok(None)}
            let marks=rows(db,&format!("{} SELECT q.id,q.created_at FROM chain c CROSS JOIN session_turn_soul q ON q.session_state_id=c.id WHERE EXISTS(SELECT 1 FROM session_turn_state s WHERE s.session_turn_soul_id=q.id) ORDER BY q.created_at,c.depth DESC,q.position",crate::turns::CHAIN),[&a.leader_id],|r|Ok((r.get::<_,String>(0)?,r.get::<_,i64>(1)?)))?;
            let after=|ms|marks.iter().take_while(|(_,at)|*at<=ms).last().map(|(id,_)|id.clone());
            let mut ids=a.turn_ids.clone();
            if ids.is_empty() {
                ids.push(a.team_id.clone());
                let starts=a.runs.iter().filter_map(|run|run.start).chain(a.resumed_at).collect::<Vec<_>>();
                if starts.len()>1 {for time in starts {if let Some(id)=after(time) && !ids.contains(&id) { ids.push(id);}}}
            }
            if let Some(id)=after(now) && !ids.contains(&id) {ids.push(id);}
            let ids=if ids==[a.team_id.clone()] {None} else {Some(serde_json::to_string(&ids)?)};
            db.execute("UPDATE session_agent SET runs=CASE WHEN ?5 THEN json_insert(coalesce(runs,'[]'),'$[#]',json_object('start',coalesce(started_at,finished_at,resumed_at,created_at),'end',coalesce(finished_at,started_at,resumed_at,created_at),'status',status,'outcome',outcome)) ELSE runs END, status='queued',resumed_turns=?2,resumed_at=?3,checkpoint=X'',started_at=NULL,claimed_at=NULL,result=NULL,outcome=NULL,finished_at=NULL,turn_ids=?4 WHERE session_id=?1",params![sid,turns,now,ids,terminal(&a.status)])?;
            refresh_teams(db,&a.leader_id)?;
            agent_info(db,sid)
        })
    }

    fn agent_create(&self, input: &AgentCreate) -> vis_store::Result<Agent> {
        let parent = &input.parent;
        let id = &input.id;
        let at = input.created_at;
        let files = input
            .files
            .as_ref()
            .map(serde_json::to_string)
            .transpose()?;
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
                    input.role,
                    input.title,
                    input.status,
                    input.budget,
                    input.inherited_turns,
                    files,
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
            sql.execute("INSERT INTO session_agent(session_id,parent_id,leader_id,team_id,task,depth,inherited_turns,files,spawn_key,spawn_fingerprint,checkpoint,created_at)
            VALUES(?1,?2,?2,'team','check',1,0,?3,'k','f',X'',1)",params![child,leader,r#"{"write":["src/**"]}"#])?;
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
        assert_eq!(
            facts[&child].agent.as_ref().unwrap().files,
            Some(json!({"write":["src/**"]}))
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
            "failed"
        );
        assert_eq!(
            db.agent_claim_iteration(&child).unwrap(),
            AgentClaim::Granted
        );
        let retried = db.agent_info(&child).unwrap().unwrap();
        assert_eq!(retried.status, "running");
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
            sql.execute("UPDATE session_agent SET status='running',started_at=20,claimed_at=30,iterations_used=4,iteration_budget=4 WHERE session_id=?1",[&child])?;
            Ok(())
        }).unwrap();
        let end = db.agent_end_orphan(&child).unwrap().unwrap();
        assert_eq!(end.finished_at, Some(30));
        assert_eq!(end.worked_ms, 10);
        assert_eq!(db.agent_end_orphan(&child).unwrap(), Some(end));
        let resumed = db.agent_resume(&child, 0, i64::MAX).unwrap().unwrap();
        assert_eq!(resumed.status, "queued");
        assert_eq!(resumed.runs[0].start, Some(20));
        assert_eq!(resumed.runs[0].end, Some(30));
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
                    "UPDATE session_agent SET status=?2,iterations_used=4,iteration_budget=4 WHERE session_id=?1",
                    params![child, status],
                )?;
                Ok(())
            })
            .unwrap();
        };
        // `budget_limited` is in old rows only.
        for status in ["running", "failed", "budget_limited"] {
            set(status);
            assert_eq!(
                db.agent_claim_iteration(&child).unwrap(),
                AgentClaim::Granted
            );
            let row = db.agent_info(&child).unwrap().unwrap();
            assert_eq!((row.status.as_str(), row.iterations_used), ("running", 5));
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
                    status: Some("cancelled".into()),
                    ..Default::default()
                },
            )
            .unwrap();
        let attempted = db
            .agent_update(
                &child,
                &AgentPatch {
                    expected_status: Some("queued".into()),
                    status: Some("failed".into()),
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
        let started = crate::now_ms() - 5_000;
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
        let clock = db.team_clocks(&leader).unwrap()["team"];
        assert_eq!(clock.busy_started_at, Some(started));
        assert!(clock.elapsed_ms >= 5_000, "{}", clock.elapsed_ms);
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
        let clock = db.team_clocks(&leader).unwrap()["team"];
        assert_eq!((clock.worked_ms, clock.busy_started_at), (0, Some(started)));
        assert!(clock.elapsed_ms >= 0);
        let patch = AgentPatch {
            status: Some("completed".into()),
            finished_at: Some(Some(started + 30)),
            ..Default::default()
        };
        let ended = db.agent_update(&child, &patch).unwrap().unwrap();
        assert_eq!(ended.worked_ms, 30);
        assert_eq!(db.agent_update(&child, &patch).unwrap(), Some(ended));
        assert_eq!(
            db.team_clocks(&leader).unwrap()["team"],
            TeamClock {
                worked_ms: 30,
                busy_started_at: None,
                elapsed_ms: 30,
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
            Some(TeamClock {
                worked_ms: 16,
                busy_started_at: Some(31),
                elapsed_ms: 16,
            })
        );
    }
}
