use crate::navigation::{none, nullable};
use crate::sql;
use crate::{Result, SqliteStore, blob_json, column_error, json_col, now_ms, one, rows};
use rusqlite::{Connection, Row, params};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::collections::BTreeMap;

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct Agent {
    pub session_id: String,
    pub parent_id: String,
    pub leader_id: String,
    pub team_id: String,
    pub task: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub role: Option<String>,
    pub status: String,
    pub iteration_budget: i64,
    pub iterations_used: i64,
    pub inherited_turns: i64,
    pub allowed_models: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub fallback_model: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub files: Option<Value>,
    pub spawn_key: String,
    pub spawn_fingerprint: String,
    pub created_at: i64,
    pub resumed_turns: i64,
    pub resumed_at: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub title: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub result: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub outcome: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub finished_at: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub id: Option<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub after: Vec<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub runs: Vec<AgentRun>,
    pub worked_ms: i64,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub turn_ids: Vec<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub started_at: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub busy_since: Option<i64>,
    // Keep this as metadata, not on the wire.
    #[serde(skip)]
    pub spawn_files: Option<Value>,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct AgentRun {
    pub start: Option<i64>,
    pub end: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub status: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub outcome: Option<String>,
}

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct AgentTeamCounts {
    pub active: i64,
    pub total: i64,
}

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct TeamClock {
    pub worked_ms: i64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub busy_since: Option<i64>,
}

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct AgentPatch {
    pub status: Option<String>,
    pub resumed_turns: Option<i64>,
    #[serde(default, deserialize_with = "nullable", skip_serializing_if = "none")]
    pub resumed_at: Option<Option<i64>>,
    #[serde(default, deserialize_with = "nullable", skip_serializing_if = "none")]
    pub started_at: Option<Option<i64>>,
    #[serde(default, deserialize_with = "nullable", skip_serializing_if = "none")]
    pub finished_at: Option<Option<i64>>,
    #[serde(default, deserialize_with = "nullable", skip_serializing_if = "none")]
    pub result: Option<Option<String>>,
    #[serde(default, deserialize_with = "nullable", skip_serializing_if = "none")]
    pub outcome: Option<Option<String>>,
    #[serde(default, deserialize_with = "nullable", skip_serializing_if = "none")]
    pub files: Option<Option<serde_json::Map<String, Value>>>,
    pub runs: Option<Vec<AgentRun>>,
    pub turn_ids: Option<Vec<String>>,
    pub worked_ms: Option<i64>,
    pub budget_attempt: Option<BudgetAttempt>,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct BudgetAttempt {
    pub status: String,
    pub resumed_at: Option<i64>,
    pub resumed_turns: i64,
    pub started_at: Option<i64>,
    pub iterations_used: i64,
}

fn terminal(status: &str) -> bool {
    matches!(
        status,
        "completed" | "failed" | "cancelled" | "budget_limited"
    )
}

const COLUMNS: &str = "session_id,parent_id,leader_id,team_id,task,role,status,iteration_budget,iterations_used,inherited_turns,allowed_models,fallback_model,files,spawn_key,spawn_fingerprint,created_at,resumed_turns,resumed_at,title,result,outcome,finished_at,ordinal,after,runs,worked_ms,turn_ids,started_at";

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

fn busy_since(status: &str, start: Option<i64>, end: Option<i64>) -> Option<i64> {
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
        allowed_models: json_col(r, "allowed_models")?,
        fallback_model: json_col(r, "fallback_model")?,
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
        worked_ms: r.get("worked_ms")?,
        turn_ids: read_json(r, "turn_ids")?.unwrap_or_default(),
        started_at,
        finished_at,
        busy_since: busy_since(&status, started_at, finished_at),
        status,
    })
}

fn agent_info(db: &Connection, sid: &str) -> Result<Option<Agent>> {
    one(db, sql::AGENT_INFO, [sid], agent_row)
}

pub(crate) fn agent_many(db: &Connection, ids: &str) -> Result<BTreeMap<String, Agent>> {
    Ok(rows(db,&format!("SELECT {COLUMNS} FROM session_agent WHERE session_id IN (SELECT value FROM json_each(?1))"),[ids],agent_row)?.into_iter().map(|a|(a.session_id.clone(),a)).collect())
}

pub(crate) fn team_counts(db: &Connection, ids: &str) -> Result<BTreeMap<String, AgentTeamCounts>> {
    Ok(rows(db,"SELECT leader_id,count(*),sum(status IN ('queued','running')) FROM session_agent WHERE leader_id IN (SELECT value FROM json_each(?1)) GROUP BY leader_id",[ids],|r|Ok((r.get(0)?,AgentTeamCounts{total:r.get(1)?,active:r.get(2)?})))?.into_iter().collect())
}

impl SqliteStore {
    pub fn agent_info(&self, sid: &str) -> Result<Option<Agent>> {
        self.read(|db| agent_info(db, sid))
    }

    pub fn agent_list(&self, leader: Option<&str>) -> Result<Vec<Agent>> {
        self.read(|db| rows(db, sql::AGENT_LIST, [leader], agent_row))
    }

    pub fn agent_team_counts(&self, ids: &[String]) -> Result<BTreeMap<String, AgentTeamCounts>> {
        let ids = serde_json::to_string(ids)?;
        self.read(|db| team_counts(db, &ids))
    }

    pub fn team_clocks(&self, leader: &str) -> Result<BTreeMap<String, TeamClock>> {
        self.read(|db| team_clocks(db, leader))
    }

    pub fn agent_checkpoint(&self, sid: &str) -> Result<Option<Value>> {
        self.read(|db| {
            Ok(one(
                db,
                "SELECT checkpoint FROM session_agent WHERE session_id=?1",
                [sid],
                |r| blob_json(r, "checkpoint"),
            )?
            .flatten())
        })
    }

    pub fn agent_update(&self, sid: &str, patch: &AgentPatch) -> Result<Option<Agent>> {
        if *patch == AgentPatch::default() {
            return self.agent_info(sid);
        }
        self.write(|db| {
            let Some(before)=agent_info(db,sid)? else {return Ok(None)};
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

    pub fn agent_claim_iteration(&self, sid: &str) -> Result<bool> {
        self.write(|db| {
            let before=one(db,"SELECT leader_id,started_at,status FROM session_agent WHERE session_id=?1",[sid],|r|Ok((r.get::<_,String>(0)?,r.get::<_,Option<i64>>(1)?,r.get::<_,String>(2)?)))?;
            let Some((leader, start, status))=before else{return Ok(false)};
            let ended=terminal(&status);
            let changed=db.execute("UPDATE session_agent SET iterations_used=iterations_used+1,status='running',claimed_at=?2,
               runs=CASE WHEN ?3 THEN json_insert(coalesce(runs,'[]'),'$[#]',json_object('start',coalesce(started_at,finished_at,resumed_at,created_at),'end',coalesce(finished_at,started_at,resumed_at,created_at),'status',status,'outcome',outcome)) ELSE runs END,
               started_at=CASE WHEN ?3 THEN ?2 ELSE coalesce(started_at,?2) END,
               finished_at=CASE WHEN ?3 THEN NULL ELSE finished_at END
               WHERE session_id=?1 AND status NOT IN ('cancelled','budget_limited') AND iterations_used<iteration_budget",params![sid,now_ms(),ended])?>0;
            if changed && (start.is_none() || ended) { refresh_teams(db,&leader)?; }
            Ok(changed)
        })
    }
}

impl SqliteStore {
    pub fn agent_extend_budget(&self, sid: &str, iterations: i64) -> Result<Option<Agent>> {
        self.write(|db| {
            if db.execute(sql::AGENT_EXTEND, params![sid, iterations])? > 0 {
                agent_info(db, sid)
            } else {
                Ok(None)
            }
        })
    }
    pub fn agent_end_orphan(&self, sid: &str) -> Result<Option<Agent>> {
        const START: &str = "coalesce(started_at,resumed_at,created_at)";
        self.write(|db|{
            let end=format!("max({START},coalesce(claimed_at,0))");
            db.execute(&format!("UPDATE session_agent SET status='failed',finished_at=coalesce(finished_at,{end}),worked_ms=worked_ms+CASE WHEN finished_at IS NULL AND started_at IS NOT NULL THEN {end}-{START} ELSE 0 END WHERE session_id=?1 AND status IN ('queued','running')"),[sid])?;
            let agent=agent_info(db,sid)?;
            if let Some(a)=&agent {refresh_teams(db,&a.leader_id)?;}
            Ok(agent)
        })
    }
    pub fn agent_resume(&self, sid: &str, turns: i64, now: i64) -> Result<Option<Agent>> {
        self.write(|db|{
            let Some(a)=agent_info(db,sid)? else{return Ok(None)};
            if matches!(a.status.as_str(),"queued"|"running") || a.iterations_used>=a.iteration_budget {return Ok(None)}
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
            db.execute("UPDATE session_agent SET runs=CASE WHEN ?5 THEN json_insert(coalesce(runs,'[]'),'$[#]',json_object('start',coalesce(started_at,finished_at,resumed_at,created_at),'end',coalesce(finished_at,started_at,resumed_at,created_at),'status',status,'outcome',outcome)) ELSE runs END, status='queued',resumed_turns=?2,resumed_at=?3,started_at=NULL,claimed_at=NULL,result=NULL,outcome=NULL,finished_at=NULL,turn_ids=?4 WHERE session_id=?1",params![sid,turns,now,ids,terminal(&a.status)])?;
            refresh_teams(db,&a.leader_id)?;
            agent_info(db,sid)
        })
    }
}

/// The child turns that a finished task wrote into `turn_ids` before the fix:
/// that list names leader turns only.
const CHILD_TURN_IDS: &str = "SELECT a.session_id,a.leader_id FROM session_agent a
    WHERE a.turn_ids IS NOT NULL AND EXISTS(SELECT 1 FROM json_each(a.turn_ids) j
    JOIN session_turn_soul t ON t.id=j.value JOIN session_state s ON s.id=t.session_state_id
    WHERE s.session_soul_id=a.session_id)";

/// Remove the child's own turns from `turn_ids` and rebuild the clocks of each
/// changed team. A row without a leader turn then works in `team_id` only.
pub(crate) fn repair_child_turn_ids(db: &Connection) -> Result<()> {
    let changed = rows(db, CHILD_TURN_IDS, [], |r| {
        Ok((r.get::<_, String>(0)?, r.get::<_, String>(1)?))
    })?;
    let mut leaders = std::collections::BTreeSet::new();
    for (sid, leader) in changed {
        db.execute(
            "UPDATE session_agent SET turn_ids=(SELECT CASE WHEN count(*)=0 THEN NULL ELSE json_group_array(j.value) END
                FROM json_each(session_agent.turn_ids) j WHERE NOT EXISTS(SELECT 1 FROM session_turn_soul t
                JOIN session_state s ON s.id=t.session_state_id WHERE t.id=j.value AND s.session_soul_id=?1))
             WHERE session_id=?1",
            [&sid],
        )?;
        leaders.insert(leader);
    }
    for leader in leaders {
        refresh_teams(db, &leader)?;
    }
    Ok(())
}

fn as_nonempty_json<T: Serialize>(v: &[T]) -> Result<Option<String>> {
    Ok((!v.is_empty())
        .then(|| serde_json::to_string(v))
        .transpose()?)
}

fn team_clocks(db: &Connection, leader: &str) -> Result<BTreeMap<String, TeamClock>> {
    Ok(rows(
        db,
        "SELECT turn_id,worked_ms,busy_since FROM session_team WHERE leader_id=?1",
        [leader],
        |r| {
            Ok((
                r.get(0)?,
                TeamClock {
                    worked_ms: r.get(1)?,
                    busy_since: r.get(2)?,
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
    Some(TeamClock {
        worked_ms,
        busy_since: to.is_none().then_some(from),
    })
}

fn refresh_teams(db: &Connection, leader: &str) -> Result<()> {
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
            if let Some(from) = busy_since(&status, start, end) {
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
            && stale.remove(&team) != Some(clock)
        {
            db.execute("INSERT INTO session_team(leader_id,turn_id,worked_ms,busy_since) VALUES(?1,?2,?3,?4)
                ON CONFLICT(leader_id,turn_id) DO UPDATE SET worked_ms=excluded.worked_ms,busy_since=excluded.busy_since",params![leader,team,clock.worked_ms,clock.busy_since])?;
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

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{NewProject, NewSession, NewWorkspace};
    use serde_json::json;

    fn sessions() -> (SqliteStore, String, String, String) {
        let db = SqliteStore::memory().unwrap();
        let create = |title: &str, channel: &str| {
            let workspace = db
                .workspace_insert(&NewWorkspace {
                    repo_id: "repo".into(),
                    root: "/work".into(),
                    ..Default::default()
                })
                .unwrap()
                .id;
            db.session_create(&NewSession {
                workspace_id: workspace,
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
    fn page_facts_match_single_session_reads() {
        let (db, leader, child, other) = sessions();
        let p = db
            .project_create(&NewProject {
                name: "facts".into(),
                ..Default::default()
            })
            .unwrap();
        db.session_set_project(&leader, Some(&p.id)).unwrap();
        db.session_lock_routing(&child, true).unwrap();
        db.session_lock_routing(&other, false).unwrap();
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
            );
            assert_eq!(
                row.is_routing_locked,
                db.session_routing_locked(id).unwrap()
            );
        }
        assert_eq!(
            facts[&leader].session.project_name.as_deref(),
            Some("facts")
        );
        assert_eq!(
            facts[&leader].team,
            Some(AgentTeamCounts {
                active: 1,
                total: 1
            })
        );
        assert!(facts[&child].is_routing_locked);
        assert_eq!(
            facts[&child].agent.as_ref().unwrap().files,
            Some(json!({"write":["src/**"]}))
        );
        assert_eq!(facts[&child].workspace.as_ref().unwrap().root, "/work");
        assert!(db.session_page_facts(&[]).unwrap().is_empty());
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
        assert!(db.agent_resume(&child, 0, i64::MAX).unwrap().is_none());
        assert_eq!(
            db.agent_extend_budget(&child, 1).unwrap().unwrap().status,
            "failed"
        );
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
    fn repair_keeps_leader_turns_and_moves_the_clock_to_the_team() {
        let (db, leader, child, _) = sessions();
        let own = db
            .turn_create(&crate::NewTurn {
                session_id: child.clone(),
                ..Default::default()
            })
            .unwrap();
        let lead_turn = db
            .turn_create(&crate::NewTurn {
                session_id: leader.clone(),
                ..Default::default()
            })
            .unwrap();
        // A finished task saved its own turn id, as the gateway did before the fix.
        let patch = AgentPatch {
            status: Some("completed".into()),
            started_at: Some(Some(10)),
            finished_at: Some(Some(40)),
            turn_ids: Some(vec![own.clone()]),
            ..Default::default()
        };
        db.agent_update(&child, &patch).unwrap();
        assert_eq!(
            db.agent_info(&child).unwrap().unwrap().turn_ids,
            [own.as_str()]
        );
        assert!(db.team_clocks(&leader).unwrap().contains_key(&own));
        db.write(repair_child_turn_ids).unwrap();
        let row = db.agent_info(&child).unwrap().unwrap();
        assert!(row.turn_ids.is_empty(), "{:?}", row.turn_ids);
        let clocks = db.team_clocks(&leader).unwrap();
        assert_eq!(clocks.keys().collect::<Vec<_>>(), ["team"]);
        assert_eq!(clocks["team"].worked_ms, 30);
        // A follow-up turn of the leader stays.
        let patch = AgentPatch {
            turn_ids: Some(vec!["team".into(), lead_turn.clone(), own]),
            ..Default::default()
        };
        db.agent_update(&child, &patch).unwrap();
        db.write(repair_child_turn_ids).unwrap();
        assert_eq!(
            db.agent_info(&child).unwrap().unwrap().turn_ids,
            ["team", lead_turn.as_str()]
        );
    }

    #[test]
    fn clock_ignores_queue_time_and_accrues_each_end_once() {
        let (db, leader, child, _) = sessions();
        assert!(db.team_clocks(&leader).unwrap().is_empty());
        assert!(db.agent_claim_iteration(&child).unwrap());
        let started = db.agent_info(&child).unwrap().unwrap().started_at.unwrap();
        assert_eq!(
            db.team_clocks(&leader).unwrap()["team"],
            TeamClock {
                worked_ms: 0,
                busy_since: Some(started)
            }
        );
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
                busy_since: None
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
                busy_since: Some(31)
            })
        );
    }
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct AgentCreate {
    pub id: String,
    pub state_id: String,
    pub workspace_id: String,
    pub parent: String,
    pub turn: String,
    pub task: String,
    pub session_title: String,
    pub title: Option<String>,
    pub role: String,
    pub status: String,
    pub model: String,
    pub provider: String,
    pub budget: i64,
    pub inherited_turns: i64,
    pub files: Option<Value>,
    pub allowed: Option<Value>,
    pub fallback: Option<Value>,
    pub key: String,
    pub fingerprint: String,
    pub checkpoint: Value,
    pub created_at: i64,
    pub after: Option<Vec<i64>>,
}

impl SqliteStore {
    pub fn agent_create(&self, input: &AgentCreate) -> Result<Agent> {
        let parent = &input.parent;
        let id = &input.id;
        let at = input.created_at;
        let files = input
            .files
            .as_ref()
            .map(serde_json::to_string)
            .transpose()?;
        let allowed = input
            .allowed
            .as_ref()
            .map(serde_json::to_string)
            .transpose()?;
        let fallback = input
            .fallback
            .as_ref()
            .map(serde_json::to_string)
            .transpose()?;
        let after = input
            .after
            .as_ref()
            .map(serde_json::to_string)
            .transpose()?;
        let checkpoint = crate::payload::pack(&input.checkpoint)?;
        self.write(|db| {
            if let Some(previous) = one(
                db,
                sql::AGENT_SPAWN_KEY,
                params![parent, input.key],
                agent_row,
            )? {
                return Ok(previous);
            }
            db.execute(
                sql::AGENT_WORKSPACE,
                params![parent, input.workspace_id, at],
            )?;
            db.execute(
                sql::AGENT_SOUL,
                params![parent, id, at, input.turn, input.provider, input.model],
            )?;
            db.execute(
                sql::CREATE_STATE,
                params![
                    input.state_id,
                    id,
                    input.workspace_id,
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
                    allowed,
                    fallback,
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

    pub fn agent_timeline(&self, sid: &str, since: i64) -> Result<Vec<Value>> {
        self.read(|db| {
            let turns = rows(db,sql::AGENT_TIMELINE,params![sid,since],|r|Ok((r.get::<_,i64>(1)?,r.get::<_,String>(2)?)))?;
            let mut out = Vec::new();
            for (index,(at,state)) in turns.into_iter().enumerate() {
                out.push(serde_json::json!({"at":at,"kind":if index == 0 { "started" } else { "continued" }}));
                let steps = rows(db,sql::AGENT_TIMELINE_STEPS,[state],|r|Ok((r.get::<_,i64>(0)?,r.get::<_,Option<i64>>(1)?,r.get::<_,Option<String>>(2)?,blob_json(r,"council_publications")?)))?;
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

    pub fn agent_answer_content(&self, sid: &str, after: i64) -> Result<Option<Value>> {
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
