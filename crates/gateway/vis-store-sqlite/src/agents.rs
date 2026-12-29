use crate::columns::{Cells, Columns, Select, columns, select};
use crate::sql;
use crate::types::*;
use crate::{Result, SqliteStore, new_id, now_ms, one, rows};
use rusqlite::{Connection, params, types::ValueRef};
use serde::Serialize;
use std::collections::BTreeMap;
use vis_contract::{
    agents::{
        AgentMoment, AgentMomentKind, AgentOutcome, AgentRole, AgentRun, AgentRunStatus,
        AgentStatus, TeamClock, TeamCounts,
    },
    content::Block,
    ids::AgentRef,
};
use vis_store::Error as StoreError;

/// The clock of the host. The contract has no time before 1970.
fn now() -> u64 {
    u64::try_from(now_ms()).unwrap_or(0)
}

const STORED: Columns<AgentRow> = columns!(AgentRow {
    session_id: "session_id",
    parent_id: "parent_id",
    leader_id: "leader_id",
    team_id: "team_id",
    task: "task",
    role: "role" => role,
    status: "status" => status,
    iterations_used: "iterations_used",
    inherited_turns: "inherited_turns",
    spawn_fingerprint: "spawn_fingerprint",
    created_at: "created_at",
    resumed_turns: "resumed_turns",
    resumed_at: "resumed_at",
    title: "title",
    result: "result",
    outcome: "outcome" => outcome,
    finished_at: "finished_at",
    id: "ordinal" => agent_ref,
    after: "after" => after,
    runs: "runs" => Cells::list,
    worked_ms: "worked_ms",
    turn_ids: "turn_ids" => Cells::list,
    started_at: "started_at",
} with { busy_started_at: None, elapsed_ms: 0 });
/// The stored row with the work that runs now.
const AGENT: Columns<AgentRow> = Columns {
    list: STORED.list,
    read: |cells| {
        let mut row = (STORED.read)(cells)?;
        row.busy_started_at = busy_started_at(row.status, row.started_at, row.finished_at);
        row.elapsed_ms = elapsed_ms(row.worked_ms, row.busy_started_at, now());
        Ok(row)
    },
};
const AGENT_BY_ID: Select<AgentRow> = select!(AGENT, "FROM session_agent WHERE session_id=?1");
const AGENT_BY_KEY: Select<AgentRow> = select!(
    AGENT,
    "FROM session_agent WHERE parent_id=?1 AND spawn_key=?2"
);
const AGENTS_OF: Select<AgentRow> = select!(
    AGENT,
    "FROM session_agent WHERE session_id IN (SELECT value FROM json_each(?1)) ORDER BY session_id"
);
// One statement for one leader and for all leaders would read the whole table.
pub(crate) const AGENTS_OF_LEADER: Select<AgentRow> = select!(
    AGENT,
    "FROM session_agent WHERE leader_id=?1 ORDER BY created_at,ordinal,session_id"
);
const ALL_AGENTS: Select<AgentRow> = select!(
    AGENT,
    "FROM session_agent ORDER BY created_at,ordinal,session_id"
);

/// The work of an agent, for the clocks of its teams.
struct Work {
    team_id: String,
    turn_ids: Vec<String>,
    status: AgentStatus,
    started_at: Option<u64>,
    finished_at: Option<u64>,
    runs: Vec<AgentRun>,
}

const WORK: Columns<Work> = columns!(Work {
    team_id: "team_id",
    turn_ids: "turn_ids" => Cells::list,
    status: "status" => status,
    started_at: "started_at",
    finished_at: "finished_at",
    runs: "runs" => Cells::list,
});
const WORK_OF_LEADER: Select<Work> = select!(WORK, "FROM session_agent WHERE leader_id=?1");

fn status(cells: &mut Cells<'_>) -> rusqlite::Result<AgentStatus> {
    cells
        .word(AgentStatus::from_wire)?
        .ok_or_else(|| cells.refuse(rusqlite::types::FromSqlError::InvalidType))
}

fn outcome(cells: &mut Cells<'_>) -> rusqlite::Result<Option<AgentOutcome>> {
    cells.word(AgentOutcome::from_wire)
}

fn role(cells: &mut Cells<'_>) -> rusqlite::Result<Option<AgentRole>> {
    cells.word(AgentRole::from_wire)
}

fn agent_ref(cells: &mut Cells<'_>) -> rusqlite::Result<Option<AgentRef>> {
    let ordinal: Option<u64> = cells.get()?;
    Ok(ordinal.and_then(AgentRef::new))
}

fn after(cells: &mut Cells<'_>) -> rusqlite::Result<Vec<AgentRef>> {
    let tasks: Vec<u64> = cells.list()?;
    Ok(tasks.into_iter().filter_map(AgentRef::new).collect())
}

fn encode_checkpoint(text: &str) -> Result<Vec<u8>> {
    vis_codec::compression::compress(text.as_bytes())
        .map_err(|error| StoreError::Codec(Box::new(error)).into())
}

/// An empty blob is no checkpoint.
fn checkpoint(cells: &mut Cells<'_>) -> rusqlite::Result<Option<String>> {
    let cell = cells.raw()?;
    if cell == ValueRef::Blob(&[]) {
        return Ok(None);
    }
    cells.unpack_text(cell)
}

fn busy_started_at(status: AgentStatus, start: Option<u64>, end: Option<u64>) -> Option<u64> {
    if status.is_active() && end.is_none() {
        start
    } else {
        None
    }
}

pub(crate) fn agent_info(db: &Connection, sid: &str) -> Result<Option<AgentRow>> {
    AGENT_BY_ID.one(db, [sid])
}

fn agent_spawned(db: &Connection, parent: &str, key: &str) -> Result<Option<AgentRow>> {
    AGENT_BY_KEY.one(db, [parent, key])
}

pub(crate) fn team_count(db: &Connection, leader: &str) -> Result<TeamCounts> {
    let count = one(
        db,
        "SELECT count(*),coalesce(sum(status IN (?2,?3)),0) FROM session_agent WHERE leader_id=?1",
        [
            leader,
            AgentStatus::Queued.wire(),
            AgentStatus::Running.wire(),
        ],
        |r| {
            let (total, active) = (r.get(0)?, r.get(1)?);
            Ok(TeamCounts { total, active })
        },
    )?;
    Ok(count.unwrap_or_default())
}

/// The page of a session in a list that is sorted by session ID.
fn page_of<'a>(
    by_id: &'a mut [&mut SessionPageFacts],
    id: &str,
) -> Option<&'a mut SessionPageFacts> {
    let place = by_id.binary_search_by(|page| page.session.id.as_str().cmp(id));
    by_id.get_mut(place.ok()?).map(|page| &mut **page)
}

/// Add the agent row and the team of each session.
pub(crate) fn add_agents(db: &Connection, pages: &mut [SessionPageFacts]) -> Result<()> {
    if pages.is_empty() {
        return Ok(());
    }
    let mut by_id: Vec<_> = pages.iter_mut().collect();
    by_id.sort_unstable_by(|a, b| a.session.id.cmp(&b.session.id));
    let ids: Vec<_> = by_id.iter().map(|page| &page.session.id).collect();
    let ids = vis_codec::json::to_string(&ids)?;
    AGENTS_OF.each(db, [&ids], |agent| {
        if let Some(page) = page_of(&mut by_id, &agent.session_id) {
            page.agent = Some(agent);
        }
        Ok(())
    })?;
    let teams = rows(
        db,
        "SELECT leader_id,count(*),sum(status IN (?2,?3)) FROM session_agent
         WHERE leader_id IN (SELECT value FROM json_each(?1)) GROUP BY leader_id",
        [
            ids.as_str(),
            AgentStatus::Queued.wire(),
            AgentStatus::Running.wire(),
        ],
        |r| {
            let (total, active) = (r.get(1)?, r.get(2)?);
            Ok((r.get::<_, String>(0)?, TeamCounts { total, active }))
        },
    )?;
    for (leader, team) in teams {
        if let Some(page) = page_of(&mut by_id, &leader) {
            page.team = team;
        }
    }
    Ok(())
}

/// The end of the last turn of each running child. A parked turn has not ended.
const ENDED_CHILDREN: &str = "SELECT a.session_id,t.status,t.prior_outcome,
        max(coalesce(a.started_at,a.resumed_at,a.created_at),q.created_at+t.duration_ms)
    FROM session_agent a
    JOIN session_turn_soul q ON q.id=(
        SELECT x.id FROM session_turn_soul x JOIN session_state s ON s.id=x.session_state_id
        WHERE s.session_soul_id=a.session_id ORDER BY s.version DESC,x.position DESC LIMIT 1)
    JOIN session_turn_state t ON t.id=(
        SELECT x.id FROM session_turn_state x
        WHERE x.session_turn_soul_id=q.id ORDER BY x.version DESC LIMIT 1)
    WHERE a.status='running' AND t.status<>'running' AND NOT EXISTS(
        SELECT 1 FROM gateway_pending_turn p WHERE p.session_id=a.session_id AND p.kind='parked')";

fn ended_children(db: &Connection) -> Result<Vec<EndedChild>> {
    let ends = rows(db, ENDED_CHILDREN, [], |row| {
        let mut cells = Cells::new(row);
        let child: String = cells.get()?;
        let status = crate::turn_status(&mut cells)?;
        let outcome = crate::turns::prior_outcome(&mut cells)?;
        let status = match (status, outcome) {
            (TurnStatus::Done, _) => AgentStatus::Completed,
            (TurnStatus::Interrupted, Some(PriorOutcome::Cancelled)) => AgentStatus::Cancelled,
            (TurnStatus::Running | TurnStatus::Error | TurnStatus::Interrupted, _) => {
                AgentStatus::Failed
            }
        };
        Ok((child, status, cells.get()?))
    })?;
    let mut children = Vec::with_capacity(ends.len());
    for (child, status, ended_at) in ends {
        children.extend(agent_info(db, &child)?.map(|agent| EndedChild {
            agent,
            status,
            ended_at,
        }));
    }
    Ok(children)
}

fn as_nonempty_json<T: Serialize>(v: &[T]) -> Result<Option<String>> {
    Ok((!v.is_empty())
        .then(|| vis_codec::json::to_string(v))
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
    for work in WORK_OF_LEADER.all(db, [leader])? {
        let runs = work.runs.into_iter();
        let mut spans: Vec<Span> = runs.map(|run| (run.start, Some(run.end))).collect();
        if let Some(from) = busy_started_at(work.status, work.started_at, work.finished_at) {
            spans.push((from, None));
        } else if let (Some(from), Some(to)) = (work.started_at, work.finished_at) {
            spans.push((from, Some(to.max(from))));
        }
        if work.turn_ids.is_empty() {
            teams.entry(work.team_id).or_default().extend(spans);
        } else {
            for turn in work.turn_ids {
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
            crate::execute_cached(db, "INSERT INTO session_team(leader_id,turn_id,worked_ms,busy_started_at) VALUES(?1,?2,?3,?4)
                ON CONFLICT(leader_id,turn_id) DO UPDATE SET worked_ms=excluded.worked_ms,busy_started_at=excluded.busy_started_at",params![leader,team,worked_ms,busy_started_at])?;
        }
    }
    for team in stale.keys() {
        crate::execute_cached(
            db,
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
        self.read(|db| {
            leader.map_or_else(
                || ALL_AGENTS.all(db, []),
                |leader| AGENTS_OF_LEADER.all(db, [leader]),
            )
        })
    }

    fn agents_of_ended_turns(&self) -> vis_store::Result<Vec<EndedChild>> {
        self.read(ended_children)
    }

    fn agents_of(&self, sessions: &[String]) -> vis_store::Result<Vec<AgentRow>> {
        let ids = vis_codec::json::to_string(sessions)?;
        self.read(|db| AGENTS_OF.all(db, [ids]))
    }

    fn agent_latest_notes(
        &self,
        children: &[String],
    ) -> vis_store::Result<BTreeMap<String, String>> {
        if children.is_empty() {
            return Ok(BTreeMap::new());
        }
        let ids = vis_codec::json::to_string(children)?;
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

    fn agent_checkpoint(&self, sid: &str) -> vis_store::Result<Option<String>> {
        self.read(|db| {
            Ok(one(
                db,
                "SELECT checkpoint FROM session_agent WHERE session_id=?1",
                [sid],
                |r| checkpoint(&mut Cells::new(r)),
            )?
            .flatten())
        })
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
            let end=patch.finished_at.or_else(||patch.status.and_then(AgentRunStatus::of).map(|_|now()));
            let accrual=if let (Some(end),None,Some(start))=(end,before.finished_at,before.started_at) {end.saturating_sub(start)} else {0};
            crate::execute_cached(db, "UPDATE session_agent SET status=coalesce(?2,status),finished_at=?3,result=coalesce(?4,result),outcome=coalesce(?5,outcome),worked_ms=?6
                WHERE session_id=?1",params![sid,patch.status.map(AgentStatus::wire),before.finished_at.or(end),
                    patch.result,patch.outcome.map(AgentOutcome::wire),before.worked_ms.saturating_add(accrual)])?;
            if patch.status.is_some()||patch.finished_at.is_some(){refresh_teams(db,&before.leader_id)?;}
            agent_info(db,sid)
        })
    }

    fn agent_claim_iteration(&self, sid: &str) -> vis_store::Result<AgentClaim> {
        self.write(|db| {
            let before=one(db,"SELECT leader_id,started_at,status FROM session_agent WHERE session_id=?1",[sid],|r| {let mut cells=Cells::new(r); Ok((cells.get::<String>()?,cells.get::<Option<u64>>()?,status(&mut cells)?))})?;
            let Some((leader, start, status))=before else{return Ok(AgentClaim::Missing)};
            if status==AgentStatus::Cancelled {return Ok(AgentClaim::Cancelled)}
            let ended=AgentRunStatus::of(status).is_some();
            crate::execute_cached(db, "UPDATE session_agent SET iterations_used=iterations_used+1,status=?4,claimed_at=?2,
               runs=CASE WHEN ?3 THEN json_insert(coalesce(runs,'[]'),'$[#]',json_object('start',coalesce(started_at,finished_at,resumed_at,created_at),'end',coalesce(finished_at,started_at,resumed_at,created_at),'status',status,'outcome',outcome)) ELSE runs END,
               started_at=CASE WHEN ?3 THEN ?2 ELSE coalesce(started_at,?2) END,
               finished_at=CASE WHEN ?3 THEN NULL ELSE finished_at END
               WHERE session_id=?1",params![sid,now(),ended,AgentStatus::Running.wire()])?;
            if start.is_none() || ended { refresh_teams(db,&leader)?; }
            Ok(AgentClaim::Granted)
        })
    }

    fn agent_resume(&self, sid: &str, turns: u64, now: u64) -> vis_store::Result<Option<AgentRow>> {
        self.write(|db|{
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
            let ids=if ids==[a.team_id.clone()] {None} else {Some(vis_codec::json::to_string(&ids)?)};
            crate::execute_cached(db, "UPDATE session_agent SET runs=CASE WHEN ?5 THEN json_insert(coalesce(runs,'[]'),'$[#]',json_object('start',coalesce(started_at,finished_at,resumed_at,created_at),'end',coalesce(finished_at,started_at,resumed_at,created_at),'status',status,'outcome',outcome)) ELSE runs END, status=?6,resumed_turns=?2,resumed_at=?3,started_at=NULL,claimed_at=NULL,result=NULL,outcome=NULL,finished_at=NULL,turn_ids=?4 WHERE session_id=?1",params![sid,turns,now,ids,AgentRunStatus::of(a.status).is_some(),AgentStatus::Queued.wire()])?;
            refresh_teams(db,&a.leader_id)?;
            agent_info(db,sid)
        })
    }

    fn agent_spawned(&self, parent: &str, key: &str) -> vis_store::Result<Option<AgentRow>> {
        self.read(|db| agent_spawned(db, parent, key))
    }

    fn agent_create(&self, input: &AgentCreate) -> vis_store::Result<AgentRow> {
        let parent = &input.parent;
        let id = &input.id;
        let at = input.created_at;
        let after: Vec<_> = input.after.iter().map(|task| task.number()).collect();
        let after = as_nonempty_json(&after)?;
        let checkpoint = encode_checkpoint(&input.checkpoint)?;
        self.write(|db| {
            if let Some(previous) = agent_spawned(db, parent, &input.key)? {
                return Ok(previous);
            }
            let root_id = new_id(db)?;
            crate::execute_cached(db, sql::AGENT_ROOT, params![parent, root_id, at])?;
            crate::execute_cached(
                db,
                sql::AGENT_SOUL,
                params![parent, id, at, input.turn, input.provider, input.model],
            )?;
            crate::execute_cached(
                db,
                sql::CREATE_STATE,
                params![
                    input.state_id,
                    id,
                    root_id,
                    input.title,
                    input.model,
                    input.provider,
                    at
                ],
            )?;
            crate::execute_cached(
                db,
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

    fn agent_timeline(&self, sid: &str, since: u64) -> vis_store::Result<Vec<AgentMoment>> {
        self.read(|db| {
            let turns = rows(db, sql::AGENT_TIMELINE, params![sid, since], |r| {
                Ok((r.get(1)?, r.get::<_, String>(2)?))
            })?;
            let mut out = Vec::new();
            for (index, (at, state)) in turns.into_iter().enumerate() {
                let kind = if index == 0 {
                    AgentMomentKind::Started
                } else {
                    AgentMomentKind::Continued
                };
                out.push(AgentMoment::new(at, kind));
                add_steps(db, &state, &mut out)?;
            }
            Ok(out)
        })
    }

    fn agent_answer(&self, sid: &str, after: u64) -> vis_store::Result<Option<Vec<Block>>> {
        self.read(|db| {
            let text = one(db, sql::AGENT_ANSWER, params![sid, after], |r| {
                r.get::<_, Option<String>>(0)
            })?;
            let content = text.flatten().map(|text| serde_json::from_str(&text));
            Ok(content.transpose()?)
        })
    }
}

/// Add the notes and the Council messages of one turn.
fn add_steps(db: &Connection, turn: &str, out: &mut Vec<AgentMoment>) -> Result<()> {
    let mut add = |at: u64, kind: AgentMomentKind, text: Option<String>| {
        if let Some(text) = text.filter(|text| !text.trim().is_empty()) {
            out.push(AgentMoment {
                text: Some(text.chars().take(600).collect()),
                ..AgentMoment::new(at, kind)
            });
        }
    };
    for step in STEPS_OF_TURN.all(db, [turn])? {
        let at = step.finished_at.unwrap_or(step.created_at);
        add(at, AgentMomentKind::Note, step.note);
        for entry in step.published {
            let content = "SELECT content FROM council_entry WHERE id=?1";
            let content = one(db, content, [entry.entry_id], |r| r.get(0))?;
            add(at, AgentMomentKind::Message, content);
        }
    }
    Ok(())
}

/// The part of a stored publication that names its entry.
#[derive(serde::Deserialize)]
struct Published {
    entry_id: i64,
}

/// One model call in the timeline of an agent.
struct TimelineStep {
    created_at: u64,
    finished_at: Option<u64>,
    note: Option<String>,
    published: Vec<Published>,
}

const TIMELINE_STEP: Columns<TimelineStep> = columns!(TimelineStep {
    created_at: "created_at",
    finished_at: "finished_at",
    note: "llm_assistant_prose",
    published: "council_publications" => Cells::list,
});
const STEPS_OF_TURN: Select<TimelineStep> = select!(
    TIMELINE_STEP,
    "FROM session_turn_iteration WHERE session_turn_state_id=?1 ORDER BY position"
);

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{NewProject, NewSession};
    use serde_json::json;
    use vis_contract::agents::Agent;

    /// SQLite has no greater number.
    const LATE: u64 = i64::MAX as u64;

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
            sql.execute("INSERT INTO session_agent(session_id,parent_id,leader_id,team_id,task,title,depth,inherited_turns,spawn_key,spawn_fingerprint,checkpoint,created_at)
            VALUES(?1,?2,?2,'team','check','Check',1,0,'k','f',X'',1)",params![child,leader])?;
            Ok(())
        }).unwrap();
        (db, leader, child, other)
    }

    /// The child failed, now or at `at`.
    fn end(db: &SqliteStore, child: &str, at: Option<u64>) -> AgentRow {
        let failed = AgentPatch {
            finished_at: at,
            ..AgentStatus::Failed.into()
        };
        db.agent_update(child, &failed).unwrap().unwrap()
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
        db.agent_claim_iteration(&child).unwrap();
        end(&db, &child, None);
        db.agent_resume(&child, 1, now()).unwrap().unwrap();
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
        let page = |id: &str| db.session_page(id).unwrap();
        for id in [&leader, &child] {
            let row = page(id).unwrap();
            assert_eq!(row.session, db.session_get(id).unwrap().unwrap());
            assert_eq!(row.state_id, db.session_latest_state_id(id).unwrap());
            assert_eq!(row.agent, db.agent_info(id).unwrap());
        }
        let team = page(&leader).unwrap();
        assert_eq!(team.session.project_name.as_deref(), Some("facts"));
        assert_eq!((team.team.active, team.team.total), (1, 1));
        assert_eq!(page(&child).unwrap().root.as_deref(), Some("/work"));
        assert_eq!(page("missing"), None);
        let listed = db.session_pages(&SessionListFilter::default()).unwrap();
        assert_eq!(listed.len(), db.session_list(None).unwrap().len());
        assert!(listed.contains(&team));
        for row in listed {
            assert_eq!(page(&row.session.id), Some(row));
        }
        let agents = db.agents_of(&[leader, child.clone(), "missing".into()]);
        let ids = agents.unwrap().into_iter().map(|agent| agent.session_id);
        assert_eq!(ids.collect::<Vec<_>>(), [child]);
        assert!(db.agents_of(&[]).unwrap().is_empty());
    }

    #[test]
    fn a_retry_and_a_follow_up_keep_the_spawn_context() {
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
        end(&db, &child, None);
        assert_eq!(
            db.agent_claim_iteration(&child).unwrap(),
            AgentClaim::Granted
        );
        let retried = db.agent_info(&child).unwrap().unwrap();
        assert_eq!(retried.status, AgentStatus::Running);
        assert_eq!(retried.resumed_at, None);
        assert_eq!(
            db.agent_checkpoint(&child).unwrap(),
            Some(checkpoint.to_string())
        );
        end(&db, &child, None);
        assert!(db.agent_resume(&child, 0, 100).unwrap().is_some());
        assert_eq!(
            db.agent_checkpoint(&child).unwrap(),
            Some(checkpoint.to_string())
        );
    }

    #[test]
    fn a_child_left_running_ends_with_its_turn_and_a_follow_up_keeps_that_run() {
        let (db, leader, child, _) = sessions();
        let turn_of = |session: &str| {
            let input = crate::NewTurn {
                session_id: session.into(),
                status: Some(TurnStatus::Running),
                ..Default::default()
            };
            db.turn_create(&input).unwrap()
        };
        let lead_turn = turn_of(&leader);
        let turn = turn_of(&child);
        let set = |sql: &str| {
            db.write(|db| Ok(db.execute(sql, [])?)).unwrap();
        };
        set("UPDATE session_agent SET status='running',started_at=20");
        set("UPDATE session_turn_soul SET created_at=20");
        assert_eq!(db.agents_of_ended_turns().unwrap(), []);
        let last = |status, prior_outcome| {
            let finish = FinishTurn {
                status: Some(status),
                duration_ms: Some(10),
                prior_outcome,
                ..Default::default()
            };
            assert!(db.turn_finish(&turn, &finish).unwrap());
            let ended = db.agents_of_ended_turns().unwrap().remove(0);
            set("UPDATE session_turn_state SET status='running',prior_outcome=NULL");
            assert_eq!((&ended.agent.session_id, ended.ended_at), (&child, 30));
            ended.status
        };
        let cancelled = Some(PriorOutcome::Cancelled);
        assert_eq!(last(TurnStatus::Done, None), AgentStatus::Completed);
        assert_eq!(last(TurnStatus::Error, None), AgentStatus::Failed);
        assert_eq!(last(TurnStatus::Interrupted, None), AgentStatus::Failed);
        assert_eq!(
            last(TurnStatus::Interrupted, cancelled),
            AgentStatus::Cancelled
        );

        let ended = end(&db, &child, Some(30));
        assert_eq!((ended.finished_at, ended.worked_ms), (Some(30), 10));
        let resumed = db.agent_resume(&child, 0, LATE).unwrap().unwrap();
        assert_eq!(resumed.status, AgentStatus::Queued);
        assert_eq!(resumed.runs[0].start, 20);
        assert_eq!(resumed.runs[0].end, 30);
        assert_eq!(resumed.turn_ids, ["team", lead_turn.as_str()]);
        assert!(db.agent_resume(&child, 0, LATE).unwrap().is_none());
        let tip = db.latest_child_turn(&leader).unwrap();
        assert_eq!(tip.turn.unwrap().id, lead_turn);
        assert_eq!(db.latest_child_turn(&child).unwrap().total, 1);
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
            .agent_update(&child, &AgentStatus::Cancelled.into())
            .unwrap();
        let attempted = db
            .agent_update(
                &child,
                &AgentPatch {
                    expected_status: Some(AgentStatus::Queued),
                    ..AgentStatus::Failed.into()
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
            finished_at: Some(started + 30),
            ..AgentStatus::Completed.into()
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
        assert_eq!(db.session_page(&leader).unwrap().unwrap().team.active, 0);
        assert_eq!(
            merge_clock(&mut [(5, Some(14)), (7, Some(21)), (31, None)]),
            Some((16, Some(31)))
        );
    }

    /// Clients get these rows as JSON.
    #[test]
    fn each_row_keeps_its_json() {
        let (db, leader, child, _) = sessions();
        let read = || {
            let row = db.agent_info(&child).unwrap().unwrap();
            assert_eq!(row.spawn_fingerprint, "f");
            let mut row = json!(Agent::from(row));
            let elapsed = row.as_object_mut().unwrap().remove("elapsed_ms");
            assert!(elapsed.unwrap().is_u64());
            row
        };
        let mut row = json!({
            "session_id":child, "parent_id":leader, "leader_id":leader, "team_id":"team",
            "task":"check", "title":"Check", "role":"research", "status":"queued", "iterations_used":0,
            "inherited_turns":0, "created_at":1,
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
                    "inherited_turns":0, "created_at":1,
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

    /// A CHECK refuses such a status or outcome, so only a changed table can hold one.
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
        for (column, wrong, right) in [
            ("role", "explorer", "implement"),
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
