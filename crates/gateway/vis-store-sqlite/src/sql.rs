//! SQL statements of the SQLite store.

/// The generation of the vendored `schema.sql`.
pub(crate) const GENERATION: i64 = 57;
/// The generation before `session_message`.
pub(crate) const MESSAGES_FROM: i64 = 56;
/// Remove the request index, which reads the old columns, and a rebuild of it in progress.
pub(crate) const MESSAGES_OPEN: &str = "DROP TRIGGER trg_transcript_request_fts_ai;
DROP TRIGGER trg_transcript_request_fts_bd;
DROP TRIGGER trg_transcript_request_fts_bu;
DROP TRIGGER trg_transcript_request_fts_au;
DROP TABLE transcript_request_fts;
DROP VIEW transcript_request_text;
DROP TRIGGER IF EXISTS transcript_request_fts_rebuild_bd;
DROP TRIGGER IF EXISTS transcript_request_fts_rebuild_bu;
DROP TRIGGER IF EXISTS transcript_request_fts_rebuild_ai;
DROP TRIGGER IF EXISTS transcript_request_fts_rebuild_au;
DROP TABLE IF EXISTS transcript_request_fts_rebuild;";
/// Give each saved message its row. Only a Council message has a known author.
pub(crate) const MESSAGES_MOVE: &str = r#"INSERT INTO session_message(id,turn_id,position,author_kind,author_session_id,content,display_content,council_entry_id,created_at)
SELECT lower(hex(randomblob(4))||'-'||hex(randomblob(2))||'-4'||substr(hex(randomblob(2)),2)||'-a'||substr(hex(randomblob(2)),2)||'-'||hex(randomblob(6))),q.id,1,CASE WHEN e.id IS NULL THEN 'unknown' ELSE 'agent' END,e.author_sid,
  CASE WHEN e.id IS NULL THEN q.user_request END,CASE WHEN e.id IS NULL THEN q.display_request END,e.id,coalesce(e.created_at,q.created_at)
FROM session_turn_soul q LEFT JOIN council_entry e ON e.id=q.council_entry_id;
INSERT INTO session_message(id,turn_id,position,author_kind,author_session_id,council_entry_id,created_at)
SELECT lower(hex(randomblob(4))||'-'||hex(randomblob(2))||'-4'||substr(hex(randomblob(2)),2)||'-a'||substr(hex(randomblob(2)),2)||'-'||hex(randomblob(6))),c.session_turn_soul_id,c.position,'agent',e.author_sid,e.id,e.created_at
FROM session_turn_council_entry c JOIN council_entry e ON e.id=c.council_entry_id;
INSERT INTO session_message(id,turn_id,position,iteration_id,author_kind,content,display_content,attachments,queued_turn_id)
SELECT lower(hex(randomblob(4))||'-'||hex(randomblob(2))||'-4'||substr(hex(randomblob(2)),2)||'-a'||substr(hex(randomblob(2)),2)||'-'||hex(randomblob(6))),turn_id,base+row_number() OVER (PARTITION BY turn_id ORDER BY version,step,n),iteration_id,'unknown',
  json_extract(m,'$.request'),json_extract(m,'$.display_request'),json_extract(m,'$.attachment_previews'),json_extract(m,'$.queued_turn_id')
FROM (SELECT s.session_turn_soul_id turn_id,s.version,i.position step,j.key n,i.id iteration_id,j.value m,
  (SELECT max(position) FROM session_message x WHERE x.turn_id=s.session_turn_soul_id) base
  FROM session_turn_iteration i JOIN session_turn_state s ON s.id=i.session_turn_state_id, json_each(CASE WHEN json_valid(i.user_input) THEN i.user_input ELSE '[]' END) j
  WHERE i.user_input IS NOT NULL);"#;
/// Fill the new turn table and drop the old homes of the messages.
pub(crate) const MESSAGES_CLOSE: &str = "ALTER TABLE session_turn_soul ADD COLUMN checkpoint_pruned INTEGER NOT NULL DEFAULT 0;
INSERT INTO session_turn_soul(id,session_state_id,position,request_kind,created_at,checkpoint_pruned)
SELECT id,session_state_id,position,request_kind,created_at,checkpoint_pruned FROM old_turn_soul ORDER BY rowid;
DROP TABLE session_turn_council_entry;
DROP TABLE old_turn_soul;
UPDATE session_turn_iteration SET user_input=NULL WHERE user_input IS NOT NULL;";

// Older stores keep these nullable columns. Dropping them would rewrite each row.
pub(crate) const RETIRED_ITERATION_FIELDS: &[&str] = &[
    "llm_assistant_raw",
    "council_input",
    "presentation_content",
    "presentation_status",
    "presentation_repair",
    "user_input",
];
/// A generation-31 store gets `session_turn_soul.display_request` in place.
pub(crate) const DISPLAY_REQUEST_FROM: i64 = 31;
pub(crate) const DISPLAY_REQUEST_UPGRADE: &str =
    "ALTER TABLE session_turn_soul ADD COLUMN display_request TEXT;";
/// Generations 51 and 56 rebuild `session_agent`: this runs before the new table exists.
pub(crate) const AGENTS_OPEN: &str = "DROP INDEX idx_session_agent_team;
DROP INDEX idx_session_agent_parent;
DROP INDEX idx_session_agent_leader_status;
DROP INDEX idx_session_agent_ordinal;
ALTER TABLE session_agent RENAME TO old_session_agent;";
/// Copy the agents into the new table. An old agent at its limit failed. An agent without a
/// title gets the first line of its task, at most 60 characters.
pub(crate) const AGENTS_CLOSE: &str = "INSERT INTO session_agent(session_id,parent_id,leader_id,team_id,task,role,title,status,depth,iterations_used,
  inherited_turns,spawn_key,spawn_fingerprint,checkpoint,created_at,resumed_turns,resumed_at,result,outcome,
  finished_at,ordinal,after,runs,worked_ms,turn_ids,claimed_at,started_at)
SELECT session_id,parent_id,leader_id,team_id,task,role,
  coalesce(title,(
    SELECT nullif(trim(substr(line,1,60)),'') FROM (
      SELECT trim(substr(body,1,instr(body||char(10),char(10))-1),' '||char(9)) AS line FROM (
        SELECT ltrim(replace(old.task,char(13),char(10)),' '||char(9)||char(10)) AS body))),'Subagent'),
  CASE status WHEN 'budget_limited' THEN 'failed' ELSE status END,
  depth,iterations_used,inherited_turns,spawn_key,spawn_fingerprint,checkpoint,created_at,resumed_turns,resumed_at,
  CASE status WHEN 'budget_limited' THEN coalesce(nullif(result,'')||' ','')||'(Stopped at the former step limit.)' ELSE result END,
  outcome,finished_at,ordinal,after,
  CASE WHEN runs LIKE '%budget_limited%' THEN (
    SELECT json_group_array(json(CASE WHEN json_extract(value,'$.status')='budget_limited'
      THEN json_set(value,'$.status','failed') ELSE value END) ORDER BY key)
    FROM json_each(old.runs)) ELSE runs END,
  worked_ms,turn_ids,claimed_at,started_at
FROM old_session_agent old ORDER BY old.rowid;
DROP TABLE old_session_agent;";
/// A request for more steps or files that nobody answered ends, because nobody can grant it.
pub(crate) const AGENT_LIMIT_REQUESTS: &str = "UPDATE council_ping SET state='interrupted'
WHERE state IN ('pending','delivered') AND reply_entry_id IS NULL AND entry_id IN (
  SELECT e.id FROM council_entry e JOIN session_agent a ON a.session_id=e.author_sid
  WHERE e.reply_required=1 AND council_ping.recipient_sid=a.parent_id
    AND (CAST(e.content AS TEXT) LIKE 'Request for % more iterations: %'
      OR CAST(e.content AS TEXT) LIKE 'Request for file access: %'));";
pub(crate) const CHAIN: &str = "WITH RECURSIVE chain(id,parent_state_id,depth) AS (
    SELECT id,parent_state_id,0 FROM session_state WHERE id=(SELECT id FROM session_state WHERE session_soul_id=?1 ORDER BY version DESC LIMIT 1)
    UNION ALL SELECT s.id,s.parent_state_id,c.depth+1 FROM chain c JOIN session_state s ON s.id=c.parent_state_id)";
pub(crate) const CREATE_SOUL: &str = "INSERT INTO session_soul (id,channel,runtime_id,external_id,owner_id,parent_state_id,created_at,claimed_at,origin)
                VALUES (?1,coalesce(?2,'tui'),coalesce(?3,'python'),?4,coalesce(?5,'local'),?6,?7,?8,?9)";
pub(crate) const CREATE_STATE: &str = "INSERT INTO session_state (id,session_soul_id,root_id,title,version,llm_root_model,llm_root_provider,created_at)
                VALUES (?1,?2,?3,?4,0,coalesce(?5,''),?6,?7)";
pub(crate) const EMPTY: &str = "SELECT NOT EXISTS(SELECT 1 FROM sqlite_schema)";
pub(crate) const GENERATION_READ: &str = "SELECT generation FROM vis_schema WHERE id=1";
pub(crate) const GENERATION_TABLE: &str = "SELECT 1 FROM sqlite_schema WHERE name='vis_schema'";
pub(crate) const GENERATION_WRITE: &str = "INSERT INTO vis_schema VALUES (1,?1,?2)";
/// Only names change: IDs, memberships and Council logs stay.
pub(crate) const COUNCIL_SPACE_NAMES: &str =
    "ALTER TABLE council_entry RENAME COLUMN group_id TO space_id;
ALTER TABLE council_ping RENAME COLUMN group_id TO space_id;
DROP INDEX IF EXISTS idx_council_group;
CREATE INDEX idx_council_space ON council_entry(space_id, id);";
pub(crate) const SPACE_NAMES: &str = "ALTER TABLE session_group RENAME TO space;
ALTER TABLE session_group_member RENAME TO space_member;
ALTER TABLE space_member RENAME COLUMN group_id TO space_id;
DROP INDEX idx_session_group_owner;
DROP INDEX idx_session_group_member_session;
CREATE INDEX idx_space_owner ON space(owner_id, position, created_at);
CREATE INDEX idx_space_member_session ON space_member(session_id, added_at, space_id);";
/// Read the old links before the column and the old table go away.
pub(crate) const SPACES_OPEN: &str = "INSERT OR IGNORE INTO session_setting(owner_id,setting_id,value)
  SELECT s.id,g.setting_id,g.value FROM group_setting g JOIN session_soul s ON s.group_id=g.owner_id;
DROP TABLE group_setting;
CREATE TEMP TABLE old_space_member AS
  SELECT group_id,id AS session_id,created_at FROM session_soul WHERE group_id IS NOT NULL;
CREATE TEMP TABLE old_space AS
  SELECT g.id,p.owner_id,g.name,g.color,g.position,g.created_at,g.archived_at
  FROM session_group g JOIN project p ON p.id=g.project_id;
DROP INDEX IF EXISTS idx_session_soul_group;
ALTER TABLE session_soul DROP COLUMN group_id;
DROP TABLE session_group;";
pub(crate) const SPACES_CLOSE: &str =
    "INSERT INTO space(id,owner_id,name,color,position,created_at,archived_at)
  SELECT id,owner_id,name,color,position,created_at,archived_at FROM old_space;
INSERT INTO space_member(space_id,session_id,added_at)
  SELECT group_id,session_id,created_at FROM old_space_member;
DROP TABLE old_space_member;
DROP TABLE old_space;";
/// The Spaces of session `s`, oldest membership first, as a JSON array.
pub(crate) const SPACE_IDS: &str =
    "(SELECT json_group_array(space_id) FROM (SELECT space_id FROM space_member
    WHERE session_id=s.id ORDER BY added_at,space_id))";
pub(crate) const SPACE_MEMBERS: &str = "SELECT m.session_id FROM space_member m
    JOIN session_soul s ON s.id=m.session_id WHERE m.space_id=?1 ORDER BY s.created_at DESC";
pub(crate) const LATEST_STATE: &str =
    "SELECT id FROM session_state WHERE session_soul_id=?1 ORDER BY version DESC LIMIT 1";
pub(crate) const ORDER: &str = "ORDER BY c.depth DESC,q.position,q.created_at";
pub(crate) const CREATE_PROJECT: &str = "INSERT INTO project (id,owner_id,name,color,position,root,created_at)
                VALUES (?1,coalesce(?2,'local'),?3,?4,coalesce((SELECT max(position)+1 FROM project WHERE owner_id=coalesce(?2,'local')),0),?5,?6)";
pub(crate) const READ_MARKS: &str =
    "SELECT session_id,seen_answers FROM session_read_mark WHERE reader_id=?1";
pub(crate) const SCOPED_READ: &str =
    "SELECT setting_id,value FROM session_setting WHERE owner_id=?1";
pub(crate) const SCOPED_REMOVE: &str =
    "DELETE FROM session_setting WHERE owner_id=?1 AND setting_id=?2";
pub(crate) const SCOPED_UPSERT: &str =
    "INSERT INTO session_setting(owner_id,setting_id,value) VALUES (?1,?2,?3)
                ON CONFLICT(owner_id,setting_id) DO UPDATE SET value=excluded.value";
pub(crate) const TURN_JOIN: &str = "JOIN session_turn_state ts ON ts.id=(SELECT id FROM session_turn_state WHERE session_turn_soul_id=q.id ORDER BY version DESC LIMIT 1)";
pub(crate) const AUTO_PUT: &str = "INSERT INTO automation(id,name,enabled,definition,webhook_secret,callback_secret,created_at,updated_at) VALUES(?1,?2,?3,?4,?5,?6,?7,?8) ON CONFLICT(id) DO UPDATE SET name=excluded.name,enabled=excluded.enabled,definition=excluded.definition,webhook_secret=excluded.webhook_secret,callback_secret=excluded.callback_secret,updated_at=excluded.updated_at";
pub(crate) const AUTO_DELETE: &str = "DELETE FROM automation WHERE id=?1";
pub(crate) const AUTO_CLAIM: &str = "WITH capacity AS (SELECT count(*) >= 8 + NOT EXISTS(SELECT 1 FROM automation_run r WHERE r.automation_id = ?2 AND r.status = 'running') AS queue_full FROM automation_run WHERE automation_id = ?2 AND status = 'queued'), claim AS (SELECT queue_full AND ?5 = 'queued' AS capped FROM capacity) INSERT INTO automation_run(id,automation_id,trigger_kind,trigger_key,status,reason,request,scheduled_at,created_at,started_at,finished_at,session_id,turn_id,answer,error,is_silent,owner_pid,owner_started_at) SELECT ?1,?2,?3,?4,CASE WHEN capped THEN 'skipped' ELSE ?5 END,CASE WHEN capped THEN 'queue_full' ELSE ?6 END,?7,?8,?9,?10,CASE WHEN capped THEN ?9 ELSE ?11 END,?12,?13,?14,?15,?16,?17,?18 FROM claim WHERE true ON CONFLICT(automation_id,trigger_key) DO NOTHING";
pub(crate) const AUTO_UPDATE: &str = "UPDATE automation_run SET status=?2, reason=?3, started_at=?4, finished_at=?5, session_id=?6,turn_id=?7,answer=?8,error=?9,is_silent=?10 WHERE id=?1 AND status=?11 AND (?11<>'queued' OR ?2<>'running' OR NOT EXISTS (SELECT 1 FROM automation_run other WHERE other.automation_id=automation_run.automation_id AND other.status='running'))";

pub(crate) const AUTO_DELIVERY_PUT: &str = "INSERT INTO automation_delivery(id,run_id,event,payload,status,attempts,next_attempt_at,last_error,created_at,updated_at) VALUES(?1,?2,?3,?4,?5,?6,?7,?8,?9,?10) ON CONFLICT(run_id,event) DO NOTHING";
pub(crate) const COUNCIL_ADD: &str = "INSERT INTO council_entry(space_id,author_sid,activation_id,source,source_ref,thread_id,reply_required,reply_to,title,content,created_at,idempotency_key,fingerprint) VALUES(?1,?2,?3,?4,?5,?6,?7,?8,?9,?10,?11,?12,?13) RETURNING id";
pub(crate) const COUNCIL_INFER: &str = "SELECT e.id,e.author_sid,e.reply_to,p.reply_entry_id,p.state,e.reply_required FROM council_entry e JOIN council_ping p ON p.entry_id=e.id AND p.recipient_sid=?1 WHERE e.space_id=?2 AND e.author_sid<>?1 AND (e.thread_id=?3 OR e.id=?3) ORDER BY e.id DESC LIMIT 1";
pub(crate) const COUNCIL_REPLY: &str =
    "SELECT reply_entry_id FROM council_ping WHERE entry_id=?1 AND recipient_sid=?2";
pub(crate) const COUNCIL_PING_ADD: &str =
    "INSERT INTO council_ping(entry_id,space_id,recipient_sid) VALUES(?1,?2,?3)";
pub(crate) const COUNCIL_REPLIED: &str = "UPDATE council_ping SET state='replied',reply_entry_id=?3 WHERE entry_id=?1 AND recipient_sid=?2 AND reply_entry_id IS NULL";
pub(crate) const COUNCIL_DELIVER_ONE: &str = "UPDATE council_ping SET state='delivered',delivered_turn_id=?3,delivered_at=?4 WHERE recipient_sid=?1 AND entry_id=?2 AND state='pending'";
pub(crate) const COUNCIL_UNAVAILABLE: &str = "UPDATE council_ping SET state='unavailable' WHERE entry_id=?1 AND recipient_sid=?2 AND state='pending'";
/// Requests a turn ends without an answer: those it saw, and its own task entry.
pub(crate) const COUNCIL_INTERRUPTED: &str = "SELECT e.id,e.author_sid,e.space_id,coalesce(e.thread_id,e.id) FROM council_ping p JOIN council_entry e ON e.id=p.entry_id WHERE p.recipient_sid=?1 AND ((p.state='delivered' AND p.delivered_turn_id=?2) OR (p.state='pending' AND p.entry_id=?3)) AND e.reply_required=1 ORDER BY e.id";
pub(crate) const COUNCIL_INTERRUPT: &str = "UPDATE council_ping SET state='interrupted' WHERE entry_id=?1 AND recipient_sid=?2 AND state IN ('pending','delivered')";

pub(crate) const COUNCIL_SOURCE_TURN: &str = "SELECT t.id AS session_turn_soul_id,t.session_state_id,(SELECT s.id FROM session_turn_state s WHERE s.session_turn_soul_id=t.id ORDER BY s.version DESC LIMIT 1) AS session_turn_state_id FROM session_turn_soul t JOIN session_state ss ON ss.id=t.session_state_id WHERE ss.session_soul_id=?1 AND (t.id=?2 OR (?2 IS NULL AND t.session_state_id=?3 AND t.position=?4))";

pub(crate) const AGENT_ROOT: &str = "INSERT INTO session_root(id,root,created_at)
    SELECT ?2,r.root,?3 FROM session_root r JOIN session_state st ON st.root_id=r.id WHERE st.id=(SELECT id FROM session_state WHERE session_soul_id=?1 ORDER BY version DESC LIMIT 1)";
pub(crate) const AGENT_SOUL: &str = "INSERT INTO session_soul(id,channel,runtime_id,owner_id,created_at,claimed_at,project_id,project_position,parent_state_id,forked_from_session_id,forked_from_turn_id,llm_pref_provider,llm_pref_model)
    SELECT ?2,s.channel,s.runtime_id,s.owner_id,?3,?3,s.project_id,
    coalesce((SELECT max(project_position)+1 FROM session_soul WHERE project_id=s.project_id),0),st.id,s.id,?4,?5,?6
    FROM session_soul s JOIN session_state st ON st.id=(SELECT id FROM session_state WHERE session_soul_id=s.id ORDER BY version DESC LIMIT 1) WHERE s.id=?1";
pub(crate) const AGENT_ADD: &str = "INSERT INTO session_agent(session_id,parent_id,leader_id,team_id,task,role,title,status,depth,inherited_turns,spawn_key,spawn_fingerprint,checkpoint,created_at,ordinal,after)
    VALUES(?1,?2,?2,?3,?4,?5,?6,?7,1,?8,?9,?10,?11,?12,
    coalesce((SELECT max(ordinal)+1 FROM session_agent WHERE parent_id=?2),1),?13)";
pub(crate) const AGENT_TIMELINE: &str = "SELECT q.id AS turn_id,q.created_at,t.id AS state_id FROM session_soul s JOIN session_state st ON st.session_soul_id=s.id JOIN session_turn_soul q ON q.session_state_id=st.id JOIN session_turn_state t ON t.id=(SELECT id FROM session_turn_state WHERE session_turn_soul_id=q.id ORDER BY version DESC LIMIT 1) WHERE s.id=?1 AND q.created_at>=?2 ORDER BY q.position,q.created_at";
pub(crate) const AGENT_ANSWER: &str = "SELECT t.content_json AS answer FROM session_state st JOIN session_turn_soul q ON q.session_state_id=st.id JOIN session_turn_state t ON t.session_turn_soul_id=q.id WHERE st.session_soul_id=?1 AND q.position>?2 ORDER BY st.version DESC,q.position DESC,t.version DESC LIMIT 1";

pub(crate) const NEXT_TASK_NUMBER: &str = "UPDATE session_soul SET host_task_number=max(host_task_number+1,?2) WHERE id=?1 RETURNING host_task_number";

/// Descendants of every root in the JSON array, including the roots.
pub(crate) const SESSION_DELETE_SCOPE: &str = "WITH RECURSIVE tree(id) AS (
    SELECT s.id FROM session_soul s JOIN json_each(?1) root ON root.value=s.id UNION
    SELECT s.id FROM tree t JOIN session_state st ON st.session_soul_id=t.id
    JOIN session_soul s ON s.parent_state_id=st.id) SELECT id FROM tree";
