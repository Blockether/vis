//! SQL statements of the SQLite store.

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
