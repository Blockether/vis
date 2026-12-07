//! Statements shared by the native SQLite store and the browser host.

/// The generation of the vendored `schema.sql`. The browser store uses it as it is.
pub(crate) const GENERATION: i64 = 28;
/// The one older generation that both stores upgrade in place, like Vis.
pub(crate) const UPGRADES_FROM: i64 = 27;
#[cfg(target_arch = "wasm32")]
pub const SCHEMA: &str = include_str!("../../../../contract/engine/resources/db/sqlite/schema.sql");
/// The browser store applies the same generation 27 to 28 upgrade as the native store.
#[cfg(target_arch = "wasm32")]
pub const UPGRADE: &str = include_str!("turn_stats_28.sql");
pub const CHAIN: &str = "WITH RECURSIVE chain(id,parent_state_id,depth) AS (
    SELECT id,parent_state_id,0 FROM session_state WHERE id=(SELECT id FROM session_state WHERE session_soul_id=?1 ORDER BY version DESC LIMIT 1)
    UNION ALL SELECT s.id,s.parent_state_id,c.depth+1 FROM chain c JOIN session_state s ON s.id=c.parent_state_id)";
pub const CREATE_SOUL: &str = "INSERT INTO session_soul (id,channel,runtime_id,runtime_artifact_digest,external_id,owner_id,parent_state_id,created_at,claimed_at,origin)
                VALUES (?1,coalesce(?2,'tui'),coalesce(?3,'python'),?4,?5,coalesce(?6,'local'),?7,?8,?9,?10)";
pub const CREATE_STATE: &str = "INSERT INTO session_state (id,session_soul_id,workspace_id,title,version,llm_root_model,llm_root_provider,created_at)
                VALUES (?1,?2,?3,?4,0,coalesce(?5,''),?6,?7)";
pub const EMPTY: &str = "SELECT NOT EXISTS(SELECT 1 FROM sqlite_schema)";
pub const GENERATION_READ: &str = "SELECT generation FROM vis_schema WHERE id=1";
pub const GENERATION_TABLE: &str = "SELECT 1 FROM sqlite_schema WHERE name='vis_schema'";
pub const GENERATION_WRITE: &str = "INSERT INTO vis_schema VALUES (1,?1,?2)";
pub const GROUP: &str = "SELECT g.*,(SELECT count(*) FROM session_soul s WHERE s.group_id=g.id) session_count,
    max(g.created_at,coalesce((SELECT max(coalesce(t.created_at,s.created_at)) FROM session_soul s
    LEFT JOIN session_state st ON st.session_soul_id=s.id LEFT JOIN session_turn_soul t ON t.session_state_id=st.id WHERE s.group_id=g.id),0)) active_at FROM session_group g";
pub fn group_get() -> String {
    format!("{GROUP} WHERE g.id=?1")
}
pub fn group_list() -> String {
    format!(
        "{GROUP} WHERE (?1 IS NULL OR g.project_id=?1) AND (?2 IS NULL OR (g.archived_at IS NOT NULL)=?2) ORDER BY lower(g.name),g.name,g.rowid"
    )
}
pub const GROUP_MEMBERS: &str =
    "SELECT id FROM session_soul WHERE group_id=?1 ORDER BY created_at DESC";
pub const LATEST_STATE: &str =
    "SELECT id FROM session_state WHERE session_soul_id=?1 ORDER BY version DESC LIMIT 1";
pub const LOCKED: &str = "SELECT session_id FROM session_routing_policy WHERE locked=1 AND session_id IN (SELECT value FROM json_each(?1))";
pub const META: &str = "q.id,q.position,q.created_at,q.request_kind,ts.status";
pub const ORDER: &str = "ORDER BY c.depth DESC,q.position,q.created_at";
pub const CREATE_PROJECT: &str = "INSERT INTO project (id,owner_id,name,color,position,workspace_root,created_at)
                VALUES (?1,coalesce(?2,'local'),?3,?4,coalesce(?5,(SELECT max(position)+1 FROM project WHERE owner_id=coalesce(?2,'local')),0),?6,?7)";
pub const PROJECT: &str = "SELECT p.*,(SELECT count(*) FROM session_soul s WHERE s.project_id=p.id) session_count FROM project p";
pub fn project_get() -> String {
    format!("{PROJECT} WHERE p.id=?1")
}
pub fn project_list() -> String {
    format!(
        "{PROJECT} WHERE p.owner_id=coalesce(?1,'local') AND (?2 IS NULL OR (p.archived_at IS NOT NULL)=?2) ORDER BY p.position,p.created_at"
    )
}
pub fn project_root() -> String {
    format!("{PROJECT} WHERE p.owner_id=coalesce(?1,'local') AND p.workspace_root=?2")
}
pub const READ_MARKS: &str =
    "SELECT session_id,seen_answers FROM session_read_mark WHERE reader_id=?1";
pub fn scoped_read(group: bool) -> String {
    let table = if group {
        "group_setting"
    } else {
        "session_setting"
    };
    format!("SELECT setting_id,value FROM {table} WHERE owner_id=?1")
}
pub fn scoped_remove(group: bool) -> String {
    let table = if group {
        "group_setting"
    } else {
        "session_setting"
    };
    format!("DELETE FROM {table} WHERE owner_id=?1 AND setting_id=?2")
}
pub fn scoped_upsert(group: bool) -> String {
    let table = if group {
        "group_setting"
    } else {
        "session_setting"
    };
    format!(
        "INSERT INTO {table}(owner_id,setting_id,value) VALUES (?1,?2,?3)
                ON CONFLICT(owner_id,setting_id) DO UPDATE SET value=excluded.value"
    )
}
pub fn session_by_id() -> String {
    format!("{SESSION_SELECT} WHERE s.id=?1")
}
pub const SESSION_LIST: &str = "SELECT s.id,s.channel,s.external_id,st.title,s.goal,st.version,
            (SELECT count(*) FROM session_state child WHERE child.session_soul_id=s.id AND child.parent_state_id IS NOT NULL) fork_count,
            s.created_at,s.runtime_id,s.claimed_at,s.owner_id,s.project_id,s.project_position,p.name project_name,s.group_id,s.favorite_rank,s.archived_at
            FROM session_soul s JOIN session_state st ON st.id=(SELECT id FROM session_state WHERE session_soul_id=s.id ORDER BY version DESC LIMIT 1)
            LEFT JOIN project p ON p.id=s.project_id
            WHERE s.parent_state_id IS NULL AND s.claimed_at IS NOT NULL
            AND (?1 IS NULL OR ?1='all' OR s.channel=?1) AND (?2 IS NULL OR s.project_id=?2)
            AND (?3 IS NULL OR s.group_id=?3) AND (?4 IS NULL OR (s.archived_at IS NOT NULL)=?4)
            ORDER BY s.project_position ASC,s.created_at DESC LIMIT ?5 OFFSET ?6";
pub fn session_page() -> String {
    format!("{SESSION_SELECT} WHERE s.id IN (SELECT value FROM json_each(?1))")
}
pub const SESSION_SELECT: &str = "SELECT s.*,st.id state_id,st.workspace_id,st.title,st.version,st.llm_root_provider,st.llm_root_model,p.name project_name
        FROM session_soul s LEFT JOIN session_state st ON st.id=(SELECT id FROM session_state
        WHERE session_soul_id=s.id ORDER BY version DESC LIMIT 1)
        LEFT JOIN project p ON p.id=s.project_id";
pub fn session_title() -> String {
    format!("UPDATE session_state SET title=?2 WHERE id=({LATEST_STATE})")
}
pub const TURN_JOIN: &str = "JOIN session_turn_state ts ON ts.id=(SELECT id FROM session_turn_state WHERE session_turn_soul_id=q.id ORDER BY version DESC LIMIT 1)";
pub fn turn_meta() -> String {
    format!(
        "{CHAIN} SELECT {META} FROM chain c JOIN session_turn_soul q ON q.session_state_id=c.id {TURN_JOIN} {ORDER}"
    )
}
pub const WORKSPACES: &str =
    "SELECT * FROM workspace WHERE id IN (SELECT value FROM json_each(?1))";

pub const AUTO_LIST: &str = "SELECT * FROM automation ORDER BY created_at,id";
pub const AUTO_GET: &str = "SELECT * FROM automation WHERE id=?1";
pub const AUTO_PUT: &str = "INSERT INTO automation(id,name,enabled,definition,webhook_secret,callback_secret,created_at,updated_at) VALUES(?1,?2,?3,?4,?5,?6,?7,?8) ON CONFLICT(id) DO UPDATE SET name=excluded.name,enabled=excluded.enabled,definition=excluded.definition,webhook_secret=excluded.webhook_secret,callback_secret=excluded.callback_secret,updated_at=excluded.updated_at";
pub const AUTO_DELETE: &str = "DELETE FROM automation WHERE id=?1";
pub const AUTO_RUN_GET: &str = "SELECT r.*,a.name automation_name FROM automation_run r LEFT JOIN automation a ON a.id=r.automation_id WHERE r.id=?1";
pub const AUTO_RUNS: &str = "SELECT r.*,a.name automation_name FROM automation_run r LEFT JOIN automation a ON a.id=r.automation_id WHERE (?1 IS NULL OR r.automation_id=?1) AND (?2 IS NULL OR r.status=?2) AND (?3 IS NULL OR r.session_id=?3) ORDER BY r.created_at DESC,r.rowid DESC LIMIT ?4";
pub const AUTO_CLAIM: &str = "WITH capacity AS (SELECT count(*) >= 8 + NOT EXISTS(SELECT 1 FROM automation_run r WHERE r.automation_id = ?2 AND r.status = 'running') AS queue_full FROM automation_run WHERE automation_id = ?2 AND status = 'queued'), claim AS (SELECT queue_full AND ?5 = 'queued' AS capped FROM capacity) INSERT INTO automation_run(id,automation_id,trigger_kind,trigger_key,status,reason,request,scheduled_at,created_at,started_at,finished_at,session_id,turn_id,answer,error,is_silent,owner_pid,owner_started_at) SELECT ?1,?2,?3,?4,CASE WHEN capped THEN 'skipped' ELSE ?5 END,CASE WHEN capped THEN 'queue_full' ELSE ?6 END,?7,?8,?9,?10,CASE WHEN capped THEN ?9 ELSE ?11 END,?12,?13,?14,?15,?16,?17,?18 FROM claim WHERE true ON CONFLICT(automation_id,trigger_key) DO NOTHING";
pub const AUTO_UPDATE: &str = "UPDATE automation_run SET status=?2, reason=?3, started_at=?4, finished_at=?5, session_id=?6,turn_id=?7,answer=?8,error=?9,is_silent=coalesce(?10,is_silent) WHERE id=?1 AND status=?11 AND (?11<>'queued' OR ?2<>'running' OR NOT EXISTS (SELECT 1 FROM automation_run other WHERE other.automation_id=automation_run.automation_id AND other.status='running'))";

pub const AUTO_DELIVERY_PUT: &str = "INSERT INTO automation_delivery(id,run_id,event,payload,status,attempts,next_attempt_at,last_error,created_at,updated_at) VALUES(?1,?2,?3,?4,?5,?6,?7,?8,?9,?10) ON CONFLICT(run_id,event) DO NOTHING";
pub const AUTO_DELIVERY_DUE: &str = "SELECT d.*,json_extract(a.definition,'$.delivery.callback.url') callback_url,a.callback_secret FROM automation_delivery d LEFT JOIN automation_run r ON r.id=d.run_id LEFT JOIN automation a ON a.id=r.automation_id WHERE d.status='pending' AND d.next_attempt_at<=?1 ORDER BY d.next_attempt_at,d.id LIMIT ?2";

pub const COUNCIL_GET: &str = "SELECT * FROM council_entry WHERE id=?1";
pub const COUNCIL_REPLAY: &str =
    "SELECT * FROM council_entry WHERE author_sid=?1 AND idempotency_key=?2";
pub const COUNCIL_ROOTS: &str = "SELECT id AS thread_id,title,author_sid AS author_session_id,created_at FROM council_entry WHERE group_id=?1 AND id>?2 AND thread_id IS NULL AND (?4 IS NULL OR id=?4) ORDER BY id LIMIT ?3";
pub const COUNCIL_PAGE: &str = "SELECT * FROM council_entry WHERE group_id=?1 AND id>?2 AND (?4 IS NULL OR thread_id=?4 OR id=?4) ORDER BY id LIMIT ?3";
pub const COUNCIL_ADD: &str = "INSERT INTO council_entry(group_id,author_sid,activation_id,source,source_ref,thread_id,reply_required,reply_to,title,content,created_at,idempotency_key,fingerprint) VALUES(?1,?2,?3,?4,?5,?6,?7,?8,?9,?10,?11,?12,?13) RETURNING id";
pub const COUNCIL_INFER: &str = "SELECT e.id,e.author_sid,e.reply_to,p.reply_entry_id,p.state FROM council_entry e JOIN council_ping p ON p.entry_id=e.id AND p.recipient_sid=?1 WHERE e.group_id=?2 AND e.author_sid<>?1 AND (e.thread_id=?3 OR e.id=?3) ORDER BY e.id DESC LIMIT 1";
pub const COUNCIL_REPLY: &str =
    "SELECT reply_entry_id FROM council_ping WHERE entry_id=?1 AND recipient_sid=?2";
pub const COUNCIL_PING_ADD: &str =
    "INSERT INTO council_ping(entry_id,group_id,recipient_sid,activation_id) VALUES(?1,?2,?3,?4)";
pub const COUNCIL_REPLIED: &str = "UPDATE council_ping SET state='replied',reply_entry_id=?3 WHERE entry_id=?1 AND recipient_sid=?2 AND reply_entry_id IS NULL";
pub const COUNCIL_PINGS: &str =
    "SELECT entry_id,recipient_sid,state,reply_entry_id FROM council_ping";
pub const COUNCIL_DELIVER_ONE: &str = "UPDATE council_ping SET state='delivered' WHERE recipient_sid=?1 AND entry_id=?2 AND state='pending'";
pub const COUNCIL_SKIP_WAKE: &str = "UPDATE council_ping SET activation_id='council-wake',state=CASE WHEN ?3 THEN 'unavailable' ELSE state END WHERE entry_id=?1 AND recipient_sid=?2 AND activation_id='council-dispatch' AND state='pending'";

#[cfg(target_arch = "wasm32")]
pub const COUNCIL_SOURCE_STATE: &str = "SELECT id AS session_state_id FROM session_state WHERE session_soul_id=?1 ORDER BY version DESC LIMIT 1";
pub const COUNCIL_SOURCE_TURN: &str = "SELECT t.id AS session_turn_soul_id,t.session_state_id,(SELECT s.id FROM session_turn_state s WHERE s.session_turn_soul_id=t.id ORDER BY s.version DESC LIMIT 1) AS session_turn_state_id FROM session_turn_soul t JOIN session_state ss ON ss.id=t.session_state_id WHERE ss.session_soul_id=?1 AND (t.id=?2 OR (?2 IS NULL AND t.session_state_id=?3 AND t.position=?4))";
#[cfg(target_arch = "wasm32")]
pub const COUNCIL_BROWSER_PING_ADD: &str = "INSERT INTO council_ping(entry_id,group_id,recipient_sid,activation_id) SELECT id,group_id,?3,?4 FROM council_entry WHERE author_sid=?1 AND idempotency_key=?2";
#[cfg(target_arch = "wasm32")]
pub const COUNCIL_BROWSER_REPLIED: &str = "UPDATE council_ping SET state='replied',reply_entry_id=(SELECT id FROM council_entry WHERE author_sid=?2 AND idempotency_key=?3) WHERE entry_id=?1 AND recipient_sid=?2 AND reply_entry_id IS NULL";

#[cfg(target_arch = "wasm32")]
pub fn council_browser_rows(sql: &str) -> String {
    format!("SELECT entry.*,vis_text(entry.content) AS text,hex(entry.source_ref) AS ref_hex,
        (SELECT coalesce(json_group_array(json_object('session_id',recipient_sid,'state',state,'reply_entry_id',reply_entry_id)),'[]')
         FROM (SELECT * FROM council_ping WHERE entry_id=entry.id ORDER BY recipient_sid)) AS replies_json
        FROM ({sql}) entry")
}

#[cfg(target_arch = "wasm32")]
pub fn council_browser_add() -> String {
    COUNCIL_ADD.replace("?5,?6,?7,?8,?9,?10", "unhex(?5),?6,?7,(SELECT entry_id FROM council_ping WHERE entry_id=?8 AND recipient_sid=?2 AND reply_entry_id IS NULL),?9,unhex(?10)")
}

pub const AGENT_INFO: &str = "SELECT * FROM session_agent WHERE session_id=?1";
pub const AGENT_LIST: &str = "SELECT * FROM session_agent WHERE ?1 IS NULL OR leader_id=?1 ORDER BY created_at,ordinal,session_id";
pub const AGENT_EXTEND: &str = "UPDATE session_agent SET iteration_budget=iteration_budget+?2 WHERE session_id=?1 AND iteration_budget<=9223372036854775807-?2";
pub const AGENT_WORKSPACE: &str = "INSERT INTO workspace(id,repo_id,root,created_at)
    SELECT ?2,w.repo_id,w.root,?3 FROM workspace w JOIN session_state st ON st.workspace_id=w.id WHERE st.id=(SELECT id FROM session_state WHERE session_soul_id=?1 ORDER BY version DESC LIMIT 1)";
pub const AGENT_SOUL: &str = "INSERT INTO session_soul(id,channel,runtime_id,runtime_artifact_digest,owner_id,created_at,claimed_at,project_id,group_id,project_position,parent_state_id,forked_from_session_id,forked_from_turn_id,llm_pref_provider,llm_pref_model)
    SELECT ?2,s.channel,s.runtime_id,s.runtime_artifact_digest,s.owner_id,?3,?3,s.project_id,s.group_id,
    coalesce((SELECT max(project_position)+1 FROM session_soul WHERE project_id=s.project_id),0),st.id,s.id,?4,?5,?6
    FROM session_soul s JOIN session_state st ON st.id=(SELECT id FROM session_state WHERE session_soul_id=s.id ORDER BY version DESC LIMIT 1) WHERE s.id=?1";
pub const AGENT_ADD: &str = "INSERT INTO session_agent(session_id,parent_id,leader_id,team_id,task,role,title,status,depth,iteration_budget,inherited_turns,allowed_models,fallback_model,files,spawn_key,spawn_fingerprint,checkpoint,created_at,ordinal,after)
    VALUES(?1,?2,?2,?3,?4,?5,?6,?7,1,?8,?9,?10,?11,?12,?13,?14,?15,?16,
    coalesce((SELECT max(ordinal)+1 FROM session_agent WHERE parent_id=?2),1),?17)";
pub const AGENT_TIMELINE: &str = "SELECT q.id AS turn_id,q.created_at,t.id AS state_id FROM session_soul s JOIN session_state st ON st.session_soul_id=s.id JOIN session_turn_soul q ON q.session_state_id=st.id JOIN session_turn_state t ON t.id=(SELECT id FROM session_turn_state WHERE session_turn_soul_id=q.id ORDER BY version DESC LIMIT 1) WHERE s.id=?1 AND q.created_at>=?2 ORDER BY q.position,q.created_at";
pub const AGENT_TIMELINE_STEPS: &str = "SELECT i.created_at,i.finished_at,vis_text(i.llm_assistant_prose) AS note,i.council_publications FROM session_turn_iteration i WHERE i.session_turn_state_id=?1 ORDER BY i.position";
pub const AGENT_ANSWER: &str = "SELECT vis_text(t.content_json) AS answer FROM session_state st JOIN session_turn_soul q ON q.session_state_id=st.id JOIN session_turn_state t ON t.session_turn_soul_id=q.id WHERE st.session_soul_id=?1 AND q.position>?2 ORDER BY st.version DESC,q.position DESC,t.version DESC LIMIT 1";

#[cfg(target_arch = "wasm32")]
pub const AGENT_CLAIM: &str = "UPDATE session_agent SET iterations_used=iterations_used+1,status='running',claimed_at=?2,started_at=coalesce(started_at,?2)
    WHERE session_id=?1 AND status IN ('queued','running') AND iterations_used<iteration_budget RETURNING session_id";
#[cfg(target_arch = "wasm32")]
pub const AGENT_RESUME: &str = "UPDATE session_agent SET status='queued',resumed_turns=?2,resumed_at=?3,
    runs=json_insert(coalesce(runs,'[]'),'$[#]',json_object('start',coalesce(started_at,resumed_at,created_at),'end',finished_at,'status',status,'outcome',outcome)),
    started_at=NULL,finished_at=NULL,result=NULL,outcome=NULL WHERE session_id=?1 AND status IN ('completed','failed','cancelled','budget_limited') AND iterations_used<iteration_budget";
#[cfg(target_arch = "wasm32")]
pub const AGENT_PATCH: &str = "UPDATE session_agent SET status=coalesce(?2,status),result=CASE WHEN ?3 THEN ?4 ELSE result END,outcome=CASE WHEN ?5 THEN ?6 ELSE outcome END,
    files=CASE WHEN ?7 THEN json_set(coalesce(?8,'{}'),'$.spawn_files',coalesce(files -> '$.spawn_files',json(files),'null')) ELSE files END,
    finished_at=CASE WHEN ?2 IN ('completed','failed','cancelled','budget_limited','blocked') THEN coalesce(finished_at,?9) ELSE finished_at END WHERE session_id=?1";
pub const AGENT_SPAWN_KEY: &str = "SELECT * FROM session_agent WHERE parent_id=?1 AND spawn_key=?2";
#[cfg(target_arch = "wasm32")]
pub const AGENT_CHECKPOINT_HEX: &str =
    "SELECT hex(checkpoint) AS ref_hex FROM session_agent WHERE session_id=?1";
#[cfg(target_arch = "wasm32")]
pub const AGENT_PUBLICATIONS_HEX: &str = "SELECT hex(council_publications) AS ref_hex FROM session_turn_iteration WHERE session_turn_state_id=?1 ORDER BY position";

pub const NEXT_TASK_NUMBER: &str = "UPDATE session_soul SET host_task_number=max(host_task_number+1,?2) WHERE id=?1 RETURNING host_task_number";

/// Descendants of every root in the JSON array, including the roots.
pub(crate) const SESSION_DELETE_SCOPE: &str = "WITH RECURSIVE tree(id) AS (
    SELECT s.id FROM session_soul s JOIN json_each(?1) root ON root.value=s.id UNION
    SELECT s.id FROM tree t JOIN session_state st ON st.session_soul_id=t.id
    JOIN session_soul s ON s.parent_state_id=st.id) SELECT id FROM tree";
