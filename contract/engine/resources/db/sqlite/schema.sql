-- Vis SQLite schema. Install only in an empty store.

CREATE TABLE owner (
  id           TEXT PRIMARY KEY NOT NULL,
  name         TEXT NOT NULL CHECK (trim(name) <> ''),
  created_at   INTEGER NOT NULL
);

-- The single implicit owner every session belongs to until real accounts land.
-- created_at = 0 marks it as the schema-seeded default.
INSERT INTO owner (id, name, created_at) VALUES ('local', 'local', 0);

-- =============================================================================
-- project — the CROSS-CHANNEL "what belongs together" axis. A project OWNS its
-- member sessions (the TUI calls them TABS), ordered by
-- session_soul.project_position. `root` binds a project to a directory: the
-- sessions with that session root belong to the project. No channel column:
-- every channel sees the same projects.
--
-- `root` is the canonical absolute path of the directory. NULL = a LOOSE
-- project (made with the move-to-project picker), not tied to a directory. It
-- is the same directory as `session_root.root`. Callers store a canonical,
-- case-normalized path, so a directory never splits into two projects. The
-- CHECK forbids a blank binding that poses as "bound".
-- =============================================================================
CREATE TABLE project (
  id             TEXT PRIMARY KEY NOT NULL,
  owner_id       TEXT NOT NULL REFERENCES owner(id),
  name           TEXT NOT NULL CHECK (trim(name) <> ''),
  color          TEXT,                        -- optional TUI/web accent
  position       INTEGER NOT NULL DEFAULT 0,  -- manual ordering
  created_at     INTEGER NOT NULL,
  archived_at    INTEGER,                     -- soft-hide without deleting
  root           TEXT CHECK (root IS NULL OR trim(root) <> '')
);

CREATE INDEX idx_project_owner
  ON project(owner_id, position, created_at);

-- One project per (owner, root): partial-unique makes get-or-create
-- race-safe (a losing concurrent insert fails and the caller re-reads).
CREATE UNIQUE INDEX idx_project_owner_root
  ON project(owner_id, root)
  WHERE root IS NOT NULL;

-- =============================================================================
-- session_group — the human's own division of ONE project's sessions. A project
-- is the directory the work happens in; a group is the division a person made
-- inside it ("Release apps", "Gateway"), and it is also the Council boundary
-- its members publish in. Dropping the project drops its groups; the
-- conversations only lose the pointer (session_soul.group_id, SET NULL).
-- =============================================================================
CREATE TABLE session_group (
  id          TEXT PRIMARY KEY NOT NULL,
  project_id  TEXT NOT NULL REFERENCES project(id) ON DELETE CASCADE,
  name        TEXT NOT NULL CHECK (trim(name) <> ''),
  -- A palette TOKEN ('blue', 'amber', …), never a hex string: the TUI paints it
  -- on a 16/256-colour terminal and the app out of a theme, and both surfaces
  -- have to show the reader the SAME colour.
  color       TEXT NOT NULL CHECK (trim(color) <> ''),
  position    INTEGER NOT NULL DEFAULT 0,  -- manual order inside the project
  created_at  INTEGER NOT NULL,

  -- The human's ARCHIVE of a whole division, epoch ms; NULL = active. Archiving a
  -- group takes its sessions out of sight WITHOUT stamping them, so unarchiving it
  -- brings back exactly the set that was visible before.
  archived_at INTEGER
);

CREATE INDEX idx_session_group_project
  ON session_group(project_id, position, created_at);

-- A group is addressed by the name a human typed, so one name per project.
CREATE UNIQUE INDEX idx_session_group_project_name
  ON session_group(project_id, name);

-- =============================================================================
-- session_soul — pure identity.
-- =============================================================================
CREATE TABLE session_soul (
  id           TEXT PRIMARY KEY NOT NULL,
  channel      TEXT NOT NULL DEFAULT 'tui',
  runtime_id   TEXT NOT NULL DEFAULT 'python',
  external_id  TEXT,
  -- Managed subagents belong to the parent's captured state. Ordinary forks
  -- are independent leaders and leave this link NULL. Child sessions are
  -- discoverable through their team, not the top-level conversation list.
  parent_state_id   TEXT REFERENCES session_state(id) ON DELETE CASCADE,
  -- The session and the turn that a fork copied last. NULL when the session is not
  -- a fork. No foreign key: a fork keeps its origin after the source is deleted.
  forked_from_session_id TEXT,
  forked_from_turn_id    TEXT,
  -- Per-session model preference: the PROVIDER + MODEL this session routes
  -- through, set via the web picker or the TUI (Ctrl+T). Both NULL = router
  -- default.
  llm_pref_provider TEXT,
  llm_pref_model    TEXT,
  -- Explicit user-owned objective and its versioned lifecycle, independent of folds.
  goal              TEXT CHECK (goal IS NULL OR json_valid(goal)),
  created_at        INTEGER NOT NULL,
  host_task_number INTEGER NOT NULL DEFAULT 0,

  -- Adoption stamp. NULL = unclaimed warm-pool scaffolding (hidden from
  -- db-list-sessions); non-NULL = a real conversation (user-created or received
  -- its first turn). Direct resume by id stays unfiltered.
  claimed_at        INTEGER,

  -- Ownership tag.
  owner_id          TEXT REFERENCES owner(id),

  -- Exclusive project membership pointer. A soul
  -- is in 0..1 projects; deleting the project SCATTERS members back to loose
  -- (SET NULL), never cascade-deletes conversations.
  project_id        TEXT REFERENCES project(id) ON DELETE SET NULL,

  -- Manual order of this soul within its project (the movable TAB order, V7).
  -- Held gap-free & unique per project by idx_project_position.
  project_position  INTEGER NOT NULL DEFAULT 0,

  -- Exclusive membership of ONE group inside this soul's project (0..1 groups).
  -- Deleting the group SCATTERS its sessions back to ungrouped; deleting the
  -- conversations with it is a caller's explicit choice, never this FK's.
  group_id          TEXT REFERENCES session_group(id) ON DELETE SET NULL,

  -- The human's STAR, owned HERE and nowhere else: every client of this gateway
  -- reads one truth instead of each device keeping its own copy. A RANK, not a
  -- boolean — allocated MAX()+1 — so the pinned band has a total order that no
  -- wall-clock tie can break. The numbers are only ever compared, never shown,
  -- so the gaps unstarring leaves behind cost nothing. NULL = unstarred.
  favorite_rank     INTEGER,

  -- The human's ARCHIVE, owned HERE for the same reason the star above is: a
  -- session put out of sight keeps its whole conversation and has to be out of
  -- sight on every device, so ONE column answers the app, the TUI and the SDK.
  -- Epoch ms of the archiving; NULL = active. An archived session leaves the
  -- navigator list and turns READ-ONLY, while resume by id still finds it.
  archived_at       INTEGER,

  -- The program that created this session, as a JSON object. An extension that
  -- creates a session through its host gets {"kind":"extension","extension":
  -- name,"session_id":creator}. NULL = a person or an SDK client created it.
  origin            TEXT CHECK (origin IS NULL OR json_valid(origin)),
  -- The snapshot that a restore made this session from (#405), as a JSON object:
  -- {"session_id":source,"snapshot_sha256":digest}, plus "key" on the restored root.
  -- NULL = the session was not restored from a snapshot.
  imported_from     TEXT CHECK (imported_from IS NULL OR json_valid(imported_from)),
  -- Epoch ms when the person last chose a model or Auto. A session keeps the route of
  -- its newest turn only when that turn started after this choice. NULL = never chose.
  llm_pref_at       INTEGER,
  -- The account of the pinned provider, a Vis account UUID. NULL = the router
  -- picks the account.
  llm_pref_account  TEXT
);

-- Managed delegation metadata. Context is a model-message snapshot, never runtime handles.
CREATE TABLE session_agent (
  session_id       TEXT PRIMARY KEY NOT NULL REFERENCES session_soul(id) ON DELETE CASCADE,
  parent_id        TEXT NOT NULL REFERENCES session_soul(id) ON DELETE CASCADE,
  leader_id        TEXT NOT NULL REFERENCES session_soul(id) ON DELETE CASCADE,
  team_id          TEXT NOT NULL,
  task             TEXT NOT NULL CHECK (trim(task) <> ''),
  -- A label for people from the agents contract, for example research. It sets no limit.
  role             TEXT,
  -- A short one-line label for people from council.run. NULL = people see the child number.
  -- The agents contract owns its length, so this table does not repeat it.
  title            TEXT CHECK (title IS NULL OR trim(title) <> ''),
  -- waiting = a task in after did not end yet; blocked = a task in after did not complete.
  status           TEXT NOT NULL DEFAULT 'queued'
                   CHECK (status IN ('waiting', 'queued', 'running', 'completed', 'failed', 'cancelled',
                                     'budget_limited', 'blocked')),
  depth            INTEGER NOT NULL CHECK (depth BETWEEN 1 AND 2),
  iteration_budget INTEGER NOT NULL DEFAULT 64 CHECK (iteration_budget >= 1),
  iterations_used  INTEGER NOT NULL DEFAULT 0 CHECK (iterations_used >= 0),
  inherited_turns  INTEGER NOT NULL,
  -- Subagent file grant: {"write", "read_only", "deny"} rules, also for future files.
  files            TEXT CHECK (files IS NULL OR json_valid(files)),
  spawn_key        TEXT NOT NULL,
  spawn_fingerprint TEXT NOT NULL,
  checkpoint       TEXT NOT NULL,
  created_at       INTEGER NOT NULL,
  -- council.resume: the turn count before the follow-up task, and when it started.
  resumed_turns    INTEGER NOT NULL DEFAULT 0 CHECK (resumed_turns >= 0),
  resumed_at       INTEGER,
  -- The one-line result of the current task: from council.result or the answer's first line.
  result           TEXT,
  -- The outcome of a verify child from council.result. NULL = the child gave none.
  outcome          TEXT CHECK (outcome IS NULL OR outcome IN ('passed', 'failed')),
  -- When the current task ended. NULL = the task runs or never ended.
  finished_at      INTEGER,
  -- The task number under the parent: 1 shows as task id a1. NULL = a child from before task ids.
  ordinal          INTEGER CHECK (ordinal IS NULL OR ordinal >= 1),
  -- The ordinals of the sibling tasks that must complete before this task starts, as a JSON array.
  after            TEXT CHECK (after IS NULL OR json_valid(after)),
  -- The earlier tasks, oldest first, as a JSON array of {start, end, status, outcome}. A resume
  -- adds the task that ended before it, so a failed task stays visible. NULL = no earlier task.
  runs             TEXT CHECK (runs IS NULL OR json_valid(runs)),
  -- The time in ms of the tasks that ended. The write that ends a task adds its time, so a reader
  -- adds only the time of a task that runs.
  worked_ms        INTEGER NOT NULL DEFAULT 0 CHECK (worked_ms >= 0),
  -- The leader turns in which the agent worked, oldest first, as a JSON array of turn ids: the
  -- turn that started it, then the turn of each follow-up task. NULL = only team_id.
  turn_ids         TEXT CHECK (turn_ids IS NULL OR json_valid(turn_ids)),
  -- When the agent last started a model iteration. The task of an agent that a dead process
  -- left ends at this time, so the time without a process is not work.
  claimed_at       INTEGER,
  -- When the current task started its first model iteration. The time of a task is from this
  -- time to its end, so the time in the queue is not work. NULL = the task did not start.
  started_at       INTEGER,
  UNIQUE (parent_id, spawn_key),
  CHECK (session_id <> parent_id AND session_id <> leader_id)
);

-- The clock of each team: the agents that worked in one turn of a leader. The write of an agent
-- row stores it in the same transaction, so no reader adds
-- the tasks of the agents again.
CREATE TABLE session_team (
  leader_id  TEXT NOT NULL REFERENCES session_soul(id) ON DELETE CASCADE,
  turn_id    TEXT NOT NULL,
  -- The time in ms in which at least one agent of the team worked, without the time since
  -- busy_started_at.
  worked_ms  INTEGER NOT NULL DEFAULT 0 CHECK (worked_ms >= 0),
  -- The start of the work that still continues. NULL = no agent of the team works.
  busy_started_at INTEGER,
  PRIMARY KEY (leader_id, turn_id)
);

CREATE INDEX idx_session_agent_team ON session_agent(team_id, created_at);
CREATE INDEX idx_session_agent_parent ON session_agent(parent_id, created_at);
CREATE INDEX idx_session_agent_leader_status ON session_agent(leader_id, status);
CREATE UNIQUE INDEX idx_session_agent_ordinal ON session_agent(parent_id, ordinal)
  WHERE ordinal IS NOT NULL;

CREATE INDEX idx_session_soul_parent ON session_soul(parent_state_id)
  WHERE parent_state_id IS NOT NULL;

CREATE INDEX idx_session_soul_channel_created
  ON session_soul(channel, created_at DESC);

CREATE UNIQUE INDEX idx_session_soul_channel_external
  ON session_soul(channel, external_id)
  WHERE external_id IS NOT NULL;

-- Claimed-only listing hot path.
CREATE INDEX idx_session_soul_claimed
  ON session_soul(channel, claimed_at, created_at DESC)
  WHERE claimed_at IS NOT NULL;

CREATE INDEX idx_session_soul_owner ON session_soul(owner_id);

-- Direct `:latest` lookup is newest identity, independent of channel/claim state.
CREATE INDEX idx_session_soul_created
  ON session_soul(created_at DESC);

-- One slot per (project, position), forever — position integrity is structural,
-- not application convention. The reorder fn parks members in negative
-- temp slots first so a row-by-row renumber never transiently collides.
CREATE UNIQUE INDEX idx_project_position
  ON session_soul(project_id, project_position)
  WHERE project_id IS NOT NULL;

-- Starred souls only. The next star's rank is MAX(favorite_rank)+1, which this
-- partial index answers with one lookup instead of a scan of every session.
CREATE INDEX idx_session_soul_favorite ON session_soul(favorite_rank)
  WHERE favorite_rank IS NOT NULL;

-- A group is a SHELF: every surface paints it whole, however deep its rows sit,
-- so one group's members are read by group id. Without this index that read is a
-- scan of every session in the store, paid again for every group.
CREATE INDEX idx_session_soul_group ON session_soul(group_id, created_at DESC)
  WHERE group_id IS NOT NULL;

-- Cross-channel session list: its predicates match this partial index exactly,
-- and its order avoids a transient sort of every claimed top-level session.
CREATE INDEX idx_session_soul_list_order
  ON session_soul(project_position ASC, created_at DESC)
  WHERE claimed_at IS NOT NULL AND parent_state_id IS NULL;

-- =============================================================================
-- session_read_mark — how far a reader has read one conversation. "NEW" is the
-- gateway's own fact, like the star above: every surface reads one truth instead
-- of each device keeping a private watermark and disagreeing about a session it
-- never happened to list. `seen_answers` is the `answer_count` this reader has
-- already been shown; the row is written the FIRST time the gateway answers that
-- session to that reader, so a conversation nobody has met yet reads as read,
-- and one that has answered since is unread — however deep in the fleet it sits.
-- One row per (reader, session), and the primary key IS the lookup: a listing
-- reads a reader's whole set of watermarks in one indexed pass.
-- =============================================================================
CREATE TABLE session_read_mark (
  -- The human whose reading position this is. A gateway serves ONE owner today
  -- ('local', the way `project.owner_id` does), and naming the reader keeps a
  -- store that later serves more than one honest.
  reader_id    TEXT NOT NULL,
  session_id   TEXT NOT NULL REFERENCES session_soul(id) ON DELETE CASCADE,
  seen_answers INTEGER NOT NULL DEFAULT 0 CHECK (seen_answers >= 0),
  seen_at      INTEGER NOT NULL,
  PRIMARY KEY (reader_id, session_id)
);

-- The FK's own side: dropping a conversation drops its marks without a scan.
CREATE INDEX idx_session_read_mark_session ON session_read_mark(session_id);

-- =============================================================================
-- session_root — the directory a session state works in. One row = one
-- session state (1:1). A root change adds a row; the older rows stay.
-- =============================================================================
CREATE TABLE session_root (
  id                   TEXT PRIMARY KEY NOT NULL,
  root                 TEXT NOT NULL,     -- the real cwd of the session
  created_at           INTEGER NOT NULL
);

-- =============================================================================
-- session_state — forkable mutable snapshot. Pinned 1:1 to a session root.
-- =============================================================================
CREATE TABLE session_state (
  id                    TEXT PRIMARY KEY NOT NULL,
  session_soul_id       TEXT NOT NULL
                        REFERENCES session_soul(id) ON DELETE CASCADE,
  parent_state_id       TEXT
                        REFERENCES session_state(id) ON DELETE CASCADE,
  root_id               TEXT NOT NULL
                        REFERENCES session_root(id) ON DELETE RESTRICT,
  title                 TEXT,
  version               INTEGER NOT NULL CHECK (version >= 0),
  llm_root_provider     TEXT,
  llm_root_model        TEXT,
  prompt_cache_state    TEXT,  -- JSON: one latest exact provider-prefix checkpoint
  prompt_cache_expires_at INTEGER,
  created_at            INTEGER NOT NULL,

  UNIQUE (session_soul_id, version)
);

-- Each session root pins to exactly one session_state (1:1 invariant).
CREATE UNIQUE INDEX uq_session_state_root
  ON session_state(root_id);

CREATE INDEX idx_session_state_prompt_cache_expiry
  ON session_state(prompt_cache_expires_at) WHERE prompt_cache_state IS NOT NULL;

CREATE INDEX idx_session_state_parent
  ON session_state(parent_state_id);

CREATE INDEX idx_session_state_summary
  ON session_state(id, session_soul_id);

-- =============================================================================
-- session_turn_soul — immutable identity of a user request, branch-local.
-- =============================================================================
CREATE TABLE session_turn_soul (
  id                     TEXT PRIMARY KEY NOT NULL,
  session_state_id       TEXT NOT NULL
                         REFERENCES session_state(id) ON DELETE CASCADE,
  position               INTEGER NOT NULL CHECK (position >= 1),
  user_request           TEXT,
  request_kind           TEXT NOT NULL DEFAULT 'user'
                         CHECK (request_kind IN ('user', 'council')),
  council_entry_id       INTEGER REFERENCES council_entry(id),
  created_at             INTEGER NOT NULL,
  -- The request as the person wrote it, with each paste folded. NULL when it is
  -- the same as user_request. Last, so the upgrade from generation 31 adds it.
  display_request        TEXT,

  CHECK ((request_kind = 'council' AND council_entry_id IS NOT NULL)
      OR (request_kind = 'user' AND council_entry_id IS NULL)),
  UNIQUE (session_state_id, position)
);

-- =============================================================================
-- session_turn_council_entry — the later Council entries of one Council turn.
-- Entries that come together start one turn. session_turn_soul.council_entry_id
-- is the first entry; these rows are the others, in arrival order. The rows are
-- written before their turn in the same transaction, so the request index of the
-- turn sees all of them: the foreign key to the turn is deferred.
-- =============================================================================
CREATE TABLE session_turn_council_entry (
  session_turn_soul_id   TEXT NOT NULL
                         REFERENCES session_turn_soul(id) ON DELETE CASCADE
                         DEFERRABLE INITIALLY DEFERRED,
  position               INTEGER NOT NULL CHECK (position >= 2),
  council_entry_id       INTEGER NOT NULL REFERENCES council_entry(id),
  PRIMARY KEY (session_turn_soul_id, position)
);

-- The usage rollup chooses the newest completed model for each session.
CREATE INDEX idx_session_turn_soul_state_created
  ON session_turn_soul(session_state_id, created_at DESC);

CREATE INDEX idx_session_turn_soul_summary
  ON session_turn_soul(id, session_state_id, request_kind, created_at, position);

CREATE TRIGGER trg_session_turn_soul_position_ai
BEFORE INSERT ON session_turn_soul
BEGIN
  SELECT CASE
    WHEN NOT EXISTS (
           SELECT 1 FROM session_turn_soul s
           WHERE s.session_state_id = NEW.session_state_id)
         AND NEW.position <> 1
    THEN RAISE(ABORT, 'first session_turn_soul position must be 1')
  END;

  SELECT CASE
    WHEN EXISTS (
           SELECT 1 FROM session_turn_soul s
           WHERE s.session_state_id = NEW.session_state_id)
         AND NEW.position <> (
           SELECT max(s.position) + 1 FROM session_turn_soul s
           WHERE s.session_state_id = NEW.session_state_id)
    THEN RAISE(ABORT, 'session_turn_soul position must increment by 1')
  END;
END;

CREATE TRIGGER trg_session_turn_soul_position_au
BEFORE UPDATE ON session_turn_soul
BEGIN
  SELECT CASE
    WHEN NEW.session_state_id <> OLD.session_state_id OR NEW.position <> OLD.position
    THEN RAISE(ABORT, 'session_turn_soul state/position are immutable')
  END;
END;

-- =============================================================================
-- session_turn_state — one run of session_turn_soul. Retry = new version.
-- =============================================================================
CREATE TABLE session_turn_state (
  id                           TEXT PRIMARY KEY NOT NULL,
  session_turn_soul_id                TEXT NOT NULL
                               REFERENCES session_turn_soul(id) ON DELETE CASCADE,
  forked_from_session_turn_state_id   TEXT
                               REFERENCES session_turn_state(id) ON DELETE SET NULL,
  version                      INTEGER NOT NULL CHECK (version >= 0),
  llm_root_provider            TEXT,
  llm_root_model               TEXT,
  status                       TEXT NOT NULL
                               CHECK (status IN ('running', 'done', 'error', 'interrupted')),
  iteration_count              INTEGER NOT NULL DEFAULT 0 CHECK (iteration_count >= 0),
  duration_ms                  INTEGER NOT NULL DEFAULT 0 CHECK (duration_ms >= 0),
  -- Canonical token shape. input_tokens is ALWAYS TOTAL; the detail columns are
  -- SUBSETS: input_regular + input_cache_write + input_cache_read = input_tokens.
  input_tokens                 INTEGER NOT NULL DEFAULT 0 CHECK (input_tokens >= 0),
  input_regular_tokens         INTEGER NOT NULL DEFAULT 0 CHECK (input_regular_tokens >= 0),
  input_cache_write_tokens     INTEGER NOT NULL DEFAULT 0 CHECK (input_cache_write_tokens >= 0),
  input_cache_read_tokens      INTEGER NOT NULL DEFAULT 0 CHECK (input_cache_read_tokens >= 0),
  output_tokens                INTEGER NOT NULL DEFAULT 0 CHECK (output_tokens >= 0),
  output_reasoning_tokens      INTEGER NOT NULL DEFAULT 0 CHECK (output_reasoning_tokens >= 0),
  total_cost_usd               REAL NOT NULL DEFAULT 0 CHECK (total_cost_usd >= 0),
  content_json                 TEXT,
  -- Per-turn final outcome, derived at turn end.
  prior_outcome                TEXT
                               CHECK (prior_outcome IS NULL OR
                                      prior_outcome IN ('complete', 'cancelled', 'error')),

  -- JSON-encoded STRUCTURED terminal error for a status='error' turn. NULL for
  -- a successful turn.
  error                        TEXT,

  created_at                   INTEGER NOT NULL,

  -- Each NULL fact inherits from the active branch.
  fold_revision                INTEGER CHECK (fold_revision >= 0),
  pressure_measurement         TEXT,
  pressure_stale               INTEGER CHECK (pressure_stale IN (0, 1)),
  image_reinspections          TEXT,
  fact_branch                  TEXT,
  fact_position                INTEGER,
  -- Vis account UUID of the route; NULL = the primary account of llm_root_provider.
  llm_root_account             TEXT,

  UNIQUE (session_turn_soul_id, version)
);

CREATE INDEX idx_session_turn_state_forked_from
  ON session_turn_state(forked_from_session_turn_state_id);

CREATE INDEX idx_session_turn_state_summary
  ON session_turn_state(session_turn_soul_id, version, status, id);

-- Admission reads only the running attempts, not each attempt of the session.
CREATE INDEX idx_session_turn_state_running
  ON session_turn_state(session_turn_soul_id, version)
  WHERE status = 'running';

-- BEGIN FOLD EVENTS
CREATE TABLE IF NOT EXISTS session_fold_event (
  id        INTEGER PRIMARY KEY AUTOINCREMENT,
  state_id  TEXT NOT NULL REFERENCES session_turn_state(id) ON DELETE CASCADE,
  removed   TEXT NOT NULL,
  added     TEXT NOT NULL,
  result_count INTEGER NOT NULL
);
CREATE INDEX IF NOT EXISTS idx_fold_event_state ON session_fold_event(state_id, id);
-- The fold cache uses the event id to identify its contents.
CREATE TRIGGER IF NOT EXISTS trg_fold_event_immutable
BEFORE UPDATE ON session_fold_event
BEGIN
  SELECT RAISE(ABORT, 'fold events are immutable');
END;
-- END FOLD EVENTS

-- BEGIN TURN FACT INDEXES
-- A fork copies the run, including its old index keys. Take them from the new turn.
CREATE TRIGGER IF NOT EXISTS trg_turn_fact_ai
AFTER INSERT ON session_turn_state
WHEN NEW.fold_revision IS NOT NULL
  OR NEW.pressure_measurement IS NOT NULL OR NEW.pressure_stale IS NOT NULL
  OR NEW.image_reinspections IS NOT NULL
BEGIN
  UPDATE session_turn_state SET (fact_branch, fact_position) = (
    SELECT session_state_id, position FROM session_turn_soul WHERE id = NEW.session_turn_soul_id
  ) WHERE rowid = NEW.rowid;
END;

-- The turn's branch and position are immutable. Fill the keys once on the first fact.
CREATE TRIGGER IF NOT EXISTS trg_turn_fact_au
AFTER UPDATE OF session_turn_soul_id, fold_revision,
                pressure_measurement, pressure_stale, image_reinspections ON session_turn_state
WHEN NEW.fact_branch IS NULL OR NEW.session_turn_soul_id <> OLD.session_turn_soul_id
BEGIN
  UPDATE session_turn_state SET (fact_branch, fact_position) = (
    SELECT session_state_id, position FROM session_turn_soul WHERE id = NEW.session_turn_soul_id
  ) WHERE rowid = NEW.rowid;
END;

CREATE INDEX IF NOT EXISTS idx_turn_fact_fold_revision
  ON session_turn_state(fact_branch, fact_position, version)
  WHERE fact_branch IS NOT NULL AND fold_revision IS NOT NULL;
CREATE INDEX IF NOT EXISTS idx_turn_fact_pressure_measurement
  ON session_turn_state(fact_branch, fact_position, version)
  WHERE fact_branch IS NOT NULL AND pressure_measurement IS NOT NULL;
CREATE INDEX IF NOT EXISTS idx_turn_fact_pressure_stale
  ON session_turn_state(fact_branch, fact_position, version)
  WHERE fact_branch IS NOT NULL AND pressure_stale IS NOT NULL;
CREATE INDEX IF NOT EXISTS idx_turn_fact_image_reinspections
  ON session_turn_state(fact_branch, fact_position, version)
  WHERE fact_branch IS NOT NULL AND image_reinspections IS NOT NULL;
-- END TURN FACT INDEXES

-- =============================================================================
-- session_turn_iteration — one LLM round-trip within a session_turn_state.
-- =============================================================================
CREATE TABLE session_turn_iteration (
  id                              TEXT PRIMARY KEY NOT NULL,
  session_turn_state_id                  TEXT NOT NULL
                                  REFERENCES session_turn_state(id) ON DELETE CASCADE,
  position                        INTEGER NOT NULL CHECK (position >= 1),

  status                          TEXT NOT NULL
                                  CHECK (status IN ('running', 'done', 'error', 'interrupted')),

  llm_selected_provider           TEXT,
  llm_selected_model              TEXT,
  llm_actual_provider             TEXT,
  llm_actual_model                TEXT,
  is_llm_fallback                    INTEGER NOT NULL DEFAULT 0
                                  CHECK (is_llm_fallback IN (0, 1)),

  llm_full_duration_ms            INTEGER CHECK (
                                    llm_full_duration_ms IS NULL OR llm_full_duration_ms >= 0
                                  ),
  -- Request-aligned context budget and text estimates; never prompt contents.
  request_health                 TEXT,
  council_publications           TEXT,
  -- Queued user messages delivered into this iteration (send now); text and
  -- attachment metadata only, never image bytes.
  user_input                     TEXT,
  llm_thinking                    TEXT,
  -- Human-readable text for transcript search.
  llm_assistant_prose             TEXT,
  is_llm_returned_empty_code         INTEGER NOT NULL DEFAULT 0
                                  CHECK (is_llm_returned_empty_code IN (0, 1)),

  -- Canonical per-iteration token shape (NULL when the response surfaced no
  -- usage). input_tokens is TOTAL; detail columns are subsets; cost is
  -- provider-estimated USD at write time.
  input_tokens                    INTEGER CHECK (
                                    input_tokens IS NULL OR input_tokens >= 0
                                  ),
  input_regular_tokens            INTEGER CHECK (
                                    input_regular_tokens IS NULL OR input_regular_tokens >= 0
                                  ),
  input_cache_write_tokens        INTEGER CHECK (
                                    input_cache_write_tokens IS NULL OR input_cache_write_tokens >= 0
                                  ),
  input_cache_read_tokens         INTEGER CHECK (
                                    input_cache_read_tokens IS NULL OR input_cache_read_tokens >= 0
                                  ),
  -- How much of THIS request the previous same-route request could have left in
  -- the provider cache: the whole prior input while it is still an exact prefix,
  -- the surviving share of it after a fold or a rewrite, 0 when nothing was
  -- recoverable. A miss is CLASSIFIED below, never dropped.
  prompt_cache_reusable_tokens   INTEGER CHECK (
                                    prompt_cache_reusable_tokens IS NULL OR
                                    prompt_cache_reusable_tokens >= 0
                                  ),
  -- Why that denominator is what it is: 'initial' first call on the route,
  -- 'append-only' the whole prior request is still a prefix, 'rewrite' only part
  -- of it survived, 'cache-context-changed' the provider prefix or namespace changed,
  -- 'expired' it survived but the provider had let it go.
  prompt_cache_continuity        TEXT CHECK (
                                    prompt_cache_continuity IS NULL OR
                                    prompt_cache_continuity IN
                                      ('initial', 'append-only', 'rewrite',
                                       'cache-context-changed', 'expired')
                                  ),
  output_tokens                   INTEGER CHECK (
                                    output_tokens IS NULL OR output_tokens >= 0
                                  ),
  output_reasoning_tokens         INTEGER CHECK (
                                    output_reasoning_tokens IS NULL OR output_reasoning_tokens >= 0
                                  ),
  cost_usd                        REAL    CHECK (
                                    cost_usd IS NULL OR cost_usd >= 0
                                  ),

  -- The python_execution program this iteration executed.
  code                            TEXT NOT NULL,

  -- Executed forms with stdout or an error. Plain JSON TEXT or a Zstandard
  -- frame in a BLOB; NULL on empty iterations.
  tool_calls                      TEXT,
  -- Counts from tool_calls, written with it. NULL on a row from an earlier Vis:
  -- a reader counts the BLOB and writes the counts back. No CHECK: an open adds
  -- these columns to an old store, and SQLite then tests a CHECK on every row
  -- (66 s on a 4.3 GB table) before the store opens.
  tool_call_count                 INTEGER NOT NULL DEFAULT 0,
  tool_failure_count              INTEGER NOT NULL DEFAULT 0,
  fold_count                      INTEGER NOT NULL DEFAULT 0,
  -- Sandbox eval wall time for this iteration's block.
  eval_duration_ms                INTEGER CHECK (
                                    eval_duration_ms IS NULL OR eval_duration_ms >= 0
                                  ),

  created_at                      INTEGER NOT NULL,
  finished_at                     INTEGER,

  UNIQUE (session_turn_state_id, position)
);

CREATE INDEX idx_session_turn_iteration_session_turn_state_created
  ON session_turn_iteration(session_turn_state_id, created_at);

CREATE TRIGGER trg_session_turn_iteration_position_ai
BEFORE INSERT ON session_turn_iteration
BEGIN
  SELECT CASE
    WHEN NOT EXISTS (
           SELECT 1 FROM session_turn_iteration i
           WHERE i.session_turn_state_id = NEW.session_turn_state_id)
         AND NEW.position <> 1
    THEN RAISE(ABORT, 'first session_turn_iteration position must be 1')
  END;

  SELECT CASE
    WHEN EXISTS (
           SELECT 1 FROM session_turn_iteration i
           WHERE i.session_turn_state_id = NEW.session_turn_state_id)
         AND NEW.position <> (
           SELECT max(i.position) + 1 FROM session_turn_iteration i
           WHERE i.session_turn_state_id = NEW.session_turn_state_id)
    THEN RAISE(ABORT, 'session_turn_iteration position must increment by 1')
  END;
END;

CREATE TRIGGER trg_session_turn_iteration_position_au
BEFORE UPDATE ON session_turn_iteration
BEGIN
  SELECT CASE
    WHEN NEW.session_turn_state_id <> OLD.session_turn_state_id OR NEW.position <> OLD.position
    THEN RAISE(ABORT, 'session_turn_iteration turn-state/position are immutable')
  END;
END;

-- Begin request health retention.
-- NULL last_rowid means the one-time sweep has finished.
CREATE TABLE IF NOT EXISTS request_health_sweep (
  id INTEGER PRIMARY KEY CHECK (id = 1),
  last_rowid INTEGER
);

-- Enforce the same retention for appends, forks, and snapshot restores.
CREATE TRIGGER trg_request_health_retention
AFTER INSERT ON session_turn_iteration
WHEN NEW.input_tokens > 0 OR NEW.request_health IS NOT NULL
BEGIN
  UPDATE session_turn_iteration
  SET request_health = CASE WHEN json_valid(request_health) THEN
    NULLIF(json_patch('{}', json_object(
      'cache-warms', CASE WHEN json_array_length(request_health, '$."cache-warms"') > 0 THEN json_extract(request_health, '$."cache-warms"') END,
      'fold_events', CASE WHEN json_array_length(request_health, '$.fold_events') > 0 THEN json_extract(request_health, '$.fold_events') END
    )), '{}') ELSE request_health END
  WHERE rowid = CASE WHEN NEW.input_tokens > 0 THEN (
    SELECT rowid FROM session_turn_iteration
    WHERE session_turn_state_id = NEW.session_turn_state_id
      AND position < NEW.position AND input_tokens > 0
    ORDER BY position DESC LIMIT 1
  ) ELSE NEW.rowid END
  AND request_health IS NOT NULL;
END;
-- End request health retention.

-- One revision per changed turn state. Row -1 supplies the initial revision of
-- older states, and changes if the store repairs these triggers. No backfill.
CREATE TABLE session_turn_replay_revision (
  id INTEGER PRIMARY KEY,
  turn_state_id TEXT UNIQUE REFERENCES session_turn_state(id) ON DELETE CASCADE,
  revision TEXT NOT NULL
);

INSERT INTO session_turn_replay_revision (id, revision) VALUES (-1, hex(randomblob(16)));

CREATE TRIGGER trg_session_turn_replay_revision_insert
AFTER INSERT ON session_turn_iteration
BEGIN
  INSERT INTO session_turn_replay_revision (turn_state_id, revision) VALUES (NEW.session_turn_state_id, hex(randomblob(16)))
  ON CONFLICT(turn_state_id) DO UPDATE SET revision = excluded.revision;
END;

CREATE TRIGGER trg_session_turn_replay_revision_delete
AFTER DELETE ON session_turn_iteration
BEGIN
  INSERT INTO session_turn_replay_revision (turn_state_id, revision)
  SELECT OLD.session_turn_state_id, hex(randomblob(16))
  WHERE EXISTS (SELECT 1 FROM session_turn_state WHERE id = OLD.session_turn_state_id)
  ON CONFLICT(turn_state_id) DO UPDATE SET revision = excluded.revision;
END;

-- Each distinct root list of request health, stored once. Request health names it by digest.
CREATE TABLE request_roots (
  digest TEXT PRIMARY KEY NOT NULL,
  roots TEXT NOT NULL
);

-- BEGIN TURN STATS
-- Turn counts and reply times for the session lists, across all states of a soul.
CREATE TABLE session_turn_stats (
  session_soul_id TEXT PRIMARY KEY NOT NULL REFERENCES session_soul(id) ON DELETE CASCADE,
  turn_count INTEGER NOT NULL DEFAULT 0,
  answer_count INTEGER NOT NULL DEFAULT 0,
  last_status TEXT,
  latest_turn_at INTEGER
);

-- Keep one row per turn. The indexes let us find a new head after a
-- deletion without reading the other turns.
CREATE TABLE session_turn_contribution (
  turn_id TEXT PRIMARY KEY NOT NULL REFERENCES session_turn_soul(id) ON DELETE CASCADE ON UPDATE CASCADE,
  session_soul_id TEXT NOT NULL,
  created_at INTEGER NOT NULL,
  position INTEGER NOT NULL,
  answer INTEGER NOT NULL,
  user_status TEXT,
  latest_turn_at INTEGER,
  measured_branch TEXT
) WITHOUT ROWID;

CREATE INDEX idx_session_turn_contribution_status
  ON session_turn_contribution(session_soul_id, created_at DESC, position DESC, turn_id)
  WHERE user_status IS NOT NULL;

CREATE INDEX idx_session_turn_contribution_time
  ON session_turn_contribution(session_soul_id, latest_turn_at DESC)
  WHERE latest_turn_at IS NOT NULL;

-- BEGIN MEASUREMENT INDEXES
-- Skip unmeasured tails both between turns and within a single attempt.
CREATE INDEX idx_iteration_measured
  ON session_turn_iteration(session_turn_state_id, position) WHERE input_tokens > 0;
CREATE INDEX idx_turn_measured
  ON session_turn_contribution(measured_branch, position) WHERE measured_branch IS NOT NULL;

-- Only the newest attempt contributes. Running attempts can already have measurements.
CREATE VIEW session_turn_contribution_source AS
SELECT ts.id AS turn_id, ss.session_soul_id, ts.created_at, ts.position,
       CASE WHEN ts.request_kind = 'user'
             AND f.status IN ('done', 'error', 'interrupted') THEN 1 ELSE 0 END AS answer,
       CASE WHEN ts.request_kind = 'user' THEN f.status END AS user_status,
       CASE WHEN f.status <> 'running' THEN (
         SELECT MAX(i.created_at) FROM session_turn_iteration i WHERE i.session_turn_state_id = f.id
       ) END AS latest_turn_at,
       CASE WHEN EXISTS (
         SELECT 1 FROM session_turn_iteration i INDEXED BY idx_iteration_measured
         WHERE i.session_turn_state_id = f.id AND i.input_tokens > 0
       ) THEN ts.session_state_id END AS measured_branch
FROM session_turn_soul ts
JOIN session_state ss ON ss.id = ts.session_state_id
LEFT JOIN session_turn_state f ON f.id = (
  SELECT fs.id FROM session_turn_state fs
  WHERE fs.session_turn_soul_id = ts.id ORDER BY fs.version DESC LIMIT 1
);

-- An insert into the view asks SQLite to refresh one turn by primary key.
CREATE TRIGGER trg_session_turn_contribution_refresh
INSTEAD OF INSERT ON session_turn_contribution_source
BEGIN
  INSERT INTO session_turn_contribution
    (turn_id, session_soul_id, created_at, position, answer, user_status, latest_turn_at, measured_branch)
  SELECT turn_id, session_soul_id, created_at, position, answer, user_status, latest_turn_at, measured_branch
  FROM session_turn_contribution_source WHERE turn_id = NEW.turn_id
  ON CONFLICT(turn_id) DO UPDATE SET
    created_at = excluded.created_at, position = excluded.position, answer = excluded.answer,
    user_status = excluded.user_status, latest_turn_at = excluded.latest_turn_at,
    measured_branch = excluded.measured_branch
  WHERE created_at IS NOT excluded.created_at OR position IS NOT excluded.position
     OR answer IS NOT excluded.answer OR user_status IS NOT excluded.user_status
     OR latest_turn_at IS NOT excluded.latest_turn_at OR measured_branch IS NOT excluded.measured_branch;
END;

CREATE TRIGGER trg_session_turn_stats_turn_iteration_ai
AFTER INSERT ON session_turn_iteration
BEGIN
  INSERT INTO session_turn_contribution_source (turn_id)
  SELECT session_turn_soul_id FROM session_turn_state
  WHERE id = NEW.session_turn_state_id AND (status <> 'running' OR NEW.input_tokens > 0);
END;

CREATE TRIGGER trg_session_turn_stats_turn_iteration_ad
AFTER DELETE ON session_turn_iteration
BEGIN
  INSERT INTO session_turn_contribution_source (turn_id)
  SELECT session_turn_soul_id FROM session_turn_state
  WHERE id = OLD.session_turn_state_id AND (status <> 'running' OR OLD.input_tokens > 0);
END;

CREATE TRIGGER trg_session_turn_stats_turn_iteration_au
AFTER UPDATE OF created_at, input_tokens ON session_turn_iteration
WHEN OLD.created_at IS NOT NEW.created_at
  OR (coalesce(OLD.input_tokens, 0) > 0) <> (coalesce(NEW.input_tokens, 0) > 0)
BEGIN
  INSERT INTO session_turn_contribution_source (turn_id)
  SELECT session_turn_soul_id FROM session_turn_state
  WHERE id = NEW.session_turn_state_id AND (status <> 'running' OR OLD.input_tokens > 0 OR NEW.input_tokens > 0);
END;

CREATE TRIGGER trg_session_turn_contribution_au
AFTER UPDATE ON session_turn_contribution
WHEN OLD.session_soul_id = NEW.session_soul_id
  AND (OLD.created_at IS NOT NEW.created_at OR OLD.position IS NOT NEW.position
       OR OLD.answer IS NOT NEW.answer OR OLD.user_status IS NOT NEW.user_status
       OR OLD.latest_turn_at IS NOT NEW.latest_turn_at)
BEGIN
  UPDATE session_turn_stats SET answer_count = answer_count + NEW.answer - OLD.answer
  WHERE session_soul_id = NEW.session_soul_id;
END;

-- END MEASUREMENT INDEXES

-- Each change to the counts also refreshes the two heads. Count assignments
-- can leave the values unchanged: an iteration can change only the reply time.
CREATE TRIGGER trg_session_turn_stats_heads
AFTER UPDATE OF turn_count, answer_count ON session_turn_stats
BEGIN
  UPDATE session_turn_stats
  SET last_status = (
        SELECT user_status FROM session_turn_contribution
        WHERE session_soul_id = NEW.session_soul_id AND user_status IS NOT NULL
        ORDER BY created_at DESC, position DESC, turn_id LIMIT 1
      ),
      latest_turn_at = (
        SELECT latest_turn_at FROM session_turn_contribution
        WHERE session_soul_id = NEW.session_soul_id AND latest_turn_at IS NOT NULL
        ORDER BY latest_turn_at DESC LIMIT 1
      )
  WHERE session_soul_id = NEW.session_soul_id AND NEW.turn_count > 0;

  DELETE FROM session_turn_stats WHERE session_soul_id = NEW.session_soul_id AND NEW.turn_count = 0;
END;

CREATE TRIGGER trg_session_turn_contribution_ai
AFTER INSERT ON session_turn_contribution
BEGIN
  INSERT INTO session_turn_stats (session_soul_id) VALUES (NEW.session_soul_id)
  ON CONFLICT(session_soul_id) DO NOTHING;
  UPDATE session_turn_stats SET turn_count = turn_count + 1, answer_count = answer_count + NEW.answer
  WHERE session_soul_id = NEW.session_soul_id;
END;

CREATE TRIGGER trg_session_turn_contribution_ad
AFTER DELETE ON session_turn_contribution
BEGIN
  UPDATE session_turn_stats SET turn_count = turn_count - 1, answer_count = answer_count - OLD.answer
  WHERE session_soul_id = OLD.session_soul_id;
END;

CREATE TRIGGER trg_session_turn_contribution_move
AFTER UPDATE OF session_soul_id ON session_turn_contribution
WHEN OLD.session_soul_id <> NEW.session_soul_id
BEGIN
  UPDATE session_turn_stats SET turn_count = turn_count - 1, answer_count = answer_count - OLD.answer
  WHERE session_soul_id = OLD.session_soul_id;
  INSERT INTO session_turn_stats (session_soul_id) VALUES (NEW.session_soul_id)
  ON CONFLICT(session_soul_id) DO NOTHING;
  UPDATE session_turn_stats SET turn_count = turn_count + 1, answer_count = answer_count + NEW.answer
  WHERE session_soul_id = NEW.session_soul_id;
END;

CREATE TRIGGER trg_session_turn_stats_turn_soul_ai
AFTER INSERT ON session_turn_soul
BEGIN
  INSERT INTO session_turn_contribution_source (turn_id) VALUES (NEW.id);
END;

CREATE TRIGGER trg_session_turn_stats_turn_soul_au
AFTER UPDATE OF request_kind, created_at ON session_turn_soul
WHEN OLD.request_kind IS NOT NEW.request_kind OR OLD.created_at IS NOT NEW.created_at
BEGIN
  INSERT INTO session_turn_contribution_source (turn_id) VALUES (NEW.id);
END;

CREATE TRIGGER trg_session_turn_stats_turn_state_ai
AFTER INSERT ON session_turn_state
BEGIN
  INSERT INTO session_turn_contribution_source (turn_id) VALUES (NEW.session_turn_soul_id);
END;

CREATE TRIGGER trg_session_turn_stats_turn_state_ad
AFTER DELETE ON session_turn_state
BEGIN
  INSERT INTO session_turn_contribution_source (turn_id) VALUES (OLD.session_turn_soul_id);
END;

CREATE TRIGGER trg_session_turn_stats_turn_state_au
AFTER UPDATE OF status, version, session_turn_soul_id ON session_turn_state
WHEN OLD.status IS NOT NEW.status OR OLD.version IS NOT NEW.version OR OLD.session_turn_soul_id IS NOT NEW.session_turn_soul_id
BEGIN
  INSERT INTO session_turn_contribution_source (turn_id) VALUES (NEW.session_turn_soul_id);
  INSERT INTO session_turn_contribution_source (turn_id)
  SELECT OLD.session_turn_soul_id WHERE OLD.session_turn_soul_id <> NEW.session_turn_soul_id;
END;

-- A state move touches its own turns, not any other turns in either session.
CREATE TRIGGER trg_session_turn_stats_state_au
AFTER UPDATE OF session_soul_id ON session_state
WHEN OLD.session_soul_id <> NEW.session_soul_id
BEGIN
  UPDATE session_turn_contribution SET session_soul_id = NEW.session_soul_id
  WHERE turn_id IN (SELECT id FROM session_turn_soul WHERE session_state_id = NEW.id);
END;
-- END TURN STATS

-- Logs are not store data. Generation 29 moved the model routing trace from the
-- llm_routing_event table to the log files under logs/<date>/routing/.

-- =============================================================================
-- extension_aggregate — extension-owned durable sidecar state.
-- =============================================================================
CREATE TABLE extension_aggregate (
  id                          TEXT PRIMARY KEY NOT NULL,

  extension_id                TEXT NOT NULL CHECK (trim(extension_id) <> ''),
  aggregate_key               TEXT NOT NULL CHECK (trim(aggregate_key) <> ''), -- JSON
  kind                        TEXT NOT NULL CHECK (trim(kind) <> ''),          -- JSON

  index_data                  TEXT,            -- JSON query and index fields
  content                     TEXT,            -- JSON TEXT; parked model steps may use a Zstandard BLOB

  session_soul_id        TEXT
                              REFERENCES session_soul(id) ON DELETE CASCADE,
  session_state_id       TEXT
                              REFERENCES session_state(id) ON DELETE CASCADE,
  session_turn_state_id  TEXT
                              REFERENCES session_turn_state(id) ON DELETE CASCADE,
  session_turn_iteration_id                TEXT
                              REFERENCES session_turn_iteration(id) ON DELETE CASCADE,
  session_turn_iteration_block_index       INTEGER CHECK (
                                session_turn_iteration_block_index IS NULL OR session_turn_iteration_block_index >= 0
                              ),
  session_turn_iteration_block_id          TEXT CHECK (
                                session_turn_iteration_block_id IS NULL OR trim(session_turn_iteration_block_id) <> ''
                              ),

  -- Singleton dedupe key for upsert (SQLite treats NULLs in UNIQUE as distinct,
  -- which would otherwise defeat ON CONFLICT against the FK columns directly).
  scope_key                   TEXT GENERATED ALWAYS AS (
                                CASE
                                  WHEN session_turn_iteration_block_id IS NOT NULL
                                    THEN 'block-id:' || session_turn_iteration_block_id
                                  WHEN session_turn_iteration_id IS NOT NULL AND session_turn_iteration_block_index IS NOT NULL
                                    THEN 'block:' || session_turn_iteration_id || ':' || session_turn_iteration_block_index
                                  WHEN session_turn_iteration_id IS NOT NULL
                                    THEN 'session_turn_iteration:' || session_turn_iteration_id
                                  WHEN session_turn_state_id IS NOT NULL
                                    THEN 'turn-state:' || session_turn_state_id
                                  WHEN session_state_id IS NOT NULL
                                    THEN 'session-state:' || session_state_id
                                  WHEN session_soul_id IS NOT NULL
                                    THEN 'session-soul:' || session_soul_id
                                  ELSE 'global'
                                END
                              ) STORED NOT NULL,

  created_at                  INTEGER NOT NULL,
  updated_at                  INTEGER NOT NULL CHECK (updated_at >= created_at),

  CHECK ((session_turn_iteration_block_index IS NULL AND session_turn_iteration_block_id IS NULL)
         OR session_turn_iteration_id IS NOT NULL),
  UNIQUE (extension_id, aggregate_key, kind, scope_key)
);

CREATE INDEX idx_extension_aggregate_ext_kind_updated
  ON extension_aggregate(extension_id, kind, updated_at);

CREATE INDEX idx_extension_aggregate_session_soul
  ON extension_aggregate(session_soul_id)
  WHERE session_soul_id IS NOT NULL;

CREATE INDEX idx_extension_aggregate_session_state
  ON extension_aggregate(session_state_id)
  WHERE session_state_id IS NOT NULL;

CREATE INDEX idx_extension_aggregate_session_turn_state
  ON extension_aggregate(session_turn_state_id)
  WHERE session_turn_state_id IS NOT NULL;

CREATE INDEX idx_extension_aggregate_iteration
  ON extension_aggregate(session_turn_iteration_id)
  WHERE session_turn_iteration_id IS NOT NULL;

CREATE INDEX idx_extension_aggregate_iteration_block
  ON extension_aggregate(session_turn_iteration_id, session_turn_iteration_block_index)
  WHERE session_turn_iteration_id IS NOT NULL AND session_turn_iteration_block_index IS NOT NULL;

CREATE INDEX idx_extension_aggregate_iteration_block_id
  ON extension_aggregate(session_turn_iteration_block_id)
  WHERE session_turn_iteration_block_id IS NOT NULL;

CREATE INDEX idx_extension_aggregate_index_data_kind
  ON extension_aggregate(extension_id, kind, json_extract(index_data, '$.kind'))
  WHERE index_data IS NOT NULL;

CREATE INDEX idx_extension_aggregate_index_source
  ON extension_aggregate(extension_id, kind, json_extract(index_data, '$.source'))
  WHERE index_data IS NOT NULL;

CREATE INDEX idx_extension_aggregate_index_target
  ON extension_aggregate(extension_id, kind, json_extract(index_data, '$.target'))
  WHERE index_data IS NOT NULL;

CREATE INDEX idx_extension_aggregate_index_path
  ON extension_aggregate(extension_id, kind, json_extract(index_data, '$.path'))
  WHERE index_data IS NOT NULL;

-- =============================================================================
-- session_attachment — unified attachment table.
--
-- Every row carries session_turn_soul_id (ALWAYS set: the turn it belongs to).
-- A row with session_turn_iteration_id set is a TOOL artifact (OUTBOUND); NULL
-- means a USER image (INBOUND). `source` is DERIVED from that, never stored.
-- A user image that came with a message sent into a running turn (`→ Send now`)
-- also names that message in `queued_turn_id`.
-- Storage: inline `bytes` now, `storage_uri` reserved for externalization;
-- exactly one is set.
--
-- `audience` says WHO the artifact was attached FOR (see the audience gate of
-- the attachment store): 'both' is the default and reaches
-- the human and the wire; 'user' is stored and rendered for the human but NEVER
-- turned into a wire image block (the model is told it exists and can pull it
-- deliberately with `read_attachment` / `show_attachment`); 'model'
-- is sent to the model and hidden from every human-facing gallery.
-- =============================================================================
CREATE TABLE session_attachment (
  id                        TEXT PRIMARY KEY NOT NULL,

  session_turn_soul_id      TEXT NOT NULL
                            REFERENCES session_turn_soul(id) ON DELETE CASCADE,

  session_turn_iteration_id TEXT
                            REFERENCES session_turn_iteration(id) ON DELETE CASCADE,

  tool_call_id              TEXT,

  -- The queued message this user image came with, when the human sent that
  -- message into the running turn (`→ Send now`). The row stays on the user rail
  -- of the receiving turn, apart from the turn's own request images, and the
  -- step's `user_input` names it by id. NULL for every other row.
  queued_turn_id            TEXT,

  position                  INTEGER NOT NULL CHECK (position >= 0),
  kind                      TEXT NOT NULL DEFAULT 'image',
  media_type                TEXT NOT NULL,
  filename                  TEXT,
  -- A settled live view keeps the identity of the surface it replaces. NULL for
  -- ordinary attachments.
  view_id                   TEXT,
  live_invocation_id        TEXT,
  live_activity_id          TEXT,

  -- VERSION: artifacts with the SAME `filename` inside one session are ONE
  -- artifact iterated over time, not N loose files. The writer allocates
  -- `1 + max(version)` over the session's own rows for that name, so a rail of
  -- hundreds of attachments collapses into a handful of version chains and the
  -- gallery can show "latest, with history". Anonymous rows (NULL filename) have
  -- nothing to chain to and stay at 1.
  version                   INTEGER NOT NULL DEFAULT 1 CHECK (version >= 1),

  size_bytes                INTEGER NOT NULL CHECK (size_bytes >= 0),
  audience                  TEXT NOT NULL DEFAULT 'both'
                            CHECK (audience IN ('both', 'user', 'model')),

  -- Stable composer token, such as [IMAGE #3], independent of filename and row order.
  -- NULL for attachments without a composer reference.
  reference                 TEXT,

  -- TRANSCRIPTION: what a RECORDING says, in words. No provider wire carries
  -- audio, so a voice memo is transcribed once by the local speech engine on the
  -- turn that carried it and the words are stored beside the bytes: the model
  -- reads them in the manifest, every player offers them under itself, and a
  -- resumed session re-renders both without transcribing anything again. NULL for
  -- every attachment that is not a recording, and for one nothing could read.
  transcription             TEXT,

  -- TRANSCRIPTION_SEGMENTS: the same words, cut into the lines they were spoken in,
  -- as a JSON array of {start, end, text} with the seconds each line occupies. The
  -- transcript alone cannot be followed while the recording plays: a player needs to
  -- know which sentence is sounding right now, and a click on a sentence needs to
  -- know where to seek to. NULL for every attachment that is not a recording, and
  -- for one whose engine reported no times.
  transcription_segments    TEXT,
  storage_uri               TEXT,

  -- COMPACTION_PENDING: 1 while the stored payload waits for its lossless
  -- compaction. A step stores the bytes as they arrived, so that the next model
  -- request does not wait. The idle worker clears the flag and writes the
  -- smaller payload, if any, in the same transaction.
  compaction_pending        INTEGER NOT NULL DEFAULT 0 CHECK (compaction_pending IN (0, 1)),

  -- STORAGE_CODEC: how `bytes` holds the payload. 'raw' is the payload itself;
  -- 'zstd' is one zstd frame of it. Every read gives back the payload, and
  -- `size_bytes` is always the size of the payload, never of the frame.
  storage_codec             TEXT NOT NULL DEFAULT 'raw' CHECK (storage_codec IN ('raw', 'zstd')),

  created_at                INTEGER NOT NULL,

  -- BYTES: the stored payload. Keep it the last column. SQLite reads a column
  -- after a large BLOB only through all the overflow pages of that BLOB, so a
  -- column after it makes each read of the row metadata read the payload too.
  bytes                     BLOB,

  -- Exactly one payload location: never both, never neither.
  CHECK (
    (bytes IS NOT NULL AND storage_uri IS NULL)
    OR
    (bytes IS NULL AND storage_uri IS NOT NULL)
  ),

  -- Tool grain (iteration, tool_call_id, position). User rows have a NULL
  -- iteration and SQLite treats NULLs as distinct in UNIQUE, so user images
  -- stay unconstrained.
  UNIQUE (session_turn_iteration_id, tool_call_id, position)
);

-- Per-turn roll-up (user + tool together): the introspection hot path.
CREATE INDEX idx_attachment_soul
  ON session_attachment(session_turn_soul_id, position);

-- Version chain per named artifact: the writer's `max(version)` probe and the
-- gallery's "previous versions" read are the same indexed walk.
CREATE INDEX idx_attachment_version
  ON session_attachment(filename, version);

-- The images of one message sent into a running turn, by its queued turn id.
CREATE INDEX idx_attachment_queued_turn
  ON session_attachment(queued_turn_id, position)
  WHERE queued_turn_id IS NOT NULL;

-- The payloads that wait for the attachment compactor.
CREATE INDEX idx_attachment_compaction_pending
  ON session_attachment(id)
  WHERE compaction_pending = 1;

-- =============================================================================
-- session_attachment_audio
--
-- What a player shows of a stored recording before it reads one byte of it:
-- its length and the loudness bars of its waveform.
-- =============================================================================
CREATE TABLE session_attachment_audio (
  attachment_id             TEXT PRIMARY KEY NOT NULL
                            REFERENCES session_attachment(id) ON DELETE CASCADE,

  -- The length of the recording in seconds.
  duration                  REAL NOT NULL CHECK (duration >= 0),

  -- A JSON array of loudness bars from 0 to 100, the loudest at 100.
  peaks                     TEXT NOT NULL
);

-- =============================================================================
-- Terminal transcription outcomes without words. Keep them out of the byte row.
-- =============================================================================
CREATE TABLE session_attachment_transcription_status (
  attachment_id             TEXT PRIMARY KEY NOT NULL
                            REFERENCES session_attachment(id) ON DELETE CASCADE,
  status                    TEXT NOT NULL CHECK (status IN ('silent', 'unavailable'))
);

-- Begin attachment metadata.
CREATE TABLE session_attachment_meta (
  attachment_id TEXT NOT NULL REFERENCES session_attachment(id) ON DELETE CASCADE,
  key TEXT NOT NULL CHECK (key <> ''),
  value TEXT NOT NULL CHECK (json_valid(value)),
  PRIMARY KEY (attachment_id, key)
) WITHOUT ROWID;
-- End attachment metadata.

-- =============================================================================
-- transcript full-text search (FTS5)
--
-- Session search used to be four `LIKE '%q%'` predicates over the whole
-- transcript corpus. A leading-wildcard LIKE can use no index, so every
-- keystroke scanned the complete assistant transcript.
--
-- These are FTS5 EXTERNAL-CONTENT indexes: the text is NOT copied, only the
-- inverted index is stored, and `snippet()` reads the match window straight
-- out of the base table. Triggers keep the indexes in sync.
--
-- Search stays substring-ish via FTS5 PREFIX queries ("dia" -> "dia"*), and
-- a query containing punctuation only matches nothing.
-- =============================================================================

-- The request index and its snippets use the text that people see.
CREATE VIEW transcript_request_text AS
SELECT ts.rowid AS rowid,
       CASE ts.request_kind
         WHEN 'council' THEN
           ce.content || COALESCE(char(10) || char(10) ||
             (SELECT group_concat(content, char(10) || char(10))
              FROM (SELECT later.content AS content
                    FROM session_turn_council_entry tce
                    JOIN council_entry later ON later.id = tce.council_entry_id
                    WHERE tce.session_turn_soul_id = ts.id
                    ORDER BY tce.position)), '')
         ELSE ts.user_request
       END AS user_request
FROM session_turn_soul ts
LEFT JOIN council_entry ce ON ce.id = ts.council_entry_id;

CREATE VIRTUAL TABLE transcript_request_fts USING fts5(
  user_request,
  content='transcript_request_text',
  content_rowid='rowid',
  tokenize='unicode61'
);

CREATE TRIGGER trg_transcript_request_fts_ai
AFTER INSERT ON session_turn_soul
BEGIN
  INSERT INTO transcript_request_fts(rowid, user_request)
  SELECT rowid, user_request FROM transcript_request_text WHERE rowid = new.rowid;
END;

-- The old text is read before the row goes, while its Council entry rows exist.
CREATE TRIGGER trg_transcript_request_fts_bd
BEFORE DELETE ON session_turn_soul
BEGIN
  INSERT INTO transcript_request_fts(transcript_request_fts, rowid, user_request)
  SELECT 'delete', rowid, user_request FROM transcript_request_text WHERE rowid = old.rowid;
END;

CREATE TRIGGER trg_transcript_request_fts_bu
BEFORE UPDATE ON session_turn_soul
BEGIN
  INSERT INTO transcript_request_fts(transcript_request_fts, rowid, user_request)
  SELECT 'delete', rowid, user_request FROM transcript_request_text WHERE rowid = old.rowid;
END;

CREATE TRIGGER trg_transcript_request_fts_au
AFTER UPDATE ON session_turn_soul
BEGIN
  INSERT INTO transcript_request_fts(rowid, user_request)
  SELECT rowid, user_request FROM transcript_request_text WHERE rowid = new.rowid;
END;

-- Assistant iterations. Only HUMAN-READABLE reply text is indexed:
-- `llm_assistant_prose` and `llm_thinking`.
CREATE VIEW transcript_reply_text AS
SELECT rowid, llm_assistant_prose AS llm_assistant_prose,
       llm_thinking AS llm_thinking
FROM session_turn_iteration;

CREATE VIRTUAL TABLE transcript_reply_fts USING fts5(
  llm_assistant_prose,
  llm_thinking,
  content='transcript_reply_text',
  content_rowid='rowid',
  tokenize='unicode61'
);

CREATE TRIGGER trg_transcript_reply_fts_ai
AFTER INSERT ON session_turn_iteration
BEGIN
  INSERT INTO transcript_reply_fts(rowid, llm_assistant_prose, llm_thinking)
  VALUES (new.rowid, new.llm_assistant_prose, new.llm_thinking);
END;

CREATE TRIGGER trg_transcript_reply_fts_ad
AFTER DELETE ON session_turn_iteration
BEGIN
  INSERT INTO transcript_reply_fts(transcript_reply_fts, rowid,
                                   llm_assistant_prose, llm_thinking)
  VALUES ('delete', old.rowid, old.llm_assistant_prose, old.llm_thinking);
END;

CREATE TRIGGER trg_transcript_reply_fts_au
AFTER UPDATE OF rowid, llm_assistant_prose, llm_thinking ON session_turn_iteration
WHEN old.rowid IS NOT new.rowid
  OR old.llm_assistant_prose IS NOT new.llm_assistant_prose
  OR old.llm_thinking IS NOT new.llm_thinking
BEGIN
  INSERT INTO transcript_reply_fts(transcript_reply_fts, rowid,
                                   llm_assistant_prose, llm_thinking)
  VALUES ('delete', old.rowid, old.llm_assistant_prose, old.llm_thinking);
  INSERT INTO transcript_reply_fts(rowid, llm_assistant_prose, llm_thinking)
  VALUES (new.rowid, new.llm_assistant_prose, new.llm_thinking);
END;

-- Council is an append-only project log. Activation identities are process-local targets.
CREATE TABLE council_entry (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  group_id TEXT,
  author_sid TEXT NOT NULL,
  activation_id TEXT NOT NULL,
  source TEXT NOT NULL DEFAULT 'host' CHECK (source IN ('host', 'sdk')),
  source_ref TEXT,
  thread_id INTEGER REFERENCES council_entry(id),
  reply_required INTEGER NOT NULL DEFAULT 0 CHECK (reply_required IN (0, 1)),
  reply_to INTEGER REFERENCES council_entry(id),
  title TEXT CHECK (title IS NULL OR length(CAST(title AS BLOB)) BETWEEN 1 AND 256),
  content TEXT NOT NULL CHECK (length(CAST(content AS BLOB)) BETWEEN 1 AND 65536),
  created_at INTEGER NOT NULL,
  idempotency_key TEXT NOT NULL,
  fingerprint TEXT NOT NULL,
  CHECK (reply_to IS NULL OR (reply_required = 0 AND thread_id IS NOT NULL)),
  CHECK ((thread_id IS NULL AND title IS NOT NULL) OR (thread_id IS NOT NULL AND title IS NULL)),
  UNIQUE (author_sid, idempotency_key)
);
CREATE INDEX idx_council_group ON council_entry(group_id, id);
CREATE INDEX idx_council_thread ON council_entry(group_id, thread_id, id);

-- A ping belongs to its recipient session, not to one of its turns. Any later
-- turn of the recipient shows a pending ping once, then marks it delivered.
CREATE TABLE council_ping (
  recipient_sid TEXT NOT NULL,
  group_id TEXT NOT NULL,
  entry_id INTEGER NOT NULL REFERENCES council_entry(id) ON DELETE CASCADE,
  state TEXT NOT NULL DEFAULT 'pending' CHECK (state IN ('pending', 'delivered', 'replied', 'unavailable', 'interrupted')),
  reply_entry_id INTEGER REFERENCES council_entry(id),
  -- The recipient turn whose model call first showed the ping, and when (epoch ms).
  delivered_turn_id TEXT,
  delivered_at INTEGER,
  PRIMARY KEY (recipient_sid, group_id, entry_id)
);

CREATE INDEX idx_council_ping_entry ON council_ping(entry_id, recipient_sid);
CREATE INDEX idx_council_ping_pending ON council_ping(recipient_sid, group_id, entry_id) WHERE state = 'pending';
-- END COUNCIL PING

-- Keep the last Task row until its terminal event reaches the gateway journal.
CREATE TABLE host_task_intent (
  session_id TEXT NOT NULL REFERENCES session_soul(id) ON DELETE CASCADE,
  task_id TEXT NOT NULL,
  owner_pid INTEGER NOT NULL,
  owner_started_at INTEGER,
  started INTEGER NOT NULL DEFAULT 0,
  ended INTEGER NOT NULL DEFAULT 0,
  payload TEXT NOT NULL,
  PRIMARY KEY (session_id, task_id)
);

-- Activity keeps admitted invocation details independently of transcript page budgets.
CREATE TABLE activity_history (
  id TEXT PRIMARY KEY NOT NULL,
  session_soul_id TEXT NOT NULL REFERENCES session_soul(id) ON DELETE CASCADE,
  revision INTEGER NOT NULL DEFAULT 0,
  metadata TEXT NOT NULL,
  owner_pid INTEGER,
  owner_started_at INTEGER
);
CREATE INDEX idx_activity_history_session ON activity_history(session_soul_id, id);

CREATE TABLE activity_invocation (
  history_id TEXT NOT NULL REFERENCES activity_history(id) ON DELETE CASCADE,
  id TEXT NOT NULL,
  sequence INTEGER NOT NULL,
  state TEXT NOT NULL,
  visible INTEGER NOT NULL,
  payload TEXT NOT NULL,
  PRIMARY KEY (history_id, id),
  UNIQUE (history_id, sequence)
);
CREATE INDEX idx_activity_invocation_running
  ON activity_invocation(history_id, sequence) WHERE state = 'running';

-- Sparse settings follow the entity, not a cached runtime or a client.
CREATE TABLE session_setting (
  owner_id TEXT NOT NULL REFERENCES session_soul(id) ON DELETE CASCADE,
  setting_id TEXT NOT NULL,
  value TEXT NOT NULL,
  PRIMARY KEY (owner_id, setting_id)
);

CREATE TABLE group_setting (
  owner_id TEXT NOT NULL REFERENCES session_group(id) ON DELETE CASCADE,
  setting_id TEXT NOT NULL,
  value TEXT NOT NULL,
  PRIMARY KEY (owner_id, setting_id)
);

-- Automations start turns from schedules, manual runs and signed webhooks.
-- The definition is canonical contract JSON. Secrets never leave the gateway after creation.
CREATE TABLE automation (
  id TEXT PRIMARY KEY NOT NULL,
  name TEXT NOT NULL CHECK (length(trim(name)) BETWEEN 1 AND 512),
  enabled INTEGER NOT NULL DEFAULT 1 CHECK (enabled IN (0, 1)),
  definition TEXT NOT NULL,
  webhook_secret TEXT,
  callback_secret TEXT,
  created_at INTEGER NOT NULL,
  updated_at INTEGER NOT NULL,
  -- An extension that declares the automation owns it. The extension, its key and its
  -- project root identify the row; the root is empty for a global extension.
  owner_extension TEXT,
  owner_key TEXT,
  owner_root TEXT
);
CREATE UNIQUE INDEX idx_automation_owner ON automation(owner_extension, owner_key, owner_root);

-- One row claims one trigger occurrence at most once. A queued or running row of a
-- stopped gateway becomes unknown and never runs again. The process ID and its start
-- time identify the gateway that claimed the row, also after the system reuses the ID.
CREATE TABLE automation_run (
  id TEXT PRIMARY KEY NOT NULL,
  automation_id TEXT NOT NULL REFERENCES automation(id) ON DELETE CASCADE,
  trigger_kind TEXT NOT NULL CHECK (trigger_kind IN ('cron', 'every', 'once', 'webhook', 'manual')),
  trigger_key TEXT NOT NULL,
  status TEXT NOT NULL CHECK (status IN ('queued', 'running', 'completed', 'failed', 'cancelled', 'skipped', 'unknown')),
  reason TEXT,
  request TEXT,
  scheduled_at INTEGER,
  created_at INTEGER NOT NULL,
  started_at INTEGER,
  finished_at INTEGER,
  session_id TEXT,
  turn_id TEXT,
  answer TEXT,
  error TEXT,
  is_silent INTEGER NOT NULL DEFAULT 0 CHECK (is_silent IN (0, 1)),
  owner_pid INTEGER,
  owner_started_at INTEGER,
  UNIQUE (automation_id, trigger_key)
);
CREATE INDEX idx_automation_run_automation ON automation_run(automation_id, created_at);
CREATE INDEX idx_automation_run_status ON automation_run(status, created_at);

-- Callback events wait here until delivery succeeds or the attempts end.
CREATE TABLE automation_delivery (
  id TEXT PRIMARY KEY NOT NULL,
  run_id TEXT NOT NULL REFERENCES automation_run(id) ON DELETE CASCADE,
  event TEXT NOT NULL,
  payload TEXT NOT NULL,
  status TEXT NOT NULL CHECK (status IN ('pending', 'delivered', 'failed')),
  attempts INTEGER NOT NULL DEFAULT 0 CHECK (attempts >= 0),
  next_attempt_at INTEGER NOT NULL,
  last_error TEXT,
  created_at INTEGER NOT NULL,
  updated_at INTEGER NOT NULL,
  UNIQUE (run_id, event)
);
CREATE INDEX idx_automation_delivery_due ON automation_delivery(status, next_attempt_at);

-- Queued and parked gateway turns wait here, so the next gateway process can continue them.
-- The owner process ID and start time keep the rows of a live gateway with that gateway.
CREATE TABLE gateway_pending_turn (
  turn_id TEXT PRIMARY KEY NOT NULL,
  session_id TEXT NOT NULL REFERENCES session_soul(id) ON DELETE CASCADE,
  kind TEXT NOT NULL CHECK (kind IN ('queued', 'parked')),
  position INTEGER NOT NULL,
  payload TEXT NOT NULL,
  owner_pid INTEGER,
  owner_started_at INTEGER,
  updated_at INTEGER NOT NULL
);
CREATE INDEX idx_gateway_pending_turn_session ON gateway_pending_turn(session_id, kind, position);

-- A held queue stays held after a restart: one row for each held session.
CREATE TABLE gateway_queue_hold (
  session_id TEXT PRIMARY KEY NOT NULL REFERENCES session_soul(id) ON DELETE CASCADE,
  payload TEXT NOT NULL,
  updated_at INTEGER NOT NULL
);

-- The schema generation of this store: one row. A Vis with a lower generation does
-- not open the store, because a newer Vis removed columns or values from it (#455).
CREATE TABLE vis_schema (
  id INTEGER PRIMARY KEY NOT NULL CHECK (id = 1),
  generation INTEGER NOT NULL,
  updated_at INTEGER NOT NULL
);

-- Runtime checkpoint ledger (generation 33).
CREATE TABLE runtime_checkpoint_writer (
  session_id TEXT PRIMARY KEY NOT NULL REFERENCES session_soul(id) ON DELETE CASCADE,
  generation TEXT NOT NULL CHECK (generation <> '')
);

CREATE TABLE runtime_checkpoint (
  sequence INTEGER PRIMARY KEY,
  owner_id TEXT NOT NULL REFERENCES owner(id),
  session_id TEXT NOT NULL REFERENCES session_soul(id) ON DELETE CASCADE,
  turn_id TEXT NOT NULL,
  generation TEXT NOT NULL,
  runtime_id TEXT NOT NULL,
  codec_id TEXT NOT NULL CHECK (length(CAST(codec_id AS BLOB)) BETWEEN 1 AND 128),
  codec_version INTEGER NOT NULL CHECK (codec_version BETWEEN 1 AND 9007199254740991),
  bytes INTEGER NOT NULL CHECK (bytes BETWEEN 0 AND 268435456),
  sha256 TEXT NOT NULL CHECK (length(sha256) = 64 AND sha256 NOT GLOB '*[^0-9a-f]*'),
  artifact TEXT NOT NULL UNIQUE,
  provenance TEXT NOT NULL CHECK (provenance IN ('local-capture', 'local-conversion'))
);
CREATE INDEX idx_runtime_checkpoint_session ON runtime_checkpoint(session_id, sequence DESC);

-- Runtime checkpoint pruning (generation 34).
-- A CHECK on ADD COLUMN scans the existing table. The default is valid;
-- enforce the same rule on new rows and changes without reading old rows.
ALTER TABLE session_turn_soul ADD COLUMN checkpoint_pruned INTEGER NOT NULL DEFAULT 0;
CREATE TRIGGER trg_checkpoint_pruned_insert
BEFORE INSERT ON session_turn_soul
WHEN NEW.checkpoint_pruned NOT IN (0, 1)
BEGIN
  SELECT RAISE(ABORT, 'Invalid checkpoint_pruned');
END;
CREATE TRIGGER trg_checkpoint_pruned_update
BEFORE UPDATE OF checkpoint_pruned ON session_turn_soul
WHEN NEW.checkpoint_pruned NOT IN (0, 1)
BEGIN
  SELECT RAISE(ABORT, 'Invalid checkpoint_pruned');
END;

-- JSON payload compaction (generation 36).
-- Each row tracks the last rowid checked for one table. NULL marks completion.
CREATE TABLE IF NOT EXISTS vis_json_payload_progress (
  name TEXT PRIMARY KEY NOT NULL,
  cursor INTEGER
);

-- Background packing changes no replay data. Its guard is transactional.
DROP TRIGGER IF EXISTS trg_session_turn_replay_revision_update;
CREATE TRIGGER trg_session_turn_replay_revision_update
AFTER UPDATE ON session_turn_iteration
WHEN typeof(OLD.tool_calls) <> 'text' OR typeof(NEW.tool_calls) <> 'blob'
  OR NOT EXISTS (SELECT 1 FROM vis_json_payload_progress WHERE name='repacking-tool-calls')
BEGIN
  INSERT INTO session_turn_replay_revision (turn_state_id, revision) VALUES (NEW.session_turn_state_id, hex(randomblob(16)))
  ON CONFLICT(turn_state_id) DO UPDATE SET revision = excluded.revision;
END;

-- Sealed secrets (generation 40).
-- =============================================================================
-- secret — values that the gateway masks as [secret:NAME] before a model sees
-- text, and substitutes into tool calls that name them. `sealed` is the value
-- sealed with ChaCha20-Poly1305 under the key `key_id` of the gateway keyring (a
-- 0600 file next to the store), nonce first; no route returns it. The keyring
-- gets a new key every two days and every row is sealed again with it.
-- session_id NULL: a global secret. `hosts`: JSON array of the hosts a tool call
-- carrying the value may reach; NULL: any host the jail allows. `expires_at`:
-- the row is deleted then, at most three days after it was written. Secrets from
-- configuration are not stored here. Generation 38 rows had no expiry: dropped.
-- =============================================================================
DROP TABLE IF EXISTS secret;
CREATE TABLE secret (
  id          INTEGER PRIMARY KEY,
  session_id  TEXT REFERENCES session_soul(id) ON DELETE CASCADE,
  name        TEXT NOT NULL CHECK (length(name) BETWEEN 1 AND 64),
  kind        TEXT NOT NULL CHECK (length(kind) BETWEEN 1 AND 64),
  source      TEXT NOT NULL CHECK (source IN ('user', 'detected', 'extension')),
  key_id      INTEGER NOT NULL,
  sealed      BLOB NOT NULL,
  hosts       TEXT,
  created_at  INTEGER NOT NULL,
  updated_at  INTEGER NOT NULL,
  expires_at  INTEGER NOT NULL
);
CREATE UNIQUE INDEX idx_secret_name ON secret(ifnull(session_id, ''), name);
CREATE INDEX idx_secret_expiry ON secret(expires_at);
