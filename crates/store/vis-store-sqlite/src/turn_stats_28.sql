-- Generation 28 from Vis 9894865f3 (resources/db/sqlite/turn-stats-upgrade.sql with the
-- DDL between BEGIN TURN STATS and END TURN STATS in schema.sql). It upgrades a
-- generation-27 store in the caller's IMMEDIATE transaction. Do not change it by hand.


DROP TRIGGER trg_session_turn_stats_refresh;
DROP TRIGGER trg_session_turn_stats_turn_soul_ai;
DROP TRIGGER trg_session_turn_stats_turn_soul_ad;
DROP TRIGGER trg_session_turn_stats_turn_soul_au;
DROP TRIGGER trg_session_turn_stats_turn_state_ai;
DROP TRIGGER trg_session_turn_stats_turn_state_ad;
DROP TRIGGER trg_session_turn_stats_turn_state_au;
DROP TRIGGER trg_session_turn_stats_turn_state_move;
DROP TRIGGER trg_session_turn_stats_turn_iteration_ai;
DROP TRIGGER trg_session_turn_stats_turn_iteration_ad;
DROP TRIGGER trg_session_turn_stats_turn_iteration_au;
DROP TRIGGER trg_session_turn_stats_state_ad;
DROP TRIGGER trg_session_turn_stats_state_au;
DROP TRIGGER trg_session_turn_stats_state_move;
DROP TABLE session_turn_stats;

-- Turn counts and reply times for the session lists, across all states of a soul.
CREATE TABLE session_turn_stats (
  session_soul_id TEXT PRIMARY KEY NOT NULL REFERENCES session_soul(id) ON DELETE CASCADE,
  turn_count INTEGER NOT NULL DEFAULT 0,
  answer_count INTEGER NOT NULL DEFAULT 0,
  last_status TEXT,
  latest_turn_at INTEGER
);

-- Keep one row per turn. The two indexes let us find a new head after a
-- deletion without reading the other turns.
CREATE TABLE session_turn_contribution (
  turn_id TEXT PRIMARY KEY NOT NULL REFERENCES session_turn_soul(id) ON DELETE CASCADE ON UPDATE CASCADE,
  session_soul_id TEXT NOT NULL,
  created_at INTEGER NOT NULL,
  position INTEGER NOT NULL,
  answer INTEGER NOT NULL,
  user_status TEXT,
  latest_turn_at INTEGER
) WITHOUT ROWID;

CREATE INDEX idx_session_turn_contribution_status
  ON session_turn_contribution(session_soul_id, created_at DESC, position DESC, turn_id)
  WHERE user_status IS NOT NULL;

CREATE INDEX idx_session_turn_contribution_time
  ON session_turn_contribution(session_soul_id, latest_turn_at DESC)
  WHERE latest_turn_at IS NOT NULL;

-- Only the newest attempt contributes. The view also supplies the upgrade.
CREATE VIEW session_turn_contribution_source AS
SELECT ts.id AS turn_id, ss.session_soul_id, ts.created_at, ts.position,
       CASE WHEN ts.request_kind = 'user'
             AND f.status IN ('done', 'error', 'interrupted') THEN 1 ELSE 0 END AS answer,
       CASE WHEN ts.request_kind = 'user' THEN f.status END AS user_status,
       CASE WHEN f.status <> 'running' THEN (
         SELECT MAX(i.created_at) FROM session_turn_iteration i WHERE i.session_turn_state_id = f.id
       ) END AS latest_turn_at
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
    (turn_id, session_soul_id, created_at, position, answer, user_status, latest_turn_at)
  SELECT turn_id, session_soul_id, created_at, position, answer, user_status, latest_turn_at
  FROM session_turn_contribution_source WHERE turn_id = NEW.turn_id
  ON CONFLICT(turn_id) DO UPDATE SET
    created_at = excluded.created_at, position = excluded.position, answer = excluded.answer,
    user_status = excluded.user_status, latest_turn_at = excluded.latest_turn_at
  WHERE created_at IS NOT excluded.created_at OR position IS NOT excluded.position
     OR answer IS NOT excluded.answer OR user_status IS NOT excluded.user_status
     OR latest_turn_at IS NOT excluded.latest_turn_at;
END;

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

CREATE TRIGGER trg_session_turn_contribution_au
AFTER UPDATE ON session_turn_contribution
WHEN OLD.session_soul_id = NEW.session_soul_id
BEGIN
  UPDATE session_turn_stats SET answer_count = answer_count + NEW.answer - OLD.answer
  WHERE session_soul_id = NEW.session_soul_id;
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

CREATE TRIGGER trg_session_turn_stats_turn_iteration_ai
AFTER INSERT ON session_turn_iteration
BEGIN
  INSERT INTO session_turn_contribution_source (turn_id)
  SELECT session_turn_soul_id FROM session_turn_state WHERE id = NEW.session_turn_state_id AND status <> 'running';
END;

CREATE TRIGGER trg_session_turn_stats_turn_iteration_ad
AFTER DELETE ON session_turn_iteration
BEGIN
  INSERT INTO session_turn_contribution_source (turn_id)
  SELECT session_turn_soul_id FROM session_turn_state WHERE id = OLD.session_turn_state_id AND status <> 'running';
END;

CREATE TRIGGER trg_session_turn_stats_turn_iteration_au
AFTER UPDATE OF created_at ON session_turn_iteration
WHEN OLD.created_at IS NOT NEW.created_at
BEGIN
  INSERT INTO session_turn_contribution_source (turn_id)
  SELECT session_turn_soul_id FROM session_turn_state WHERE id = NEW.session_turn_state_id AND status <> 'running';
END;

-- A state move touches its own turns, not any other turns in either session.
CREATE TRIGGER trg_session_turn_stats_state_au
AFTER UPDATE OF session_soul_id ON session_state
WHEN OLD.session_soul_id <> NEW.session_soul_id
BEGIN
  UPDATE session_turn_contribution SET session_soul_id = NEW.session_soul_id
  WHERE turn_id IN (SELECT id FROM session_turn_soul WHERE session_state_id = NEW.id);
END;

INSERT INTO session_turn_contribution
  (turn_id, session_soul_id, created_at, position, answer, user_status, latest_turn_at)
SELECT turn_id, session_soul_id, created_at, position, answer, user_status, latest_turn_at
FROM session_turn_contribution_source;

CREATE INDEX idx_session_turn_state_running
  ON session_turn_state(session_turn_soul_id, version)
  WHERE status = 'running';

UPDATE vis_schema
SET generation = 28, updated_at = CAST(unixepoch('subsec') * 1000 AS INTEGER)
WHERE id = 1;
