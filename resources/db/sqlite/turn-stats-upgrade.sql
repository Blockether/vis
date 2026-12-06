-- Upgrade generation 27 to 28 in the caller's IMMEDIATE transaction.
-- Replace the marker below with the SQL between BEGIN TURN STATS and
-- END TURN STATS in schema.sql before running this file.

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

-- INSERT TURN STATS DDL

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
