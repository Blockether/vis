-- Generation 30: the session root replaces the workspace.
-- Each statement changes the tables in place. A table rebuild of
-- session_state would delete the turns through ON DELETE CASCADE.

DROP TABLE repo_focus;
DROP INDEX idx_workspace_repo_state;
ALTER TABLE workspace DROP COLUMN repo_id;
ALTER TABLE workspace DROP COLUMN state;
ALTER TABLE workspace DROP COLUMN label;
ALTER TABLE workspace DROP COLUMN last_focused_at_ms;
ALTER TABLE workspace DROP COLUMN discarded_at;
ALTER TABLE workspace RENAME TO session_root;

DROP INDEX uq_session_state_workspace;
ALTER TABLE session_state RENAME COLUMN workspace_id TO root_id;
CREATE UNIQUE INDEX uq_session_state_root
  ON session_state(root_id);

DROP INDEX idx_project_owner_workspace_root;
ALTER TABLE project RENAME COLUMN workspace_root TO root;
CREATE UNIQUE INDEX idx_project_owner_root
  ON project(owner_id, root)
  WHERE root IS NOT NULL;

-- The setting key of the extra filesystem roots. A value under the new key wins.
DELETE FROM session_setting
WHERE setting_id = 'config:workspace:filesystem'
  AND owner_id IN (SELECT owner_id FROM session_setting WHERE setting_id = 'config:filesystem:roots');
UPDATE session_setting SET setting_id = 'config:filesystem:roots'
WHERE setting_id = 'config:workspace:filesystem';
DELETE FROM group_setting
WHERE setting_id = 'config:workspace:filesystem'
  AND owner_id IN (SELECT owner_id FROM group_setting WHERE setting_id = 'config:filesystem:roots');
UPDATE group_setting SET setting_id = 'config:filesystem:roots'
WHERE setting_id = 'config:workspace:filesystem';

UPDATE vis_schema
SET generation = 30, updated_at = CAST(unixepoch('subsec') * 1000 AS INTEGER)
WHERE id = 1;
