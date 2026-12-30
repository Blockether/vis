import type { AgentsAgent, TeamChange } from './wire.generated';

/**
 * Apply changed agent rows to a team. A row with a known `session_id` replaces that row
 * in place; a row with a new `session_id` goes at the end. A repeated change gives the same rows.
 */
export function mergeAgents(rows: readonly AgentsAgent[], changed: readonly AgentsAgent[]): AgentsAgent[] {
  const next = [...rows];
  for (const row of changed) {
    const at = next.findIndex((one) => one.session_id === row.session_id);
    if (at < 0) next.push(row);
    else next[at] = row;
  }
  return next;
}

/** An agent row with the keys of one change. Null removes a key: null and a missing key mean the same. */
export function changedAgent(row: AgentsAgent, change: TeamChange): AgentsAgent {
  const next = { ...row };
  for (const key of ['activity', 'note'] as const) {
    const value = change[key];
    if (value === null) delete next[key];
    else if (value !== undefined) next[key] = value;
  }
  return next;
}

/**
 * Apply row changes to a team. A change of an unknown row changes nothing: the next ready
 * frame has the whole row. A repeated change gives the same rows.
 */
export function applyAgentChanges(rows: readonly AgentsAgent[], changes: readonly TeamChange[]): AgentsAgent[] {
  const next = [...rows];
  for (const change of changes) {
    const at = next.findIndex((one) => one.session_id === change.session_id);
    if (at >= 0) next[at] = changedAgent(next[at], change);
  }
  return next;
}
