import type { LeaderLane } from '../components/agent-team';
import type { Subagent } from '../lib/types';

const NOW = Date.now();
export const T0 = NOW - 350_000;
const base = { parent_id: 'leader', leader_id: 'leader', team_id: 'turn-1', iteration_budget: 40, iterations_used: 12, provider: 'p', model: 'm' };
export const done: Subagent[] = [{
  ...base, session_id: 's-votes', id: 'a1', title: 'Isolate round two votes', role: 'implement', status: 'completed', outcome: 'passed',
  task: 'Isolate the votes of round two', created_at: T0 + 200_000, finished_at: T0 + 297_000, worked_ms: 97_000,
  result: 'Done: `/api/math` is live in code, backed by its own `math_votes` table, and `/api/votes` plus its data are untouched.',
} as Subagent];
export const leader: LeaderLane = { start: T0, end: T0 + 350_000, waits: [{ start: T0 + 205_000, end: T0 + 297_000 }], note: 'Round 02 is live. Mathematics meets Open Intelligence.' };
export const live: Subagent[] = [
  { ...base, team_id: 'turn-2', session_id: 's-r', id: 'a1', title: 'Map the vote routes', role: 'research', status: 'completed', outcome: 'passed', task: 'Map', created_at: T0, finished_at: T0 + 60_000, worked_ms: 60_000, result: 'Three routes write votes; only `/api/votes` reads them.' },
  { ...base, team_id: 'turn-2', session_id: 's-i', id: 'a2', title: 'Split the tables', role: 'implement', status: 'running', task: 'Split', created_at: T0 + 60_000, busy_started_at: T0 + 60_000, note: 'Moving `math_votes` into its own migration' },
  { ...base, team_id: 'turn-2', session_id: 's-v', id: 'a3', title: 'Verify the split', role: 'verify', status: 'waiting', after: ['a2'], task: 'Verify', created_at: T0 + 61_000 },
] as Subagent[];
