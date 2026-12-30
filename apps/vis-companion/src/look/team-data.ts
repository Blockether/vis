import type { AgentsAgent } from '../lib/wire.generated';

const NOW = Date.now();
const T0 = NOW - 350_000;
const base = { parent_id: 'leader', leader_id: 'leader', team_id: 'turn-1', iterations_used: 12, provider: 'p', model: 'm' };
export const live: AgentsAgent[] = [
  { ...base, team_id: 'turn-2', session_id: 's-r', id: 'a1', title: 'Map the vote routes', role: 'research', status: 'completed', outcome: 'passed', task: 'Map', created_at: T0, finished_at: T0 + 60_000, worked_ms: 60_000, result: 'Three routes write votes; only `/api/votes` reads them.' },
  { ...base, team_id: 'turn-2', session_id: 's-i', id: 'a2', title: 'Split the tables', role: 'implement', status: 'running', task: 'Split', created_at: T0 + 60_000, busy_started_at: T0 + 60_000, note: 'Moving `math_votes` into its own migration' },
  { ...base, team_id: 'turn-2', session_id: 's-v', id: 'a3', title: 'Verify the split', role: 'verify', status: 'waiting', after: ['a2'], task: 'Verify', created_at: T0 + 61_000 },
] as AgentsAgent[];
