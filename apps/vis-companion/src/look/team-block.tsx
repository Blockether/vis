import { useEffect } from 'react';
import { TurnAgents, type LeaderLane } from '../components/AgentTeam';
import type { Subagent } from '../lib/types';
const frame = () => new Promise<void>((resolve) => requestAnimationFrame(() => resolve()));

const NOW = Date.now();
const T0 = NOW - 350_000;
const base = { parent_id: 'leader', leader_id: 'leader', team_id: 'turn-1', iteration_budget: 40, iterations_used: 12, provider: 'p', model: 'm' };
const done: Subagent[] = [{
  ...base, session_id: 's-votes', id: 'a1', title: 'Isolate round two votes', role: 'implement', status: 'completed', outcome: 'passed',
  task: 'Isolate the votes of round two', created_at: T0 + 200_000, finished_at: T0 + 297_000, worked_ms: 97_000,
  result: 'Done: `/api/math` is live in code, backed by its own `math_votes` table, and `/api/votes` plus its data are untouched.',
} as Subagent];
const leader: LeaderLane = { start: T0, end: T0 + 350_000, waits: [{ start: T0 + 205_000, end: T0 + 297_000 }], note: 'Round 02 is live. Mathematics meets Open Intelligence.' };
export const live: Subagent[] = [
  { ...base, team_id: 'turn-2', session_id: 's-r', id: 'a1', title: 'Map the vote routes', role: 'research', status: 'completed', outcome: 'passed', task: 'Map', created_at: T0, finished_at: T0 + 60_000, worked_ms: 60_000, result: 'Three routes write votes; only `/api/votes` reads them.' },
  { ...base, team_id: 'turn-2', session_id: 's-i', id: 'a2', title: 'Split the tables', role: 'implement', status: 'running', task: 'Split', created_at: T0 + 60_000, busy_started_at: T0 + 60_000, note: 'Moving `math_votes` into its own migration' },
  { ...base, team_id: 'turn-2', session_id: 's-v', id: 'a3', title: 'Verify the split', role: 'verify', status: 'waiting', after: ['a2'], task: 'Verify', created_at: T0 + 61_000 },
] as Subagent[];

/** Team blocks in the transcript: a finished team with its leader, and a running one. States: closed, open, timeline. */
export function TeamBlockScene({ state, ready }: { state: string; ready: () => void }) {
  useEffect(() => {
    void (async () => {
      await frame();
      if (state === 'open') document.querySelectorAll<HTMLElement>('section[aria-label=Subagents] button[aria-expanded=false]').forEach((b) => b.click());
      if (state === 'timeline') document.querySelectorAll<HTMLElement>('section[aria-label=Subagents] button[aria-label=Timeline]').forEach((b) => b.click());
      await frame();
      // Wait out the fold motion, so the shot shows the whole table.
      await Promise.all(document.getAnimations().map((animation) => animation.finished));
      await frame();
      ready();
    })();
  }, [ready, state]);
  return (
    <div className="mx-auto max-w-3xl p-(--layout-lg) text-white">
      <p className="face-app type-detail">Publish Round 02 as the default and keep Round 01 linked from the header.</p>
      <TurnAgents agents={done} leader={leader} clock={{ turn_id: 'turn-1', worked_ms: 97_000 }} onOpen={() => {}} />
      <p className="face-app type-detail">Round 02 is live. Mathematics meets Open Intelligence.</p>
      <TurnAgents agents={live} clock={{ turn_id: 'turn-2', worked_ms: 60_000, busy_started_at: T0 + 60_000 }} onOpen={() => {}} />
      <p className="face-app type-detail">The split runs.</p>
    </div>
  );
}
