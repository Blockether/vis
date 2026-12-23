import { useEffect } from 'react';
import { TurnAgents } from '../components/AgentTeam';
import { T0, done, leader, live } from './team-data';

const frame = () => new Promise<void>((resolve) => requestAnimationFrame(() => resolve()));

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
