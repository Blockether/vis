import { useEffect } from 'react';
import runCases from '../../../vis-tui/fixtures/gallery/inputs/run-cases.json';
import { IterationTrace } from '../components/ChatContent';
import type { TranscriptIteration } from '../lib/types';
const frame = () => new Promise<void>((resolve) => requestAnimationFrame(() => resolve()));

/** Every run case of one turn, as the gateway puts the steps into runs. States: closed, open, live. */
export function RunCasesScene({ state, ready }: { state: string; ready: () => void }) {
  useEffect(() => {
    void (async () => {
      await frame();
      if (state === 'open') document.querySelectorAll<HTMLElement>('button[data-step-digest]').forEach((b) => b.click());
      await frame();
      ready();
    })();
  }, [ready, state]);
  const live = state === 'live';
  const iterations = (live ? runCases.live : runCases.settled) as unknown as TranscriptIteration[];
  return (
    <div className="mx-auto max-w-3xl p-4">
      <IterationTrace whole live={live} iterations={iterations} />
    </div>
  );
}
