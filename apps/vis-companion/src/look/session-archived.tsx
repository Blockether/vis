import { useEffect } from 'react';
import { IterationTrace } from '../components/ChatContent';
import { SessionArchivedBar, SessionArchivedDialog } from '../components/SessionArchived';
import type { TranscriptIteration } from '../lib/types';
const frame = () => new Promise<void>((resolve) => requestAnimationFrame(() => resolve()));

const iterations: TranscriptIteration[] = [
  {
    position: 1,
    user_input: [{ request: 'Check that the gateway marks the session archived after a sync.' }],
  } as TranscriptIteration,
];

const noop = () => {};
const ERROR = 'Gateway unreachable. Try again.';

/** An archived session: the dialog when the archive arrives, then the bar in place of the composer. */
export function SessionArchivedScene({ state, ready }: { state: string; ready: () => void }) {
  useEffect(() => {
    void (async () => {
      await frame();
      // Shoot the dialog at rest, not in the middle of its entry.
      await Promise.all(document.getAnimations().map((animation) => animation.finished));
      await frame();
      ready();
    })();
  }, [ready, state]);
  const error = state.endsWith('error') ? ERROR : null;
  return (
    <div className="flex h-dvh flex-col">
      <div className="mx-auto w-full max-w-3xl flex-1 overflow-hidden p-4">
        <IterationTrace whole iterations={iterations} />
      </div>
      <div className="mx-auto w-full max-w-3xl p-3">
        <SessionArchivedBar isUnarchiving={state === 'busy'} error={state === 'bar-error' ? ERROR : null} onUnarchive={noop} />
      </div>
      {state.startsWith('dialog') && (
        <SessionArchivedDialog isUnarchiving={false} error={error} onUnarchive={noop} onClose={noop} />
      )}
    </div>
  );
}
