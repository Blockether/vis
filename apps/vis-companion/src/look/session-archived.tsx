import { useEffect } from 'react';
import { StepTrace } from '../components/ChatContent';
import { SessionArchivedBar } from '../components/SessionArchived';
import { storySteps } from '../dev/story-steps';

const steps = storySteps([
  {
    position: 1,
    user_input: [{ queued_turn_id: 'q1', request: 'Check that the gateway marks the session archived after a sync.' }],
  },
]);

const noop = () => {};
const ERROR = 'Gateway unreachable. Try again.';

export function SessionArchivedScene({ state, ready }: { state: string; ready: () => void }) {
  useEffect(ready, [ready, state]);
  return (
    <div className="flex h-dvh flex-col">
      <div className="mx-auto w-full max-w-3xl flex-1 overflow-hidden p-(--layout-lg)">
        <StepTrace whole steps={steps} />
      </div>
      <SessionArchivedBar
        archivedAt={new Date(2026, 11, 18, 14, 36).getTime()}
        isUnarchiving={state === 'busy'}
        error={state === 'bar-error' ? ERROR : null}
        onUnarchive={noop}
      />
    </div>
  );
}
