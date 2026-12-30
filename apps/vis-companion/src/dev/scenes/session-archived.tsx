import { useEffect } from 'react';
import { storyStep } from '@/dev/story-steps';
import { renderSessionScreen, sessionFixture } from '@/scenes/Session/session-screen-harness';
import type { SceneView } from './registry';

const ERROR = 'Gateway unreachable. Try again.';

// Let SessionScreen own the layout, so the bar stands under the real header.
export const SessionArchivedScene: SceneView = ({ state, ready }) => {
  useEffect(() => {
    let frame = requestAnimationFrame(() => {
      const view = renderSessionScreen({
        session: sessionFixture({
          title: 'Check the archive after a sync',
          archived_at: new Date(2026, 11, 18, 14, 36).getTime(),
        }),
        attachSteps: [storyStep({ id: 't1:1' })],
        client: {
          setSessionArchived: () => (state === 'busy' ? new Promise(() => {}) : Promise.reject(new Error(ERROR))),
        },
      });
      view.container.className = 'fixed inset-0 flex flex-col bg-ink text-white';
      if (state !== 'bar') view.getByRole('button', { name: 'Unarchive' }).click();
      frame = requestAnimationFrame(ready);
    });
    return () => cancelAnimationFrame(frame);
  }, [ready, state]);
  return null;
};
