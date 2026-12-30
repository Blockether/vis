import { fireEvent, screen, within } from '@testing-library/react';
import { useEffect } from 'react';
import fixture from '../../../../../contract/fixtures/task.json';
import { storyStep } from '@/dev/story-steps';
import type { Task } from '@/lib/wire.generated';
import { renderSessionScreen, sessionFixture, subscriptionHub } from '@/scenes/Session/session-screen-harness';
import type { SceneView } from './registry';

const OUTPUT = [
  '   Compiling vis-events v0.1.0 (crates/gateway/vis-events)',
  '   Compiling vis-gateway-core v0.1.0 (crates/gateway/vis-gateway-core)',
  '    Finished `test` profile [unoptimized + debuginfo] target(s) in 41.20s',
  '     Running tests/replay.rs',
  'test a_cursor_gets_each_end_of_a_task_after_it ... ok',
];

/** Shells of the model, as the gateway sends them after three seconds. */
function shells(state: string): Task[] {
  const row = (id: string, label: string, seconds: number): Task => ({
    ...fixture, kind: 'shell', session_id: 'leader', id, label, name: `${id} shell`,
    state: 'running', started_at: Date.now() - seconds * 1000, detached: false,
  });
  const test = row('p2', 'cargo test -p vis-events -p vis-gateway-core --features identity-bootstrap -- replay', 74);
  return [row('p1', 'npm run dev', 912), state === 'stopping' ? { ...test, cancel_reason: 'person' } : test];
}

async function open(state: string) {
  const tasks = shells(state);
  const events = subscriptionHub();
  const session = sessionFixture({
    id: 'leader', title: 'Repair the replay', status: 'running', live: true, current_turn_id: 'turn-2',
  });
  const view = renderSessionScreen({
    session, attachSteps: [storyStep({ id: 'turn-2:1', status: 'running' })],
    subscriptions: { tasks: () => tasks, subscribeSession: events.subscribeSession },
    client: { taskLog: async () => OUTPUT },
  });
  view.container.className = 'fixed inset-0 flex bg-ink text-white';
  // The state before this one can have left the sidebar open.
  const toggle = await screen.findByRole('button', { name: 'Right sidebar' });
  if (!screen.queryByRole('tab', { name: 'Tasks' })) fireEvent.click(toggle);
  fireEvent.click(await screen.findByRole('tab', { name: 'Tasks' }));
  const panel = await screen.findByRole('region', { name: 'Tasks' });
  // The sidebar slides in.
  await new Promise(requestAnimationFrame);
  await Promise.all(document.getAnimations().filter((motion) => motion.effect?.getTiming().iterations !== Infinity)
    .map((motion) => motion.finished.catch(() => undefined)));
  if (state !== 'output') return;
  fireEvent.click(within(panel).getByRole('button', { name: /^cargo test/ }));
  await screen.findByLabelText(/^Output of cargo test/);
}

/** The Tasks panel in its real place, with two shells that the model started. */
export const TasksScene: SceneView = ({ state, ready }) => {
  useEffect(() => {
    let isShown = true;
    // The harness has its own root, so it waits for the end of this render.
    const frame = requestAnimationFrame(() => void open(state).then(() => { if (isShown) ready(); }));
    return () => { isShown = false; cancelAnimationFrame(frame); };
  }, [ready, state]);
  return null;
};
