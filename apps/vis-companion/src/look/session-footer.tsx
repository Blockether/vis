import './session-footer.css';
import { useEffect } from 'react';
import { storyStep } from '../dev/story-steps';
import { STORY_LIVE_VIEW } from '../dev/story-data';
import type { BackgroundTask } from '../lib/gateway';
import task from '../../../../contract/fixtures/task.json';
import { renderSessionScreen, sessionFixture, subscriptionHub } from '../screens/session-screen-harness';
import type { TurnQueuedPayload } from '../lib/wire.generated';
import type { QueuedTurn } from '../lib/types';
import type { SceneView } from './registry';
import { live as liveTeam } from './team-data';

function mountFooter(state: string) {
  const sidebar = state === 'sidebar';
  const team = !sidebar && state !== 'running' && state !== 'queued';
  const agents = team ? liveTeam : [];
  const started = agents[0]?.created_at ?? Date.now() - 72_000;
  const session = sessionFixture({
    id: 'leader', title: 'Review the vote routes', status: 'running', live: true,
    current_turn_id: 'turn-2', running_started_at: started, running_created_at: started,
    running_position: 1, running_request: 'Separate the vote tables and check the migration.',
  });
  const events = subscriptionHub();
  const model = { provider: 'openai-codex', model: 'gpt-6-astra' };
  const tasks: BackgroundTask[] = [{ ...task, session_id: session.id, kind: 'tool', state: 'running', started_at: started }];
  let seq = 0;
  const messages = ['Check the mobile layout too.', 'Test the migration rollback.', 'Summarize the changes.'];
  let turns: QueuedTurn[] = sidebar || state === 'running' || state === 'team' ? [] :
    messages.map((request, i) => ({ turnId: `next-${i}`, request, preview: request, attachments: [] }));
  const mark = (id: string, deliver: TurnQueuedPayload['deliver']) => {
    turns = turns.map(row => row.turnId === id ? { ...row, deliver } : row);
    const row = turns.find(item => item.turnId === id);
    if (row) events.emit({ type: 'turn.queued.updated', seq: ++seq, turn_id: id,
      request: row.request, request_preview: row.preview, deliver });
  };
  return renderSessionScreen({
    session, attachSteps: [storyStep({ id: 'turn-2:1', status: 'running' })],
    subscriptions: {
      tasks: () => sidebar ? tasks : undefined,
      ...(!sidebar && { subscribeSession: events.subscribeSession }),
      subscribeConnection: (notify: (connected: boolean) => void) => {
        notify(true);
        return () => {};
      },
    },
    client: {
      cachedSessionModel: () => model,
      sessionModel: async () => model,
      liveViews: async () => sidebar ? [{ ...STORY_LIVE_VIEW, placement: 'panel' }] : [],
      suggestFiles: async () => [
        { name: 'src/', size: '', status: 'clean', age: '1d' },
        { name: 'routes.ts', size: '1KB', status: 'modified', age: '2m' },
      ],
      cachedAgents: () => agents,
      cachedQueuedTurns: () => turns,
      queuedTurns: async () => ({ turns, paused: null }),
      deleteQueuedTurn: async (_sid: string, id: string) => {
        turns = turns.filter(row => row.turnId !== id);
        events.emit({ type: 'turn.queued.deleted', seq: ++seq, turn_id: id, reason: 'cancelled' });
      },
      markQueuedTurn: async (_sid: string, id: string, deliver: TurnQueuedPayload['deliver']) => mark(id, deliver),
      sendQueueNow: async () => turns.forEach(row => mark(row.turnId, 'next_iteration')),
      moveQueuedTurn: async (_sid: string, id: string, position: number, deliver?: TurnQueuedPayload['deliver']) => {
        if (deliver) mark(id, deliver);
        const row = turns.find(item => item.turnId === id);
        if (!row) return;
        turns = turns.filter(item => item !== row);
        turns.splice(position - 1, 0, row);
        events.emit({ type: 'turn.queued.moved', seq: ++seq, turn_id: id, queue: turns.map(item => item.turnId) });
      },
      editQueuedTurn: async (_sid: string, id: string, _token: string, action: string,
        draft?: { request: string; displayRequest: string }) => {
        if (action === 'save' && draft) {
          turns = turns.map(row => row.turnId === id
            ? { ...row, request: draft.request, preview: draft.displayRequest } : row);
        }
        return turns.find(row => row.turnId === id);
      },
    },
  });
}

// Let SessionScreen own the layout, subscriptions and interactions. Only the data is local.
export const SessionFooterScene: SceneView = ({ state, ready }) => {
  useEffect(() => {
    let frame = requestAnimationFrame(() => {
      const view = mountFooter(state);
      view.container.className = 'fixed inset-0 flex flex-col bg-ink text-white';
      view.container.classList.add('look-session-footer');
      const footer = view.container.querySelector('footer')!;
      if (state === 'expanded') footer.querySelector<HTMLButtonElement>('[data-agent-dock] button[aria-expanded="false"]')?.click();
      frame = requestAnimationFrame(ready);
    });
    return () => cancelAnimationFrame(frame);
  }, [ready, state]);
  return null;
};
