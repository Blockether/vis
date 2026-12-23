import './session-footer.css';
import { useEffect, useRef } from 'react';
import { renderSessionScreen, sessionFixture, subscriptionHub } from '../screens/session-screen-harness';
import type { QueuedTurn, QueuedTurnDeliver } from '../lib/types';
import type { SceneView } from './registry';
import { live as liveTeam } from './team-block';

function mountFooter(state: string) {
  const team = state !== 'running' && state !== 'queued';
  const agents = team ? liveTeam : [];
  const started = agents[0]?.created_at ?? Date.now() - 72_000;
  const session = sessionFixture({
    id: 'leader', title: 'Review the vote routes', status: 'running', live: true,
    current_turn_id: 'turn-2', running_started_at: started, running_created_at: started,
    running_position: 1, running_request: 'Separate the vote tables and check the migration.',
  });
  const events = subscriptionHub();
  let seq = 0;
  let turns: QueuedTurn[] = state === 'running' || state === 'team' ? [] : [{
    turnId: 'next', request: 'Check the mobile layout too.', preview: 'Check the mobile layout too.', attachments: [],
  }];
  return renderSessionScreen({
    session, attachIteration: 1,
    subscriptions: {
      subscribeSession: events.subscribeSession,
      subscribeConnection: (notify: (connected: boolean) => void) => {
        notify(true);
        return () => {};
      },
    },
    client: {
      cachedAgents: () => agents,
      cachedQueuedTurns: () => turns,
      queuedTurns: async () => ({ turns, paused: null }),
      deleteQueuedTurn: async (_sid: string, id: string) => {
        turns = turns.filter(row => row.turnId !== id);
        events.emit({ type: 'turn.queued.deleted', seq: ++seq, turn_id: id, reason: 'cancelled' });
      },
      markQueuedTurn: async (_sid: string, id: string, deliver: QueuedTurnDeliver) => {
        turns = turns.map(row => row.turnId === id ? { ...row, deliver } : row);
        const row = turns.find(item => item.turnId === id);
        if (row) events.emit({ type: 'turn.queued.updated', seq: ++seq, turn_id: id,
          request: row.request, request_preview: row.preview, deliver });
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

// Separate documents give each live screen its own viewport, shortcuts and dialogs.
function Comparison({ ready }: { ready: () => void }) {
  const pair = useRef<HTMLDivElement>(null);
  useEffect(() => {
    let frame: number;
    const check = () => {
      const screens = pair.current?.querySelectorAll('iframe');
      if (screens?.length === 2 && [...screens].every(screen => screen.contentDocument?.body?.dataset.lookReady)) ready();
      else frame = requestAnimationFrame(check);
    };
    check();
    return () => cancelAnimationFrame(frame);
  }, [ready]);
  const theme = document.documentElement.dataset.theme;
  return (
    <div ref={pair} className="footer-comparison face-app text-dialog-foreground">
      {(['stacked', 'inline'] as const).map((variant, index) => {
        const title = index === 0 ? 'A · Separate rows' : 'B · Shared row';
        const url = `look.html?scene=SessionFooter&state=${variant}&theme=${encodeURIComponent(theme ?? '')}`;
        return (
          <section key={variant}>
            <a className="type-turn-meta hover:text-accent-ink" href={url}>{title} ↗</a>
            <iframe title={title} src={url} />
          </section>
        );
      })}
    </div>
  );
}

// Let SessionScreen own the layout, subscriptions and interactions. Only the data is local.
export const SessionFooterScene: SceneView = ({ state, ready }) => {
  useEffect(() => {
    if (state === 'compare') return;
    let frame = requestAnimationFrame(() => {
      const view = mountFooter(state);
      view.container.className = 'fixed inset-0 flex flex-col bg-ink text-white';
      if (state === 'stacked' || state === 'inline') view.container.dataset.footerVariant = state;
      const footer = view.container.querySelector('footer')!;
      if (state === 'expanded') footer.querySelector<HTMLButtonElement>('[data-agent-dock] button[aria-expanded="false"]')?.click();
      frame = requestAnimationFrame(ready);
    });
    return () => cancelAnimationFrame(frame);
  }, [ready, state]);
  return state === 'compare' ? <Comparison ready={ready} /> : null;
};
