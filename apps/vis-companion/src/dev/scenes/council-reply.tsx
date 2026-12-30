import { SessionEventsContext } from '@/lib/session-events';
import { useEffect } from 'react';
import { AssistantMessage } from '@/scenes/ChatContent/ChatContent';
import { OpenSessionContext } from '@/lib/open-session';
import { storyTrace } from '@/dev/story-steps';
import type { HeldTurn } from '@/lib/types';
import { sessionRow } from '@/test-wire';
import { fakeClient, fakeHub } from './fake-client';
const frame = () => new Promise<void>((resolve) => requestAnimationFrame(() => resolve()));

const MESSAGE = [
  'Usunąłeś `target/secrets-bench` razem z `.worktrees/secrets-masking/target`. To były dane do benchmarku sekretów: CredData, harness, gitleaks i Secret Guard.',
  'Nie ruszaj `target/injection-bench` ani `target/wt/infer-bert`. Potwierdź, że je zostawisz.',
].join('\n');
const ANSWER = [
  'Sprzątając dysk, usunąłem też cudze dane. Razem z `.worktrees/secrets-masking/target` poszło `target/secrets-bench`, w którym inna sesja trzymała dane do benchmarku sekretów: CredData, harness, gitleaks i Secret Guard. Kopii nie ma. Ta sesja zbuduje to od nowa, jeśli będzie potrzebne.',
  '',
  '- Przeprosiłem w council (wpis 1130).',
  '- Dwa katalogi, o które prosiła ta sesja, są nietknięte:',
  '  - `target/injection-bench`: leży poza `target/wt`, więc ani `bin/wt sweep`, ani `bin/check` go nie ruszą.',
  '  - `target/wt/infer-bert`: `bin/wt sweep` go zostawi, bo należy do zarejestrowanego worktree `.worktrees/infer-bert`.',
  '- Od teraz usuwam tylko buildy, które sam zrobiłem, zgodnie z AGENTS.md.',
  '',
  'Testy TTS czekają na twoje „tak”.',
].join('\n');
const turn: HeldTurn = {
  ...storyTrace(),
  turn_id: 't24',
  position: 24,
  status: 'done',
  created_at: Date.parse('2026-12-12T21:27:50Z'),
  request_kind: 'council',
  council: {
    source: 'session',
    entry_id: 1129,
    thread_id: 1129,
    content: MESSAGE,
    author_session_id: 's-anti',
    author_title: 'Naprawa wklejania tekstu',
  },
  content: [{ id: 'answer', type: 'prose', markdown: ANSWER }],
};

const hub = fakeHub({ subscribeFleet: () => () => {} });

/** The reply opens the message; the sender links to its session. */
export function CouncilReplyScene({ state, ready }: { state: string; ready: () => void }) {
  const client = fakeClient({ session: async () => sessionRow({ live: state === 'running', was_failed: state === 'failed' }) });
  useEffect(() => {
    void (async () => {
      await frame();
      const chip = document.querySelector<HTMLElement>('[data-council] [data-slot="inline-button"]');
      if (state === 'open') chip?.click();
      if (state === 'hover') {
        chip?.dispatchEvent(new PointerEvent('pointerover', { bubbles: true, pointerType: 'mouse' }));
        chip?.dispatchEvent(new PointerEvent('pointerenter', { pointerType: 'mouse' }));
        await new Promise((resolve) => setTimeout(resolve, 400));
      }
      await frame();
      // Wait out the panel's entry animation, so the shot shows it settled.
      await Promise.all(document.getAnimations().filter((a) => a.effect?.getTiming().iterations !== Infinity).map((animation) => animation.finished));
      await frame();
      ready();
    })();
  }, [ready, state]);
  return (
    <div className="mx-auto max-w-3xl p-(--layout-lg)">
      <OpenSessionContext.Provider value={() => {}}>
        <SessionEventsContext.Provider value={hub}>
          <AssistantMessage turn={turn} client={client} whole settled />
        </SessionEventsContext.Provider>
      </OpenSessionContext.Provider>
    </div>
  );
}
