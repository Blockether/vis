import { useEffect } from 'react';
import runCases from './run-cases.json';
import { AssistantMessage, IterationTrace, UserMessage } from '../components/ChatContent';
import type { TranscriptIteration } from '../lib/types';
const frame = () => new Promise<void>((resolve) => requestAnimationFrame(() => resolve()));

/** Every run case of one turn, as the gateway puts the steps into runs. States: closed, open, expanded, live. */
export function RunCasesScene({ state, ready }: { state: string; ready: () => void }) {
  useEffect(() => {
    void (async () => {
      await frame();
      if (state === 'open' || state === 'expanded') document.querySelectorAll<HTMLElement>('button[data-step-digest]').forEach((b) => b.click());
      await frame();
      while (document.querySelector('[data-transcript-part][aria-busy=true]')) await frame();
      if (state === 'expanded') {
        document.querySelectorAll<HTMLElement>('[data-tab-id="results"]').forEach((tab) => tab.click());
        await frame();
        const named = /^Expand (code|result|thinking)$/;
        for (let round = 0; round < 3; round += 1) {
          document.querySelectorAll<HTMLElement>('button[aria-label]').forEach((b) => {
            if (named.test(b.getAttribute('aria-label') ?? '')) b.click();
          });
          await frame();
        }
      }
      ready();
    })();
  }, [ready, state]);
  if (state === 'messages') {
    return (
      <div className="mx-auto max-w-3xl p-(--layout-lg)">
        <UserMessage>{'How do I filter files?\n```js\nfiles.filter(test)\n```'}</UserMessage>
        <AssistantMessage turn={{ turn_id: 'filter', content: [
          { id: 'example', type: 'prose', markdown: 'Use `filter` with a predicate.\n\n```js\nfiles.filter(test)\n```\n\n- Matches\n\n| File |\n| --- |\n| main.js |\n\n- Done\n  - Nested\n    1. Check\n       - File\n         - Name\n\n       | File |\n       | --- |\n       | main.js |' },
        ] }} />
      </div>
    );
  }
  const live = state === 'live';
  const iterations = (live ? runCases.live : runCases.settled) as unknown as TranscriptIteration[];
  return (
    <div className="mx-auto max-w-3xl p-(--layout-lg)">
      <IterationTrace whole live={live} iterations={iterations} />
    </div>
  );
}
