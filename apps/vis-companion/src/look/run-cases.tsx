import { useEffect } from 'react';
import runCases from './run-cases.json';
import { AssistantMessage, StepTrace, UserMessage } from '../components/ChatContent';
import { transcriptColumnClass } from '../components/transcript-column';
import type { GatewayClient } from '../lib/gateway';
import { storySteps, storyTrace } from '../dev/story-steps';
import type { Step } from '../lib/wire.generated';
import { iterationAttachment } from '../test-wire';

const preview = 'data:text/html,' + encodeURIComponent('<p>Preview</p>');
const client = {
  retainAttachment: () => () => {},
  attachmentUrl: async () => preview,
} as unknown as GatewayClient;
// Two steps share the first frame. One frame stands above a note, one above the answer.
const previews = storySteps(['Here is the first draft.', '', 'Now the last one.'].map((note, index) => ({
  id: `preview-${index}`,
  position: index + 1,
  run: { head: index + 1, kind: 'steps' },
  assistant_prose: note,
  blocks: [{ code: 'await visualize(html)', duration_ms: 20 }],
  attachments: [iterationAttachment({ iteration_id: `preview-${index}`, filename: `draft-${index}.visualize.html`, media_type: 'text/html', size: 20 })],
})));
// Code outside the block failed: in a project file, in a helper of an earlier block, in a file that cannot be read.
const failures = storySteps([{
  id: 'failures',
  position: 1,
  run: { head: 1, kind: 'steps' },
  blocks: [
    { status: 'failed', code: 'rows = load("orders.json")\ntotals(rows)', error: "KeyError: 'price'",
      result_detail: { span: { start: 27, end: 39 }, outside: { name: 'totals', path: 'src/shop/billing/invoice_totals.py',
        text: 'def totals(rows):\n    # Each row must have a price in the smallest unit of the currency, before tax and before any discount of the shop.\n    return sum(row["price"] * row["count"] for row in rows)', start_line: 98, line: 100 } } },
    { status: 'failed', code: 'first([])', error: 'IndexError: list index out of range',
      result_detail: { span: { start: 0, end: 9 }, outside: { name: 'first', text: 'def first(rows):\n    return rows[0]', start_line: 1, line: 2 } } },
    { status: 'failed', display_language: 'clj', code: '(shop/total [])', error: 'IndexOutOfBoundsException',
      result_detail: { span: { start: 0, end: 15 }, outside: { path: 'src/shop.clj', text: '', start_line: 3, line: 3 } } },
  ],
}]);
const frame = () => new Promise<void>((resolve) => requestAnimationFrame(() => resolve()));

/** Every run case of one turn, as the gateway puts the steps into runs. States: closed, open, expanded, live, visualization, failed. */
export function RunCasesScene({ state, ready }: { state: string; ready: () => void }) {
  useEffect(() => {
    void (async () => {
      await frame();
      if (state === 'open' || state === 'expanded' || state === 'failed') document.querySelectorAll<HTMLElement>('button[data-step-digest]').forEach((b) => b.click());
      await frame();
      while (document.querySelector('[data-transcript-part][aria-busy=true]')) await frame();
      while (state === 'visualization' && document.querySelectorAll('iframe').length < previews.length) await frame();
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
      <div className={transcriptColumnClass({ empty: false })}>
        <UserMessage>{'How do I filter files?\n```js\nfiles.filter(test)\n```'}</UserMessage>
        <AssistantMessage turn={{ turn_id: 'filter', ...storyTrace(), content: [
          { id: 'example', type: 'prose', markdown: 'Use `filter` with a predicate.\n\n```js\nfiles.filter(test)\n```\n\n- Matches\n\n| File |\n| --- |\n| main.js |\n\n- Done\n  - Nested\n    1. Check\n       - File\n         - Name\n\n       | File |\n       | --- |\n       | main.js |' },
        ] }} />
      </div>
    );
  }
  if (state === 'visualization') {
    return (
      <div className="transcript-column mx-auto max-w-3xl p-(--layout-lg)">
        <AssistantMessage client={client} sid="look" turn={{ turn_id: 'previews', ...storyTrace(previews), content: [
          { id: 'answer', type: 'prose', markdown: 'Both drafts are above.' },
        ] }} />
      </div>
    );
  }
  const live = state === 'live';
  const steps = state === 'failed' ? failures : (live ? runCases.live : runCases.settled) as unknown as Step[];
  return (
    <div className="transcript-column mx-auto max-w-3xl p-(--layout-lg)">
      <StepTrace whole live={live} steps={steps} />
    </div>
  );
}
