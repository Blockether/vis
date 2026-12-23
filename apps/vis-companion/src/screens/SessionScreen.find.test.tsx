// @vitest-environment jsdom
import { createRef } from 'react';
import { act, screen, waitFor } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { JUMP_MARGIN } from '../lib/transcript-outline';
import type { SessionScreenHandle } from './SessionScreen';
import { renderSessionScreen, turnRow, turnStep } from './session-screen-harness';

afterEach(() => vi.restoreAllMocks());

it.each([
  { side: 'request', term: 'Turn 0' },
  { side: 'reply', term: 'number 0' },
] as const)('pages in an old $side and seats its first match, not its turn header', async ({ side, term }) => {
  const turns = Array.from({ length: 64 }, (_, position) => turnRow({
    turn_id: `t${position}`, position: position + 1, request: `Turn ${position}`,
    steps: [turnStep(`t${position}`, 1, { status: 'done', assistant_prose: `Reply number ${position}.` })],
  }));
  let offset = 56;
  const transcriptEarlier = vi.fn(async () => { offset = 0; return turns; });
  const sessionRef = createRef<SessionScreenHandle>();
  const { getByRole } = renderSessionScreen({ sessionRef, client: {
    cachedTranscript: () => turns.slice(offset), transcriptWindow: () => ({ offset, total: turns.length }),
    transcriptEarlier,
  } });
  await screen.findByText('Turn 63');
  expect(screen.queryByText('Turn 0')).toBeNull();
  const viewport = getByRole('region', { name: 'Transcript' });
  Object.defineProperties(viewport, { clientHeight: { value: 500 }, scrollHeight: { value: 5000 } });
  viewport.scrollTop = 100;
  vi.spyOn(viewport, 'getBoundingClientRect').mockReturnValue(new DOMRect(0, 100, 800, 500));
  const createRange = Document.prototype.createRange;
  vi.spyOn(document, 'createRange').mockImplementation(() => Object.assign(createRange.call(document), {
    getBoundingClientRect: () => new DOMRect(0, 330, 100, 20),
  }));
  let landing: { found: boolean; scrollTop: number } | undefined;
  act(() => { void sessionRef.current!.revealHit({ turnId: 't0', turnPosition: 0, side, terms: [term] })
    .then((found) => { landing = { found, scrollTop: viewport.scrollTop }; }); });
  await waitFor(() => expect(landing).toBeDefined());
  expect({ landing, calls: transcriptEarlier.mock.calls.length, row: viewport.querySelector('[data-turn-id=t0]')?.textContent }).toEqual({
    landing: { found: true, scrollTop: 100 + 330 - 100 - JUMP_MARGIN }, calls: 1,
    row: expect.stringContaining('Reply number 0.'),
  });
  expect(transcriptEarlier).toHaveBeenCalledOnce();
  const row = viewport.querySelector('[data-turn-id=t0]');
  expect(row).toHaveTextContent('Reply number 0.');
  expect(row).toHaveAttribute('aria-posinset', '1');
  expect(row).toHaveAttribute('aria-setsize', '64');
});
