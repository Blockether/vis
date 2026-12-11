// @vitest-environment jsdom
import { createRef, useRef } from 'react';
import { act, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { SessionFind } from '../components/SessionFind';
import { useSessionFind } from '../lib/use-session-find';
import type { SessionScreenHandle } from './SessionScreen';
import { renderSessionScreen } from './session-screen-harness';

afterEach(() => vi.restoreAllMocks());

it.each([
  { side: 'request', term: 'Turn 0' },
  { side: 'reply', term: 'number 0' },
] as const)('pages in an old $side and seats its first match, not its turn header', async ({ side, term }) => {
  const turns = Array.from({ length: 64 }, (_, position) => ({
    turn_id: `t${position}`, position: position + 1, request: `Turn ${position}`,
    status: 'completed', iterations: [{ assistant_prose: `Reply number ${position}.` }],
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
    // Centred: the 20 px match sits in the middle of the 500 px viewport.
    landing: { found: true, scrollTop: 100 + 330 - 100 - (500 - 20) / 2 }, calls: 1,
    row: expect.stringContaining('Reply number 0.'),
  });
  expect(transcriptEarlier).toHaveBeenCalledOnce();
  const row = viewport.querySelector('[data-turn-id=t0]');
  expect(row).toHaveTextContent('Reply number 0.');
  expect(row).toHaveAttribute('aria-posinset', '1');
  expect(row).toHaveAttribute('aria-setsize', '64');
});

it('puts a landed hit back when the browser clamps the scroller under it', async () => {
  const turns = Array.from({ length: 8 }, (_, position) => ({
    turn_id: `t${position}`, position: position + 1, request: `Turn ${position}`,
    status: 'completed', iterations: [{ assistant_prose: `Reply number ${position}.` }],
  }));
  const sessionRef = createRef<SessionScreenHandle>();
  const { getByRole } = renderSessionScreen({ sessionRef, client: {
    cachedTranscript: () => turns, transcriptWindow: () => ({ offset: 0, total: turns.length }),
  } });
  await screen.findByText('Turn 7');
  const viewport = getByRole('region', { name: 'Transcript' });
  Object.defineProperties(viewport, { clientHeight: { value: 500 }, scrollHeight: { value: 5000 } });
  viewport.scrollTop = 100;
  vi.spyOn(viewport, 'getBoundingClientRect').mockReturnValue(new DOMRect(0, 100, 800, 500));
  // The match is 330 px down the content: it moves with the scroller.
  const createRange = Document.prototype.createRange;
  vi.spyOn(document, 'createRange').mockImplementation(() => Object.assign(createRange.call(document), {
    getBoundingClientRect: () => new DOMRect(0, 100 + 430 - viewport.scrollTop, 100, 20),
  }));
  let found: boolean | undefined;
  act(() => { void sessionRef.current!.revealHit({ turnId: 't2', turnPosition: 2, side: 'request', terms: ['Turn 2'] })
    .then((value) => { found = value; }); });
  await waitFor(() => expect(found).toBe(true));
  const landed = 430 - 240;
  expect(viewport.scrollTop).toBe(landed);
  fireEvent.scroll(viewport);
  await act(() => new Promise<void>((done) => requestAnimationFrame(() => done())));
  // A chunk leaves for one forced layout, and the browser clamps the scroller. No reader moved it.
  act(() => { viewport.querySelector('[data-turn-id=t0]')!.append(document.createElement('span')); });
  viewport.scrollTop = landed - 120;
  fireEvent.scroll(viewport);
  await act(() => new Promise<void>((done) => requestAnimationFrame(() => done())));
  expect(viewport.scrollTop).toBe(landed);
});

it('takes Cmd/Ctrl+F only in the session, and Escape restores focus', async () => {
  const transcriptSearch = vi.fn(async () => ({ hits: [], total: 0, next_offset: null }));
  renderSessionScreen({ client: { transcriptSearch } });
  const composer = await screen.findByLabelText('Message Vis');
  composer.focus();
  expect(fireEvent.keyDown(composer, { key: 'f', metaKey: true })).toBe(false);
  const find = screen.getByRole('searchbox', { name: 'Find in transcript' });
  expect(document.activeElement).toBe(find);
  fireEvent.change(find, { target: { value: 'sample' } });
  expect(await screen.findByText('No matches')).toBeTruthy();
  expect(transcriptSearch).toHaveBeenCalledWith(expect.any(String), 'sample', 0, expect.any(AbortSignal));
  expect(fireEvent.keyDown(find, { key: 'Escape' })).toBe(false);
  expect(screen.queryByRole('searchbox')).toBeNull();
  expect(document.activeElement).toBe(composer);
  expect(fireEvent.keyDown(document.body, { key: 'f', ctrlKey: true })).toBe(true);
});

it('pages the result set and wraps with Enter and Shift+Enter', async () => {
  const hit = (n: number) => ({
    turn_id: `turn-${n}`, turn_position: n, side: 'request' as const,
    snippet: 'sample', offsets: [{ start: 0, end: 6 }],
  });
  const transcriptSearch = vi.fn(async (_sid: string, _q: string, offset: number) => ({
    hits: offset === 0 ? Array.from({ length: 100 }, (_, i) => hit(i)) : [hit(100)],
    total: 101,
    next_offset: offset === 0 ? 100 : null,
  }));
  renderSessionScreen({ client: { transcriptSearch } });
  fireEvent.click(await screen.findByRole('button', { name: 'Find in transcript' }));
  const find = screen.getByRole('searchbox');
  const bar = find.closest('search')!;
  fireEvent.change(find, { target: { value: 'sample' } });
  await screen.findByText('1 of 101');
  expect(bar.getAttribute('data-find-turn-id')).toBe('turn-0');
  fireEvent.keyDown(find, { key: 'Enter', shiftKey: true });
  await vi.waitFor(() => expect(bar.getAttribute('data-find-turn-id')).toBe('turn-100'));
  expect(screen.getByText('101 of 101')).toBeTruthy();
  fireEvent.keyDown(find, { key: 'Enter' });
  await vi.waitFor(() => expect(bar.getAttribute('data-find-turn-id')).toBe('turn-0'));
  expect(screen.getByText('1 of 101')).toBeTruthy();
});

it('finds text that has only streamed to the client', async () => {
  const client = { transcriptSearch: vi.fn(async () => ({ hits: [], total: 0, next_offset: null })) };
  const reveal = vi.fn(async () => true);
  function Probe() {
    const surface = useRef<HTMLElement>(null);
    const find = useSessionFind({ client, sid: 'session', surface, isActive: true, reveal,
      live: { id: 'stream', request: 'foo', answer: 'Streaming a unique answer', iterations: [], startedAt: 0, status: 'running' },
    });
    return <section ref={surface}><button onClick={find.open}>Open find</button><SessionFind find={find} /></section>;
  }
  render(<Probe />);
  fireEvent.click(screen.getByText('Open find'));
  fireEvent.change(screen.getByRole('searchbox'), { target: { value: 'unique' } });
  await screen.findByText('1 of 1');
  expect(reveal).toHaveBeenCalledWith({ turnId: 'stream', side: 'reply', part: 'live-answer', terms: ['unique'] });
});

it('finds a step that is still streaming, but leaves committed steps to the gateway', async () => {
  const client = { transcriptSearch: vi.fn(async () => ({ hits: [], total: 0, next_offset: null })) };
  const reveal = vi.fn(async () => true);
  function Probe() {
    const surface = useRef<HTMLElement>(null);
    const find = useSessionFind({ client, sid: 'session', surface, isActive: true, reveal,
      live: { id: 'stream', request: 'foo', answer: '', startedAt: 0, status: 'running', iterations: [
        { id: 'stored', position: 1, assistant_prose: 'unique in the stored step' },
        { position: 2, settled: true, assistant_prose: 'unique in the committed step' },
        { position: 3, assistant_prose: 'unique while it streams' },
      ] },
    });
    return <section ref={surface}><button onClick={find.open}>Open find</button><SessionFind find={find} /></section>;
  }
  render(<Probe />);
  fireEvent.click(screen.getByText('Open find'));
  fireEvent.change(screen.getByRole('searchbox'), { target: { value: 'unique' } });
  await screen.findByText('1 of 1');
  expect(reveal).toHaveBeenCalledWith({ turnId: 'stream', side: 'reply', terms: ['unique'] });
});
