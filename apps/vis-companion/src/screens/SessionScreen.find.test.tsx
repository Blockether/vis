// @vitest-environment jsdom
import { createRef, useRef } from 'react';
import { act, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { SessionFind } from '../components/SessionFind';
import { useSessionFind } from '../lib/use-session-find';
import { GatewayError } from '../lib/gateway';
import { JUMP_MARGIN } from '../lib/transcript-outline';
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
    landing: { found: true, scrollTop: 100 + 330 - 100 - JUMP_MARGIN }, calls: 1,
    row: expect.stringContaining('Reply number 0.'),
  });
  expect(transcriptEarlier).toHaveBeenCalledOnce();
  const row = viewport.querySelector('[data-turn-id=t0]');
  expect(row).toHaveTextContent('Reply number 0.');
  expect(row).toHaveAttribute('aria-posinset', '1');
  expect(row).toHaveAttribute('aria-setsize', '64');
});

it('takes Cmd/Ctrl+F and Alt+F anywhere in the app, and Escape restores focus', async () => {
  const transcriptSearch = vi.fn(async () => ({ hits: [], total: 0, next_offset: null }));
  renderSessionScreen({ client: { transcriptSearch } });
  const composer = await screen.findByLabelText('Message Vis');
  composer.focus();
  expect(fireEvent.keyDown(composer, { key: 'f', metaKey: true })).toBe(false);
  const find = screen.getByRole('searchbox', { name: 'Find in transcript' });
  expect(document.activeElement).toBe(find);
  fireEvent.change(find, { target: { value: 'sample' } });
  expect(await screen.findByText('No matches')).toBeTruthy();
  expect(transcriptSearch).toHaveBeenCalledWith(expect.any(String), 'sample', { matchCase: false, regex: false }, 0, expect.any(AbortSignal));
  expect(fireEvent.keyDown(find, { key: 'Escape' })).toBe(false);
  expect(screen.queryByRole('searchbox')).toBeNull();
  expect(document.activeElement).toBe(composer);
  expect(fireEvent.keyDown(document.body, { key: 'f', code: 'KeyF', ctrlKey: true })).toBe(false);
  expect(screen.getByRole('searchbox', { name: 'Find in transcript' })).toBeTruthy();
  fireEvent.keyDown(screen.getByRole('searchbox'), { key: 'Escape' });
  // Option+F on a Mac types `ƒ`; the key code still names F.
  expect(fireEvent.keyDown(document.body, { key: 'ƒ', code: 'KeyF', altKey: true })).toBe(false);
  expect(screen.getByRole('searchbox', { name: 'Find in transcript' })).toBeTruthy();
});

it('pages the result set and wraps with Enter and Shift+Enter', async () => {
  const hit = (n: number) => ({
    turn_id: `turn-${n}`, turn_position: n, side: 'request' as const, occurrence: 0,
    snippet: 'sample', offsets: [{ start: 0, end: 6 }],
  });
  const transcriptSearch = vi.fn(async (_sid: string, _q: string, _mode: unknown, offset: number) => ({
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
    const find = useSessionFind({ client, sid: 'session', isActive: true, reveal,
      live: { id: 'stream', request: 'foo', answer: 'Streaming a unique answer', iterations: [], startedAt: 0, status: 'running' },
    });
    return <section ref={surface}><button onClick={find.open}>Open find</button><SessionFind find={find} /></section>;
  }
  render(<Probe />);
  fireEvent.click(screen.getByText('Open find'));
  fireEvent.change(screen.getByRole('searchbox'), { target: { value: 'unique' } });
  await screen.findByText('1 of 1');
  expect(reveal).toHaveBeenCalledWith({ turnId: 'stream', side: 'reply', part: 'live-answer', occurrence: 0, terms: ['unique'],
    mode: { matchCase: false, regex: false } });
});

it('matches case and reads regex when the toggles are on, and names a bad pattern', async () => {
  const transcriptSearch = vi.fn(async (_sid: string, q: string, mode: { regex: boolean }) => {
    if (mode.regex && q === '(') throw new GatewayError(400, 'Invalid regex');
    return { hits: [], total: 0, next_offset: null };
  });
  const reveal = vi.fn(async () => true);
  function Probe() {
    const find = useSessionFind({ client: { transcriptSearch }, sid: 'session', isActive: true, reveal,
      live: { id: 'stream', request: 'foo', answer: 'Stream 42, stream 7', iterations: [], startedAt: 0, status: 'running' },
    });
    return <section><button onClick={find.open}>Open find</button><SessionFind find={find} /></section>;
  }
  render(<Probe />);
  fireEvent.click(screen.getByText('Open find'));
  const find = screen.getByRole('searchbox');
  fireEvent.change(find, { target: { value: 'stream' } });
  await screen.findByText('1 of 2');
  const matchCase = screen.getByRole('button', { name: 'Match case' });
  fireEvent.click(matchCase);
  expect(matchCase).toHaveAttribute('aria-pressed', 'true');
  expect(await screen.findByText('1 of 1')).toBeTruthy();
  fireEvent.change(find, { target: { value: '\\d+' } });
  expect(await screen.findByText('No matches')).toBeTruthy();
  fireEvent.click(screen.getByRole('button', { name: 'Use regular expression' }));
  expect(await screen.findByText('1 of 2')).toBeTruthy();
  await vi.waitFor(() => expect(transcriptSearch).toHaveBeenLastCalledWith('session', '\\d+', { matchCase: true, regex: true }, 0, expect.any(AbortSignal)));
  expect(reveal).toHaveBeenLastCalledWith(expect.objectContaining({ terms: ['\\d+'], mode: { matchCase: true, regex: true } }));
  fireEvent.change(find, { target: { value: '(' } });
  expect(await screen.findByText('Invalid regex')).toBeTruthy();
});

it('seats the picked find match in the session and clears its highlight on close', async () => {
  const turns = Array.from({ length: 8 }, (_, position) => ({
    turn_id: `t${position}`, position: position + 1, request: `Turn ${position}`,
    status: 'completed', iterations: [{ assistant_prose: `Reply number ${position}.` }],
  }));
  const transcriptSearch = vi.fn(async () => ({
    hits: [{ turn_id: 't2', turn_position: 2, side: 'reply' as const, occurrence: 0, snippet: 'number 2', offsets: [{ start: 0, end: 8 }] }],
    total: 1, next_offset: null,
  }));
  const highlights = { set: vi.fn(), delete: vi.fn() };
  vi.stubGlobal('CSS', { ...globalThis.CSS, highlights });
  vi.stubGlobal('Highlight', class { constructor(..._ranges: Range[]) {} });
  const { getByRole } = renderSessionScreen({ client: {
    cachedTranscript: () => turns, transcriptWindow: () => ({ offset: 0, total: turns.length }), transcriptSearch,
  } });
  await screen.findByText('Turn 7');
  const viewport = getByRole('region', { name: 'Transcript' });
  Object.defineProperties(viewport, { clientHeight: { value: 500 }, scrollHeight: { value: 5000 } });
  viewport.scrollTop = 100;
  vi.spyOn(viewport, 'getBoundingClientRect').mockReturnValue(new DOMRect(0, 100, 800, 500));
  const createRange = Document.prototype.createRange;
  vi.spyOn(document, 'createRange').mockImplementation(() => Object.assign(createRange.call(document), {
    getBoundingClientRect: () => new DOMRect(0, 330, 100, 20),
  }));
  fireEvent.click(screen.getByRole('button', { name: 'Find in transcript' }));
  const find = screen.getByRole('searchbox');
  const bar = find.closest('search')!;
  fireEvent.change(find, { target: { value: 'number 2' } });
  await screen.findByText('1 of 1');
  await vi.waitFor(() => expect(bar.getAttribute('data-find-visible')).toBe('true'));
  expect(viewport.scrollTop).toBe(100 + 330 - 100 - JUMP_MARGIN);
  expect(highlights.set).toHaveBeenCalledWith('transcript-hit-active', expect.anything());
  highlights.delete.mockClear();
  fireEvent.keyDown(find, { key: 'Escape' });
  expect(highlights.delete).toHaveBeenCalledWith('transcript-hit-active');
  vi.unstubAllGlobals();
});
