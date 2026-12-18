// @vitest-environment jsdom
import { fireEvent, render, screen } from '@testing-library/react';
import { renderHook } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { useFindKey } from '../lib/find-key';
import { useOpenSessionHits } from './use-open-session-hits';
import { OpenSessionHits } from './OpenSessionHits';

function Hits({ client, sid, needle, onOpen }: {
  client: Parameters<typeof useOpenSessionHits>[0];
  sid: string;
  needle: string;
  onOpen: React.ComponentProps<typeof OpenSessionHits>['onOpen'];
}) {
  const hits = useOpenSessionHits(client, sid, needle);
  return <OpenSessionHits hits={hits} needle={needle} activeKey={null} onOpen={onOpen} />;
}

afterEach(() => {
  vi.restoreAllMocks();
  document.body.innerHTML = '';
});

const hit = (position: number, side: 'request' | 'reply') => ({
  turn_id: `t${position}`, turn_position: position, side, occurrence: 0,
  snippet: `the sample text ${position}`, offsets: [{ start: 4, end: 10 }],
});

it('lists the open session hits, one line each with its author, and opens one at its turn', async () => {
  const transcriptSearch = vi.fn(async () => ({
    hits: [hit(0, 'request'), ...Array.from({ length: 6 }, (_, i) => hit(i + 1, 'reply'))],
    total: 7, next_offset: null,
  }));
  const onOpen = vi.fn();
  render(<Hits client={{ transcriptSearch }} sid="s1" needle="sample" onOpen={onOpen} />);
  const first = await screen.findByRole('button', { name: /sample text 0\s*You/ });
  expect(transcriptSearch).toHaveBeenCalledWith('s1', 'sample', { matchCase: false, regex: false }, 0, expect.any(AbortSignal));
  expect(screen.getAllByRole('listitem')).toHaveLength(5);
  fireEvent.click(screen.getByRole('button', { name: 'Show 2 more' }));
  expect(screen.getAllByRole('listitem')).toHaveLength(7);
  fireEvent.click(first);
  expect(onOpen).toHaveBeenCalledWith({
    turnId: 't0', turnPosition: 0, side: 'request', part: undefined, occurrence: 0,
    terms: ['sample'], mode: { matchCase: false, regex: false },
  });
});

it('says when the open session has no match, and asks nothing without a query', async () => {
  const transcriptSearch = vi.fn(async () => ({ hits: [], total: 0, next_offset: null }));
  const { rerender } = render(<Hits client={{ transcriptSearch }} sid="s1" needle="" onOpen={() => {}} />);
  expect(transcriptSearch).not.toHaveBeenCalled();
  rerender(<Hits client={{ transcriptSearch }} sid="s1" needle="zzz" onOpen={() => {}} />);
  expect(await screen.findByText('No matches in this session.')).toBeTruthy();
});

it('opens the one search on Cmd/Ctrl+F and Alt+F, and refocuses its field when open', () => {
  const onFind = vi.fn();
  renderHook(() => useFindKey(onFind));
  expect(fireEvent.keyDown(document.body, { key: 'f', code: 'KeyF', metaKey: true })).toBe(false);
  expect(fireEvent.keyDown(document.body, { key: 'f', code: 'KeyF', ctrlKey: true })).toBe(false);
  // Option+F on a Mac types `ƒ`; the key code still names F.
  expect(fireEvent.keyDown(document.body, { key: 'ƒ', code: 'KeyF', altKey: true })).toBe(false);
  expect(onFind).toHaveBeenCalledTimes(3);
  expect(fireEvent.keyDown(document.body, { key: 'f', code: 'KeyF' })).toBe(true);
  const field = document.createElement('input');
  field.setAttribute('aria-label', 'Search session titles and messages');
  document.body.append(field);
  fireEvent.keyDown(document.body, { key: 'f', code: 'KeyF', metaKey: true });
  expect(onFind).toHaveBeenCalledTimes(3);
  expect(document.activeElement).toBe(field);
});

it('keeps the matched word near the start of long snippets', async () => {
  const transcriptSearch = vi.fn(async () => ({
    hits: [{ ...hit(0, 'reply'), snippet: 'old context '.repeat(15) + 'sample text' }],
    total: 1, next_offset: null,
  }));
  render(<Hits client={{ transcriptSearch }} sid="s1" needle="sample" onOpen={() => {}} />);
  const row = await screen.findByRole('button', { name: /sample text/ });
  expect(row.textContent!.indexOf('sample')).toBeLessThan(35);
});
