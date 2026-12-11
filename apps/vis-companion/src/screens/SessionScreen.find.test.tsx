// @vitest-environment jsdom
import { fireEvent, render, screen } from '@testing-library/react';
import { expect, it, vi } from 'vitest';
import { useRef } from 'react';
import { SessionFind } from '../components/SessionFind';
import { useSessionFind } from '../lib/use-session-find';
import { renderSessionScreen } from './session-screen-harness';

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
