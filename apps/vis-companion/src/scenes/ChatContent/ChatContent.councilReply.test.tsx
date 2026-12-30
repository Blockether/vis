// @vitest-environment jsdom

import { act, fireEvent, render, screen } from '@testing-library/react';
import { describe, expect, it, vi } from 'vitest';
import { OpenSessionContext } from '@/lib/open-session';
import type { GatewayClient } from '@/lib/gateway';
import { SessionEventsContext } from '@/lib/session-events';
import type { SessionSubscriptionHub } from '@/lib/subscriptions';
import type { SseEvent, HeldTurn } from '@/lib/types';
import { AssistantMessage } from './ChatContent';
import { StoredTurnRow } from '@/scenes/TranscriptRows/TranscriptRows';
import { storyTrace } from '@/dev/story-steps';
import type { TurnCouncilEntry } from '@/lib/wire.generated';
import authorFixture from '../../../../../contract/fixtures/message-authors.json';
import { sseEvent } from '@/test-events';

const turn = {
  turn_id: 't', ...storyTrace(),
  request_kind: 'council',
  request: 'Keep target/injection-bench.',
  council: { entry_id: 1, thread_id: 1, content: 'Keep target/injection-bench.', author_session_id: 'anti', author_title: 'Anti injection' },
  content: [{ id: 'answer', type: 'prose', markdown: 'Kept.' }],
} as unknown as HeldTurn;

describe('Council reply', () => {
  it('previews the original Space question without treating ordinary JSON as a reply', () => {
    const mention: HeldTurn = { ...turn, request_kind: 'user', council: undefined, request: 'Which folder?',
      content: [{ type: 'prose', id: 't:space-reply', markdown: 'The current folder.' }] };
    const view = render(<AssistantMessage turn={mention} />);
    expect(screen.getByText('The current folder.')).toBeVisible();
    fireEvent.click(screen.getByRole('button', { name: 'Space' }));
    expect(screen.getByRole('dialog')).toHaveTextContent('Which folder?');
    const raw = '{"publish":"Example","files":[]}';
    view.rerender(<AssistantMessage turn={{ ...mention, content: [{ type: 'prose', id: 't:content:1', markdown: raw }] }} />);
    expect(screen.queryByRole('button', { name: 'Space' })).toBeNull();
    expect(screen.getByText(raw)).toBeVisible();
  });

  // User report 2026-12-28: `Agent 0a4afeb4` did not tell which session wrote.
  it('names each Council sender by the title of its session', () => {
    const entry = authorFixture.council_entry as TurnCouncilEntry;
    const council = { ...turn.council!, entries: [
      { ...entry, author_title: 'Anti injection' },
      { ...entry, entry_id: 3, author_title: 'A long title of the second sender', content: 'Second.' },
    ] };
    render(<AssistantMessage turn={{ ...turn, council, author: entry.author }} />);
    fireEvent.click(screen.getByRole('button', { name: 'Anti injection' }));
    expect([...screen.getByRole('dialog').querySelectorAll('[data-message-author]')].map(node => node.textContent)).toEqual([
      'Anti injection', 'A long title of the second sender',
    ]);
  });

  it.each([false, true])('shows the alias of a Council sender without a title at phone width %s', (phone) => {
    vi.stubGlobal('matchMedia', (query: string) => ({
      matches: phone && query === '(width < 40rem)',
      addEventListener: vi.fn(), removeEventListener: vi.fn(),
    }));
    const entry = authorFixture.council_entry as TurnCouncilEntry;
    const council = { ...turn.council!, author_title: undefined, entries: [
      entry,
      { ...entry, entry_id: 3, content: 'No verified sender.', author: { kind: 'unknown' } as const },
    ] };
    try {
      render(<AssistantMessage turn={{ ...turn, council, author: entry.author }} />);
      fireEvent.click(screen.getByRole('button', { name: 'Agent 0a4afeb4' }));
      const preview = screen.getByRole('dialog');
      expect([...preview.querySelectorAll('[data-message-author]')].map(node => node.textContent)).toEqual([
        'Agent 0a4afeb4', 'Unknown author',
      ]);
    } finally {
      vi.unstubAllGlobals();
    }
  });

  it('justifies each authored Council line independently', () => {
    const council = { ...turn.council!, content: 'First line.\nSecond line.' };
    render(<AssistantMessage turn={{ ...turn, council }} />);
    fireEvent.click(screen.getByRole('button', { name: 'Anti injection' }));
    const lines = screen.getByRole('dialog').querySelectorAll('[data-council-body] p');
    expect([...lines].map((line) => line.textContent)).toEqual(['First line.', 'Second line.']);
    for (const line of lines) expect(line).toHaveClass('text-justify');
  });

  // User report 2026-12-12: a Council message took its own row above the reply that
  // already named its sender. The sender is now a chip that opens the message.
  it('draws no row for the Council message', () => {
    const view = render(<StoredTurnRow turn={turn} />);
    expect(view.container.querySelectorAll('[data-search-side="request"]')).toHaveLength(0);
    expect(view.container.textContent).not.toContain('Message from');
  });

  it('opens the message and links directly to the sender session', () => {
    const open = vi.fn();
    render(
      <OpenSessionContext.Provider value={open}>
        <AssistantMessage turn={{ ...turn, position: 3 }} />
      </OpenSessionContext.Provider>,
    );
    fireEvent.click(screen.getByRole('button', { name: 'in reply to' }));
    const preview = screen.getByRole('dialog');
    expect(preview).toHaveClass('border-dialog-edge/40', 'shadow-float');
    const body = preview.querySelector('[data-council-body]');
    expect(body).toHaveClass('type-detail', 'text-justify');
    expect(body).not.toHaveClass('slant-aside');
    expect(preview.textContent).toBe(turn.council!.content);
    expect(screen.getByText('T3')).toBeVisible();
    expect(preview).not.toHaveTextContent('Kept.');
    expect(screen.getByText('Kept.')).toBeVisible();
    expect(screen.getByRole('dialog')).not.toHaveTextContent('Open Anti injection');
    const sender = screen.getByRole('button', { name: 'Anti injection' });
    expect(sender.querySelector('svg')).toBeNull();
    expect(sender).not.toHaveClass('slant-aside');
    fireEvent.click(sender);
    expect(open).toHaveBeenCalledWith('anti');
  });

  // User reports: the tooltip of the sender covered the preview, a tall panel covered the
  // conversation, and a panel narrower than the message cut the lines beside it.
  it('opens a full-width, short preview without a tooltip over it', () => {
    vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect').mockReturnValue(
      { left: 24, top: 40, right: 1024, bottom: 60, width: 1000, height: 20 } as DOMRect,
    );
    try {
      render(
        <OpenSessionContext.Provider value={vi.fn()}>
          <AssistantMessage turn={turn} />
        </OpenSessionContext.Provider>,
      );
      expect(screen.getByRole('button', { name: 'Anti injection' })).not.toHaveAttribute('title');
      fireEvent.click(screen.getByRole('button', { name: 'in reply to' }));
      const { style } = screen.getByRole('dialog');
      expect(style.getPropertyValue('--menu-width')).toBe('1000px');
      expect(style.getPropertyValue('--menu-max-height')).toBe('320px');
    } finally {
      vi.restoreAllMocks();
    }
  });

  it('previews the same message across the reply prefix and sender', () => {
    vi.useFakeTimers();
    try {
      render(
        <OpenSessionContext.Provider value={vi.fn()}>
          <AssistantMessage turn={turn} />
        </OpenSessionContext.Provider>,
      );
      const sender = screen.getByRole('button', { name: 'Anti injection' });
      const prefix = screen.getByRole('button', { name: 'in reply to' });
      const group = prefix.closest('[data-council]');
      expect(group).toContainElement(sender);
      fireEvent.pointerEnter(sender, { pointerType: 'mouse' });
      act(() => void vi.advanceTimersByTime(300));
      const preview = screen.getByRole('dialog');
      fireEvent.pointerOut(sender, { pointerType: 'mouse', relatedTarget: prefix });
      act(() => void vi.advanceTimersByTime(300));
      expect(screen.getByRole('dialog')).toBe(preview);
      fireEvent.pointerLeave(group!, { pointerType: 'mouse' });
      act(() => void vi.advanceTimersByTime(300));
      expect(screen.queryByRole('dialog')).toBeNull();
    } finally {
      vi.useRealTimers();
    }
  });

  it('fits a phone header without fetching status and reveals the full time on tap', () => {
    vi.stubGlobal('matchMedia', (query: string) => ({
      matches: query === '(width < 40rem)', addEventListener: vi.fn(), removeEventListener: vi.fn(),
    }));
    const session = vi.fn().mockResolvedValue({ live: true });
    const created_at = new Date(2026, 11, 16, 8, 41, 4).getTime();
    try {
      render(
        <SessionEventsContext.Provider value={{ subscribeFleet: () => () => {} } as unknown as SessionSubscriptionHub}>
          <OpenSessionContext.Provider value={vi.fn()}>
            <AssistantMessage turn={{ ...turn, created_at, position: 15 }} client={{ session } as unknown as GatewayClient} onFork={vi.fn()} />
          </OpenSessionContext.Provider>
        </SessionEventsContext.Provider>,
      );
      expect(session).not.toHaveBeenCalled();
      const reply = screen.getByRole('button', { name: 'in reply to' });
      expect(reply.closest('label')).toHaveClass('max-sm:inline-flex', 'max-sm:items-center');
      expect(reply.closest('label')?.querySelector('svg')).toHaveClass('lucide-reply');
      const sender = screen.getByRole('button', { name: 'Anti injection' });
      expect(sender.querySelector('svg')).toBeNull();
      expect(sender).toHaveClass('max-sm:max-w-[16ch]', 'emphasis-regular');
      const fork = screen.getByRole('button', { name: 'Fork from this turn' });
      expect(fork).toHaveTextContent(/^$/);
      expect(fork.closest('[data-message-actions]')).toContainElement(screen.getByRole('button', { name: 'Copy message' }));
      expect(screen.getByRole('article')).toHaveTextContent('08:41 · T15');
      fireEvent.click(screen.getByText('08:41'));
      expect(screen.getByRole('dialog')).toHaveTextContent('16/12/2026, 08:41:04');
    } finally {
      vi.unstubAllGlobals();
    }
  });

  it('updates the sender status on old replies, not the status of the reply itself', async () => {
    let receive!: (event: SseEvent) => void;
    const off = vi.fn();
    const hub = { subscribeFleet(listener: typeof receive) { receive = listener; return off; } } as unknown as SessionSubscriptionHub;
    const session = vi.fn().mockResolvedValueOnce({ live: true })
      .mockResolvedValueOnce({ live: false }).mockResolvedValueOnce({ live: false, was_failed: true });
    const client = { session } as unknown as GatewayClient;
    const view = render(
      <SessionEventsContext.Provider value={hub}>
        <OpenSessionContext.Provider value={vi.fn()}>
          <AssistantMessage turn={turn} client={client} />
        </OpenSessionContext.Provider>
      </SessionEventsContext.Provider>,
    );
    const status = (live: boolean) => act(() => receive(sseEvent('session.status', { session_id: 'anti', is_live: live })));
    const running = await screen.findByRole('img', { name: 'Running' });
    expect(running.querySelector('svg')).toHaveClass('lucide-loader-circle');
    expect(running).toHaveAttribute('title', 'Running');
    expect(screen.queryByText('Running')).toBeNull();
    status(false);
    const done = await screen.findByRole('img', { name: 'Completed' });
    expect(done.querySelector('svg')).toBeVisible();
    expect(done.querySelector('svg')).toHaveClass('lucide-circle-check');
    expect(done.querySelector('svg')).toHaveAttribute('fill', 'none');
    expect(done).toHaveAttribute('title', 'Completed');
    expect(screen.queryByText('Completed')).toBeNull();
    status(true);
    expect(screen.getByRole('img', { name: 'Running' })).toBeVisible();
    status(false);
    const failed = await screen.findByRole('img', { name: 'Failed' });
    expect(failed.querySelector('svg')).toHaveClass('lucide-circle-x');
    expect(failed).toHaveAttribute('title', 'Failed');
    expect(screen.queryByText('Failed')).toBeNull();
    view.unmount();
    expect(off).toHaveBeenCalled();
  });

  // User request 2026-12-12: a hover on any chip shows its panel; a press pins it.
  it.each([
    { label: 'Anti injection', council: turn.council },
    { label: 'Council', council: undefined },
  ])('peeks on hover over $label and leaves the page usable', ({ label, council }) => {
    vi.useFakeTimers();
    render(<AssistantMessage turn={{ ...turn, council }} />);
    const chip = screen.getByRole('button', { name: label });
    fireEvent.pointerEnter(chip, { pointerType: 'mouse' });
    act(() => void vi.advanceTimersByTime(300));
    const panel = screen.getByRole('dialog');
    expect(panel).toHaveTextContent('Keep target/injection-bench.');
    expect(panel).not.toHaveAttribute('aria-modal');
    fireEvent.pointerLeave(chip, { pointerType: 'mouse' });
    act(() => void vi.advanceTimersByTime(300));
    expect(screen.queryByRole('dialog')).toBeNull();
    vi.useRealTimers();
  });
});
