// @vitest-environment jsdom

import { act, fireEvent, render, screen } from '@testing-library/react';
import { describe, expect, it, vi } from 'vitest';
import { OpenSessionContext } from '../lib/open-session';
import type { GatewayClient } from '../lib/gateway';
import { SessionEventsContext } from '../lib/session-events';
import type { SessionSubscriptionHub } from '../lib/subscriptions';
import type { SseEvent, TranscriptTurn } from '../lib/types';
import { AssistantMessage } from './ChatContent';
import { StoredTurnRow } from './TranscriptRows';

const turn = {
  turn_id: 't',
  request_kind: 'council',
  request: 'Keep target/injection-bench.',
  council: { entry_id: 1, thread_id: 1, content: 'Keep target/injection-bench.', author_session_id: 'anti', author_title: 'Anti injection' },
  content: [{ id: 'answer', type: 'prose', markdown: 'Kept.' }],
} as unknown as TranscriptTurn;

describe('Council reply', () => {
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
        <AssistantMessage turn={turn} />
      </OpenSessionContext.Provider>,
    );
    fireEvent.click(screen.getByRole('button', { name: 'in reply to' }));
    expect(screen.getByRole('dialog')).toHaveTextContent('Keep target/injection-bench.');
    expect(screen.getByRole('dialog')).not.toHaveTextContent('Open Anti injection');
    fireEvent.click(screen.getByRole('button', { name: 'Anti injection' }));
    expect(open).toHaveBeenCalledWith('anti');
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
    const status = (live: boolean) => act(() => receive({ type: 'session.status', session_id: 'anti', is_live: live }));
    expect(await screen.findByText('Running')).toBeVisible();
    status(false);
    expect(await screen.findByText('Completed')).toBeVisible();
    status(true);
    expect(screen.getByText('Running')).toBeVisible();
    status(false);
    expect(await screen.findByText('Failed')).toBeVisible();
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
