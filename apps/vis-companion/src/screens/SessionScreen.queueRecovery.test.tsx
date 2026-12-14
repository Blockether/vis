// @vitest-environment jsdom
import { act, cleanup, fireEvent, screen, waitFor, within } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';

import { attached } from '../lib/attach-test-fixture';
import { renderSessionScreen, sessionFixture, subscriptionHub } from './session-screen-harness';
import type { QueuedTurn, Session, SseEvent } from '../lib/types';
import { clearDraftMessage, draftMessageKey } from '../lib/draft-messages';
import gatewaySchema from '../../../../contract/schema/gateway.json';

afterEach(() => {
  cleanup();
  clearDraftMessage(draftMessageKey('http://gateway.example.com', 's1'));
  vi.useRealTimers();
});

function deferred<T>() {
  let resolve!: (value: T) => void;
  const promise = new Promise<T>((finish) => {
    resolve = finish;
  });
  return { promise, resolve };
}

async function advance(ms: number) {
  await act(async () => {
    await vi.advanceTimersByTimeAsync(ms);
  });
}

const waiting = {
  turnId: 'waiting',
  request: 'Next request',
  preview: 'Next request',
  attachments: [],
};
const paused = { reason: 'turn_failed', held: 1 };

describe('a queued turn after a failed request', () => {
  it('reads queue rows and pause with one inclusive request on a cold attach', async () => {
    vi.useFakeTimers();
    const events = subscriptionHub();
    let cachedRows: typeof waiting[] = [];
    let cachedPause: typeof paused | null = null;
    let reads = 0;
    const readSession = vi.fn(async (_sid: string, _signal?: AbortSignal, includeQueued = false) => {
      reads += 1;
      if (reads > 1 && includeQueued) {
        cachedRows = [waiting];
        cachedPause = paused;
      }
      return sessionFixture();
    });
    const queuedTurns = vi.fn(async () => ({ turns: [waiting], paused }));
    await act(async () => {
      renderSessionScreen({
        client: {
          session: readSession,
          cachedQueuedTurns: () => cachedRows,
          cachedQueuePaused: () => cachedPause,
          queuedTurns,
        },
        subscriptions: events,
      });
    });
    expect(screen.queryByText('Queue paused')).toBeNull();

    await advance(5_000);
    expect(readSession).toHaveBeenCalledTimes(1);
    await act(async () => events.emit(attached('s1')));
    expect(readSession).toHaveBeenCalledTimes(2);
    expect(readSession).toHaveBeenLastCalledWith('s1', expect.any(AbortSignal), true);
    expect(queuedTurns).not.toHaveBeenCalled();
    expect(screen.getByText('Next request')).toBeVisible();
    expect(screen.getByText('1 held · turn failed')).toBeVisible();
  });

  it.each([
    ['first', 'queue.resumed'],
    ['first', 'queue.paused'],
    ['second', 'queue.resumed'],
    ['second', 'queue.paused'],
  ] as const)('keeps the %s cold read from undoing %s', async (source, type) => {
    vi.useFakeTimers();
    const events = subscriptionHub();
    const staleRead = deferred<void>();
    const resumes = type === 'queue.resumed';
    const snapshotPause = resumes ? paused : null;
    let reads = 0;
    const readSession = vi.fn(async () => {
      reads += 1;
      if ((source === 'first' && reads === 1) || (source === 'second' && reads === 2)) {
        await staleRead.promise;
      }
      return sessionFixture();
    });
    const queuedTurns = vi.fn(async () => ({ turns: [waiting], paused: snapshotPause }));
    const resumeQueue = vi.fn().mockResolvedValue(undefined);
    await act(async () => {
      renderSessionScreen({
        client: {
          session: readSession,
          cachedQueuedTurns: () => [waiting],
          cachedQueuePaused: () => snapshotPause,
          queuedTurns,
          resumeQueue,
        },
        subscriptions: events,
      });
    });
    expect(readSession).toHaveBeenCalled();
    if (source === 'second') {
      await act(async () => events.emit(attached('s1')));
      expect(readSession).toHaveBeenCalledTimes(2);
      expect(queuedTurns).not.toHaveBeenCalled();
    }

    if (resumes) {
      act(() =>
        events.emit({
          type: 'queue.paused',
          seq: 1,
          ...paused,
        } as unknown as SseEvent),
      );
      await advance(150);
      fireEvent.click(screen.getByRole('button', { name: 'Continue queue' }));
      expect(resumeQueue).toHaveBeenCalledWith('s1');
      expect(screen.getByText('Queue paused')).toBeInTheDocument();
    }
    act(() => events.emit({ type, seq: 2, ...paused } as unknown as SseEvent));
    await advance(150);
    expect(screen.queryByText('Queue paused') !== null).toBe(!resumes);

    await act(async () => {
      staleRead.resolve();
    });
    expect(screen.queryByText('Queue paused') !== null).toBe(!resumes);
    expect(screen.getByText('Next request')).toBeInTheDocument();

    // A reset takes the canonical pause after the gateway loses the gap.
    await act(async () => events.emit(attached('s1')));
    expect(screen.queryByText('Queue paused') !== null).toBe(resumes);
  });

  // Review of `→` (Council #240): `turn.queued.updated` changed the row but left no
  // live delta, so a queue read that started before a mark or unmark put the old
  // delivery mode back when it resolved.
  it.each([
    ['first', 'next_iteration'],
    ['first', 'turn_end'],
    ['second', 'next_iteration'],
    ['second', 'turn_end'],
  ] as const)('the %s cold read keeps the newer %s delivery mode', async (source, deliver) => {
    vi.useFakeTimers();
    const events = subscriptionHub();
    const staleRead = deferred<void>();
    const marks = deliver === 'next_iteration';
    const snapshotRow: QueuedTurn = { ...waiting, deliver: marks ? 'turn_end' : 'next_iteration' };
    let reads = 0;
    const readSession = vi.fn(async () => {
      reads += 1;
      if ((source === 'first' && reads === 1) || (source === 'second' && reads === 2)) {
        await staleRead.promise;
      }
      return sessionFixture();
    });
    await act(async () => {
      renderSessionScreen({
        client: {
          session: readSession,
          cachedQueuedTurns: () => [snapshotRow],
          cachedQueuePaused: () => null,
        },
        subscriptions: events,
      });
    });
    if (source === 'second') {
      await act(async () => events.emit(attached('s1')));
      expect(readSession).toHaveBeenCalledTimes(2);
    }
    act(() =>
      events.emit({
        type: 'turn.queued.updated',
        seq: 1,
        turn_id: 'waiting',
        request: 'Next request',
        deliver,
      } as unknown as SseEvent),
    );
    await advance(150);
    expect(screen.queryByText('next iter') !== null).toBe(marks);

    await act(async () => {
      staleRead.resolve();
    });
    expect(screen.queryByText('next iter') !== null).toBe(marks);
    expect(screen.getByText('Next request')).toBeInTheDocument();
  });

  it('opens a queued paste and keeps it folded when delivery changes', async () => {
    const events = subscriptionHub();
    renderSessionScreen({ subscriptions: events });
    const request = 'Check first\nsecond';
    const row = { turn_id: 'paste', request, request_preview: 'Check first second' };
    act(() => events.emit({
      ...row, type: 'turn.queued', seq: 1,
      display_request: ['Check ', '````vis-paste', '[Pasted #1: 2 lines, 12B]', 'first', 'second', '````'].join('\n'),
    } as unknown as SseEvent));
    const chip = { name: /^Pasted #1/ };
    fireEvent.click(await screen.findByRole('button', chip));
    const lines = document.querySelectorAll('[data-paste-body] > :not(:has([data-slot]))');
    expect(Array.from(lines, (line) => line.textContent)).toEqual(['first', 'second']);
    act(() => events.emit({ ...row, type: 'turn.queued.updated', seq: 2, deliver: 'next_iteration' } as unknown as SseEvent));
    expect(await screen.findByText('next iter')).toBeVisible();
    expect(screen.getByRole('button', chip)).toBeVisible();
  });

  it('does not carry a late paused snapshot into another session', async () => {
    const oldSession = deferred<Session>();
    const view = renderSessionScreen({
      client: {
        session: (sid: string) =>
          sid === 's1' ? oldSession.promise : Promise.resolve(sessionFixture({ id: sid })),
        cachedQueuedTurns: () => [waiting],
        cachedQueuePaused: (sid: string) => (sid === 's1' ? paused : null),
      },
    });
    await act(async () => {
      view.rerenderSession('s2');
    });
    expect(screen.queryByText('Queue paused')).toBeNull();

    await act(async () => {
      oldSession.resolve(sessionFixture());
    });
    expect(screen.queryByText('Queue paused')).toBeNull();
    expect(screen.getByText('Next request')).toBeInTheDocument();
  });
});

// A resumed attach reports a queued turn that a step took while the stream was down.
describe('a queued turn sent into the running turn', () => {
  const marked: QueuedTurn = { ...waiting, deliver: 'next_iteration' };

  it('drops a row sent while the stream was down on a resumed attach', async () => {
    vi.useFakeTimers();
    const events = subscriptionHub();
    let rows: QueuedTurn[] = [marked];
    await act(async () => {
      renderSessionScreen({
        client: {
          session: async () => sessionFixture(),
          cachedQueuedTurns: () => rows,
          cachedQueuePaused: () => null,
        },
        subscriptions: events,
      });
    });
    expect(screen.getByText('Next request')).toBeInTheDocument();

    rows = [];
    act(() => events.emit(attached('s1', { reset: false, seq: 1, missed: [{
      type: 'turn.queued.sent', turn_id: 'waiting', into_turn_id: 'running', iteration: 2, seq: 1,
    }] })));
    await advance(150);
    expect(screen.queryByText('Next request')).toBeNull();
  });

  it('keeps a sent row gone when an older queue read resolves later', async () => {
    vi.useFakeTimers();
    const events = subscriptionHub();
    const staleRead = deferred<void>();
    let reads = 0;
    const readSession = vi.fn(async () => {
      reads += 1;
      if (reads === 2) await staleRead.promise;
      return sessionFixture();
    });
    await act(async () => {
      renderSessionScreen({
        client: {
          session: readSession,
          cachedQueuedTurns: () => [marked],
          cachedQueuePaused: () => null,
        },
        subscriptions: events,
      });
    });
    await act(async () => events.emit(attached('s1')));
    expect(readSession).toHaveBeenCalledTimes(2);

    act(() =>
      events.emit({
        type: 'turn.queued.sent',
        seq: 1,
        turn_id: 'waiting',
        into_turn_id: 'running',
        iteration: 2,
      } as unknown as SseEvent),
    );
    await advance(150);
    expect(screen.queryByText('Next request')).toBeNull();

    await act(async () => {
      staleRead.resolve();
    });
    expect(screen.queryByText('Next request')).toBeNull();
  });
});

// `turn.queued.drained` is a live-only frame too. A phone that slept through it wakes
// with the row still in its saved queue, and the first read after a wake often fails on
// the dead socket. The turn itself is durable: its row in the transcript and its
// `turn.started` frame both say that it left the queue.
describe('a queued turn that started while the app was away', () => {
  const failedRead = async (): Promise<Session> => {
    throw new Error('network error: The network connection was lost.');
  };

  it('does not list a turn whose answer is in the transcript', async () => {
    vi.useFakeTimers();
    const answered = {
      turn_id: 'waiting',
      request: 'Next request',
      status: 'completed',
      created_at: Date.now(),
      content: [{ id: 'b1', type: 'prose', markdown: 'The answer to the next request.' }],
      iterations: [],
    };
    const forgetQueuedTurn = vi.fn();
    await act(async () => {
      renderSessionScreen({
        client: {
          session: failedRead,
          cachedQueuedTurns: () => [waiting],
          cachedQueuePaused: () => null,
          cachedTranscript: () => [answered],
          transcript: () => Promise.resolve([answered]),
          forgetQueuedTurn,
        },
      });
    });
    await advance(150);
    expect(screen.queryByRole('region', { name: 'Queued messages' })).toBeNull();
    expect(forgetQueuedTurn).toHaveBeenCalledWith('s1', 'waiting');
  });

  it('drops the row when a resumed attach reports the start of that turn', async () => {
    vi.useFakeTimers();
    const events = subscriptionHub();
    await act(async () => {
      renderSessionScreen({
        client: {
          session: async () => sessionFixture(),
          cachedQueuedTurns: () => [waiting],
          cachedQueuePaused: () => null,
        },
        subscriptions: events,
      });
    });
    expect(screen.getByRole('region', { name: 'Queued messages' })).toBeInTheDocument();

    act(() =>
      events.emit(attached('s1', { reset: false, seq: 1, missed: [{
        type: 'turn.started', seq: 1, turn_id: 'waiting', request: 'Next request', is_queued: true,
      }], turn: { turn_id: 'waiting', iteration: 0, is_truncated: false,
        frames: [{ type: 'turn.started', turn_id: 'waiting', request: 'Next request' }] } })),
    );
    await advance(150);
    expect(screen.queryByRole('region', { name: 'Queued messages' })).toBeNull();
  });
});

const other = { ...waiting, turnId: 'other', request: 'Other request', preview: 'Other request' };
const last = { ...waiting, turnId: 'last', request: 'Last request', preview: 'Last request' };
const queuedRow = (position: number) => screen.getAllByRole('listitem')[position - 1];

describe('queue order', () => {
  it('moves a row up and down and rolls back a refused move', async () => {
    const firstMove = deferred<void>();
    const moveQueuedTurn = vi.fn()
      .mockReturnValueOnce(firstMove.promise)
      .mockRejectedValueOnce(new Error('The turn is no longer queued.'));
    await act(async () => {
      renderSessionScreen({
        client: { cachedQueuedTurns: () => [waiting, other], moveQueuedTurn },
      });
    });
    expect(within(queuedRow(1)).getByRole('button', { name: /Move up/ })).toBeDisabled();
    expect(within(queuedRow(2)).getByRole('button', { name: /Move down/ })).toBeDisabled();

    fireEvent.click(within(queuedRow(2)).getByRole('button', { name: /Move up/ }));
    expect(moveQueuedTurn).toHaveBeenLastCalledWith('s1', 'other', 1);
    expect(queuedRow(1)).toHaveTextContent('Other request');
    await act(async () => firstMove.resolve());
    expect(queuedRow(1)).toHaveTextContent('Other request');

    fireEvent.click(within(queuedRow(1)).getByRole('button', { name: /Move down/ }));
    expect(moveQueuedTurn).toHaveBeenLastCalledWith('s1', 'other', 2);
    expect(queuedRow(2)).toHaveTextContent('Other request');
    expect(await screen.findByText('The turn is no longer queued.')).toBeVisible();
    expect(queuedRow(1)).toHaveTextContent('Other request');
  });

  it.each([false, true])('uses the edited row’s place on submit (clear draft: %s)', async (clear) => {
    const events = subscriptionHub();
    const deleteQueuedTurn = vi.fn().mockResolvedValue(undefined);
    const submitTurn = vi.fn(async () => {
      events.emit({ type: 'turn.queued', seq: 1, turn_id: 'edited', request: 'New text' });
      return { turn_id: 'edited', status: 'queued' };
    });
    const moveQueuedTurn = vi.fn(async () => {
      events.emit({ type: 'turn.queued.moved', seq: 2, turn_id: 'edited', queue: ['waiting', 'edited', 'last'] });
    });
    await act(async () => {
      renderSessionScreen({
        client: {
          cachedQueuedTurns: () => [waiting, other, last],
          deleteQueuedTurn,
          submitTurn,
          moveQueuedTurn,
        },
        subscriptions: events,
      });
    });
    const editor = screen.getByLabelText('Message Vis');
    // A browser can place the selection at the start when the editor gains focus.
    editor.addEventListener('focus', () => window.getSelection()?.collapse(editor, 0), { once: true });
    fireEvent.click(await screen.findByRole('button', { name: 'Edit queued message 2' }));
    await waitFor(() => expect(editor).toHaveValue('Other request'));
    await waitFor(() => expect(editor).toHaveFocus());
    expect(editor).toHaveProperty('selectionStart', 'Other request'.length);
    expect(editor).toHaveProperty('selectionEnd', 'Other request'.length);
    if (clear) fireEvent.change(editor, { target: { value: '' } });
    fireEvent.change(editor, { target: { value: 'New text' } });
    await act(async () => fireEvent.click(screen.getByRole('button', { name: /^(Send|Queue) message$/ })));
    expect(deleteQueuedTurn).toHaveBeenCalledWith('s1', 'other');
    expect(submitTurn).toHaveBeenCalledWith('s1', 'New text', expect.anything());
    if (clear) expect(moveQueuedTurn).not.toHaveBeenCalled();
    else expect(moveQueuedTurn).toHaveBeenCalledWith('s1', 'edited', 2);
    await waitFor(() => expect(queuedRow(clear ? 3 : 2)).toHaveTextContent('New text'));
  });

  it('keeps the first place when two edited rows share a draft and the screen opens again', async () => {
    let rows = [waiting, other, last];
    const client = {
      cachedQueuedTurns: () => rows,
      deleteQueuedTurn: vi.fn(async (_sid: string, id: string) => {
        rows = rows.filter((row) => row.turnId !== id);
      }),
      submitTurn: vi.fn().mockResolvedValue({ turn_id: 'merged', status: 'queued' }),
      moveQueuedTurn: vi.fn().mockResolvedValue(undefined),
    };
    const view = renderSessionScreen({ client });
    const editor = () => screen.getByLabelText('Message Vis');
    fireEvent.click(await screen.findByRole('button', { name: 'Edit queued message 3' }));
    await waitFor(() => expect(editor()).toHaveValue('Last request'));
    fireEvent.click(screen.getByRole('button', { name: 'Edit queued message 1' }));
    await waitFor(() => expect(editor()).toHaveValue('Last request\n\nNext request'));
    view.unmount();

    await act(async () => renderSessionScreen({ client }));
    expect(editor()).toHaveValue('Last request\n\nNext request');
    await act(async () => fireEvent.click(screen.getByRole('button', { name: /^(Send|Queue) message$/ })));
    expect(client.moveQueuedTurn).toHaveBeenCalledWith('s1', 'merged', 1);
  });

  it('keeps an edited row in its own draft if the session changes before the delete reply', async () => {
    const reply = deferred<void>();
    const deleteQueuedTurn = vi.fn(() => reply.promise);
    const view = renderSessionScreen({
      client: {
        cachedQueuedTurns: (sid: string) => sid === 's1' ? [waiting, other, last] : [],
        deleteQueuedTurn,
      },
    });
    const editor = () => screen.getByLabelText('Message Vis');
    fireEvent.click(await screen.findByRole('button', { name: 'Edit queued message 2' }));
    expect(deleteQueuedTurn).toHaveBeenCalled();
    await act(async () => view.rerenderSession('s2'));
    await act(async () => reply.resolve());
    expect(editor()).toHaveValue('');
    await act(async () => view.rerenderSession('s1'));
    expect(editor()).toHaveValue('Other request');
  });

  // Two clients move rows at the same time. The gateway applies the moves one by one and
  // sends each order; the last order it sends must win on screen.
  it('keeps the gateway order when a peer move lands while its own move waits', async () => {
    const events = subscriptionHub();
    const reply = deferred<void>();
    const moveQueuedTurn = vi.fn(() => reply.promise);
    await act(async () => {
      renderSessionScreen({
        client: { cachedQueuedTurns: () => [waiting, other, last], moveQueuedTurn },
        subscriptions: events,
      });
    });
    fireEvent.click(within(queuedRow(3)).getByRole('button', { name: /Move up/ }));
    expect(moveQueuedTurn).toHaveBeenCalledWith('s1', 'last', 2);
    expect(queuedRow(2)).toHaveTextContent('Last request');
    // A second tap waits for the first reply.
    fireEvent.click(within(queuedRow(2)).getByRole('button', { name: /Move up/ }));
    expect(moveQueuedTurn).toHaveBeenCalledTimes(1);

    act(() => events.emit({ type: 'turn.queued.moved', seq: 1, turn_id: 'other', queue: ['other', 'waiting', 'last'] }));
    await waitFor(() => expect(queuedRow(1)).toHaveTextContent('Other request'));
    expect(queuedRow(3)).toHaveTextContent('Last request');
    await act(async () => reply.resolve());
    // The reply alone does not bring back the local guess.
    expect(queuedRow(1)).toHaveTextContent('Other request');
    expect(queuedRow(3)).toHaveTextContent('Last request');
    act(() => events.emit({ type: 'turn.queued.moved', seq: 2, turn_id: 'last', queue: ['other', 'last', 'waiting'] }));
    await waitFor(() => expect(queuedRow(2)).toHaveTextContent('Last request'));
    expect(queuedRow(3)).toHaveTextContent('Next request');
    expect(within(queuedRow(2)).getByRole('button', { name: /Move up/ })).toBeEnabled();
  });

  it('takes a later gateway order over the reply of its own move', async () => {
    const events = subscriptionHub();
    const moveQueuedTurn = vi.fn().mockResolvedValue(undefined);
    await act(async () => {
      renderSessionScreen({
        client: { cachedQueuedTurns: () => [waiting, other, last], moveQueuedTurn },
        subscriptions: events,
      });
    });
    await act(async () => fireEvent.click(within(queuedRow(3)).getByRole('button', { name: /Move up/ })));
    expect(queuedRow(2)).toHaveTextContent('Last request');
    act(() => events.emit({ type: 'turn.queued.moved', seq: 1, turn_id: 'waiting', queue: ['last', 'other', 'waiting'] }));
    await waitFor(() => expect(queuedRow(1)).toHaveTextContent('Last request'));
    expect(queuedRow(3)).toHaveTextContent('Next request');
  });

  it('keeps the moved order when the first row starts during the move', async () => {
    const events = subscriptionHub();
    const reply = deferred<void>();
    await act(async () => {
      renderSessionScreen({
        client: { cachedQueuedTurns: () => [waiting, other, last], moveQueuedTurn: vi.fn(() => reply.promise) },
        subscriptions: events,
      });
    });
    fireEvent.click(within(queuedRow(3)).getByRole('button', { name: /Move up/ }));
    act(() =>
      events.emit({ type: 'turn.started', seq: 1, turn_id: 'waiting', request: 'Next request', is_queued: true } as unknown as SseEvent),
    );
    await waitFor(() => expect(screen.getAllByRole('listitem')).toHaveLength(2));
    expect(queuedRow(1)).toHaveTextContent('Last request');
    await act(async () => reply.resolve());
    expect(screen.getAllByRole('listitem')).toHaveLength(2);
    expect(queuedRow(1)).toHaveTextContent('Last request');
    expect(queuedRow(2)).toHaveTextContent('Other request');
  });

  it('uses a live move even if an older queue read resolves later', async () => {
    vi.useFakeTimers();
    const events = subscriptionHub();
    const staleRead = deferred<Session>();
    await act(async () => {
      renderSessionScreen({
        client: { session: () => staleRead.promise, cachedQueuedTurns: () => [waiting, other, last] },
        subscriptions: events,
      });
    });
    const payload = { turn_id: 'other', queue: ['other', 'waiting'] };
    const schema = gatewaySchema.$defs.turn_queued_moved_payload;
    expect(Object.keys(payload).sort()).toEqual([...schema.required].sort());
    expect(typeof payload.queue[0]).toBe(schema.properties.queue.items.type);
    act(() => events.emit({ type: 'turn.queued.moved', seq: 1, ...payload }));
    await advance(150);
    await act(async () => staleRead.resolve(sessionFixture()));
    expect(queuedRow(1)).toHaveTextContent('Other request');
    expect(queuedRow(3)).toHaveTextContent('Last request');
  });
});

describe('a queue painted from the cache', () => {
  it('keeps the cached rows through a reset attach until the queue read answers', async () => {
    const events = subscriptionHub();
    const read = deferred<Session>();
    await act(async () => {
      renderSessionScreen({
        client: { session: () => read.promise, cachedQueuedTurns: () => [waiting] },
        subscriptions: events,
      });
    });
    expect(queuedRow(1)).toHaveTextContent('Next request');
    act(() => events.emit(attached('s1', { attach_id: 2, seq: 3, reset: true })));
    expect(queuedRow(1)).toHaveTextContent('Next request');
  });
});
