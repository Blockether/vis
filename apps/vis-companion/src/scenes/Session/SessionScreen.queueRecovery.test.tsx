// @vitest-environment jsdom
import { fixedChipKeys } from '@/lib/chip-reference.fixture';
import { act, cleanup, fireEvent, screen, waitFor, within } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';

import { collapsePastePlaceholders, createComposerPaste } from '@/lib/paste';
import { GatewayError } from '@/lib/gateway';
import { attached } from '@/lib/attach-test-fixture';
import { attachedTurn, renderSessionScreen, sessionFixture, subscriptionHub } from './session-screen-harness';
import type { Session } from '@/lib/wire.generated';
import type { QueuedTurn, SseEvent } from '@/lib/types';
import { clearDraftMessage, draftMessageKey } from '@/lib/draft-messages';
import gatewaySchema from '../../../../../contract/schema/gateway.json';
import { openQueue, showQueue } from '@/test-queue';

fixedChipKeys();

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
    expect(screen.queryByRole('button', { name: 'Continue queue' })).toBeNull();

    await advance(5_000);
    expect(readSession).toHaveBeenCalledTimes(1);
    await act(async () => events.emit(attached('s1')));
    expect(readSession).toHaveBeenCalledTimes(2);
    expect(readSession).toHaveBeenLastCalledWith('s1', expect.any(AbortSignal), true);
    expect(queuedTurns).not.toHaveBeenCalled();
    openQueue();
    expect(screen.getByText('Next request')).toBeVisible();
    expect(screen.getByRole('button', { name: 'Continue queue' })).toBeVisible();
  });

  it.each([
    ['first', 'queue.resumed'],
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
      expect(screen.getByRole('button', { name: 'Continue queue' })).toBeInTheDocument();
    }
    act(() => events.emit({ type, seq: 2, ...paused } as unknown as SseEvent));
    await advance(150);
    expect(screen.queryByRole('button', { name: 'Continue queue' }) !== null).toBe(!resumes);

    await act(async () => {
      staleRead.resolve();
    });
    expect(screen.queryByRole('button', { name: 'Continue queue' }) !== null).toBe(!resumes);
    expect(screen.getByText('Next request')).toBeInTheDocument();

    // A reset takes the canonical pause after the gateway loses the gap.
    await act(async () => events.emit(attached('s1')));
    expect(screen.queryByRole('button', { name: 'Continue queue' }) !== null).toBe(resumes);
  });

  // Review of `→` (Council #240): `turn.queued.updated` changed the row but left no
  // live delta, so a queue read that started before a mark or unmark put the old
  // delivery mode back when it resolved.
  it.each([
    ['first', 'next_iteration'],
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
    // The Steer control, which shows the delivery mode, needs a running turn.
    act(() => events.emit({ type: 'turn.started', seq: 1, turn_id: 'live', request: 'Work' } as unknown as SseEvent));
    act(() =>
      events.emit({
        type: 'turn.queued.updated',
        seq: 2,
        turn_id: 'waiting',
        request: 'Next request',
        deliver,
      } as unknown as SseEvent),
    );
    await advance(150);
    expect(screen.getByRole('button', { name: 'Steer, queued message 1', pressed: Boolean(marks), hidden: true })).toBeInTheDocument();

    await act(async () => {
      staleRead.resolve();
    });
    expect(screen.getByRole('button', { name: 'Steer, queued message 1', pressed: Boolean(marks), hidden: true })).toBeInTheDocument();
    expect(screen.getByText('Next request')).toBeInTheDocument();
  });

  it('opens a queued paste and keeps it folded when delivery changes', async () => {
    const events = subscriptionHub();
    renderSessionScreen({ subscriptions: events });
    const request = 'Check first\nsecond';
    const row = { turn_id: 'paste', request, request_preview: 'Check first second' };
    act(() => events.emit({ type: 'turn.started', seq: 1, turn_id: 'live', request: 'Work' } as unknown as SseEvent));
    act(() => events.emit({
      ...row, type: 'turn.queued', seq: 2,
      display_request: ['Check ', '````vis-paste', '[Pasted:aaaaaaaaaaaa: 2 lines, 12B]', 'first', 'second', '````'].join('\n'),
    } as unknown as SseEvent));
    const chip = { name: /^Pasted/ };
    await showQueue();
    fireEvent.click(await screen.findByRole('button', chip));
    const lines = document.querySelectorAll('[data-paste-body] > :not(:has([data-slot]))');
    expect(Array.from(lines, (line) => line.textContent)).toEqual(['first', 'second']);
    act(() => events.emit({ ...row, type: 'turn.queued.updated', seq: 3, deliver: 'next_iteration' } as unknown as SseEvent));
    expect(await screen.findByRole('button', { name: 'Steer, queued message 1', pressed: true })).toBeVisible();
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
    expect(screen.queryByRole('button', { name: 'Continue queue' })).toBeNull();

    await act(async () => {
      oldSession.resolve(sessionFixture());
    });
    expect(screen.queryByRole('button', { name: 'Continue queue' })).toBeNull();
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
      steps: [], revisions: [],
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
    openQueue();
    expect(screen.getByRole('region', { name: 'Queued messages' })).toBeInTheDocument();

    act(() =>
      events.emit(attached('s1', { reset: false, seq: 1, missed: [{
        type: 'turn.started', seq: 1, turn_id: 'waiting', request: 'Next request', is_queued: true,
      }], turn: attachedTurn('waiting', [], { request: 'Next request' }) })),
    );
    await advance(150);
    expect(screen.queryByRole('region', { name: 'Queued messages' })).toBeNull();
  });
});

const other = { ...waiting, turnId: 'other', request: 'Other request', preview: 'Other request' };
const last = { ...waiting, turnId: 'last', request: 'Last request', preview: 'Last request' };
const queuedRow = (position: number) => {
  openQueue();
  // The gather line stands between the messages of a running turn.
  return screen.getAllByRole('listitem').filter((row) => !within(row).queryByRole('slider'))[position - 1];
};

describe('queue order', () => {
  const text = (position: number) => within(queuedRow(position)).getByRole('button', { name: /Edit queued message/ });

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
    fireEvent.keyDown(text(1), { key: 'ArrowUp' });
    fireEvent.keyDown(text(2), { key: 'ArrowDown' });
    expect(moveQueuedTurn).not.toHaveBeenCalled();

    fireEvent.keyDown(text(2), { key: 'ArrowUp' });
    expect(moveQueuedTurn).toHaveBeenLastCalledWith('s1', 'other', 1, undefined);
    expect(queuedRow(1)).toHaveTextContent('Other request');
    await act(async () => firstMove.resolve());
    expect(queuedRow(1)).toHaveTextContent('Other request');

    fireEvent.keyDown(text(1), { key: 'ArrowDown' });
    expect(moveQueuedTurn).toHaveBeenLastCalledWith('s1', 'other', 2, undefined);
    expect(queuedRow(2)).toHaveTextContent('Other request');
    expect(await screen.findByText('The turn is no longer queued.')).toBeVisible();
    expect(queuedRow(1)).toHaveTextContent('Other request');
  });

  // User decision: the messages above the pulled line make one next turn.
  it('gathers the messages above the line for the next turn, and takes a refusal back', async () => {
    const events = subscriptionHub();
    const markQueuedTurn = vi.fn().mockResolvedValueOnce(undefined)
      .mockRejectedValueOnce(new Error('The turn has ended.')).mockResolvedValue(undefined);
    const sendQueueNow = vi.fn();
    await act(async () => {
      renderSessionScreen({
        client: { cachedQueuedTurns: () => [waiting, other], markQueuedTurn, sendQueueNow },
        subscriptions: events,
      });
    });
    act(() => events.emit(attached('s1', { seq: 1, turn: attachedTurn('live', [], { request: 'Work' }) })));
    await showQueue();
    await screen.findByRole('slider');
    const line = () => screen.getByRole('slider');
    const pull = (key: string) => act(async () => { fireEvent.keyDown(line(), { key }); });
    await pull('ArrowDown');
    expect(markQueuedTurn.mock.calls).toEqual([
      ['s1', waiting.turnId, 'next_turn'], ['s1', other.turnId, 'next_turn'],
    ]);
    expect(await screen.findByText('The turn has ended.')).toBeVisible();
    expect(line()).toHaveAttribute('aria-valuenow', '1');
    await pull('ArrowDown');
    expect(line()).toHaveAttribute('aria-valuenow', '2');
    expect(sendQueueNow).not.toHaveBeenCalled();
    await pull('ArrowUp');
    expect(markQueuedTurn.mock.calls.slice(-2)).toEqual([
      ['s1', waiting.turnId, 'turn_end'], ['s1', other.turnId, 'turn_end'],
    ]);
    expect(line()).toHaveAttribute('aria-valuenow', '1');
  });

  it('explains a rejected edit hold beside the queue and lets the user retry', async () => {
    const editQueuedTurn = vi.fn()
      .mockRejectedValueOnce(new GatewayError(400, 'request, deliver or queue_position is required'))
      .mockResolvedValue(other);
    renderSessionScreen({ client: { cachedQueuedTurns: () => [other], editQueuedTurn } });
    await showQueue();
    const pencil = await screen.findByRole('button', { name: 'Edit queued message 1' });
    fireEvent.click(pencil);
    const hint = await screen.findByText(/Update Vis on the machine running this session/);
    expect(hint).toBeVisible();
    expect(screen.getByRole('region', { name: 'Transcript' })).not.toContainElement(hint);
    expect(queuedRow(1)).toHaveTextContent(other.request);
    fireEvent.click(pencil);
    expect(await screen.findByLabelText('Queued message text')).toHaveFocus();
    expect(hint).not.toBeInTheDocument();
  });

  it('uses the same Enter shortcuts when editing a queued message', async () => {
    const editQueuedTurn = vi.fn().mockResolvedValue(other);
    renderSessionScreen({client: {cachedQueuedTurns: () => [waiting, other, last], editQueuedTurn}});
    await showQueue();
    fireEvent.click(await screen.findByRole('button', {name: 'Edit queued message 2'}));
    const editor = await screen.findByLabelText('Queued message text');
    const media = window.matchMedia;
    window.matchMedia = (query) => ({...media(query), matches: query === '(pointer: fine)'});
    try {
      expect(fireEvent.keyDown(editor, {key: 'Enter', shiftKey: true})).toBe(true);
      expect(fireEvent.keyDown(editor, {key: 'Enter', ctrlKey: true, isComposing: true})).toBe(true);
      fireEvent.change(editor, {target: {value: 'New text'}});
      fireEvent.keyDown(editor, {key: 'Enter'});
      await waitFor(() => expect(editor).not.toBeInTheDocument());
      expect(editQueuedTurn.mock.calls.at(-1)?.[3]).toBe('save');
    } finally {
      window.matchMedia = media;
    }
  });

  it.each(['save', 'cancel'])('edits one row without touching the draft: %s', async (action) => {
    const editQueuedTurn = vi.fn().mockResolvedValueOnce(other)
      .mockResolvedValue({ ...other, request: 'New text', preview: 'New text' });
    const deleteQueuedTurn = vi.fn();
    const submitTurn = vi.fn();
    renderSessionScreen({ client: {
      cachedQueuedTurns: () => [waiting, other, last], editQueuedTurn, deleteQueuedTurn, submitTurn,
    } });
    const draft = screen.getByLabelText('Message Vis');
    fireEvent.change(draft, { target: { value: 'Separate draft' } });
    await showQueue();
    fireEvent.click(await screen.findByRole('button', { name: 'Edit queued message 2' }));
    const editor = await screen.findByLabelText('Queued message text');
    expect(editor).toHaveFocus();
    expect(editor).toHaveProperty('selectionStart', other.request.length);
    expect(queuedRow(2)).toHaveTextContent(other.request);
    fireEvent.change(editor, { target: { value: 'New text' } });
    fireEvent.keyDown(editor, action === 'save' ? { key: 'Enter', ctrlKey: true } : { key: 'Escape' });
    await waitFor(() => expect(editor).not.toBeInTheDocument());
    const token = editQueuedTurn.mock.calls[0][2];
    expect(editQueuedTurn).toHaveBeenCalledWith('s1', 'other', token, 'hold');
    expect(editQueuedTurn.mock.calls[1].slice(0, 4)).toEqual(['s1', 'other', token, action]);
    if (action === 'save') expect(editQueuedTurn.mock.calls[1][4]).toMatchObject({ request: 'New text' });
    expect(queuedRow(2)).toHaveTextContent(action === 'save' ? 'New text' : other.request);
    expect(draft).toHaveValue('Separate draft');
    expect(deleteQueuedTurn).not.toHaveBeenCalled();
    expect(submitTurn).not.toHaveBeenCalled();
  });

  it('applies a paste inside the held row, then saves it with a dropped image', async () => {
    const editQueuedTurn = vi.fn().mockResolvedValue(other);
    const paste = createComposerPaste('first\nsecond');
    const text = `Intro ${paste.token} after`;
    const updated = {
      ...other, request: `Intro ${paste.content} after`,
      preview: collapsePastePlaceholders(text, new Map([[paste.id, paste]])),
    };
    editQueuedTurn.mockResolvedValueOnce(updated);
    renderSessionScreen({ client: { cachedQueuedTurns: () => [other], editQueuedTurn } });
    await showQueue();
    fireEvent.click(await screen.findByRole('button', { name: 'Edit queued message 1' }));
    fireEvent.click(await screen.findByRole('button', { name: 'Edit pasted block' }));
    const field = screen.getByLabelText('Paste text');
    expect(field).toHaveValue(paste.content);
    fireEvent.change(field, { target: { value: 'changed\ntext' } });
    fireEvent.click(screen.getByRole('button', { name: 'Apply' }));
    expect(editQueuedTurn).toHaveBeenCalledTimes(1);
    const editor = screen.getByLabelText('Queued message text');
    const file = new File(['abc'], 'shot.png', { type: 'image/png' });
    fireEvent.drop(editor, { dataTransfer: { files: [file], types: ['Files'] } });
    await screen.findByLabelText('Open shot.png full screen');
    fireEvent.click(screen.getByRole('button', { name: 'Save' }));
    await waitFor(() => expect(editor).not.toBeInTheDocument());
    expect(editQueuedTurn.mock.calls[1][4]).toMatchObject({
      request: 'Intro changed\ntext after [IMAGE:bbbbbbbbbbbb]',
      displayRequest: expect.stringContaining('````vis-paste\n[Pasted:aaaaaaaaaaaa:'),
      attachments: [expect.objectContaining({ filename: 'shot.png', reference: '[IMAGE:bbbbbbbbbbbb]' })],
    });
    expect(screen.getByLabelText('Message Vis')).toHaveValue('');
  });

  it('retains the edit on a failed save, then cancels with the same token', async () => {
    const editQueuedTurn = vi.fn().mockResolvedValueOnce(other)
      .mockRejectedValueOnce(new Error('Save refused')).mockResolvedValueOnce(other);
    renderSessionScreen({ client: { cachedQueuedTurns: () => [other], editQueuedTurn } });
    await showQueue();
    fireEvent.click(await screen.findByRole('button', { name: 'Edit queued message 1' }));
    const editor = await screen.findByLabelText('Queued message text');
    fireEvent.change(editor, { target: { value: 'Still here' } });
    fireEvent.click(screen.getByRole('button', { name: 'Save' }));
    expect(await screen.findByText('Save refused')).toBeVisible();
    expect(editor).toHaveValue('Still here');
    fireEvent.click(within(screen.getByRole('dialog')).getByRole('button', { name: 'Cancel' }));
    await waitFor(() => expect(editor).not.toBeInTheDocument());
    expect(editQueuedTurn).toHaveBeenLastCalledWith('s1', 'other', editQueuedTurn.mock.calls[0][2], 'cancel');
  });

  // User report: a tap on a queued message made the keyboard close and open again.
  it('keeps the keyboard up from the draft to the queued message and through its save', async () => {
    const reply = deferred<typeof other>();
    const editQueuedTurn = vi.fn().mockImplementationOnce(() => reply.promise).mockResolvedValue(other);
    renderSessionScreen({ client: { cachedQueuedTurns: () => [other], editQueuedTurn } });
    const toggle = await screen.findByRole('button', { name: /^Queued/ });
    expect(fireEvent.mouseDown(toggle)).toBe(false);
    await showQueue();
    const row = await screen.findByRole('button', { name: 'Edit queued message 1' });
    expect(fireEvent.mouseDown(row)).toBe(false);
    fireEvent.click(row);
    // iOS sends the mouse press after the tap has disabled the row. A disabled button swallows
    // that press, so it must fall through to the row.
    expect(row).toBeDisabled();
    expect(row).toHaveClass('disabled:pointer-events-none');
    expect(fireEvent.mouseDown(row.closest('li')!)).toBe(false);
    await act(async () => reply.resolve(other));
    const editor = await screen.findByLabelText('Queued message text');
    expect(editor).toHaveFocus();
    expect(fireEvent.mouseDown(editor)).toBe(true);
    expect(fireEvent.mouseDown(screen.getByRole('button', { name: 'Save' }))).toBe(false);
  });

  it('releases the hold if the session changed before the reply', async () => {
    const reply = deferred<void>();
    const editQueuedTurn = vi.fn().mockImplementationOnce(() => reply.promise);
    const view = renderSessionScreen({ client: {
      cachedQueuedTurns: () => [other], editQueuedTurn,
    } });
    await showQueue();
    fireEvent.click(await screen.findByRole('button', { name: 'Edit queued message 1' }));
    await act(async () => view.rerenderSession('s2'));
    await act(async () => reply.resolve());
    expect(editQueuedTurn).toHaveBeenLastCalledWith('s1', 'other', expect.any(String), 'cancel');
    expect(screen.queryByLabelText('Queued message text')).toBeNull();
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
    fireEvent.keyDown(text(3), { key: 'ArrowUp' });
    expect(moveQueuedTurn).toHaveBeenCalledWith('s1', 'last', 2, undefined);
    expect(queuedRow(2)).toHaveTextContent('Last request');
    // A second tap waits for the first reply.
    fireEvent.keyDown(text(2), { key: 'ArrowUp' });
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
    expect(text(2)).toBeEnabled();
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
    openQueue();
    await act(async () => fireEvent.keyDown(text(3), { key: 'ArrowUp' }));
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
    fireEvent.keyDown(text(3), { key: 'ArrowUp' });
    act(() =>
      events.emit({ type: 'turn.started', seq: 1, turn_id: 'waiting', request: 'Next request', is_queued: true } as unknown as SseEvent),
    );
    await waitFor(() => expect(screen.getAllByRole('button', { name: /Edit queued message/ })).toHaveLength(2));
    expect(queuedRow(1)).toHaveTextContent('Last request');
    await act(async () => reply.resolve());
    expect(screen.getAllByRole('button', { name: /Edit queued message/ })).toHaveLength(2);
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
