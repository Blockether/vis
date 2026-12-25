// @vitest-environment jsdom
import { describe, expect, it, vi } from 'vitest';
import { act, fireEvent, screen, waitFor } from '@testing-library/react';

import { attached } from '../lib/attach-test-fixture';
import { stepRevisions } from '../dev/story-steps';
import {
  renderSessionScreen, sessionFixture, stepUpdated, subscriptionHub, turnEnded, turnRow, turnStep,
} from './session-screen-harness';
import type { SseEvent, HeldTurn } from '../lib/types';
import { skipWaits } from '../test-clock';

function deferred<T>() {
  let resolve!: (value: T) => void;
  const promise = new Promise<T>((answer) => {
    resolve = answer;
  });
  return { promise, resolve };
}

const linger = (ms: number) => new Promise((done) => setTimeout(done, ms));

function livePhase(): string {
  return document.querySelector('[data-live-phase]')?.textContent ?? '';
}

// Regression, reported from a phone: "sometimes when I send the message I just
// see Vis and nothing happens — the stream died, or never started — and I have
// to go back to the session list and open it again". The rail had settled the
// message that was still being POSTed: the terminal frame of the PREVIOUS turn
// claimed the optimistic bubble because that bubble carries no id until
// `submitTurn` answers, and a bubble that has stopped running drops every delta
// that arrives after it.
// Thinking alone folds under a Thinking digest row; open it to read the work.
async function shownWork() {
  const folded = screen.queryByRole('button', { name: 'Expand steps: Thinking' });
  if (folded) fireEvent.click(folded);
  return screen.findByText('PARTIAL AGENT WORK');
}

describe('the message just sent', () => {
  it("keeps streaming when the previous turn's terminal frame lands first", async () => {
    const events = subscriptionHub();
    const posted = deferred<unknown>();

    renderSessionScreen({
      client: {
        transcript: () => Promise.resolve([]),
        // The POST is still on the wire, so the bubble on the rail has no id.
        submitTurn: () => posted.promise,
      },
      subscriptions: {
        subscribeSession: events.subscribeSession,
        subscribeConnection: (on: (connected: boolean) => void) => {
          on(true);
          return () => {};
        },
      },
    });

    const box = await screen.findByLabelText('Message Vis');
    fireEvent.change(box, { target: { value: 'run the tests' } });
    fireEvent.click(screen.getByRole('button', { name: 'Send message' }));
    expect(await screen.findByText('run the tests')).toBeInTheDocument();

    events.emit({
      type: 'turn.completed',
      turn_id: 'the-previous-turn',
      seq: 10,
      status: 'completed',
    } as unknown as SseEvent);
    await linger(300);

    // The rail must carry a SENTENCE, not a bare "Vis". With no phase marker
    // from the engine yet, the honest one names what this screen knows: sent.
    expect(livePhase()).toMatch(/Vis sent your message/);
  });
});

// Regression, same report: a terminal answer disappeared while the running bubble
// handed over to its durable row. Protocol 8 makes both carriers the same canonical
// turn, so the durable row and terminal frame carry the same final prose.
describe('a finished turn handed to its persisted row', () => {
  const step = turnStep('gw-1', 1, { status: 'done', thinking: 'weighing it up' });
  const bubble = {
    id: 'gw-1',
    request: 'explain the failure',
    startedAt: Date.now(),
    status: 'running' as const,
  };
  const settledRow = turnRow({
    turn_id: 'gw-1',
    request: 'explain the failure',
    created_at: Date.now(),
    content: [{ id: 'b1', type: 'prose', markdown: 'THE FINAL ANSWER' }],
    steps: [step],
  });

  it('goes directly to history when the finished request has attachments', async () => {
    const events = subscriptionHub();
    const attachments = [{ filename: 'report.gz', media_type: 'application/gzip', base64: 'YQ==' }];
    const transcript = vi.fn(async () => [] as HeldTurn[]);
    renderSessionScreen({
      attachSteps: [step],
      client: {
        cachedRunningTurn: () => ({ turn: { ...bubble, attachments }, seq: 5 }),
        cachedTranscript: () => [],
        transcript,
      },
      subscriptions: { subscribeSession: events.subscribeSession },
    });
    expect(await screen.findByText(bubble.request)).toBeInTheDocument();
    transcript.mockClear();
    transcript.mockResolvedValue([{ ...settledRow, attachments }]);
    await act(async () => events.emit({
      type: 'turn.completed', turn_id: bubble.id, seq: 11, status: 'completed',
    } as unknown as SseEvent));
    await waitFor(() => expect(transcript).toHaveBeenCalled());
    expect(await screen.findByText('THE FINAL ANSWER')).toBeInTheDocument();
  });

  it('keeps one canonical answer through terminal handover', async () => {
    skipWaits();
    const events = subscriptionHub();
    let finished = false;
    renderSessionScreen({
      attachSteps: [step],
      client: {
        cachedRunningTurn: () => ({ turn: bubble, seq: 5 }),
        cachedTranscript: () => [],
        transcript: () => Promise.resolve(finished ? [settledRow] : []),
      },
      subscriptions: {
        subscribeSession: events.subscribeSession,
      },
    });

    expect(await screen.findByText('explain the failure')).toBeInTheDocument();
    finished = true;
    events.emit({
      type: 'turn.completed',
      turn_id: 'gw-1',
      seq: 11,
      status: 'completed',
      content: [{ id: 'b1', type: 'prose', markdown: 'THE FINAL ANSWER' }],
    } as unknown as SseEvent);

    expect(await screen.findByText('THE FINAL ANSWER')).toBeInTheDocument();
    // Long enough for the settle poll to swap in that same canonical row.
    await linger(600);
    expect(screen.queryByText('THE FINAL ANSWER')).toBeInTheDocument();
  });
});
// The end of a turn paints a provisional row from the terminal frame. The stored row then
// takes its place. The reader must see one transcript that never blinks between the two.
describe('the handover from the provisional row to the stored row', () => {
  const REQUEST = 'explain the failure';
  const WORK = 'The parser drops the last token.';
  const ANSWER = 'THE FINAL ANSWER';
  const painted = (text: string) => (document.body.textContent ?? '').split(text).length - 1;

  it.each([
    ['the last step closes in a frame', true],
    ['the frame of the last close is lost', false],
  ])('never drops or repeats the request, the work or the answer when %s', async (_name, closes) => {
    const events = subscriptionHub();
    const open = turnStep('gw-1', 1, { revision: 3, assistant_prose: WORK,
      blocks: [{ status: 'running', code: 'inspect()', started_at: Date.now() }] });
    const closed = turnStep('gw-1', 1, { revision: 4, status: 'done', assistant_prose: WORK,
      blocks: [{ code: 'inspect()', started_at: Date.now(), duration_ms: 20 }] });
    const content = [{ id: 'b1', type: 'prose' as const, markdown: ANSWER }];
    const stored = turnRow({ turn_id: 'gw-1', request: REQUEST, content, steps: [closed],
      created_at: Date.now(), input_tokens: 1200, output_tokens: 80 });
    const page = deferred<HeldTurn[]>();
    const steps = deferred<object>();
    let ended = false;
    const transcript = vi.fn(() => ended ? page.promise : Promise.resolve([] as HeldTurn[]));
    const readTurnSteps = vi.fn(() => steps.promise);
    renderSessionScreen({
      session: sessionFixture({ live: true, status: 'running', current_turn_id: 'gw-1', running_request: REQUEST }),
      attachSteps: [open],
      client: { transcript, readTurnSteps },
      subscriptions: { subscribeSession: events.subscribeSession },
    });
    expect(await screen.findByText(WORK)).toBeVisible();
    await waitFor(() => expect(screen.queryByLabelText('Loading recent turns')).toBeNull());

    // Look at the transcript after every change of the document, not only at the end.
    const frames: { request: number; work: number; answer: number }[] = [];
    const look = () => frames.push({ request: painted(REQUEST), work: painted(WORK), answer: painted(ANSWER) });
    const observer = new MutationObserver(look);
    observer.observe(document.body, { childList: true, subtree: true, characterData: true });

    ended = true;
    await act(async () => {
      if (closes) events.emit(stepUpdated('gw-1', closed, { seq: 10 }));
      events.emit(turnEnded('gw-1', [closed], { seq: 11, content }));
      await linger(50);
    });
    expect(screen.getByText(ANSWER)).toBeVisible();
    expect(document.querySelector('[data-live-phase]')).toBeNull();
    expect(screen.queryByRole('button', { name: 'Stop response' })).toBeNull();
    const provisional = document.querySelector('[data-turn-id="gw-1"]');

    await act(async () => {
      steps.resolve({ turn_id: 'gw-1', revisions: stored.revisions, steps: [closed] });
      page.resolve([stored]);
      await linger(250);
    });
    expect(document.querySelector('[data-turn-id="gw-1"]')).toBe(provisional);
    look();
    observer.disconnect();

    expect(frames.length).toBeGreaterThan(1);
    expect(frames.filter((frame) => frame.request !== 1 || frame.work !== 1)).toEqual([]);
    // The answer comes once and stays.
    const first = frames.findIndex((frame) => frame.answer > 0);
    expect(new Set(frames.slice(first).map((frame) => frame.answer))).toEqual(new Set([1]));
    expect(readTurnSteps).toHaveBeenCalledTimes(closes ? 0 : 1);
  });
});
// Regression, user report: a subagent turn that its leader stopped said "Cancelled by
// user.", although no person stopped that session. The gateway settles it with a notice.
describe('a subagent turn that its leader stopped', () => {
  it('shows the leader notice as its status and keeps the streamed work', async () => {
    const events = subscriptionHub();
    const persisted = deferred<never[]>();
    const bubble = {
      id: 'gw-leader-stop',
      request: 'check the parser',
      startedAt: Date.now(),
      status: 'running' as const,
    };

    renderSessionScreen({
      attachSteps: [turnStep('gw-leader-stop', 1, { assistant_prose: 'STREAMED WORK' })],
      client: {
        cachedRunningTurn: () => ({ turn: bubble, seq: 5 }),
        cachedTranscript: () => [],
        transcript: () => persisted.promise,
      },
      subscriptions: { subscribeSession: events.subscribeSession },
    });

    expect(await screen.findByText('STREAMED WORK')).toBeInTheDocument();
    const stopped = turnStep('gw-leader-stop', 1, { status: 'cancelled', revision: 2, assistant_prose: 'STREAMED WORK' });
    events.emit(stepUpdated('gw-leader-stop', stopped, { seq: 6 }));
    events.emit(turnEnded('gw-leader-stop', [stopped], {
      seq: 7,
      status: 'cancelled',
      content: [
        {
          id: 'gw-leader-stop:cancelled',
          type: 'notice',
          code: 'turn_cancelled_by_leader',
          message: 'Cancelled by the leader.',
        },
      ],
    }));

    expect((await screen.findAllByText('Cancelled by the leader.')).length).toBeGreaterThan(0);
    expect(screen.queryAllByText('Cancelled by user.')).toHaveLength(0);
    expect(screen.getByText('STREAMED WORK')).toBeInTheDocument();
    // The notice is the status line, not an answer. The streamed work is prose of its step.
    const row = document.querySelector('[data-turn-id="gw-leader-stop"]') as HTMLElement;
    expect(row.querySelectorAll('.bg-answer')).toHaveLength(0);
    expect(screen.getAllByText('STREAMED WORK')).toHaveLength(1);
  });
});
// Regression, Vis session 976f705e-fd80-4787-adc6-1ae8388fdaa2: cancelling
// mounted a second loading status beneath the cancellation, so the live row grew
// for the handover and shrank again when its persisted row arrived.
describe('a turn cancelled from this screen', () => {
  it('keeps one stable cancellation status while the transcript catches up', async () => {
    const events = subscriptionHub();
    const persisted = deferred<HeldTurn[]>();
    const bubble = {
      id: 'gw-cancel',
      request: 'stop this turn',
      startedAt: Date.now(),
      status: 'running' as const,
    };

    renderSessionScreen({
      client: {
        cachedRunningTurn: () => ({ turn: bubble, seq: 5 }),
        cachedTranscript: () => [],
        transcript: () => persisted.promise,
      },
      subscriptions: {
        subscribeSession: events.subscribeSession,
      },
    });

    expect(await screen.findByText('stop this turn')).toBeInTheDocument();
    expect(document.querySelector('[data-live-phase]')).toBeVisible();
    fireEvent.click(screen.getByRole('button', { name: 'Stop response' }));
    events.emit({
      type: 'turn.cancelled',
      turn_id: 'gw-cancel',
      seq: 6,
      status: 'cancelled',
    } as unknown as SseEvent);

    expect(await screen.findAllByText('Cancelled by user.')).toHaveLength(2);
    expect(screen.queryByText('Loading latest changes')).toBeNull();
    const row = () => document.querySelector('[data-turn-id="gw-cancel"]') as HTMLElement;
    const cancelledRow = row();
    expect(cancelledRow).toBeInTheDocument();
    expect(document.querySelector('[data-live-phase]')).toBeNull();
    // Cancelling before output arrives must not create an empty answer bubble.
    expect(cancelledRow.querySelector('.bg-answer')).toBeNull();
    const shown = cancelledRow.textContent;

    // The stored row takes the place of the provisional one in the same element.
    await act(async () => persisted.resolve([
      turnRow({ turn_id: 'gw-cancel', request: 'stop this turn', status: 'cancelled', created_at: bubble.startedAt }),
    ]));
    expect(row()).toBe(cancelledRow);
    expect(row().textContent).toBe(shown);
  });
  // Regression: an empty stored row replaced the streamed work after cancellation.
  // BLO-170: a row that only names its steps also replaced that work.
  it.each([
    ['gw-partial-cancel', 'cancelled', false],
    ['gw-named-cancel', 'interrupted', true],
  ] as const)('keeps partial agent work when %s settles as %s', async (turnId, status, named) => {
    const events = subscriptionHub();
    let finished = false;
    const step = turnStep(turnId, 1, { status: 'cancelled', revision: 2, thinking: 'PARTIAL AGENT WORK' });
    const partial = {
      id: turnId,
      request: 'inspect the failure',
      startedAt: Date.now(),
      status: 'running' as const,
    };
    const cancelled = turnRow({
      turn_id: turnId,
      request: 'inspect the failure',
      status,
      created_at: Date.now(),
      revisions: named ? stepRevisions([step]) : [],
    });

    renderSessionScreen({
      attachSteps: [turnStep(turnId, 1, { thinking: 'PARTIAL AGENT WORK' })],
      client: {
        cachedRunningTurn: () => ({ turn: partial, seq: 5 }),
        cachedTranscript: () => [],
        transcript: () => Promise.resolve(finished ? [cancelled] : []),
      },
      subscriptions: { subscribeSession: events.subscribeSession },
    });

    expect(await shownWork()).toBeInTheDocument();
    finished = true;
    events.emit(stepUpdated(turnId, step, { seq: 6 }));
    events.emit(turnEnded(turnId, [step], { seq: 7, status: 'cancelled' }));

    await waitFor(() => expect(document.querySelector('[data-live="true"]')).toBeNull());
    expect(await shownWork()).toBeInTheDocument();
    expect(screen.getAllByText('inspect the failure')).toHaveLength(1);
  });
  // Regression, reported from the web and the desktop app: Escape stopped the answer and
  // the screen jumped up to the previous answer. A reconcile (a wake, or the 30 s tick)
  // can bring in the hollow `interrupted` row before the client applies `turn.cancelled`.
  // It retired the bubble without the streamed copy, so the stopped work vanished.
  it('keeps the work when a cold attach reads the cancelled row before its frame', async () => {
    const events = subscriptionHub();
    let finished = false;
    const partial = {
      id: 'gw-raced-cancel',
      request: 'inspect the race',
      startedAt: Date.now(),
      status: 'running' as const,
    };
    const cancelled = turnRow({
      turn_id: 'gw-raced-cancel',
      request: 'inspect the race',
      status: 'interrupted',
      prior_outcome: 'cancelled',
      created_at: Date.now(),
    });

    renderSessionScreen({
      attachSteps: [turnStep('gw-raced-cancel', 1, { thinking: 'PARTIAL AGENT WORK' })],
      client: {
        cachedRunningTurn: () => ({ turn: partial, seq: 5 }),
        cachedTranscript: () => [],
        session: () => Promise.resolve(sessionFixture({ live: false })),
        transcriptIfMoved: () => Promise.resolve(finished ? [cancelled] : []),
        transcript: () => Promise.resolve(finished ? [cancelled] : []),
      },
      subscriptions: { subscribeSession: events.subscribeSession },
    });

    expect(await shownWork()).toBeInTheDocument();
    finished = true;
    await act(async () => events.emit(attached('s1')));
    await waitFor(() => expect(document.querySelector('[data-live="true"]')).toBeNull());
    events.emit({
      type: 'turn.cancelled',
      turn_id: 'gw-raced-cancel',
      seq: 6,
      status: 'cancelled',
    } as unknown as SseEvent);
    await linger(100);

    expect(await shownWork()).toBeInTheDocument();
    expect(screen.getAllByText('inspect the race')).toHaveLength(1);
  });
  // Regression, same report: a message queued after the stop starts in the frame batch
  // that ends the stopped turn. The provisional row waits for its stored row, and the hollow
  // row that ended that wait took the streamed work with it.
  it('keeps the work when a queued turn takes the bubble of the stopped one', async () => {
    skipWaits();
    const events = subscriptionHub();
    const partial = {
      id: 'gw-stopped',
      request: 'inspect the queue',
      startedAt: Date.now(),
      status: 'running' as const,
    };
    const stopped = turnRow({
      turn_id: 'gw-stopped',
      request: 'inspect the queue',
      status: 'interrupted',
      prior_outcome: 'cancelled',
      created_at: Date.now(),
    });
    let rows: HeldTurn[] = [];
    let cached: HeldTurn[] = [];

    renderSessionScreen({
      attachSteps: [turnStep('gw-stopped', 1, { thinking: 'PARTIAL AGENT WORK' })],
      client: {
        cachedRunningTurn: () => ({ turn: partial, seq: 5 }),
        cachedTranscript: () => cached,
        transcript: async () => (cached = rows),
      },
      subscriptions: { subscribeSession: events.subscribeSession },
    });

    expect(await shownWork()).toBeInTheDocument();
    act(() => {
      events.emit({ type: 'turn.cancelled', turn_id: 'gw-stopped', seq: 6, status: 'cancelled' } as unknown as SseEvent);
      events.emit({ type: 'turn.started', turn_id: 'gw-next', seq: 7, request: 'run this instead', started_at: Date.now() } as unknown as SseEvent);
    });
    expect(await screen.findByText('run this instead')).toBeInTheDocument();
    rows = [stopped];
    window.dispatchEvent(new Event('online'));
    await linger(600);

    expect(await shownWork()).toBeInTheDocument();
    expect(screen.getAllByText('inspect the queue')).toHaveLength(1);
  });
});
// Regression, reported from an iPhone: the stored answer was hidden until reopen.
it('settles an idle attach from the stored turn while the transcript page waits', async () => {
  const events = subscriptionHub();
  const bubble = {
    id: 'gw-9', request: 'explain the failure',
    startedAt: Date.now(), status: 'running' as const,
  };
  const turnStatus = vi.fn(async () => ({ status: 'completed',
    content: [{ id: 'b9', type: 'prose', markdown: 'THE FINAL ANSWER' }] }));
  renderSessionScreen({
    session: sessionFixture({ live: true, current_turn_id: bubble.id }),
    attachSteps: [turnStep('gw-9', 1, { thinking: 'weighing it up' })],
    client: { cachedRunningTurn: () => ({ turn: bubble }), turnStatus,
      transcript: () => new Promise<never>(() => {}) },
    subscriptions: events,
  });
  expect(await screen.findByText('explain the failure')).toBeInTheDocument();
  await act(async () => events.emit(attached('s1', { reset: false })));
  expect(turnStatus).toHaveBeenCalledExactlyOnceWith('s1', bubble.id, expect.any(AbortSignal));
  expect(await screen.findByText('THE FINAL ANSWER')).toBeVisible();
  expect(screen.getAllByText('explain the failure')).toHaveLength(1);
});

// Regression, same report, the half the fix above did not reach: "I write a
// message on a NEW session and all I get back is the label Vis — no progress,
// no answer, nothing — until I go back to the session list and open the session
// again." The first POST of a session is the slowest one it will ever make, and
// a reconcile lands while it is still on the wire: the 5 s tick, or — on a phone
// — the wake an `online` burst fires the moment the radio settles. The registry
// answers "idle", truthfully, because nothing has asked it to run a turn yet,
// and that answer retired the bubble the composer had just painted. Frozen with
// nothing in it, that bubble IS the bare "Vis": `AssistantMessage` prints no
// phase, no clock and no placeholder for a `completed` turn, and every delta
// that arrives afterwards lands in a turn that has stopped running.
describe('a message whose POST is still on the wire', () => {
  it('survives an idle attach while its submit is in flight', async () => {
    const events = subscriptionHub();
    const idle = sessionFixture({ status: 'idle', live: false });
    const posted = deferred<unknown>();

    renderSessionScreen({
      session: idle,
      client: {
        // Every read this reconcile makes answers the way a gateway holding no
        // turn answers — because at this instant it holds none.
        session: () => Promise.resolve(idle),
        transcript: () => Promise.resolve([]),
        transcriptIfMoved: () => Promise.resolve([]),
        submitTurn: () => posted.promise,
      },
      subscriptions: {
        ...events,
        subscribeConnection: (on: (connected: boolean) => void) => {
          on(true);
          return () => {};
        },
      },
    });

    const box = await screen.findByLabelText('Message Vis');
    fireEvent.change(box, { target: { value: 'run the tests' } });
    fireEvent.click(screen.getByRole('button', { name: 'Send message' }));
    expect(await screen.findByText('run the tests')).toBeInTheDocument();
    expect(livePhase()).toMatch(/Vis sent your message/);

    await act(async () => events.emit(attached('s1', { reset: false })));

    // Still saying what it is doing. A rail that says only "Vis" is the bug.
    expect(livePhase()).toMatch(/Vis sent your message/);
  });
});

// Regression, reported from the Companion app: a fully painted answer looked as if it
// were still incomplete while the internal persisted-row handover ran. The user cannot
// act on that bookkeeping, and the terminal frame already carries the whole answer.
describe("the wait for a finished turn's persisted row", () => {
  it('keeps an already complete answer free of handover loading furniture', async () => {
    const events = subscriptionHub();
    const bubble = {
      id: 'gw-slow',
      request: 'explain the failure',
      // Two hours and change of real work, exactly as the report had it.
      startedAt: Date.now() - 137 * 60_000,
      status: 'running' as const,
    };

    renderSessionScreen({
      client: {
        cachedRunningTurn: () => ({ turn: bubble, seq: 5 }),
        cachedTranscript: () => [],
        // The row this handover is waiting for never arrives.
        transcript: () => Promise.resolve([]),
      },
      subscriptions: {
        subscribeSession: events.subscribeSession,
      },
    });

    expect(await screen.findByText('explain the failure')).toBeInTheDocument();
    events.emit({
      type: 'turn.completed',
      turn_id: 'gw-slow',
      seq: 6,
      status: 'completed',
      content: [{ id: 'b1', type: 'prose', markdown: 'THE FINAL ANSWER' }],
    } as unknown as SseEvent);
    expect(await screen.findByText('THE FINAL ANSWER')).toBeInTheDocument();

    // The terminal frame is already the answer. Persisting its replacement row is
    // internal bookkeeping, not another user-visible loading phase.
    expect(screen.queryByText('Loading latest changes')).toBeNull();

    expect(screen.getByText('THE FINAL ANSWER')).toBeInTheDocument();
  });

  // CI exposed the terminal poll continuing after its screen had been disposed.
  it.each(['read', 'backoff', 'retry'] as const)(
    'stops a terminal handover disposed during its %s',
    async (phase) => {
      vi.useFakeTimers();
      const events = subscriptionHub();
      const persisted = deferred<never[]>();
      const retried = deferred<never[]>();
      const transcript = vi.fn(() => Promise.resolve([] as never[]));
      const view = renderSessionScreen({
        client: { transcript },
        subscriptions: { subscribeSession: events.subscribeSession },
      });
      try {
        await act(async () => {
          await vi.advanceTimersByTimeAsync(1);
        });
        transcript.mockClear();
        transcript.mockImplementation(() => persisted.promise);
        events.emit({
          type: 'turn.completed',
          turn_id: 'disposed-turn',
          seq: 10,
          status: 'completed',
        } as unknown as SseEvent);
        await act(async () => {
          await vi.advanceTimersByTimeAsync(1);
        });
        expect(transcript).toHaveBeenCalledTimes(1);
        if (phase !== 'read') {
          transcript.mockImplementation(() => retried.promise);
          await act(async () => {
            persisted.resolve([]);
            if (phase === 'retry') await vi.advanceTimersByTimeAsync(70);
          });
        }
        const reads = phase === 'retry' ? 2 : 1;
        expect(transcript).toHaveBeenCalledTimes(reads);
        view.unmount();
        await act(async () => {
          persisted.resolve([]);
          retried.resolve([]);
          await vi.advanceTimersByTimeAsync(2_000);
        });
        expect(transcript).toHaveBeenCalledTimes(reads);
      } finally {
        view.unmount();
        vi.useRealTimers();
      }
    },
  );

  it('does not publish the old terminal transcript or metadata after navigation', async () => {
    vi.useFakeTimers();
    const events = subscriptionHub();
    const persisted = deferred<HeldTurn[]>();
    const metadata = deferred<ReturnType<typeof sessionFixture>>();
    let settling = false;
    const row = (sid: string) => sessionFixture({ id: sid, title: `Session ${sid}` });
    const view = renderSessionScreen({
      client: {
        cachedSession: row,
        session: (sid: string) =>
          sid === 's1' && settling ? metadata.promise : Promise.resolve(row(sid)),
        transcript: (sid: string) =>
          sid === 's1' && settling ? persisted.promise : Promise.resolve([]),
      },
      subscriptions: { subscribeSession: events.subscribeSession },
    });
    try {
      await act(async () => {
        await vi.advanceTimersByTimeAsync(1);
      });
      settling = true;
      events.emit({
        type: 'turn.completed',
        turn_id: 'old-turn',
        seq: 10,
        status: 'completed',
      } as unknown as SseEvent);
      await act(async () => {
        await vi.advanceTimersByTimeAsync(1);
      });
      view.rerenderSession('s2');
      await act(async () => {
        await vi.advanceTimersByTimeAsync(1);
      });
      await act(async () => {
        metadata.resolve(row('OLD METADATA'));
        persisted.resolve([
          turnRow({
            turn_id: 'old-turn',
            request: 'OLD REQUEST',
            content: [{ id: 'old-answer', type: 'prose', markdown: 'OLD ANSWER' }],
          }),
        ]);
        await vi.advanceTimersByTimeAsync(2_000);
      });
      expect(screen.getByText('Session s2')).toBeInTheDocument();
      expect(screen.queryByText('Session OLD METADATA')).toBeNull();
      expect(screen.queryByText('OLD REQUEST')).toBeNull();
      expect(screen.queryByText('OLD ANSWER')).toBeNull();
    } finally {
      view.unmount();
      vi.useRealTimers();
    }
  });
});
