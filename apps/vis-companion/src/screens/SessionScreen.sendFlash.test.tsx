// @vitest-environment jsdom
import { afterEach, describe, expect, it, vi } from 'vitest';
import { fireEvent, screen } from '@testing-library/react';

import { renderSessionScreen, sessionFixture, subscriptionHub, turnEnded, turnStep, turnRow } from './session-screen-harness';
import type { SseEvent } from '../lib/types';
import { skipWaits } from '../test-clock';

const HISTORY = 9;

function completedRows() {
  return Array.from({ length: HISTORY }, (_unused, index) => ({
    turn_id: `old-${index}`,
    request: `older question ${index}`,
    status: 'completed',
    created_at: 1_700_000_000_000 + index,
    content: [{ id: `b${index}`, type: 'prose', markdown: `older answer ${index}` }],
    steps: [], revisions: [],
  }));
}

/** Every history question currently mounted, oldest first. */
function paintedQuestions(): string[] {
  return Array.from({ length: HISTORY }, (_unused, index) => `older question ${index}`).filter(
    (question) => screen.queryByText(question) !== null,
  );
}

// The screen opens with a window of turns that is one turn shorter than this history.
const WINDOW = HISTORY - 1;
const RAMP_STEP_MS = 250;
const RAMP_STEPS = 60;

/**
 * Let the hydration ramp fill the window that the screen opened with. Earlier turns
 * mount in batches, each as a transition and after one second as urgent work.
 */
async function rampFilled(wait: (ms: number) => Promise<unknown>): Promise<void> {
  for (let step = 0; step < RAMP_STEPS && paintedQuestions().length < WINDOW; step += 1) {
    await wait(RAMP_STEP_MS);
  }
  expect(paintedQuestions()).toHaveLength(WINDOW);
}

afterEach(() => {
  vi.useRealTimers();
});

// Regression, reported from a phone: "about five or six seconds after I send a
// message the screen flickers, as if it remounted". A running turn is ALSO
// persisted as a bare 'running' row, which the 5s reconcile read back; the row is
// never painted — the running-turn bubble owns it — but it still counted against
// the render window, so the oldest turn on screen was unmounted, its markdown
// re-parsed, and the transcript lost that turn's pixels under a reader pinned to
// the end.
describe('the transcript while the turn you just sent starts', () => {
  it('keeps every painted turn when the running placeholder row lands', async () => {
    vi.useFakeTimers({ shouldAdvanceTime: true });
    const events = subscriptionHub();
    const rows = completedRows();
    const idle = sessionFixture({ id: 's1', status: 'idle', live: false } as never);
    const live = sessionFixture({
      id: 's1',
      status: 'running',
      live: true,
      current_turn_id: 'gw-1',
      running_request: 'run the tests',
    } as never);
    const placeholder = {
      turn_id: 'gw-1',
      request: 'run the tests',
      status: 'running',
      created_at: 1_700_000_100_000,
      content: [],
      steps: [], revisions: [],
    };
    let started = false;

    renderSessionScreen({
      session: idle,
      client: {
        cachedTranscript: () => rows,
        transcript: () => Promise.resolve(rows),
        session: () => Promise.resolve(started ? live : idle),
        // What the gateway answers once it has persisted the running turn.
        transcriptIfMoved: () => Promise.resolve(started ? [...rows, placeholder] : null),
        submitTurn: () => Promise.resolve({ turn_id: 'gw-1', status: 'running' }),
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
    // Earlier turns that mount later are not a remount: let them all land first.
    await rampFilled((ms) => vi.advanceTimersByTimeAsync(ms));
    fireEvent.change(box, { target: { value: 'run the tests' } });
    fireEvent.click(screen.getByRole('button', { name: 'Send message' }));
    await vi.advanceTimersByTimeAsync(50);
    started = true;
    events.emit({
      type: 'turn.started',
      turn_id: 'gw-1',
      seq: 1,
      request: 'run the tests',
      started_at: Date.now(),
    } as unknown as SseEvent);
    await vi.advanceTimersByTimeAsync(150);

    const painted = paintedQuestions();
    expect(painted.length).toBeGreaterThan(1);
    const oldest = screen.getByText(painted[0]);

    // The reconcile tick, with the placeholder row now in the transcript.
    await vi.advanceTimersByTimeAsync(5_300);

    expect(paintedQuestions()).toEqual(painted);
    // The same nodes, not re-created ones: a remounted turn re-parses its
    // markdown and repaints the screen the reader is looking at.
    expect(screen.getByText(painted[0])).toBe(oldest);
    // And the turn being sent is still painted exactly once.
    expect(screen.getAllByText('run the tests')).toHaveLength(1);
  });
});

const linger = (ms: number) => new Promise((done) => setTimeout(done, ms));

// Regression BLO-170, reported from the desktop app: at the end of a turn the
// scroll went back to the previous turn. The finished turn's durable row joins the
// render window in the same commit that retires its bubble, and the window counts
// back from the NEWEST turn — so the oldest turn on screen was unmounted in that
// very commit. The transcript lost its height for a frame, the scroller clamped the
// reader into the shorter page, and the anchor could only bring them back once the
// content was tall again.
describe('the transcript while the turn you are reading ends', () => {
  it('keeps every painted turn when the finished row takes the bubble', async () => {
    skipWaits();
    const events = subscriptionHub();
    const rows = completedRows();
    const step = turnStep('gw-1', 1, { status: 'done', thinking: 'weighing it up' });
    const bubble = {
      id: 'gw-1',
      request: 'run the tests',
      startedAt: Date.now(),
      status: 'running' as const,
    };
    const settledRow = turnRow({
      turn_id: 'gw-1',
      request: 'run the tests',
      status: 'completed',
      created_at: Date.now(),
      content: [{ id: 'b-final', type: 'prose', markdown: 'THE FINAL ANSWER' }],
      steps: [step],
    });
    let finished = false;

    renderSessionScreen({
      attachSteps: [step],
      client: {
        cachedRunningTurn: () => ({ turn: bubble, seq: 5 }),
        cachedTranscript: () => rows,
        transcript: () => Promise.resolve(finished ? [...rows, settledRow] : rows),
      },
      subscriptions: {
        subscribeSession: events.subscribeSession,
      },
    });

    expect(await screen.findByText('older question 8')).toBeInTheDocument();
    await rampFilled(linger);
    const painted = paintedQuestions();
    expect(painted.length).toBeGreaterThan(1);
    const oldest = screen.getByText(painted[0]);

    finished = true;
    events.emit(turnEnded('gw-1', [step], {
      seq: 11, content: [{ id: 'b-final', type: 'prose', markdown: 'THE FINAL ANSWER' }],
    }));
    expect(await screen.findByText('THE FINAL ANSWER')).toBeInTheDocument();
    await linger(600);

    // Not one row fewer, and the same nodes: a turn that unmounts here re-parses its
    // markdown and takes its pixels out from under the reader.
    expect(paintedQuestions()).toEqual(painted);
    expect(screen.getByText(painted[0])).toBe(oldest);
  });
});
