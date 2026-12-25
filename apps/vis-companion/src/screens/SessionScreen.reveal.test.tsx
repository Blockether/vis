// @vitest-environment jsdom
import { afterEach, describe, expect, it, vi } from 'vitest';
import { act, screen, waitFor } from '@testing-library/react';

import { stepRevisions } from '../dev/story-steps';
import { renderSessionScreen, sessionFixture, turnRow, turnStep } from './session-screen-harness';
import { OPENING_RAMP_MAX_MS } from './session/reading';
import { sessionRow } from '../test-wire';
import { writeParked } from '../lib/parked';
import { skipWaits } from '../test-clock';

// Regression, session 617d3b77-8522-4866-b4b4-01cc8253bf1a: an image-heavy traced
// answer stayed hidden behind "Loading session…" while the off-screen history
// ramped in — the screen waited for the WHOLE visible window to hydrate instead
// of the first painted turns.
//
// The scroll ARITHMETIC this screen performs on its transcript — following the
// end, restoring a parked reader, telling its own correction from a gesture —
// lives in `lib/reading-position.ts` and is pinned there against real figures.
// jsdom lays nothing out (`scrollHeight` is 0), so a mounted screen can prove
// what it SHOWS, never how far it scrolled.
// Regression, session 976f705e-fd80-4787-adc6-1ae8388fdaa2: returning to a cached
// session still covered ready-to-paint rows with the cold-load sheet on every visit.
describe('returning to a cached session', () => {
  it('paints the cached transcript without showing the loading sheet', () => {
    renderSessionScreen({
      client: {
        cachedTranscript: () => [
          {
            turn_id: 'cached-turn',
            request: 'Already in memory',
            status: 'completed',
            steps: [], revisions: [],
          },
        ],
      },
    });

    expect(screen.getByText('Already in memory')).toBeInTheDocument();
    expect(screen.queryByLabelText('Loading recent turns')).not.toBeInTheDocument();
  });

  // Regression: a return to a session with a long turn mounted all its steps in one task.
  // Only a visit that opens at the end may mount the older steps after the first paint.
  it.each([
    ['the end', null, 8],
    ['a saved place', { id: 't-return', index: 0, offset: -400 }, 60],
  ])('mounts the read steps of a long turn for a return to %s', async (_name, place, first) => {
    const key = JSON.stringify(['transcript', 'http://gateway.example.com', 'return']);
    writeParked(key, place);
    const steps = Array.from({ length: 60 }, (_, at) => turnStep('t-return', at + 1, {
      status: 'done', assistant_prose: `Step ${at + 1}`,
    }));
    const row = turnRow({ turn_id: 't-return', request: 'Go on', status: 'completed', steps: steps.slice(-1), revisions: stepRevisions(steps) });
    const view = renderSessionScreen({
      session: sessionFixture({ id: 'return' }),
      client: { cachedTranscript: () => [row], heldTurnSteps: () => steps, transcript: async () => [row] },
    });
    const mounted = () => view.container.querySelectorAll('section[data-search-parts]').length;
    try {
      expect(mounted()).toBe(first);
      await waitFor(() => expect(mounted()).toBe(60));
    } finally {
      writeParked(key, null);
      view.unmount();
    }
  });

  it('treats a cached empty transcript as ready rather than cold', () => {
    renderSessionScreen({ client: { cachedTranscript: () => [] } });

    expect(screen.queryByLabelText('Loading recent turns')).not.toBeInTheDocument();
  });
});

describe('opening a session', () => {
  it('shows the transcript instead of the loading sheet once turns arrive', async () => {
    renderSessionScreen({
      client: {
        transcript: () =>
          Promise.resolve([
            {
              turn_id: 't1',
              request: 'Rename the machine tag',
              status: 'completed',
              steps: [], revisions: [],
            },
          ]),
      },
    });

    expect(screen.getByLabelText('Loading recent turns')).toBeInTheDocument();
    expect(await screen.findByText('Rename the machine tag')).toBeInTheDocument();
    await waitFor(() =>
      expect(screen.queryByLabelText('Loading recent turns')).not.toBeInTheDocument(),
    );
  });

  // Regression, user report: the opaque opening sheet only said "Loading session",
  // hid already-arrived turns without saying how many were still being prepared, then
  // faded through a briefly empty-looking frame while the scroll position caught up.
  it('reports opening progress and reveals the placed transcript atomically', async () => {
    let resolveTranscript!: (
      turns: Array<{
        turn_id: string;
        request: string;
        status: string;
        steps: never[];
        revisions: never[];
      }>,
    ) => void;
    const transcript = new Promise<Parameters<typeof resolveTranscript>[0]>((resolve) => {
      resolveTranscript = resolve;
    });
    renderSessionScreen({ client: { transcript: () => transcript } });

    const loading = screen.getByLabelText('Loading recent turns');
    expect(loading).toHaveTextContent('Loading recent turns…');
    expect(loading.querySelector('svg.animate-spin')).toBeVisible();

    // A slow network response must not advance a counter for turns that do not exist yet.
    await new Promise((resolve) => window.setTimeout(resolve, 50));

    resolveTranscript(
      Array.from({ length: 8 }, (_, index) => ({
        turn_id: `t${index + 1}`,
        request: `Turn ${index + 1}`,
        status: 'completed',
        steps: [], revisions: [],
      })),
    );

    expect(await screen.findByText('Preparing 2 of 8 recent turns…')).toBeInTheDocument();
  });

  // Regression, Vis session 77fc84b5-5d0a-4780-ae96-b7f5e3f78b46: switching
  // among several live sessions while one transcript read was still in flight let
  // that old response repaint the new session, and left each abandoned request
  // occupying the transport that a later New session request needed.
  it('discards a transcript response from the session already left', async () => {
    type Turn = {
      turn_id: string;
      request: string;
      status: string;
      steps: never[];
        revisions: never[];
    };
    const resolvers = new Map<string, (turns: Turn[]) => void>();
    const signals = new Map<string, AbortSignal | undefined>();
    const view = renderSessionScreen({
      session: sessionRow({
        id: 'first',
        title: 'First',
        status: 'idle',
        live: false,
        current_turn_id: null,
        turn_count: 0,
        server_time_ms: 0,
      }),
      client: {
        cachedSession: (sid: string) => ({
          id: sid,
          title: sid,
          status: 'idle',
          live: false,
          current_turn_id: null,
          turn_count: 0,
          server_time_ms: 0,
        }),
        cachedTranscript: () => null,
        session: (sid: string) =>
          Promise.resolve({
            id: sid,
            title: sid,
            status: 'idle',
            live: false,
            current_turn_id: null,
            turn_count: 0,
            server_time_ms: 0,
          }),
        transcript: (sid: string, signal?: AbortSignal) => {
          signals.set(sid, signal);
          return new Promise<Turn[]>((resolve) => resolvers.set(sid, resolve));
        },
      },
    });

    await waitFor(() => expect(resolvers.has('first')).toBe(true));
    view.rerenderSession('second');
    await waitFor(() => expect(resolvers.has('second')).toBe(true));

    await act(async () => {
      resolvers.get('second')?.([
        {
          turn_id: 'second-turn',
          request: 'The current session',
          status: 'completed',
          steps: [], revisions: [],
        },
      ]);
    });
    expect(await screen.findByText('The current session')).toBeInTheDocument();

    await act(async () => {
      resolvers.get('first')?.([
        {
          turn_id: 'first-turn',
          request: 'The session already left',
          status: 'completed',
          steps: [], revisions: [],
        },
      ]);
    });

    expect(screen.queryByText('The session already left')).not.toBeInTheDocument();
    expect(screen.getByText('The current session')).toBeInTheDocument();
    expect(signals.get('first')?.aborted).toBe(true);
  });
});

/**
 * jsdom lays nothing out. Place the transcript view, and the mark of a long turn's earlier
 * steps. The mark reports itself near at once, as a real observer does for a mark in view.
 */
function placeEarlierSteps(markTop: number) {
  const measure = Element.prototype.getBoundingClientRect;
  vi.spyOn(Element.prototype, 'getBoundingClientRect').mockImplementation(function (this: Element) {
    let top: number;
    if (this.hasAttribute('data-earlier-steps')) top = markTop;
    else if (this.hasAttribute('data-keeps-reading-position')) top = 0;
    else return measure.call(this);
    return { top, bottom: top + 800, left: 0, right: 400, width: 400, height: 800, x: 0, y: top } as DOMRect;
  });
  vi.stubGlobal('IntersectionObserver', class {
    private readonly notify: IntersectionObserverCallback;
    constructor(notify: IntersectionObserverCallback) { this.notify = notify; }
    observe(target: Element) {
      if (!target.hasAttribute('data-earlier-steps')) return;
      this.notify([{ target, isIntersecting: true } as IntersectionObserverEntry], this as never);
    }
    unobserve() {}
    disconnect() {}
    takeRecords() { return []; }
  });
}

const allSteps = Array.from({ length: 9 }, (_, at) => turnStep('t-long', at + 1, {
  status: 'done', assistant_prose: at === 8 ? 'Latest progress' : at === 0 ? 'Earlier progress' : undefined,
}));
const longTurn = turnRow({
  turn_id: 't-long',
  request: 'Make it work end to end',
  status: 'completed',
  steps: allSteps.slice(-1),
  revisions: stepRevisions(allSteps),
});

// Regression, user report: a session opened, and a moment later a long turn in view
// grew when its earlier steps landed, so the view jumped. The sheet now covers that read.
describe('opening on a long turn in view', () => {
  afterEach(() => {
    vi.restoreAllMocks();
    vi.unstubAllGlobals();
  });

  it('keeps visible live history covered while the attach fills its missing steps', async () => {
    placeEarlierSteps(300);
    const steps = [1, 2, 3].map((position) => turnStep('live', position, {
      status: position === 3 ? 'running' : 'done', assistant_prose: `Live step ${position}`,
    }));
    let finish!: () => void;
    const readTurnSteps = vi.fn((_sid: string, tid: string, positions: number[]) => new Promise((resolve) => {
      finish = () => resolve({ turn_id: tid, revisions: stepRevisions(steps),
        steps: steps.filter((step) => positions.includes(step.position)) });
    }));
    renderSessionScreen({
      session: sessionFixture({ live: true, status: 'running', current_turn_id: 'live', running_request: 'Continue' }),
      attachSteps: steps,
      client: { transcript: async () => [turnRow({ ...longTurn, steps: allSteps })], readTurnSteps },
    });
    await waitFor(() => expect(readTurnSteps).toHaveBeenCalled());
    expect(readTurnSteps.mock.calls[0].slice(0, 3)).toEqual(['s1', 'live', [1, 2]]);
    await act(() => new Promise((done) => setTimeout(done, 150)));
    expect(screen.getByLabelText('Loading recent turns')).toBeInTheDocument();
    await act(async () => finish());
    await waitFor(() => expect(screen.queryByLabelText('Loading recent turns')).not.toBeInTheDocument());
    expect(screen.getByText('Live step 1')).toBeInTheDocument();
    expect(readTurnSteps).toHaveBeenCalledOnce();
  });

  // Regression, session 803a6fc9-0df0-4209-9908-181ea7408bd5: the list had read the running
  // turn ahead, so no sheet covered the steps that landed above the open one.
  it('covers a cached running turn until its missing steps land', async () => {
    placeEarlierSteps(300);
    // The sheet lifts after OPENING_RAMP_MAX_MS, also when the read is late. A busy machine
    // can take longer than that here, so only the read can lift it.
    const setTimer = window.setTimeout.bind(window);
    vi.spyOn(window, 'setTimeout').mockImplementation(((run: TimerHandler, ms?: number, ...args: unknown[]) =>
      ms === OPENING_RAMP_MAX_MS ? 0 : setTimer(run, ms, ...args)) as typeof window.setTimeout);
    const steps = Array.from({ length: 11 }, (_, at) => turnStep('live', at + 1, {
      status: at === 10 ? 'running' : 'done', assistant_prose: `Live step ${at + 1}`,
    }));
    const row = turnRow({
      turn_id: 'live', request: 'Continue', status: 'running',
      steps: steps.slice(0, 3), revisions: stepRevisions(steps.slice(0, 3)),
    });
    let finish!: () => void;
    const readTurnSteps = vi.fn((_sid: string, tid: string, positions: number[]) => new Promise((resolve) => {
      finish = () => resolve({ turn_id: tid, revisions: stepRevisions(steps),
        steps: steps.filter((step) => positions.includes(step.position)) });
    }));
    renderSessionScreen({
      session: sessionFixture({ live: true, status: 'running', current_turn_id: 'live', running_request: 'Continue' }),
      attachSteps: steps,
      client: { cachedTranscript: () => [row], transcript: async () => [row], readTurnSteps },
    });
    await waitFor(() => expect(readTurnSteps).toHaveBeenCalled());
    await act(() => new Promise((done) => setTimeout(done, 150)));
    expect(screen.getByLabelText('Loading recent turns')).toBeInTheDocument();
    await act(async () => finish());
    await waitFor(() => expect(screen.queryByLabelText('Loading recent turns')).not.toBeInTheDocument());
    // The trace mounts its oldest steps over the next frames.
    for (const step of steps) expect(await screen.findByText(`Live step ${step.position}`)).toBeInTheDocument();
  });

  it('holds the sheet until the earlier steps land', async () => {
    let land!: () => void;
    const readTurnSteps = vi.fn((_sid: string, tid: string, positions: number[]) => new Promise((done) => {
      land = () => done({ turn_id: tid, revisions: longTurn.revisions,
        steps: allSteps.filter((step) => positions.includes(step.position)) });
    }));
    placeEarlierSteps(300);
    renderSessionScreen({ client: { cachedTranscript: () => [longTurn], readTurnSteps } });

    expect(screen.getByLabelText('Loading recent turns')).toBeInTheDocument();
    await waitFor(() => expect(readTurnSteps).toHaveBeenCalledOnce());
    expect(readTurnSteps.mock.calls[0][2]).toEqual([1, 2, 3, 4, 5, 6, 7, 8]);
    // Longer than the quiet frames that reveal a settled transcript.
    await act(() => new Promise((done) => setTimeout(done, 120)));
    expect(screen.getByLabelText('Loading recent turns')).toBeInTheDocument();
    await act(async () => land());
    await waitFor(() =>
      expect(screen.queryByLabelText('Loading recent turns')).not.toBeInTheDocument(),
    );
    expect(screen.getByText('Earlier progress')).toBeInTheDocument();
  });

  it('paints at once when the long turn starts above the view', () => {
    placeEarlierSteps(-40);
    renderSessionScreen({
      client: { cachedTranscript: () => [longTurn], readTurnSteps: () => new Promise(() => {}) },
    });

    expect(screen.getByText('Make it work end to end')).toBeInTheDocument();
    expect(screen.queryByLabelText('Loading recent turns')).not.toBeInTheDocument();
  });

  it('reveals the session when the earlier steps never land', async () => {
    skipWaits();
    placeEarlierSteps(300);
    renderSessionScreen({
      client: { cachedTranscript: () => [longTurn], readTurnSteps: () => new Promise(() => {}) },
    });

    expect(screen.getByLabelText('Loading recent turns')).toBeInTheDocument();
    await waitFor(() =>
      expect(screen.queryByLabelText('Loading recent turns')).not.toBeInTheDocument(),
    );
  });
});
