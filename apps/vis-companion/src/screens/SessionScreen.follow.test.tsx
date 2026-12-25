// @vitest-environment jsdom
import { act, fireEvent, screen } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';

import { stepRevisions } from '../dev/story-steps';
import { renderSessionScreen, sessionFixture, turnRow, turnStep } from './session-screen-harness';
import { noteReaderGesture } from '../lib/reader-gesture';

// Regression, user report ("it was live, I even scrolled all the way down, and
// it never remembered that I want the new things — it kept putting me back
// somewhere in the middle of the running turn"): a turn being written grows the
// transcript every flush, so a reader dragging down is measured against an end
// that moved while they were reaching for it. On an iPhone 17 Pro simulator,
// six hard drags at a streaming session ended 512 px above the end, the follow
// never re-engaged, "↓ Latest" stayed offered, and every later flush widened
// the gap the reader had just closed by hand.

/** The scroller, with the transcript's height in one mutable place. */
const SHELL = 800;
/** What one flush of a running turn adds while the finger is on the glass. */
const FLUSH = 300;

function transcript() {
  return [1, 2, 3].map((position) => turnRow({
    turn_id: `t${position}`,
    request: `question ${position}`,
    status: 'completed',
    steps: [turnStep(`t${position}`, 1, { status: 'done', assistant_prose: `answer ${position}` })],
  }));
}

function measure(viewport: HTMLElement, live: { height: number }, moves: number[]): void {
  let top = 0;
  Object.defineProperty(viewport, 'scrollHeight', {
    configurable: true,
    get: () => live.height,
  });
  Object.defineProperty(viewport, 'clientHeight', {
    configurable: true,
    get: () => SHELL,
  });
  Object.defineProperty(viewport, 'scrollTop', {
    configurable: true,
    get: () => top,
    set: (value: number) => {
      top = value;
      moves.push(value);
    },
  });
}

/** Frames run by hand: `handleScroll` batches its measurement into one. */
function installFrames() {
  const frames: FrameRequestCallback[] = [];
  vi.stubGlobal('requestAnimationFrame', (callback: FrameRequestCallback) => {
    frames.push(callback);
    return frames.length;
  });
  vi.stubGlobal('cancelAnimationFrame', () => {});
  return async (rounds = 4) => {
    for (let round = 0; round < rounds; round += 1) {
      const due = frames.splice(0);
      if (!due.length) return;
      await act(async () => {
        for (const callback of due) callback(0);
      });
    }
  };
}

/** ResizeObserver reduced to firing every callback watching one element. */
function installObserver(): (element: Element) => void {
  const watchers: { target: Element; run: () => void }[] = [];
  vi.stubGlobal(
    'ResizeObserver',
    class {
      private readonly callback: () => void;
      constructor(callback: () => void) {
        this.callback = callback;
      }
      observe(target: Element) {
        watchers.push({ target, run: () => this.callback() });
      }
      unobserve() {}
      disconnect() {}
      takeRecords() {
        return [];
      }
    },
  );
  return (element) => {
    for (const watcher of watchers) {
      if (watcher.target === element) watcher.run();
    }
  };
}

/** Is the jump-down offer on screen? */
function latestOffered(): boolean {
  return !!screen.queryByRole('button', { name: /\d+ messages?/ });
}

describe('a reader reaching the end of a turn that is still being written', () => {
  afterEach(() => {
    vi.useRealTimers();
    vi.unstubAllGlobals();
    vi.restoreAllMocks();
  });

  async function readerDrags({
    sid,
    steps,
    step,
    growth,
    startAbove,
  }: {
    sid: string;
    steps: number;
    step: number;
    growth: number;
    startAbove: number;
  }) {
    const paint = installFrames();
    const live = { height: 46_000 };
    renderSessionScreen({
      session: sessionFixture({ id: sid, status: 'running' }),
      client: { transcript: () => Promise.resolve(transcript()) },
    });
    await act(async () => {});
    const viewport = screen.getByRole('region', { name: 'Transcript' });
    const moves: number[] = [];
    measure(viewport, live, moves);
    await paint();

    // The reader is in history, a good way above the newest turn.
    noteReaderGesture();
    viewport.scrollTop = live.height - SHELL - startAbove;
    fireEvent.scroll(viewport);
    await paint();

    // Now they drag DOWN, and the turn keeps being written underneath them:
    // every step of the gesture adds a flush of new height below the fold.
    for (let taken = 0; taken < steps; taken += 1) {
      noteReaderGesture();
      viewport.scrollTop = viewport.scrollTop + step;
      live.height += growth;
      fireEvent.scroll(viewport);
      await paint();
    }
    return { viewport, live, moves };
  }

  it('treats the end they were reaching for as the end', async () => {
    const { viewport, live } = await readerDrags({
      sid: 'chasing',
      steps: 7,
      step: 700,
      growth: FLUSH,
      startAbove: 3_000,
    });

    // They cannot physically close the last 200 px: each 700 px of drag is
    // eaten by 300 px of new transcript. They still ARRIVED.
    expect(live.height - viewport.scrollTop - SHELL).toBeGreaterThan(64);
    expect(latestOffered()).toBe(false);
  });

  // Regression, session 78b0c0b5-f5ba-453f-97ee-af0a85f72d25: nudging a
  // streaming transcript upward by less than the 64 px bottom tolerance left follow
  // armed, so the first live flush after the gesture grace snapped it to the end.
  it('honours even a small upward gesture from the live end', async () => {
    const paint = installFrames();
    const resize = installObserver();
    const live = { height: 46_000 };
    let now = Date.now();
    vi.spyOn(Date, 'now').mockImplementation(() => now);
    renderSessionScreen({
      session: sessionFixture({ id: 'small-retreat', status: 'running' }),
      client: {
        cachedTranscript: () => transcript(),
        transcript: () => Promise.resolve(transcript()),
      },
    });
    await act(async () => {});
    const viewport = screen.getByRole('region', { name: 'Transcript' });
    const content = viewport.querySelector(':scope > :not([data-scroll-ballast])')!;
    const moves: number[] = [];
    measure(viewport, live, moves);
    await paint();

    viewport.scrollTop = live.height - SHELL;
    fireEvent.scroll(viewport);
    await paint();

    noteReaderGesture();
    viewport.scrollTop -= 24;
    fireEvent.scroll(viewport);
    await paint();
    const chosenTop = viewport.scrollTop;
    moves.length = 0;

    now += 301;
    live.height += 40;
    act(() => resize(content));

    expect(viewport.scrollTop).toBe(chosenTop);
    expect(moves).toEqual([]);
  });

  it('updates the message count as the reader scrolls and the transcript grows', async () => {
    const paint = installFrames();
    const resize = installObserver();
    const live = { height: 46_000 };
    renderSessionScreen({
      session: sessionFixture({ id: 'remaining-messages', status: 'running' }),
      client: {
        cachedTranscript: () => transcript(),
        transcript: () => Promise.resolve(transcript()),
      },
    });
    await act(async () => {});
    const viewport = screen.getByRole('region', { name: 'Transcript' });
    const content = viewport.querySelector(':scope > :not([data-scroll-ballast])')!;
    measure(viewport, live, []);
    await paint();

    const messages = Array.from(viewport.querySelectorAll<HTMLElement>('[data-transcript-message]'));
    expect(messages).toHaveLength(6);
    const scrollStart = live.height - SHELL - 900;
    const ends = [100, 300, 500, 700, 850, 1200];
    vi.spyOn(viewport, 'getBoundingClientRect').mockReturnValue({ bottom: SHELL } as DOMRect);
    messages.forEach((message, index) => {
      vi.spyOn(message, 'getBoundingClientRect').mockImplementation(
        () => ({ bottom: scrollStart + ends[index] - viewport.scrollTop }) as DOMRect,
      );
    });

    noteReaderGesture();
    viewport.scrollTop = scrollStart;
    fireEvent.scroll(viewport);
    await paint();
    expect(screen.getByRole('button', { name: /2 messages/ }).textContent).toContain('2 messages');

    noteReaderGesture();
    viewport.scrollTop += 100;
    fireEvent.scroll(viewport);
    await paint();
    // The count follows a scroll in steps, not in each frame.
    expect((await screen.findByRole('button', { name: /1 message$/ })).textContent).toContain('1 message');

    ends[4] += 300;
    ends[5] += 300;
    act(() => resize(content));
    await paint();
    expect((await screen.findByRole('button', { name: /2 messages/ })).textContent).toContain('2 messages');
  });

  // Regression, session 3d6dc388-a21c-4005-b498-87c02668cb34: WebKit can keep
  // scrolling with native momentum after touchcancel and after the gesture grace.
  // The viewport visibly retreated into a running turn, but follow stayed armed, so
  // the geometrically stale state suppressed “Latest” while the reader sat mid-turn.
  it('offers Latest when native momentum retreats after gesture ownership expires', async () => {
    const paint = installFrames();
    const live = { height: 46_000 };
    let now = Date.now() + 10_000;
    vi.spyOn(Date, 'now').mockImplementation(() => now);
    renderSessionScreen({
      session: sessionFixture({ id: 'momentum-retreat', status: 'running' }),
      client: {
        cachedTranscript: () => transcript(),
        transcript: () => Promise.resolve(transcript()),
      },
    });
    await act(async () => {});
    const viewport = screen.getByRole('region', { name: 'Transcript' });
    const moves: number[] = [];
    measure(viewport, live, moves);
    await paint();

    viewport.scrollTop = live.height - SHELL;
    fireEvent.scroll(viewport);
    await paint();

    noteReaderGesture();
    now += 301;
    viewport.scrollTop -= 900;
    fireEvent.scroll(viewport);
    await paint();

    expect(latestOffered()).toBe(true);
  });

  /** A running session opened at its newest turn, with the reader following it. */
  async function followingTheEnd(sid: string) {
    const paint = installFrames();
    const resize = installObserver();
    const live = { height: 46_000 };
    renderSessionScreen({
      session: sessionFixture({ id: sid, status: 'running' }),
      client: {
        cachedTranscript: () => transcript(),
        transcript: () => Promise.resolve(transcript()),
      },
    });
    await act(async () => {});
    const viewport = screen.getByRole('region', { name: 'Transcript' });
    const content = viewport.querySelector(':scope > :not([data-scroll-ballast])')!;
    const moves: number[] = [];
    measure(viewport, live, moves);
    await paint();

    viewport.scrollTop = live.height - SHELL;
    fireEvent.scroll(viewport);
    await paint();
    return { paint, resize, live, viewport, content };
  }

  // Regression, user report: opening a running session landed on its newest turn and
  // then settled a line or two above it, with the live row cut off and later flushes
  // no longer followed; a finished turn could leave the reader on the turn before it.
  // A commit can shrink the transcript for one forced layout and grow it back within
  // the same task, and the browser clamps `scrollTop` on the way through. Measured in
  // WebKit: the scroller dropped 72 px while the end moved 8 px, with nobody touching it.
  it('keeps following through a clamp that no reader gesture made', async () => {
    const { paint, resize, live, viewport, content } = await followingTheEnd('clamped');

    live.height -= 8;
    viewport.scrollTop = live.height - SHELL - 64;
    fireEvent.scroll(viewport);
    await paint();

    expect(viewport.scrollTop).toBe(live.height - SHELL);
    expect(latestOffered()).toBe(false);

    live.height += FLUSH;
    act(() => resize(content));
    expect(viewport.scrollTop).toBe(live.height - SHELL);
    expect(latestOffered()).toBe(false);
  });

  it('keeps following through a clamp behind a transcript that ends where it did', async () => {
    const { paint, live, viewport, content } = await followingTheEnd('clamped-in-place');

    // The dip and its recovery happened inside one task: only the DOM saw it change.
    const row = document.createElement('div');
    content.append(row);
    row.remove();
    await act(async () => {});
    viewport.scrollTop -= 40;
    fireEvent.scroll(viewport);
    await paint();

    expect(viewport.scrollTop).toBe(live.height - SHELL);
    expect(latestOffered()).toBe(false);
  });

  // Find in page and a screen reader move the scroller without any input this screen
  // sees. With the transcript at rest nothing could have clamped it: the move is theirs.
  it('leaves the end for a move that nothing in the layout explains', async () => {
    const { paint, viewport } = await followingTheEnd('found-in-page');

    viewport.scrollTop -= 900;
    fireEvent.scroll(viewport);
    await paint();

    expect(latestOffered()).toBe(true);
  });

  // A main thread busy committing a running turn can measure the reader's own flick
  // after the gesture grace, with the transcript grown underneath it meanwhile.
  it('leaves the end for a reader scroll measured late while the turn grows', async () => {
    let now = Date.now() + 10_000;
    vi.spyOn(Date, 'now').mockImplementation(() => now);
    const { paint, live, viewport } = await followingTheEnd('late-flick');

    noteReaderGesture();
    now += 600;
    live.height += FLUSH;
    viewport.scrollTop -= 900;
    fireEvent.scroll(viewport);
    await paint();

    expect(latestOffered()).toBe(true);
  });

  it('leaves a reader who stayed in history where they are', async () => {
    const { viewport, live } = await readerDrags({
      sid: 'reading',
      steps: 3,
      step: 700,
      growth: FLUSH,
      startAbove: 12_000,
    });

    const gap = live.height - viewport.scrollTop - SHELL;
    expect(gap).toBeGreaterThan(SHELL);
    expect(latestOffered()).toBe(true);
  });

  // Regression, session 237a00b5-2c5e-466c-9b2f-c94a9793a499: consecutive
  // tool and result cards arrived while Live View was pinned, but every card larger
  // than a quarter-screen disabled follow. The transcript appeared frozen until a
  // delayed jump, then the next large card froze it again.
  it('keeps a pinned Live View on the newest content through large batches', async () => {
    const paint = installFrames();
    const resize = installObserver();
    const live = { height: 46_000 };
    vi.spyOn(Date, 'now').mockReturnValue(Date.now() + 1_000);
    renderSessionScreen({
      session: sessionFixture({ id: 'large-live-batches', status: 'running' }),
      client: {
        cachedTranscript: () => transcript(),
        transcript: () => Promise.resolve(transcript()),
      },
    });
    await act(async () => {});
    const viewport = screen.getByRole('region', { name: 'Transcript' });
    const content = viewport.querySelector(':scope > :not([data-scroll-ballast])')!;
    const moves: number[] = [];
    measure(viewport, live, moves);
    await paint();

    viewport.scrollTop = live.height - SHELL;
    fireEvent.scroll(viewport);
    await paint();
    moves.length = 0;

    for (const growth of [SHELL / 2, SHELL, SHELL / 2, SHELL * 1.5]) {
      live.height += growth;
      act(() => resize(content));
      expect(viewport.scrollTop).toBe(live.height - SHELL);
      expect(latestOffered()).toBe(false);
    }
    expect(moves).toHaveLength(4);
  });

  // Regression, session 237a00b5-2c5e-466c-9b2f-c94a9793a499: content size was
  // being used as a proxy for reader intent. Follow must stop only after the reader
  // actually moves upward, and later large batches must preserve that chosen line.
  it('holds the line after the reader scrolls upward during Live View', async () => {
    const paint = installFrames();
    const resize = installObserver();
    const live = { height: 46_000 };
    let now = Date.now() + 10_000;
    vi.spyOn(Date, 'now').mockImplementation(() => now);
    renderSessionScreen({
      session: sessionFixture({ id: 'manual-live-retreat', status: 'running' }),
      client: {
        cachedTranscript: () => transcript(),
        transcript: () => Promise.resolve(transcript()),
      },
    });
    await act(async () => {});
    const viewport = screen.getByRole('region', { name: 'Transcript' });
    const content = viewport.querySelector(':scope > :not([data-scroll-ballast])')!;
    const moves: number[] = [];
    measure(viewport, live, moves);
    await paint();

    viewport.scrollTop = live.height - SHELL;
    fireEvent.scroll(viewport);
    await paint();

    noteReaderGesture();
    viewport.scrollTop -= 900;
    fireEvent.scroll(viewport);
    await paint();
    const chosenTop = viewport.scrollTop;
    moves.length = 0;

    now += 301;
    live.height += SHELL;
    act(() => resize(content));

    expect(viewport.scrollTop).toBe(chosenTop);
    expect(moves).toEqual([]);
    expect(latestOffered()).toBe(true);
  });

  // Regression, session 78b0c0b5-f5ba-453f-97ee-af0a85f72d25: collapsing a card — or
  // the keyboard changing the shell's height — shrinks the transcript, and the browser
  // CLAMPS scrollTop to the new end. Read as an upward gesture, that dropped follow
  // under a finger that had only tapped, and the running turn stopped being carried.
  it('keeps following when shrinking content clamps the scroller', async () => {
    const paint = installFrames();
    const resize = installObserver();
    const live = { height: 46_000 };
    let now = Date.now() + 10_000;
    vi.spyOn(Date, 'now').mockImplementation(() => now);
    renderSessionScreen({
      session: sessionFixture({ id: 'clamped', status: 'running' }),
      client: {
        cachedTranscript: () => transcript(),
        transcript: () => Promise.resolve(transcript()),
      },
    });
    await act(async () => {});
    const viewport = screen.getByRole('region', { name: 'Transcript' });
    const content = viewport.querySelector(':scope > :not([data-scroll-ballast])')!;
    const moves: number[] = [];
    measure(viewport, live, moves);
    await paint();

    viewport.scrollTop = live.height - SHELL;
    fireEvent.scroll(viewport);
    await paint();

    // A tap collapses an Activity card: 400 px leave the transcript and the scroller
    // is clamped, with the finger still on the glass.
    noteReaderGesture();
    live.height -= 400;
    viewport.scrollTop = live.height - SHELL;
    fireEvent.scroll(viewport);
    await paint();

    // The next flush of the running turn must still be carried to them.
    now += 301;
    live.height += 40;
    act(() => resize(content));
    expect(viewport.scrollTop).toBe(live.height - SHELL);
    expect(latestOffered()).toBe(false);
  });

  // Regression, session 3d6dc388-a21c-4005-b498-87c02668cb34: while the app was
  // suspended at the end, WebKit briefly reflowed the scroller and emitted a scroll.
  // It restored the bottom on foreground without another event, leaving “Latest” on
  // screen even though tapping it had nowhere to go.
  it('remeasures Latest after waking at the bottom', async () => {
    vi.useFakeTimers();
    const paint = installFrames();
    const live = { height: 46_000 };
    renderSessionScreen({
      session: sessionFixture({ id: 'wake-at-end', status: 'running' }),
      client: {
        cachedTranscript: () => transcript(),
        transcript: () => Promise.resolve(transcript()),
      },
    });
    await act(async () => {});
    const viewport = screen.getByRole('region', { name: 'Transcript' });
    const moves: number[] = [];
    measure(viewport, live, moves);
    await paint();

    viewport.scrollTop = live.height - SHELL;
    fireEvent.scroll(viewport);
    await paint();
    expect(latestOffered()).toBe(false);

    // Background layout noise temporarily makes the old bottom look like history.
    viewport.scrollTop -= 900;
    fireEvent.scroll(viewport);
    await paint();
    expect(latestOffered()).toBe(true);

    // WebKit restores its viewport before the wake bus fires, but emits no scroll.
    viewport.scrollTop = live.height - SHELL;
    act(() => {
      window.dispatchEvent(new Event('online'));
      vi.advanceTimersByTime(251);
    });
    await paint();

    expect(latestOffered()).toBe(false);
  });
});

describe('a reader who scrolls while the older steps of a turn mount', () => {
  const STEP = 30;

  afterEach(() => {
    vi.unstubAllGlobals();
    vi.restoreAllMocks();
  });

  /** A return at the end of a turn of 72 steps, 24 of them mounted. Each step takes STEP px. */
  async function openInRamp(sid: string) {
    const paint = installFrames();
    const resize = installObserver();
    const clock = { now: Date.now(), above: 0, below: 0 };
    vi.spyOn(Date, 'now').mockImplementation(() => clock.now);
    // A slow frame mounts fewer steps. Here each frame is fast, also on a busy machine.
    vi.spyOn(performance, 'now').mockImplementation(() => clock.now);
    const steps = Array.from({ length: 72 }, (_, at) => turnStep('t-long', at + 1, {
      status: 'done', assistant_prose: `Step ${at + 1}`,
    }));
    const row = turnRow({
      turn_id: 't-long', request: 'Go on', status: 'completed', steps: steps.slice(-1), revisions: stepRevisions(steps),
    });
    const view = renderSessionScreen({
      session: sessionFixture({ id: sid }),
      client: { cachedTranscript: () => [row], heldTurnSteps: () => steps, transcript: async () => [row] },
    });
    const sections = () => [...view.container.querySelectorAll('section[data-search-parts]')];
    const viewport = screen.getByRole('region', { name: 'Transcript' });
    const height = () => 640 + clock.above + sections().length * STEP + clock.below;
    measure(viewport, { get height() { return height(); } }, []);
    vi.spyOn(Element.prototype, 'getBoundingClientRect').mockImplementation(function rect(this: Element) {
      if (this === viewport) return DOMRect.fromRect({ width: 400, height: SHELL });
      const section = this.closest('section[data-search-parts]');
      if (section) return DOMRect.fromRect({
        y: clock.above + sections().indexOf(section) * STEP - viewport.scrollTop, width: 400, height: STEP,
      });
      return this.querySelector('section[data-search-parts]')
        ? DOMRect.fromRect({ y: -viewport.scrollTop, width: 400, height: height() }) : new DOMRect();
    });
    viewport.scrollTop = viewport.scrollHeight - SHELL;
    fireEvent.scroll(viewport);
    await paint(1);
    expect(sections()).toHaveLength(24);
    return {
      paint, clock, sections, viewport,
      toEnd: () => viewport.scrollHeight - SHELL - viewport.scrollTop,
      grow: () => act(() => resize(viewport.querySelector(':scope > :not([data-scroll-ballast])')!)),
    };
  }

  // Regression: the wheel owns the scroller before the scroll handler has seen the move. A batch
  // of steps that mounted in between moved the reader up by its height: measured in Chromium, a
  // wheel of 120 px after a return left the view 1 672 px above the end.
  it('keeps the distance to the end between the gesture and its first scroll event', async () => {
    const { paint, clock, sections, viewport, toEnd, grow } = await openInRamp('wheel-in-ramp');
    expect(toEnd()).toBe(0);

    noteReaderGesture();
    await paint(1);
    expect(sections()).toHaveLength(72);
    expect(toEnd()).toBe(0);

    viewport.scrollTop -= 40;
    fireEvent.scroll(viewport);
    await paint();
    clock.now += 301;
    grow();
    expect(toEnd()).toBe(40);
  });

  // Regression: a chunk of older turns that mounted there was billed to nobody. In a session of
  // 60 turns, 7 of 20 readers who scrolled after a return stood in the wrong place.
  it('keeps the distance to the end when older turns mount after the gesture', async () => {
    const { paint, clock, viewport, toEnd, grow } = await openInRamp('wheel-over-turns');
    await paint();
    await paint();
    fireEvent.scroll(viewport);
    await paint();
    expect(toEnd()).toBe(0);

    noteReaderGesture();
    fireEvent.wheel(viewport);
    clock.above = 2_100;
    grow();
    expect(toEnd()).toBe(0);

    viewport.scrollTop -= 40;
    fireEvent.scroll(viewport);
    await paint();
    clock.now += 301;
    grow();
    expect(toEnd()).toBe(40);
  });

  // Regression: the steps moved the view, and the handler took that for a move down to the end.
  // It followed again, and the next growth of the turn pulled the reader off the line.
  it('does not follow again after steps mount above a reader near the end', async () => {
    const { paint, clock, sections, viewport, toEnd, grow } = await openInRamp('line-in-ramp');

    noteReaderGesture();
    viewport.scrollTop -= 40;
    fireEvent.scroll(viewport);
    await paint(1);
    expect(sections()).toHaveLength(72);
    expect(toEnd()).toBe(40);

    fireEvent.scroll(viewport);
    await paint();
    const line = viewport.scrollTop;
    clock.now += 301;
    clock.below = 40;
    grow();
    expect(viewport.scrollTop).toBe(line);
  });
});
