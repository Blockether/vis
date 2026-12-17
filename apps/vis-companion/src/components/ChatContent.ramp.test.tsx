// @vitest-environment jsdom
import { act, render } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';

import { setCodeShown, setStepsSummarized } from '../lib/transcript-display';
import type { TranscriptIteration } from '../lib/types';

const { AssistantMessage, IterationTrace } = await import('./ChatContent');

// Regression, user report ("scrolling up, the python blocks are still white"):
// pressing "Load earlier" on a big session left the transcript filling in for
// SEVEN seconds — measured on device, 20 000 nodes in 74 mounting frames of
// 30-200 ms — so a reader scrolling up chased bare paper. A ramp step costs
// ~70 ms whatever its size (one reconcile, one style pass, one paint) and only
// ~0.05 ms per node it mounts, so the step size decides how many times that
// 70 ms is paid. The old controller aimed each step at a 6 ms budget it never
// measured and halved on any frame over 32 ms — which EVERY step overruns — so
// it collapsed to its floor and paid the fixed cost hundreds of times.
function iteration(position: number): TranscriptIteration {
  return {
    position,
    id: `i${position}`,
    thinking: `thought ${position}`,
    assistant_prose: `step ${position}`,
    forms: [],
    attachments: [],
  } as unknown as TranscriptIteration;
}

const client = {
  base: 'http://gateway.example.com',
  retainAttachment: () => () => {},
  attachmentUrl: () => Promise.resolve(null),
} as never;

/** Every frame a mounting step lands in costs this — what the device measured. */
const FRAME_MS = 70;

/**
 * Mount a trace of `count` iterations and pump animation frames until it stops
 * asking for them, answering how many frames the backfill took, how many
 * segments it mounted and whether it still paints an "earlier steps" rule.
 * `summarize` picks Compact mode (the default) or separate steps.
 */
function rampFrames(
  count: number,
  { summarize = true }: { summarize?: boolean } = {},
): { frames: number; segments: number; folded: boolean } {
  const queue: FrameRequestCallback[] = [];
  let clock = 0;
  vi.stubGlobal('requestAnimationFrame', (cb: FrameRequestCallback) => {
    queue.push(cb);
    return queue.length;
  });
  vi.stubGlobal('cancelAnimationFrame', () => {});
  vi.spyOn(performance, 'now').mockImplementation(() => clock);

  setStepsSummarized(summarize);
  const iterations = Array.from({ length: count }, (_, index) => iteration(index));
  const view = render(
    <IterationTrace iterations={iterations} live={false} client={client} sid="s1" />,
  );
  const rail = () => view.container.firstElementChild?.children.length ?? 0;

  const pump = () => {
    let frames = 0;
    let previous = -1;
    while (queue.length > 0 && frames < 2000) {
      // One frame runs every callback requested before it, as a browser does.
      const ticks = queue.splice(0);
      clock += FRAME_MS;
      act(() => {
        for (const tick of ticks) tick(clock);
      });
      frames += 1;
      // The backfill is over once a whole frame mounted nothing new.
      if (rail() === previous && queue.length === 0) break;
      previous = rail();
    }
    return frames;
  };

  const frames = pump();
  const segments = rail();
  const folded = [...view.container.querySelectorAll('button')].some((button) =>
    /earlier step/.test(button.textContent ?? ''),
  );
  view.unmount();
  return { frames, segments, folded };
}

afterEach(() => {
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
  setStepsSummarized(true);
  setCodeShown(true);
});

describe('a trace backfilling the turns a reader is scrolling into', () => {
  // Regression: separate steps and Compact mode both hid earlier steps.
  // The frame limit covers the slow ramp on a long turn.
  it.each([
    ['separate steps', { summarize: false }],
    ['Compact', undefined],
  ])('mounts every step in %s mode within the frame limit', (_mode, options) => {
    const { frames, segments, folded } = rampFrames(300, options);

    expect(segments).toBe(300);
    expect(folded).toBe(false);
    expect(frames).toBeLessThanOrEqual(20);
  }, 20_000);

  it('fills the viewport before paint but ramps a late prefix above the mounted tail', () => {
    const rows = Array.from({ length: 120 }, (_, index) => iteration(index + 1));
    const trace = (iterations: TranscriptIteration[]) => (
      <div data-keeps-reading-position="">
        <IterationTrace iterations={iterations} live client={client} sid="s1" />
      </div>
    );
    const view = render(trace(rows.slice(-2)));
    const reader = view.container.firstElementChild!;
    const rail = reader.firstElementChild!;
    const suffix = [...rail.children];
    const count = () => rail.children.length;
    const pump = frameQueue(count);
    Object.defineProperty(reader, 'clientHeight', { value: 720 });
    Object.defineProperty(rail, 'offsetHeight', { get: () => count() * 40 });

    view.rerender(trace(rows));
    expect(count()).toBeGreaterThanOrEqual(18);
    expect(count()).toBeLessThan(60);
    const mounted = [...rail.children];
    expect(mounted.at(-2)).toBe(suffix[0]);
    expect(mounted.at(-1)).toBe(suffix[1]);

    view.rerender(trace([iteration(0), ...rows, iteration(121)]));
    expect(rail.children[0]).toBe(mounted[0]);
    expect(count()).toBe(mounted.length + 1);
    pump();
    expect(count()).toBe(122);
    view.unmount();
  });

  it('ramps a newly fetched history page instead of treating it as a cached trace', async () => {
    vi.stubGlobal('IntersectionObserver', undefined);
    const rows = Array.from({ length: 120 }, (_, index) => iteration(index + 1));
    const gateway = { cachedTurnTrace: () => null, turnTrace: async () => rows } as never;
    const view = render(
      <AssistantMessage
        turn={{ turn_id: 't1', status: 'done', iterations: rows.slice(-2), iterations_offset: 118 }}
        client={gateway}
        sid="s1"
      />,
    );
    const count = () => view.container.querySelectorAll('section[data-search-parts]').length;
    const pump = frameQueue(count);
    await act(async () => view.getByRole('button', { name: 'Load earlier steps' }).click());
    await act(async () => pump()); // Allow the scroll-rest check to release history.
    expect(count()).toBe(8);
    pump();
    expect(count()).toBe(120);
    view.unmount();
  });

  it('keeps the first paint small, so opening a session is not the whole turn', () => {
    const queue: FrameRequestCallback[] = [];
    vi.stubGlobal('requestAnimationFrame', (cb: FrameRequestCallback) => {
      queue.push(cb);
      return queue.length;
    });
    vi.stubGlobal('cancelAnimationFrame', () => {});

    const iterations = Array.from({ length: 200 }, (_, index) => iteration(index));
    const view = render(
      <IterationTrace iterations={iterations} live={false} client={client} sid="s1" />,
    );

    expect(view.container.firstElementChild?.children.length).toBe(8);
    view.unmount();
  });
  // Regression, user report ("it scrolls by itself, God knows where"): the ramp
  // counted the segments it had mounted FROM THE END, so every segment a
  // running turn streamed slid that window down by one and dropped the oldest
  // one on screen. Content above the reader left the scroller for a frame and
  // came back, with the screen's anchor corrector chasing it both ways —
  // measured on an iPhone 17 Pro simulator as a -294 px write followed by
  // +294 px 39 ms later, on a transcript nobody was touching.
  it('never takes back a segment it has already shown', () => {
    const queue: FrameRequestCallback[] = [];
    vi.stubGlobal('requestAnimationFrame', (cb: FrameRequestCallback) => {
      queue.push(cb);
      return queue.length;
    });
    vi.stubGlobal('cancelAnimationFrame', () => {});

    const iterations = Array.from({ length: 40 }, (_, index) => iteration(index));
    const view = render(<IterationTrace iterations={iterations} live client={client} sid="s1" />);
    const shown = () =>
      [...(view.container.firstElementChild?.children ?? [])].map((node) => node.textContent ?? '');

    const before = shown();
    expect(before.length).toBe(8);

    // One flush of a turn still being written: a segment at the END.
    view.rerender(
      <IterationTrace iterations={[...iterations, iteration(40)]} live client={client} sid="s1" />,
    );

    const after = shown();
    expect(after.slice(0, before.length)).toEqual(before);
    expect(after.length).toBe(before.length + 1);
    view.unmount();
  });
});

describe('a live trace that a session switch mounts again', () => {
  // Regression, user report (switching between two running sessions made the step digests
  // jump): every restored step replayed its entrance. So did the steps that the ramp and a
  // late history page mounted above the reader. Only a step streamed after mount enters.
  it('enters only the steps streamed after it mounted', () => {
    const queue: FrameRequestCallback[] = [];
    vi.stubGlobal('requestAnimationFrame', (cb: FrameRequestCallback) => {
      queue.push(cb);
      return queue.length;
    });
    vi.stubGlobal('cancelAnimationFrame', () => {});

    // The running turn holds its recent steps. A history page adds the earlier steps later.
    const recent = Array.from({ length: 20 }, (_, index) => iteration(index + 21));
    const history = Array.from({ length: 20 }, (_, index) => iteration(index + 1));
    const view = render(<IterationTrace iterations={recent} live client={client} sid="s1" />);
    const shown = () => view.container.firstElementChild?.children.length ?? 0;
    const entering = () =>
      [...view.container.querySelectorAll('section.animate-transcript-enter')].map(
        (section) => section.textContent ?? '',
      );
    expect(entering()).toEqual([]);

    for (let frame = 0; queue.length > 0 && frame < 100; frame += 1) {
      const tick = queue.shift();
      act(() => {
        tick?.(performance.now());
      });
    }
    expect(shown()).toBe(20);
    expect(entering()).toEqual([]);

    view.rerender(
      <IterationTrace iterations={[...history, ...recent]} live whole client={client} sid="s1" />,
    );
    expect(shown()).toBe(40);
    expect(entering()).toEqual([]);

    view.rerender(
      <IterationTrace
        iterations={[...history, ...recent, iteration(41)]}
        live
        whole
        client={client}
        sid="s1"
      />,
    );
    expect(entering()).toEqual([expect.stringContaining('step 41')]);
    view.unmount();
  });
});

/** Queue animation frames, and pump them until a frame mounts nothing new. */
function frameQueue(mounted: () => number): () => void {
  const queue: FrameRequestCallback[] = [];
  let clock = 0;
  vi.stubGlobal('requestAnimationFrame', (cb: FrameRequestCallback) => {
    queue.push(cb);
    return queue.length;
  });
  vi.stubGlobal('cancelAnimationFrame', () => {});
  vi.spyOn(performance, 'now').mockImplementation(() => clock);
  return () => {
    let previous = -1;
    for (let frame = 0; queue.length > 0 && frame < 2000; frame += 1) {
      const tick = queue.shift();
      clock += FRAME_MS;
      act(() => {
        tick?.(clock);
      });
      if (mounted() === previous && queue.length === 0) break;
      previous = mounted();
    }
  };
}

describe('a mounted trace whose display mode changes', () => {
  // Regression, user report (session dd707a35, a turn of 507 steps): with a long session open,
  // the Compact mode switch took seconds to turn off. Every mounted trace mounted the code and
  // Activity of all its separate steps in the switch's own commit, also a trace that showed
  // its whole turn. A mode change now mounts the first paint, and the ramp mounts the rest.
  const step = (position: number): TranscriptIteration => ({
    ...iteration(position),
    assistant_prose: position === 0 ? 'step 0' : '',
    // The gateway puts all the steps after the first note into one run.
    run: { head: 0, kind: 'steps' },
    forms: [{ source: `step_${position}()` }],
  });
  const steps = Array.from({ length: 300 }, (_, index) => step(index));

  it.each([{ whole: false }, { whole: true }])(
    'ramps the separate steps of Compact mode turned off (whole: $whole)',
    ({ whole }) => {
      setStepsSummarized(true);
      const view = render(
        <IterationTrace iterations={steps} whole={whole} client={client} sid="s1" />,
      );
      const rail = () => view.container.firstElementChild?.children.length ?? 0;
      const pump = frameQueue(rail);
      pump();
      expect(rail()).toBe(1);

      act(() => setStepsSummarized(false));
      expect(rail()).toBe(8);

      pump();
      expect(rail()).toBe(300);
      view.unmount();
    },
    20_000,
  );
});
