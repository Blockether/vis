import { useChunkDisclosure } from '../lib/chunk-hold';
// @vitest-environment jsdom
import { act, render } from '@testing-library/react';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { TurnAgents } from './AgentTeam';
import { AssistantMessage, TranscriptChunk } from './ChatContent';
import type { TranscriptTurn } from '../lib/types';
import { storyTrace } from '../dev/story-steps';

// Regression, reported as "scrolling a big session is slow, and it flickers":
// a long transcript is ONE paint tree, so every scroll frame costs the whole
// mounted DOM (measured on the iOS simulator, 30 turns / 64 517 nodes: 82 ms a
// frame, and 74 ms for an inert clone of the same DOM — nothing React does
// touches that). Skipping the turns WebKit is not painting is the fix, and the
// attempt before this one was reverted because it GUESSED the skipped height:
// every first reveal corrected the guess, and a correction above the reader
// moves the text under the thumb.
//
// So the invariant is not "no containment", it is "no size that nobody
// measured" — and, because a skipped turn is not laid out and can no longer
// report anything, "nothing changes under a skip without dropping it first".
// And, because arming a box CONTAINS it, a third: "arming changes nothing" —
// the box is a formatting context before the skip goes on, or it grows by its
// own last child's bottom margin at the moment it is armed.
// Arming on first sight broke the second half on the simulator: a 24-turn
// transcript that stands 443 315 px measured 100 701 px, frozen at the height
// it had before its code blocks landed.
const QUIET_MS = 400;

// The shared box observer and the frame it flushes on are made at the first
// measurement and kept for the module's lifetime, so both stand-ins are in
// place before anything renders. A test that needs a FIGURE hands over its own
// geometry — jsdom lays nothing out.
const watchers: { target: Element; fire: () => void }[] = [];

vi.stubGlobal(
  'ResizeObserver',
  class {
    private readonly callback: (entries: { target: Element }[]) => void;
    constructor(callback: (entries: { target: Element }[]) => void) {
      this.callback = callback;
    }
    observe(target: Element) {
      watchers.push({ target, fire: () => this.callback([{ target }]) });
    }
    unobserve(target: Element) {
      const at = watchers.findIndex((watcher) => watcher.target === target);
      if (at >= 0) watchers.splice(at, 1);
    }
    disconnect() {}
    takeRecords() {
      return [];
    }
  },
);

// The neighbourhood observer, made once per scroller and kept for the module's
// lifetime like the box observer above. A test moves the reader by hand: jsdom
// scrolls nothing and intersects nothing.
const neighbours: {
  target: Element;
  root: Element | null;
  rootMargin: string;
  report: (near: boolean) => void;
}[] = [];

vi.stubGlobal(
  'IntersectionObserver',
  class {
    private readonly callback: (entries: { target: Element; isIntersecting: boolean }[]) => void;
    private readonly options: { root?: Element | null; rootMargin?: string };
    constructor(
      callback: (entries: { target: Element; isIntersecting: boolean }[]) => void,
      options: { root?: Element | null; rootMargin?: string } = {},
    ) {
      this.callback = callback;
      this.options = options;
    }
    observe(target: Element) {
      neighbours.push({
        target,
        root: this.options.root ?? null,
        rootMargin: this.options.rootMargin ?? '',
        report: (near: boolean) => this.callback([{ target, isIntersecting: near }]),
      });
    }
    unobserve(target: Element) {
      const at = neighbours.findIndex((neighbour) => neighbour.target === target);
      if (at >= 0) neighbours.splice(at, 1);
    }
    disconnect() {}
    takeRecords() {
      return [];
    }
  },
);
const frames: FrameRequestCallback[] = [];

vi.stubGlobal('requestAnimationFrame', (callback: FrameRequestCallback) => {
  frames.push(callback);
  return frames.length;
});

/** Run the frames queued so far; work they queue waits for the next flush. */
function flushFrames(): void {
  const due = frames.splice(0);
  act(() => {
    for (const callback of due) callback(0);
  });
}

/** Let the quiet period pass, then run the look it scheduled. */
function waitOut(ms = QUIET_MS + 10): void {
  act(() => {
    vi.advanceTimersByTime(ms);
  });
  flushFrames();
}

function resized(target: Element): void {
  for (const watcher of watchers) {
    if (watcher.target === target) watcher.fire();
  }
}

/** Move the reader: this turn is (or is no longer) inside the warm band. */
function nearby(target: Element, near: boolean): void {
  for (const neighbour of neighbours) {
    if (neighbour.target === target) neighbour.report(near);
  }
  flushFrames();
}
/** The box the browser would report for this turn. */
function layout(box: HTMLElement, width: number, height: number): void {
  Object.defineProperty(box, 'offsetWidth', {
    configurable: true,
    value: width,
  });
  box.getBoundingClientRect = () =>
    ({ width, height, top: 0, left: 0, right: width, bottom: height }) as DOMRect;
}

const turn: TranscriptTurn = {
  turn_id: 'turn-1',
  status: 'completed',
  ...storyTrace([{ id: 'iteration-1', blocks: [{ op: 'bash', stdout: 'ok\n' }] }]),
} as TranscriptTurn;

function mount(streaming = false) {
  const view = render(<AssistantMessage turn={turn} streaming={streaming} />);
  const box = view.container.querySelector('article') as HTMLElement;
  return { view, box };
}

beforeEach(() => {
  vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout', 'Date'] });
});

afterEach(() => {
  // The module keeps ONE frame in flight for the whole transcript, and clearing
  // the queue here cannot clear THAT: a test that ends with a look still queued
  // would leave every later test's measurement scheduled against a frame that
  // is never coming. Drain first, then clear.
  for (let pass = 0; pass < 5 && frames.length > 0; pass += 1) flushFrames();
  vi.useRealTimers();
  frames.length = 0;
  watchers.length = 0;
});

function ExampleDisclosure() {
  const [open, setOpen] = useChunkDisclosure('test-part');
  return <button aria-expanded={open} onClick={() => setOpen(!open)}>Test part</button>;
}

describe('a finished turn is skipped at its own measured size', () => {

  it('skips nothing during the commit that rendered the turn', () => {
    const { box } = mount();
    layout(box, 390, 4321.5);

    // Reading geometry inside that commit would force one full transcript
    // layout per turn, which is the cost this is buying back.
    flushFrames();

    expect(box.style.contentVisibility).toBe('');
  });

  it('arms the skip at the width and height the turn held still at', () => {
    const { box } = mount();
    layout(box, 390, 4321.5);
    flushFrames();

    waitOut();

    expect(box.style.contentVisibility).toBe('auto');
    expect(box.style.containIntrinsicSize).toBe('auto 390px auto 4321.5px');
  });

  it('keeps waiting while the turn is still growing', () => {
    const { box } = mount();
    layout(box, 390, 1000);
    flushFrames();

    // The prose is up; the code blocks and pictures are still landing.
    act(() => {
      vi.advanceTimersByTime(200);
    });
    layout(box, 390, 4000);
    resized(box);
    flushFrames();

    // The look scheduled before it grew lands first, and 200 ms of stillness is
    // not stillness.
    waitOut(250);

    expect(box.style.contentVisibility).toBe('');

    waitOut();

    expect(box.style.containIntrinsicSize).toBe('auto 390px auto 4000px');
  });

  it('never skips the turn that is streaming', () => {
    const { box } = mount(true);
    layout(box, 390, 4321);
    flushFrames();

    waitOut();

    expect(box.style.contentVisibility).toBe('');
    expect(box.style.containIntrinsicSize).toBe('');
  });

  it('arms a running turn once it finishes', () => {
    const { view, box } = mount(true);
    layout(box, 390, 900);

    act(() => {
      view.rerender(<AssistantMessage turn={turn} streaming={false} />);
    });
    flushFrames();
    waitOut();

    expect(box.style.containIntrinsicSize).toBe('auto 390px auto 900px');
  });

  it('declares nothing for a turn it could not measure', () => {
    const { box } = mount();

    // No geometry handed over: jsdom reports a zero box, which means "not laid
    // out", never "empty" — and a zero-height skip is the worst guess of all.
    flushFrames();
    waitOut();

    expect(box.style.contentVisibility).toBe('');
    expect(box.style.containIntrinsicSize).toBe('');
  });

  it('refuses the placeholder height a skipped turn reports', () => {
    const { box } = mount();
    layout(box, 390, 4321);
    flushFrames();
    waitOut();

    // WebKit is skipping it now, so every metric it reports is the placeholder
    // that was written for it. Learning from that is how a measurement decays
    // back into a guess — and how a reveal corrects the reader's scroll.
    box.checkVisibility = () => false;
    layout(box, 390, 800);
    resized(box);
    flushFrames();

    expect(box.style.containIntrinsicSize).toBe('auto 390px auto 4321px');
  });

  it('drops the skip when the width comes to rest somewhere else', () => {
    const { box } = mount();
    layout(box, 390, 4321);
    flushFrames();
    waitOut();

    // A rotation (or the desk rail riding off its seam) makes the remembered height
    // a guess again: the skip goes, the turn lays itself out at the new width, and
    // the next measurement is taken for real.
    box.checkVisibility = () => false;
    layout(box, 844, 4321);
    resized(box);
    flushFrames();

    // Never on the first frame of that move, though: dropping there puts every turn
    // in the session back into layout for the rest of the ride, and the transcript's
    // height, which the placeholders were holding up, goes with it.
    expect(box.style.contentVisibility).toBe('auto');
    expect(box.style.containIntrinsicSize).toBe('auto 390px auto 4321px');

    waitOut();

    expect(box.style.contentVisibility).toBe('');
    expect(box.style.containIntrinsicSize).toBe('');

    box.checkVisibility = () => true;
    layout(box, 844, 2600);
    flushFrames();
    waitOut();

    expect(box.style.containIntrinsicSize).toBe('auto 844px auto 2600px');
  });

  it('holds the skip through every frame the width is still moving on', () => {
    const { box } = mount();
    layout(box, 390, 4321);
    flushFrames();
    waitOut();

    // The desk rail being put away reports a new width on every frame of its ride.
    box.checkVisibility = () => false;
    for (const width of [700, 780, 844]) {
      layout(box, width, 4321);
      resized(box);
      flushFrames();
      act(() => {
        vi.advanceTimersByTime(60);
      });
    }

    expect(box.style.contentVisibility).toBe('auto');

    // Landed: the look scheduled on the first frame of the ride finds a width that
    // has held still, and only now is the turn laid out again.
    waitOut();

    expect(box.style.contentVisibility).toBe('');
  });

  it('holds the skip while only its contents report the skip', () => {
    const { box } = mount();
    layout(box, 390, 4321);
    flushFrames();
    waitOut();

    // Chromium reports the armed box itself as visible and its contents as skipped.
    const inner = box.firstElementChild as HTMLElement;
    inner.checkVisibility = (options?: CheckVisibilityOptions) => !options?.contentVisibilityAuto;
    layout(box, 844, 4321);
    resized(box);
    flushFrames();

    expect(box.style.contentVisibility).toBe('auto');
  });

  it('holds the skip while the engine reports it skipped', () => {
    const { box } = mount();
    layout(box, 390, 4321);
    flushFrames();
    waitOut();

    const skipped = Object.assign(new Event('contentvisibilityautostatechange'), { skipped: true });
    box.dispatchEvent(skipped);
    layout(box, 844, 4321);
    resized(box);
    flushFrames();

    expect(box.style.contentVisibility).toBe('auto');
  });

  it('drops the skip when content lands under it', async () => {
    const { box } = mount();
    layout(box, 390, 4321);
    flushFrames();
    waitOut();
    expect(box.style.contentVisibility).toBe('auto');

    // Deferred markdown arriving into a subtree nobody is laying out: no
    // resize can report it, so the mutation itself has to.
    box.checkVisibility = () => false;
    box.append(document.createElement('span'));
    await act(async () => {});

    expect(box.style.contentVisibility).toBe('');

    box.checkVisibility = () => true;
    layout(box, 390, 5000);
    flushFrames();
    waitOut();

    expect(box.style.containIntrinsicSize).toBe('auto 390px auto 5000px');
  });

  it('drops the skip when a picture under it finishes loading', () => {
    const { box } = mount();
    const picture = document.createElement('img');
    box.append(picture);
    layout(box, 390, 4321);
    flushFrames();
    waitOut();
    expect(box.style.contentVisibility).toBe('auto');

    // A picture that lands changes no DOM at all — it just takes more room.
    picture.dispatchEvent(new Event('load'));

    expect(box.style.contentVisibility).toBe('');
  });
});

// Regression, user report ("scrolling up, the request and response before the
// one I am looking at only load then, and there is a flicker"): a finished turn
// was armed wherever it stood, so the turn one pixel above the viewport was
// skipped — not laid out at all — and the frame that revealed it had to lay it
// out and rasterize it before it could paint anything. What a reader scrolling
// up saw was the placeholder: a correctly sized box of bare paper, and the turn
// a frame or two later.
describe('the turn beside the one being read is never skipped', () => {
  it('measures the band against the scroller, not the window', () => {
    const scroller = document.createElement('div');
    scroller.style.overflowY = 'auto';
    const column = document.createElement('div');
    scroller.append(column);
    document.body.append(scroller);

    const view = render(<AssistantMessage turn={turn} />, {
      container: column,
    });
    const box = view.container.querySelector('article') as HTMLElement;
    flushFrames();

    // A root margin only ever expands the ROOT's own rect. Rooted at the
    // window, this band would still be clipped by the scroller — the turn
    // would count as near only once it was already on screen, which is the
    // reveal this exists to get ahead of.
    const watching = neighbours.find((neighbour) => neighbour.target === box);
    expect(watching?.root).toBe(scroller);
    expect(watching?.rootMargin).toBe('100%');

    view.unmount();
    scroller.remove();
  });

  it('refuses to arm the turn the reader is about to reach', () => {
    const { box } = mount();
    layout(box, 390, 4321);
    flushFrames();

    // A screenful below and coming up: this turn is next.
    nearby(box, true);
    waitOut();

    // It then holds still for another whole quiet period, which for a turn
    // anywhere else is the entirety of what arming waits for.
    resized(box);
    waitOut();

    expect(box.style.contentVisibility).toBe('');
    expect(box.style.containIntrinsicSize).toBe('');
  });

  it('gives the skip back a screen before the reader arrives', () => {
    const { box } = mount();
    layout(box, 390, 4321);
    flushFrames();
    waitOut();
    expect(box.style.contentVisibility).toBe('auto');

    nearby(box, true);

    // Laid out now, on a frame nobody is reading, instead of on the frame that
    // puts it under the reader's eyes.
    expect(box.style.contentVisibility).toBe('');
    expect(box.style.containIntrinsicSize).toBe('');
  });

  it('arms again once the reader has left it a screen behind', () => {
    const { box } = mount();
    layout(box, 390, 4321);
    flushFrames();
    nearby(box, true);
    waitOut();
    expect(box.style.contentVisibility).toBe('');

    // Far again — and armed from a fresh measurement, never from the size it
    // was carrying when the reader walked past it.
    layout(box, 390, 5000);
    nearby(box, false);
    waitOut();

    expect(box.style.containIntrinsicSize).toBe('auto 390px auto 5000px');
  });

  it('holds the whole turn before the one on screen, however tall it is', () => {
    const view = render(
      <>
        <AssistantMessage turn={turn} />
        <AssistantMessage turn={{ ...turn, turn_id: 'turn-2' }} />
      </>,
    );
    const [above, reading] = [...view.container.querySelectorAll('article')] as HTMLElement[];
    layout(above, 390, 21778);
    layout(reading, 390, 10694);
    flushFrames();
    waitOut();
    expect(above.style.contentVisibility).toBe('auto');

    // Measured in the browser, one turn of a 30-turn session stands 16 000 to
    // 22 000 px in a 708 px viewport: the reader is inside the turn below this
    // one, so its near edge is a screen and more away while its body is one
    // flick up. The band alone would leave it skipped; being the turn NEXT to
    // the one on screen is what keeps it laid out.
    nearby(reading, true);

    expect(above.style.contentVisibility).toBe('');
    expect(reading.style.contentVisibility).toBe('');
  });

  it('watches the parts of a turn only while the turn is in the band', async () => {
    // Regression: the observer followed every turn AND every part, 4 000 targets for a
    // 2 000-turn session, and Chromium spent 2.4 s of a streamed answer intersecting them.
    // A part lies inside its turn, so a turn outside the band says the same of its parts.
    const { box } = mount();
    const part = box.querySelector('[data-transcript-part]') as HTMLElement;
    expect(part).not.toBeNull();
    await act(async () => {});
    const watched = (target: Element) => neighbours.some((neighbour) => neighbour.target === target);
    expect(watched(box)).toBe(true);
    expect(watched(part)).toBe(false);

    nearby(box, true);
    expect(watched(part)).toBe(true);

    nearby(box, false);
    expect(watched(part)).toBe(false);
  });

  it('watches the turns of a chunk only while the chunk is in the band', async () => {
    // Regression: every turn of a 2 000-turn session was an intersection target and a
    // resize target, and each frame of a streamed answer walked all of them.
    const view = render(
      <TranscriptChunk live={false}>
        <AssistantMessage turn={turn} />
      </TranscriptChunk>,
    );
    const chunk = view.container.querySelector('[data-turn-chunk]') as HTMLElement;
    const box = view.container.querySelector('article') as HTMLElement;
    const part = box.querySelector('[data-transcript-part]') as HTMLElement;
    await act(async () => {});
    const watched = (target: Element) => neighbours.some((neighbour) => neighbour.target === target);
    const resizing = (target: Element) => watchers.some((watcher) => watcher.target === target);
    expect(watched(chunk)).toBe(true);
    expect([watched(box), resizing(box), watched(part)]).toEqual([false, false, false]);

    nearby(chunk, true);
    expect([watched(box), resizing(box)]).toEqual([true, true]);
    nearby(box, true);
    expect(watched(part)).toBe(true);

    nearby(chunk, false);
    expect([watched(box), resizing(box), watched(part)]).toEqual([false, false, false]);
  });

  it('reveals the landing and the next fling step without waiting for observers', () => {
    const { container } = render(
      <div data-keeps-reading-position>
        {[5000, 6900, 9100].map((start) => (
          <TranscriptChunk key={start} live={false}>{start}</TranscriptChunk>
        ))}
      </div>,
    );
    const scroller = container.firstElementChild as HTMLElement;
    layout(scroller, 600, 800);
    Object.defineProperty(scroller, 'clientWidth', { value: 600 });
    const chunks = [...scroller.querySelectorAll<HTMLElement>('[data-turn-chunk]')];
    for (const chunk of chunks) {
      layout(chunk, 600, 1000);
      const rect = chunk.getBoundingClientRect;
      chunk.getBoundingClientRect = () => {
        const top = Number(chunk.textContent) - scroller.scrollTop;
        return { ...rect(), top, bottom: top + 1000 } as DOMRect;
      };
    }
    flushFrames();
    waitOut();
    expect(chunks.map((chunk) => chunk.style.contentVisibility)).toEqual(['auto', 'auto', 'auto']);

    scroller.scrollTop = 5000;
    scroller.dispatchEvent(new Event('scroll'));

    // No IntersectionObserver callback or animation frame has run yet.
    expect(chunks.map((chunk) => chunk.style.contentVisibility)).toEqual(['', '', 'auto']);
  });

  it('empties a far chunk at its measured height and fills it again near the reader', async () => {
    // Regression: every turn the reader ever reached stayed mounted. 2 000 turns held 77 MB
    // of heap, and a jump to the first turn mounted all 2 000.
    const view = render(
      <TranscriptChunk live={false} turnIds={['t1', 't2']}>
        <p data-turn-id="t1">one</p>
        <p data-turn-id="t2">two</p>
      </TranscriptChunk>,
    );
    const chunk = view.container.querySelector('[data-turn-chunk]') as HTMLElement;
    layout(chunk, 600, 480);
    const band = (near: boolean) => {
      for (const neighbour of neighbours.filter((entry) => entry.target === chunk && entry.rootMargin === '9000px 0px'))
        act(() => neighbour.report(near));
    };
    band(false);
    expect(chunk.querySelector('[data-turn-id]')).toBeNull();
    expect(chunk.style.height).toBe('480px');
    expect(chunk.dataset.firstTurn).toBe('t1');

    band(true);
    expect(chunk.querySelectorAll('[data-turn-id]')).toHaveLength(2);
    expect(chunk.style.height).toBe('');
  });

  it('keeps a far chunk whole while the reader has something open in it', () => {
    const view = render(
      <TranscriptChunk live={false} turnIds={['t1']}>
        <details open data-turn-id="t1">
          <summary>open</summary>
        </details>
      </TranscriptChunk>,
    );
    const chunk = view.container.querySelector('[data-turn-chunk]') as HTMLElement;
    layout(chunk, 600, 300);
    for (const neighbour of neighbours.filter((entry) => entry.target === chunk && entry.rootMargin === '9000px 0px'))
      act(() => neighbour.report(false));
    expect(chunk.querySelector('details')).not.toBeNull();
  });

  it('mounts an empty landing chunk synchronously on a fast scroll', () => {
    const { container } = render(
      <div data-keeps-reading-position>
        <TranscriptChunk live={false} deferred turnIds={['t1', 't2']}>Landing text</TranscriptChunk>
      </div>,
    );
    const scroller = container.firstElementChild as HTMLElement;
    layout(scroller, 600, 800);
    Object.defineProperty(scroller, 'clientWidth', { value: 600 });
    const chunk = scroller.firstElementChild as HTMLElement;
    layout(chunk, 600, 1000);
    const rect = chunk.getBoundingClientRect;
    chunk.getBoundingClientRect = () => {
      const top = 5000 - scroller.scrollTop;
      return { ...rect(), top, bottom: top + 1000 } as DOMRect;
    };
    expect(chunk).not.toHaveTextContent('Landing text');
    scroller.scrollTop = 5000;
    act(() => scroller.dispatchEvent(new Event('scroll')));
    expect(chunk).toHaveTextContent('Landing text');
  });

  it('keeps an edited input connected while its chunk is far away', () => {
    const { container, getByRole } = render(
      <TranscriptChunk live={false}><input defaultValue="original" /></TranscriptChunk>,
    );
    const input = getByRole('textbox') as HTMLInputElement;
    const chunk = container.firstElementChild as HTMLElement;
    layout(chunk, 600, 300);
    input.value = 'edited';
    for (const neighbour of neighbours.filter((entry) => entry.target === chunk && entry.rootMargin === '9000px 0px'))
      act(() => neighbour.report(false));
    expect(input.isConnected).toBe(true);
    expect(input.value).toBe('edited');
  });

  it('keeps the middle chunk of a selection even when neither endpoint is in it', () => {
    const { container } = render(
      <><span>first</span><TranscriptChunk live={false}><p>middle</p></TranscriptChunk><span>last</span></>,
    );
    const [first, chunk, last] = [...container.children];
    layout(chunk as HTMLElement, 600, 300);
    const selection = document.getSelection()!;
    const range = document.createRange();
    range.setStart(first.firstChild!, 0);
    range.setEnd(last.firstChild!, 4);
    selection.addRange(range);
    try {
      for (const neighbour of neighbours.filter((entry) => entry.target === chunk && entry.rootMargin === '9000px 0px'))
        act(() => neighbour.report(false));
      expect(chunk).toHaveTextContent('middle');
      expect(selection.toString()).toBe('firstmiddlelast');
    } finally {
      selection.removeAllRanges();
    }
  });

  it('restores the team timeline when its turn scrolls back into view', () => {
    const member = {
      session_id: 'a', team_id: 'turn', task: 'Task', status: 'completed' as const,
      parent_id: 'p', leader_id: 'p', iteration_budget: 4, iterations_used: 1,
      created_at: 1_700_000_000_000, finished_at: 1_700_000_005_000,
    };
    const { container, getByRole } = render(
      <TranscriptChunk live={false}>
        <TurnAgents agents={[member, { ...member, session_id: 'b' }]} onOpen={vi.fn()} />
      </TranscriptChunk>,
    );
    const chunk = container.firstElementChild as HTMLElement;
    layout(chunk, 600, 300);
    // A folded team has no Timeline control: open it first.
    act(() => getByRole('button', { name: /^team/ }).click());
    const timeline = () => getByRole('button', { name: 'Timeline' });
    const first = timeline();
    act(() => first.click());
    expect(first).toHaveAttribute('aria-pressed', 'true');
    act(() => nearby(chunk, false));
    expect(first.isConnected).toBe(false);
    act(() => nearby(chunk, true));
    expect(timeline()).toHaveAttribute('aria-pressed', 'true');
  });

  it('restores a turn disclosure after its entire chunk unmounts', () => {
    const { container, getByRole } = render(
      <TranscriptChunk live={false}><ExampleDisclosure /></TranscriptChunk>,
    );
    const chunk = container.firstElementChild as HTMLElement;
    layout(chunk, 600, 300);
    const first = getByRole('button');
    act(() => first.click());
    const band = (near: boolean) => {
      for (const neighbour of neighbours.filter((entry) => entry.target === chunk && entry.rootMargin === '9000px 0px'))
        act(() => neighbour.report(near));
    };
    band(false);
    expect(first.isConnected).toBe(false);
    band(true);
    expect(getByRole('button')).toHaveAttribute('aria-expanded', 'true');
  });

  it('keeps a far chunk whole while its scroller moves, and empties it once it rests', () => {
    // Regression: a fling emptied each chunk it left and mounted it again on the way back.
    // On 2 000 turns the fast-scroll probe spent twice the main thread of the build that
    // kept every turn.
    const { container } = render(
      <div data-keeps-reading-position>
        <TranscriptChunk live={false} turnIds={['t1']}>
          <p data-turn-id="t1">one</p>
        </TranscriptChunk>
      </div>,
    );
    const scroller = container.firstElementChild as HTMLElement;
    const chunk = scroller.firstElementChild as HTMLElement;
    layout(chunk, 600, 480);
    const band = (near: boolean) => {
      for (const neighbour of neighbours.filter((entry) => entry.target === chunk && entry.rootMargin === '9000px 0px'))
        act(() => neighbour.report(near));
    };
    act(() => scroller.dispatchEvent(new Event('scroll')));
    band(false);
    expect(chunk).toHaveTextContent('one');

    act(() => vi.advanceTimersByTime(600));
    act(() => scroller.dispatchEvent(new Event('scroll')));
    act(() => vi.advanceTimersByTime(600));
    expect(chunk).toHaveTextContent('one');

    act(() => vi.advanceTimersByTime(500));
    expect(chunk.querySelector('[data-turn-id]')).toBeNull();
    expect(chunk.style.height).toBe('480px');
  });

  it('brings a skipped turn back skipped at its size when its chunk fills again', () => {
    // Regression: each remounted turn laid out again and waited out the quiet period
    // before it was skipped, so a chunk mounted ahead of a fling laid out all its turns.
    const view = render(
      <TranscriptChunk live={false} turnIds={['remembered']}>
        <div data-turn-id="remembered">
          <AssistantMessage turn={{ ...turn, turn_id: 'remembered' }} />
        </div>
      </TranscriptChunk>,
    );
    const chunk = view.container.querySelector('[data-turn-chunk]') as HTMLElement;
    const article = chunk.querySelector('article') as HTMLElement;
    layout(article, 390, 612.5);
    flushFrames();
    waitOut();
    expect(article.style.containIntrinsicSize).toBe('auto 390px auto 612.5px');

    layout(chunk, 390, 612.5);
    const band = (near: boolean) => {
      for (const neighbour of neighbours.filter((entry) => entry.target === chunk && entry.rootMargin === '9000px 0px'))
        act(() => neighbour.report(near));
    };
    band(false);
    expect(article.isConnected).toBe(false);
    band(true);

    const again = chunk.querySelector('article') as HTMLElement;
    expect(again).not.toBe(article);
    expect(again.style.contentVisibility).toBe('auto');
    expect(again.style.containIntrinsicSize).toBe('auto 390px auto 612.5px');
  });

  it('keeps the turn order between reports while no turn comes or goes', () => {
    // Regression: each report sorted every turn by DOM position again. A 2 000-turn
    // session that streamed spent most of its main thread there (4.1 s of script for
    // 500 deltas; 2.9 s of it in compareDocumentPosition).
    const view = render(
      <>
        {['a', 'b', 'c', 'd'].map((id) => (
          <AssistantMessage key={id} turn={{ ...turn, turn_id: id }} />
        ))}
      </>,
    );
    const boxes = [...view.container.querySelectorAll('article')] as HTMLElement[];
    nearby(boxes[1], true);
    const compare = vi.spyOn(Node.prototype, 'compareDocumentPosition');
    try {
      nearby(boxes[1], false);
      nearby(boxes[2], true);
      expect(compare).not.toHaveBeenCalled();
    } finally {
      compare.mockRestore();
    }
  });
});
