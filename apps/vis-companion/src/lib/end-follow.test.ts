// @vitest-environment jsdom
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { EndFollow, nextFollow } from './end-follow';

const FRAME_MS = 16;

function scroller() {
  const viewport = document.createElement('div');
  const live = document.createElement('article');
  const part = document.createElement('section');
  part.dataset.transcriptPart = '';
  live.append(part);
  viewport.append(live);
  document.body.append(viewport);
  const size = { height: 1_000, liveTop: 100, top: 600 };
  Object.defineProperties(viewport, {
    clientHeight: { value: 400 },
    scrollHeight: { get: () => size.height },
    scrollTop: { get: () => size.top, set: (top: number) => { size.top = Math.min(top, size.height - 400); } },
  });
  for (const element of [live, part]) {
    Object.defineProperties(element, {
      offsetTop: { get: () => (element === live ? size.liveTop : 0) },
      offsetParent: { get: () => (element === live ? viewport : live) },
    });
  }
  return { viewport, live, size };
}

let frames: FrameRequestCallback[] = [];
let clock = 0;
const nextFrame = () => {
  clock += FRAME_MS;
  frames.splice(0).forEach((run) => run(clock));
};

beforeEach(() => {
  clock = 0;
  vi.spyOn(performance, 'now').mockImplementation(() => clock);
  vi.stubGlobal('requestAnimationFrame', (run: FrameRequestCallback) => frames.push(run));
  vi.stubGlobal('cancelAnimationFrame', () => { frames = []; });
});
afterEach(() => {
  frames = [];
  document.body.replaceChildren();
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
});

describe('nextFollow', () => {
  it('reaches the end without a jump and never passes it', () => {
    let follow = { at: 0, speed: 0 };
    let largest = 0;
    for (let i = 0; i < 80; i += 1) {
      const next = nextFollow(follow, 120, FRAME_MS);
      expect(next.at).toBeGreaterThanOrEqual(follow.at);
      largest = Math.max(largest, next.at - follow.at);
      follow = next;
    }
    expect(follow).toEqual({ at: 120, speed: 0 });
    expect(largest).toBeLessThan(12);
  });
});

describe('EndFollow', () => {
  it('spreads a delayed frame across ticks without losing the end', () => {
    const { viewport, live, size } = scroller();
    const follow = new EndFollow({ isAllowed: () => true, onMove: () => {} });
    follow.grow(viewport, live);
    size.height += 240;
    follow.grow(viewport, live);
    for (let i = 0; i < 80; i++) {
      const before = size.top;
      if (i === 3) clock += 32;
      nextFrame();
      expect(size.top - before).toBeLessThanOrEqual(16);
    }
    expect(size.top).toBe(840);
    expect(frames).toHaveLength(0);
  });

  it('moves to new lines at the end over several frames', () => {
    const { viewport, live, size } = scroller();
    const follow = new EndFollow({ isAllowed: () => true, onMove: () => {} });
    follow.grow(viewport, live);
    size.height = 1_120;
    follow.grow(viewport, live);
    expect(size.top).toBe(600);
    nextFrame();
    expect(size.top).toBeGreaterThan(600);
    expect(size.top).toBeLessThan(620);
    for (let i = 0; i < 80; i += 1) nextFrame();
    expect(size.top).toBe(720);
    expect(frames).toHaveLength(0);
  });

  it('bills growth above the screen at once', () => {
    const { viewport, live, size } = scroller();
    const follow = new EndFollow({ isAllowed: () => true, onMove: () => {} });
    follow.grow(viewport, live);
    size.height += 3_000;
    size.liveTop += 3_000;
    follow.grow(viewport, live);
    expect(size.top).toBe(3_600);
  });

  // A turn that began while its session opened left the view 2 370 px above the end: the
  // opening had put the view at the end, and the same growth was billed again.
  it('does not bill growth again that another write already followed', () => {
    const { viewport, live, size } = scroller();
    const follow = new EndFollow({ isAllowed: () => true, onMove: () => {} });
    follow.grow(viewport, live);
    size.height += 300;
    size.liveTop += 300;
    size.top = 900;
    size.height += 100;
    follow.grow(viewport, live);
    expect(size.top).toBe(900);
    for (let i = 0; i < 80; i += 1) nextFrame();
    expect(size.top).toBe(1_000);
  });

  it('stops when the reader takes the scroller', () => {
    const { viewport, live, size } = scroller();
    let isAllowed = true;
    const follow = new EndFollow({ isAllowed: () => isAllowed, onMove: () => {} });
    follow.grow(viewport, live);
    size.height = 1_120;
    follow.grow(viewport, live);
    nextFrame();
    isAllowed = false;
    size.top = 500;
    nextFrame();
    nextFrame();
    expect(size.top).toBe(500);
  });

  it('goes to the end at once without a running turn', () => {
    const { viewport, size } = scroller();
    const follow = new EndFollow({ isAllowed: () => true, onMove: () => {} });
    size.height = 1_120;
    follow.grow(viewport, null);
    expect(size.top).toBe(720);
  });
});
