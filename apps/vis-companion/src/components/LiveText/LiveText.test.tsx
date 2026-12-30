// @vitest-environment jsdom
import { act, cleanup, render } from '@testing-library/react';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { LiveText } from './LiveText';

const FRAME_MS = 16;
let frames: FrameRequestCallback[] = [];
let clock = 0;
let highlights: Map<string, Set<Range>>;

const run = async (count: number) => {
  // The mutation observer reports before the next frame.
  await act(async () => { await Promise.resolve(); });
  for (let i = 0; i < count; i += 1) {
    clock += FRAME_MS;
    frames.splice(0).forEach((frame) => frame(clock));
  }
};
const hidden = () => [...(highlights.get('reveal-hidden') ?? [])].map(String).join('');
const LONG = 'One line of prose that the stream brings in a single flush. '.repeat(4).trim();

beforeEach(() => {
  clock += 10_000;
  highlights = new Map();
  vi.spyOn(performance, 'now').mockImplementation(() => clock);
  vi.stubGlobal('CSS', { highlights });
  vi.stubGlobal('Highlight', class extends Set<Range> {
    constructor(...ranges: Range[]) { super(ranges); }
  });
  vi.stubGlobal('requestAnimationFrame', (frame: FrameRequestCallback) => frames.push(frame));
  vi.stubGlobal('cancelAnimationFrame', () => {});
});
afterEach(() => {
  cleanup();
  frames = [];
  delete document.documentElement.dataset.theme;
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
});

describe('LiveText', () => {
  it('writes new text in and leaves nothing behind', async () => {
    const view = render(<LiveText live enters>{LONG}</LiveText>);
    // Before the first paint: the text is in the page, but no letter shows.
    expect(hidden()).toBe(LONG);
    // The colors of the fade apply only there.
    const written = view.container.querySelector('[data-reveal]');
    expect(written).toHaveTextContent(LONG);
    await run(10);
    expect(hidden().length).toBeLessThan(LONG.length);
    expect(LONG.endsWith(hidden())).toBe(true);
    await run(200);
    expect(highlights.size).toBe(0);
    expect(view.container.querySelector('[style*="reveal"]')).toBeNull();
    expect(written).not.toHaveAttribute('data-reveal');
  });

  it('shows a line of the stream in a quarter of a second', async () => {
    render(<LiveText live enters>{LONG.slice(0, 40)}</LiveText>);
    await run(Math.floor(250 / FRAME_MS));
    expect(highlights.size).toBe(0);
  });

  it('shows restored text at once and writes in only what follows', async () => {
    const view = render(<LiveText live>Restored.</LiveText>);
    expect(highlights.size).toBe(0);
    view.rerender(<LiveText live>Restored. And more.</LiveText>);
    await run(0);
    expect(hidden()).toBe(' And more.');
  });

  it('shows a stored text at once', () => {
    render(<LiveText live={false}>{LONG}</LiveText>);
    expect(highlights.size).toBe(0);
  });

  it('continues where it was when the turn becomes a stored row', async () => {
    const view = render(<LiveText key="live" live enters>{LONG}</LiveText>);
    await run(10);
    const before = hidden();
    view.rerender(<LiveText key="stored" live={false}>{LONG}</LiveText>);
    expect(hidden()).toBe(before);
    await run(200);
    expect(highlights.size).toBe(0);
  });

  it('rewrites a label from the first letter that differs', async () => {
    const view = render(<LiveText live rewrites>Read 3 files</LiveText>);
    view.rerender(<LiveText live rewrites>Read 12 files</LiveText>);
    await run(0);
    expect(hidden()).toBe('12 files');
  });

  it('hides a list marker until its first letter shows', async () => {
    const view = render(<LiveText live enters><p>{LONG}</p><ul><li>Item</li></ul></LiveText>);
    const item = view.getByText('Item');
    expect(item).toHaveAttribute('data-reveal-wait');
    await run(200);
    expect(item).not.toHaveAttribute('data-reveal-wait');
  });

  it('changes in place in a theme without motion', () => {
    document.documentElement.dataset.theme = 'paper';
    render(<LiveText live enters>{LONG}</LiveText>);
    expect(highlights.size).toBe(0);
  });
});
