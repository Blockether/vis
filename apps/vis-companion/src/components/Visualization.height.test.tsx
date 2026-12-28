// @vitest-environment jsdom
import { act, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, beforeEach, expect, it, vi } from 'vitest';
import { VisualizationPreview } from './Visualization';

beforeEach(() => {
  localStorage.clear();
  vi.stubGlobal('fetch', async () => new Response('<p>Preview</p>'));
});
afterEach(() => {
  vi.useRealTimers();
  vi.unstubAllGlobals();
});

const preview = (url: string | null, heightKey: string) => (
  <VisualizationPreview heightKey={heightKey} source="a.visualize.html" url={url} failed={false} open={() => {}} />
);
const box = () => document.querySelector<HTMLElement>('[data-visualization-box]');
const loaded = async () => await screen.findByTitle('Visualization') as HTMLIFrameElement;
const report = (frame: HTMLIFrameElement, visualHeight: number) => act(() => {
  window.dispatchEvent(new MessageEvent('message', { source: frame.contentWindow, data: { visualHeight } }));
});

// User report: on a phone, a scroll up past a visualization jumped when its frame got its height.
it('keeps the room of a visualization that was measured before, also while it loads', async () => {
  const first = render(preview('blob:one', 'step:0'));
  const frame = await loaded();
  // An unknown height is measured before the reader gets there.
  expect(frame).not.toHaveAttribute('loading', 'lazy');
  vi.useFakeTimers();
  report(frame, 560);
  act(() => vi.advanceTimersByTime(1_000));
  vi.useRealTimers();
  first.unmount();

  const again = render(preview(null, 'step:0'));
  expect(box()).toHaveStyle({ height: '560px' });
  expect(screen.getByRole('group', { name: 'Visualization controls' })).toBeInTheDocument();
  again.rerender(preview('blob:two', 'step:0'));
  expect(box()).toHaveStyle({ height: '560px' });
  expect(await loaded()).toHaveAttribute('loading', 'lazy');
  again.unmount();

  render(preview(null, 'other:0'));
  expect(box()).toHaveStyle({ height: '320px' });
});

it('ignores the short page of a preview that has not drawn yet, but takes a height that stays', async () => {
  const first = render(preview('blob:one', 'step:1'));
  const measured = await loaded();
  vi.useFakeTimers();
  report(measured, 560);
  act(() => vi.advanceTimersByTime(1_000));
  vi.useRealTimers();
  first.unmount();

  render(preview('blob:two', 'step:1'));
  const frame = await loaded();
  vi.useFakeTimers();
  report(frame, 80);
  expect(box()).toHaveStyle({ height: '560px' });
  report(frame, 560);
  act(() => vi.advanceTimersByTime(1_000));
  expect(box()).toHaveStyle({ height: '560px' });
  report(frame, 200);
  expect(box()).toHaveStyle({ height: '200px' });
});

// User report: a scroll down past a visualization jumped. Its height came when it was already
// above the screen, and the scroll write for it stops a flick on iOS.
it.each([
  ['above the screen', -900, 0, '320px'],
  ['above the screen with room to take the change', -900, 5_000, '600px'],
  ['on the screen', 100, 0, '600px'],
])('takes a new height %s only when no flick stops', async (_, top, ballast, during) => {
  render(
    <div data-testid="scroller">
      <div data-scroll-ballast style={{ height: ballast }} />
      {preview('blob:one', `flick:${top}:${ballast}`)}
    </div>,
  );
  const frame = await loaded();
  const rect = (y: number, height: number) => () => ({ top: y, bottom: y + height, height }) as DOMRect;
  screen.getByTestId('scroller').getBoundingClientRect = rect(0, 800);
  box()!.getBoundingClientRect = rect(top, 320);
  vi.useFakeTimers();
  fireEvent.wheel(window, { deltaY: 90 });
  report(frame, 600);
  expect(box()).toHaveStyle({ height: during });
  await act(async () => { await vi.advanceTimersByTimeAsync(3_000); });
  expect(box()).toHaveStyle({ height: '600px' });
});
