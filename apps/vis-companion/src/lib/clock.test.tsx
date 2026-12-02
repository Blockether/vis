// @vitest-environment jsdom
import { act, render } from '@testing-library/react';
import { Profiler } from 'react';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

import { clockTimers, useClock } from './clock';

const renders: Record<string, number> = {};

function Shown({ name, active, stepMs }: { name: string; active: boolean; stepMs?: number }) {
  const now = useClock(active, stepMs);
  return <span data-name={name}>{now}</span>;
}

// A Profiler counts the renders that React commits.
function Time({ name, active = true, stepMs }: { name: string; active?: boolean; stepMs?: number }) {
  return (
    <Profiler id={name} onRender={() => (renders[name] = (renders[name] ?? 0) + 1)}>
      <Shown name={name} active={active} stepMs={stepMs} />
    </Profiler>
  );
}

const shown = (container: HTMLElement, name: string) =>
  Number(container.querySelector(`[data-name="${name}"]`)?.textContent);

describe('useClock', () => {
  beforeEach(() => {
    vi.useFakeTimers();
    vi.setSystemTime(10_400);
    for (const name of Object.keys(renders)) delete renders[name];
  });

  afterEach(() => {
    vi.useRealTimers();
  });

  it('runs one timer for all views, and none without a view', () => {
    const view = render(
      <>
        <Time name="a" />
        <Time name="b" />
        <Time name="c" />
      </>,
    );
    expect(clockTimers()).toBe(1);
    expect(vi.getTimerCount()).toBe(1);
    // Every view shows the same whole second.
    expect(shown(view.container, 'a')).toBe(10_000);
    act(() => vi.advanceTimersByTime(600));
    expect(['a', 'b', 'c'].map((name) => shown(view.container, name))).toEqual([11_000, 11_000, 11_000]);
    expect(vi.getTimerCount()).toBe(1);
    view.unmount();
    expect(clockTimers()).toBe(0);
    expect(vi.getTimerCount()).toBe(0);
  });

  it('renders a view only when its shown time changes', () => {
    const view = render(
      <>
        <Time name="second" />
        <Time name="minute" stepMs={60_000} />
        <Time name="idle" active={false} />
      </>,
    );
    // One act for each second, because React renders the updates of one act once.
    for (let i = 0; i < 59; i++) act(() => vi.advanceTimersByTime(1_000));
    // 59 seconds: from 10.4 s to 69.4 s the seconds clock moved 59 times, the minute clock once.
    expect(renders.second).toBe(60);
    expect(renders.minute).toBe(2);
    expect(renders.idle).toBe(1);
    expect(shown(view.container, 'minute')).toBe(60_000);
    view.unmount();
  });

  it('wakes once a minute when only minute views listen', () => {
    const view = render(<Time name="minute" stepMs={60_000} />);
    const ticks = vi.spyOn(globalThis, 'setTimeout');
    for (let i = 0; i < 120; i++) act(() => vi.advanceTimersByTime(1_000));
    // From 10.4 s to 130.4 s: the minutes at 60 s and 120 s.
    expect(ticks).toHaveBeenCalledTimes(2);
    expect(renders.minute).toBe(3);
    // A seconds view makes the clock tick each second, and the minute view still renders once a minute.
    const second = render(<Time name="second" />);
    ticks.mockClear();
    for (let i = 0; i < 10; i++) act(() => vi.advanceTimersByTime(1_000));
    expect(ticks).toHaveBeenCalledTimes(10);
    expect(renders.minute).toBe(3);
    second.unmount();
    view.unmount();
    expect(clockTimers()).toBe(0);
  });

  it('starts again from the current second after a stop', () => {
    const first = render(<Time name="a" />);
    first.unmount();
    vi.setSystemTime(95_700);
    const second = render(<Time name="b" />);
    expect(shown(second.container, 'b')).toBe(95_000);
    act(() => vi.advanceTimersByTime(300));
    expect(shown(second.container, 'b')).toBe(96_000);
    second.unmount();
  });
});
