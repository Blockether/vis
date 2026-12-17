// @vitest-environment jsdom
import { act, fireEvent, render, screen } from '@testing-library/react';
import { Profiler, useRef } from 'react';
import { afterEach, describe, expect, it, vi } from 'vitest';
import { NARROW_SCREEN, RAIL_SHOW_MS, type OutlineEntry } from '../lib/transcript-outline';
import { TranscriptOutline } from './TranscriptOutline';

const LONG_ANSWER =
  'The gateway kept both images. The tile showed only the file name, because the gateway sent the attachments without their step, so the app could not fetch them.';

const ENTRIES: OutlineEntry[] = [
  { id: 't1', label: 'Where did the images go?', answer: LONG_ANSWER, status: 'failed', isCouncil: false },
  { id: 't2', label: 'Is it fixed now?', answer: 'Yes.', status: 'done', isCouncil: false },
];

function Outline({ entries = ENTRIES }: { entries?: OutlineEntry[] }) {
  const scroller = useRef<HTMLDivElement>(null);
  const column = useRef<HTMLDivElement>(null);
  return (
    <div ref={scroller}>
      <div ref={column}>
        {entries.map((entry) => (
          <div key={entry.id} data-turn-id={entry.id}>
            {entry.label}
          </div>
        ))}
      </div>
      <TranscriptOutline entries={entries} total={entries.length} scroller={scroller} column={column} onJump={() => {}} />
    </div>
  );
}

/** Makes the screen as narrow as a phone. */
function narrowScreen() {
  vi.spyOn(window, 'matchMedia').mockImplementation(
    (query: string) =>
      ({
        matches: query === NARROW_SCREEN,
        media: query,
        onchange: null,
        addListener: () => {},
        removeListener: () => {},
        addEventListener: () => {},
        removeEventListener: () => {},
        dispatchEvent: () => false,
      }) as MediaQueryList,
  );
}

/** A finger taps the rail. */
function tap(rail: HTMLElement) {
  const finger = { pointerType: 'touch', isPrimary: true, pointerId: 1 };
  fireEvent.pointerDown(rail, finger);
  fireEvent.pointerUp(rail, finger);
  fireEvent.click(rail, { detail: 1 });
}

describe('TranscriptOutline rail', () => {
  afterEach(() => {
    vi.useRealTimers();
    vi.restoreAllMocks();
  });

  it.each(['wheel', 'touchMove'] as const)('brightens on %s and dims after momentum stops', (gesture) => {
    vi.useFakeTimers();
    if (gesture === 'touchMove') narrowScreen();
    const { container } = render(<Outline />);
    const scroller = container.firstElementChild as HTMLElement;
    const rail = screen.getByRole('button', { name: 'Jump to a message' });
    expect(rail).toHaveClass('opacity-35');

    fireEvent[gesture](scroller);
    expect(rail).not.toHaveClass('opacity-35');
    act(() => vi.advanceTimersByTime(RAIL_SHOW_MS - 1));
    // Momentum scrolls on after the finger lifts and keeps the rail on screen.
    fireEvent.scroll(scroller);
    act(() => vi.advanceTimersByTime(RAIL_SHOW_MS - 1));
    expect(rail).not.toHaveClass('opacity-35');
    act(() => vi.advanceTimersByTime(1));
    expect(rail).toHaveClass('opacity-35');
  });

  it('previews only the row the mouse rests on', () => {
    vi.useFakeTimers();
    render(<Outline />);
    fireEvent.click(screen.getByRole('button', { name: 'Jump to a message' }), { detail: 1 });
    const card = screen.getByRole('dialog');
    vi.spyOn(card, 'getBoundingClientRect').mockReturnValue(new DOMRect(600, 0, 288, 120));
    const first = screen.getByRole('button', { name: ENTRIES[0].label });
    const second = screen.getByRole('button', { name: ENTRIES[1].label });
    expect(first).toHaveTextContent('T1');
    fireEvent.pointerEnter(first, { pointerType: 'mouse' });
    act(() => vi.advanceTimersByTime(100));
    fireEvent.pointerLeave(first, { pointerType: 'mouse' });
    fireEvent.pointerEnter(second, { pointerType: 'mouse' });
    act(() => vi.advanceTimersByTime(100));
    expect(screen.queryByRole('tooltip')).toBeNull();
    act(() => vi.advanceTimersByTime(100));
    const tooltip = screen.getByRole('tooltip');
    expect(tooltip.querySelector('p')).toHaveTextContent(/^T2$/);
    expect(tooltip.querySelector('.italic')).toHaveTextContent(ENTRIES[1].label);
    expect(tooltip.querySelector('.italic')).toHaveClass('text-justify');
    expect(tooltip.querySelector('.line-clamp-6')).toHaveClass('text-justify');
    expect(tooltip).not.toHaveTextContent('Done');
    expect(screen.queryByRole('img', { name: 'Running' })).toBeNull();
  });

  // User report 2026-12-17: the Council tag took more room than the turn label beside it.
  it('tags a Council turn in the smallest type', () => {
    render(<Outline entries={[...ENTRIES, { id: 't3', label: 'Checked the cache', answer: 'Yes.', status: 'done', isCouncil: true }]} />);
    fireEvent.click(screen.getByRole('button', { name: 'Jump to a message' }), { detail: 1 });
    const tag = screen.getByRole('dialog').querySelector('[data-council-tag]');
    expect(tag).toHaveTextContent('council');
    expect(tag).toHaveClass('text-chip');
  });

  it('marks a running turn with a dot instead of text', () => {
    vi.useFakeTimers();
    render(<Outline entries={[ENTRIES[0], { ...ENTRIES[1], status: 'running' }]} />);
    fireEvent.click(screen.getByRole('button', { name: 'Jump to a message' }), { detail: 1 });
    vi.spyOn(screen.getByRole('dialog'), 'getBoundingClientRect').mockReturnValue(new DOMRect(600, 0, 288, 120));
    fireEvent.pointerEnter(screen.getByRole('button', { name: ENTRIES[1].label }), { pointerType: 'mouse' });
    act(() => vi.advanceTimersByTime(200));
    expect(screen.getByRole('tooltip')).not.toHaveTextContent('Running');
    expect(screen.getByRole('img', { name: 'Running' })).toHaveClass('rounded-full', 'bg-accent');
  });

  it('brightens the dim rail on the first tap, and opens the card on the next', () => {
    narrowScreen();
    render(<Outline />);
    const rail = screen.getByRole('button', { name: 'Jump to a message' });

    tap(rail);
    expect(rail).not.toHaveClass('opacity-35');
    expect(screen.queryByRole('dialog', { name: 'Jump to a message' })).not.toBeInTheDocument();

    tap(rail);
    expect(screen.getByRole('dialog', { name: 'Jump to a message' })).toBeInTheDocument();
  });

});


describe('TranscriptOutline rail with grouped turns', () => {
  afterEach(() => {
    vi.useRealTimers();
    vi.restoreAllMocks();
  });

  it('updates the exact reading turn without repainting the same closed rail line', () => {
    vi.useFakeTimers();
    const entries = Array.from({ length: 24 }, (_, i) => ({
      ...ENTRIES[0], id: `row-${i}`, label: `Turn ${i + 1}`,
    }));
    const onRender = vi.fn();
    const { container } = render(<Profiler id="outline" onRender={onRender}><Outline entries={entries} /></Profiler>);
    const scroller = container.firstElementChild as HTMLElement;
    Object.defineProperty(scroller, 'scrollHeight', { value: 2400 });
    Object.defineProperty(scroller, 'clientHeight', { value: 300 });
    for (const [i, row] of [...scroller.querySelectorAll('[data-turn-id]')].entries()) {
      vi.spyOn(row, 'getBoundingClientRect').mockImplementation(
        () => ({ bottom: (i + 1) * 100 - scroller.scrollTop }) as DOMRect,
      );
    }
    const rail = screen.getByRole('button', { name: 'Jump to a message' });
    act(() => vi.advanceTimersByTime(20));
    expect(rail.children[0]).toHaveAttribute('data-active');
    onRender.mockClear();

    scroller.scrollTop = 100;
    fireEvent.scroll(scroller);
    act(() => vi.advanceTimersByTime(20));
    expect(rail.children[0]).toHaveAttribute('data-active');
    expect(onRender).not.toHaveBeenCalled();

    fireEvent.click(rail);
    expect(screen.getByRole('button', { name: 'Turn 2' })).toHaveAttribute('aria-current', 'true');
    scroller.scrollTop = 200;
    fireEvent.scroll(scroller);
    act(() => vi.advanceTimersByTime(20));
    expect(screen.getByRole('button', { name: 'Turn 3' })).toHaveAttribute('aria-current', 'true');
    expect(rail.children[1]).toHaveAttribute('data-active');
  });
});
