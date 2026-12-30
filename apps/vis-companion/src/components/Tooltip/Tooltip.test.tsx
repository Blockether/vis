// @vitest-environment jsdom
import { act, fireEvent, render, screen } from '@testing-library/react';
import { describe, expect, it, vi } from 'vitest';
import { Tooltip } from './Tooltip';

// Regression, user report (the hover over a subagent row should look native): the system
// `title` box of a long task covered most of the window. The note is the app's own layer.
describe('Tooltip', () => {
  const note = (label: string) => (
    <Tooltip content={`${label} task`}>
      <span>{label}</span>
    </Tooltip>
  );

  it('shows its note to a resting mouse and closes it on a press', () => {
    vi.useFakeTimers();
    try {
      render(note('First'));
      fireEvent.pointerEnter(screen.getByText('First'), { pointerType: 'mouse' });
      act(() => vi.advanceTimersByTime(400));
      expect(screen.queryByRole('tooltip')).toBeNull();
      act(() => vi.advanceTimersByTime(100));
      expect(screen.getByRole('tooltip')).toHaveTextContent('First task');
      fireEvent.pointerDown(document.body);
      expect(screen.queryByRole('tooltip')).toBeNull();
    } finally {
      vi.useRealTimers();
    }
  });

  it('never opens for a finger, which has no hover', () => {
    vi.useFakeTimers();
    try {
      render(note('First'));
      fireEvent.pointerEnter(screen.getByText('First'), { pointerType: 'touch' });
      act(() => vi.advanceTimersByTime(1000));
      expect(screen.queryByRole('tooltip')).toBeNull();
    } finally {
      vi.useRealTimers();
    }
  });

  it('shows the next note at once only right after one closed, like desktop tooltips', () => {
    vi.useFakeTimers();
    try {
      render(
        <>
          {note('First')}
          {note('Second')}
        </>,
      );
      fireEvent.pointerEnter(screen.getByText('First'), { pointerType: 'mouse' });
      act(() => vi.advanceTimersByTime(500));
      fireEvent.pointerLeave(screen.getByText('First'), { pointerType: 'mouse' });
      fireEvent.pointerEnter(screen.getByText('Second'), { pointerType: 'mouse' });
      act(() => vi.advanceTimersByTime(1));
      expect(screen.getByRole('tooltip')).toHaveTextContent('Second task');

      fireEvent.pointerLeave(screen.getByText('Second'), { pointerType: 'mouse' });
      act(() => vi.advanceTimersByTime(1000));
      fireEvent.pointerEnter(screen.getByText('First'), { pointerType: 'mouse' });
      act(() => vi.advanceTimersByTime(100));
      expect(screen.queryByRole('tooltip')).toBeNull();
    } finally {
      vi.useRealTimers();
    }
  });

  // Regression, user report (the note still covered the session header): the dock row sits in
  // the footer of the session, and its note must stay below the header of the session.
  it('keeps the note of a footer row below the header of its area', () => {
    vi.useFakeTimers();
    const boxes: Record<string, DOMRect> = {
      SECTION: new DOMRect(0, 0, 1000, window.innerHeight),
      HEADER: new DOMRect(0, 0, 1000, 100),
      BUTTON: new DOMRect(0, window.innerHeight - 60, 1000, 24),
    };
    const rect = vi.spyOn(Element.prototype, 'getBoundingClientRect').mockImplementation(function (this: Element) {
      return boxes[this.tagName] ?? new DOMRect();
    });
    const height = vi.spyOn(HTMLElement.prototype, 'offsetHeight', 'get').mockReturnValue(5000);
    try {
      render(
        <section data-hover-note-bounds>
          <header>Session</header>
          <footer>
            <button type="button">
              <Tooltip content="A long task">
                <span>Row</span>
              </Tooltip>
            </button>
          </footer>
        </section>,
      );
      fireEvent.pointerEnter(screen.getByText('Row'), { pointerType: 'mouse' });
      act(() => vi.advanceTimersByTime(1000));
      // The row starts 60px above the foot. Above it: the gap of 6px, then the margin of 12px.
      expect(screen.getByRole('tooltip').style.maxHeight).toBe(`${window.innerHeight - 60 - 6 - 12 - 100}px`);
    } finally {
      rect.mockRestore();
      height.mockRestore();
      vi.useRealTimers();
    }
  });
});
