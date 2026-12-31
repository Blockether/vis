// @vitest-environment jsdom
import { act, render } from '@testing-library/react';
import { expect, it, vi } from 'vitest';
import { CollapsibleContent, CollapsibleTrigger } from './Collapsible';

it('keeps the dock tall until the closing animation takes over', () => {
  const view = render(<CollapsibleContent open>Team</CollapsibleContent>);
  const fold = view.container.firstElementChild as HTMLElement;
  const body = fold.firstElementChild!;
  const measured: boolean[] = [];
  const rect = () => {
    // Reading layout with a zero-height footer clamps the transcript scrollTop.
    measured.push(fold.classList.contains('h-0'));
    return new DOMRect(0, 0, 300, 121);
  };
  body.getBoundingClientRect = rect;
  fold.getBoundingClientRect = rect;
  const animation = Object.assign(new EventTarget(), { cancel: vi.fn() });
  fold.animate = vi.fn(() => animation as unknown as Animation);
  view.rerender(<CollapsibleContent open={false}>Team</CollapsibleContent>);
  expect(fold.animate).toHaveBeenCalled();
  expect(measured).not.toContain(true);
  act(() => { animation.dispatchEvent(new Event('finish')); });
  expect(fold).toHaveClass('h-0');
  expect(fold).not.toHaveTextContent('Team');
});

it('retargets an opening fold outside resize delivery and cancels pending work on close', () => {
  let resize!: ResizeObserverCallback;
  vi.stubGlobal('ResizeObserver', class {
    constructor(callback: ResizeObserverCallback) { resize = callback; }
    observe() {}
    disconnect() {}
  });
  vi.useFakeTimers();
  try {
    const view = render(<CollapsibleContent open={false}>Output</CollapsibleContent>);
    const fold = view.container.firstElementChild as HTMLElement;
    const body = fold.firstElementChild!;
    let height = 60;
    body.getBoundingClientRect = () => new DOMRect(0, 0, 300, height);
    fold.getBoundingClientRect = () => new DOMRect(0, 0, 300, 20);
    const cancel = vi.fn();
    fold.animate = vi.fn(() => Object.assign(new EventTarget(), { cancel }) as unknown as Animation);
    view.rerender(<CollapsibleContent open>Output</CollapsibleContent>);
    const report = (size: number) => {
      height = size;
      resize([{ target: body, borderBoxSize: [{ blockSize: size }] } as unknown as ResizeObserverEntry], {} as ResizeObserver);
    };
    report(90);
    report(120);
    expect(cancel).not.toHaveBeenCalled();
    act(() => vi.advanceTimersToNextFrame());
    expect(fold.animate).toHaveBeenCalledTimes(2);
    expect(fold.animate).toHaveBeenLastCalledWith([{ blockSize: '20px' }, { blockSize: '120px' }], expect.anything());
    report(150);
    view.rerender(<CollapsibleContent open={false}>Output</CollapsibleContent>);
    act(() => vi.advanceTimersToNextFrame());
    expect(fold.animate).toHaveBeenCalledTimes(3);
  } finally {
    vi.useRealTimers();
    vi.unstubAllGlobals();
  }
});

it('uses the opening measurement until the observer delivers a new size', () => {
  vi.stubGlobal('ResizeObserver', class {
    observe() {}
    disconnect() {}
  });
  try {
    const view = render(<CollapsibleContent open={false}>Output</CollapsibleContent>);
    const fold = view.container.firstElementChild as HTMLElement;
    const body = fold.firstElementChild!;
    body.getBoundingClientRect = vi.fn(() => new DOMRect(0, 0, 300, 60));
    fold.animate = vi.fn(() => new EventTarget() as Animation);
    view.rerender(<CollapsibleContent open>Output</CollapsibleContent>);
    expect(body.getBoundingClientRect).toHaveBeenCalledTimes(1);
  } finally {
    vi.unstubAllGlobals();
  }
});

it('keeps one chevron after the label and before optional metadata', () => {
  const view = render(
    <CollapsibleTrigger open={false} tally={<span>3</span>}><span>Details</span></CollapsibleTrigger>,
  );
  const button = view.getByRole('button');
  expect(button.firstElementChild).toHaveTextContent('Details');
  expect(button.children[1]).toHaveClass('lucide-chevron-right');
  expect(button.lastElementChild).toHaveTextContent('3');
  view.rerender(<CollapsibleTrigger open chevron="none">Details</CollapsibleTrigger>);
  expect(button.querySelector('svg')).toBeNull();
  expect(button).toHaveAttribute('aria-expanded', 'true');
});
