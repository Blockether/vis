// @vitest-environment jsdom
import { act, render } from '@testing-library/react';
import { expect, it, vi } from 'vitest';
import { CollapsibleContent } from './collapsible';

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
