import { seatScroller } from './viewport';

const SCROLLER = '[data-keeps-reading-position]';

/** The height that the stuck headings of an open step cover above `element`. */
export function stepHeadingHeight(element: Element | null): number {
  const step = element?.closest('[data-step-fold]');
  if (!element || !step) return 0;
  const headings = [
    step.querySelector(':scope > [data-digest-row]'),
    element.closest('[data-slot="tabs"]')?.querySelector(':scope > [role="tablist"]'),
  ];
  return headings.reduce((sum, heading) =>
    sum + (heading && !heading.contains(element) ? heading.getBoundingClientRect().height : 0), 0);
}

/** Scroll back to the first line of the panel when its tabs are stuck far below that line. */
export function showPanelStart(tabs: HTMLElement): void {
  const viewport = tabs.closest<HTMLElement>(SCROLLER);
  const list = tabs.querySelector(':scope > [role="tablist"]');
  if (!viewport || !list) return;
  const passed = list.getBoundingClientRect().top - tabs.getBoundingClientRect().top;
  if (passed > 1) seatScroller(viewport, viewport.scrollTop - passed);
}
