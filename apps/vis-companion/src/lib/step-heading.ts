import { seatScroller } from './viewport';

const SCROLLER = '[data-keeps-reading-position]';

/** Stick the tabs below the whole digest when its counters wrap or unwrap. */
export function trackStepHeight(row: HTMLDivElement | null) {
  const step = row?.parentElement;
  if (!row || !step || typeof ResizeObserver === 'undefined') return;
  const observer = new ResizeObserver(([entry]) => {
    step.style.setProperty('--step-row-box', `${entry.borderBoxSize[0].blockSize}px`);
  });
  observer.observe(row, { box: 'border-box' });
  return () => {
    observer.disconnect();
    step.style.removeProperty('--step-row-box');
  };
}

/** The height that the stuck headings of an open step cover above `element`. */
export function stepHeadingHeight(element: Element | null): number {
  const step = element?.closest<HTMLElement>('[data-step-fold]');
  if (!element || !step) return 0;
  const row = step.querySelector(':scope > [data-digest-row]');
  const tabs = element.closest('[data-slot="tabs"]')?.querySelector(':scope > [role="tablist"]');
  const inset = parseFloat(step.style.getPropertyValue('--step-row-top')) || 0;
  const rowHeight = row && !row.contains(element) ? row.getBoundingClientRect().height + inset : 0;
  return rowHeight + (tabs && !tabs.contains(element) ? tabs.getBoundingClientRect().height : 0);
}

/** Scroll back to the first line of the panel when its tabs are stuck far below that line. */
export function showPanelStart(tabs: HTMLElement): void {
  const viewport = tabs.closest<HTMLElement>(SCROLLER);
  const list = tabs.querySelector(':scope > [role="tablist"]');
  if (!viewport || !list) return;
  const passed = list.getBoundingClientRect().top - tabs.getBoundingClientRect().top;
  if (passed > 1) seatScroller(viewport, viewport.scrollTop - passed);
}
