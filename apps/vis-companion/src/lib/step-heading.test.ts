// @vitest-environment jsdom
import { afterEach, describe, expect, it } from 'vitest';
import { showPanelStart, stepHeadingHeight } from './step-heading';

const at = (element: Element, top: number, height: number) => {
  element.getBoundingClientRect = () => new DOMRect(0, top, 300, height);
};

function openStep() {
  document.body.innerHTML = `<div data-keeps-reading-position><div data-step-fold>
    <div data-digest-row></div>
    <div data-slot="tabs"><div role="tablist"></div><p>Output</p></div>
  </div></div>`;
  const find = (selector: string) => document.querySelector<HTMLElement>(selector)!;
  return { scroller: find('[data-keeps-reading-position]'), row: find('[data-digest-row]'),
    tabs: find('[data-slot=tabs]'), list: find('[role=tablist]'), text: find('p') };
}

afterEach(() => { document.body.innerHTML = ''; });

describe('stuck step headings', () => {
  it('goes back to the first line of the next panel', () => {
    const { scroller, tabs, list } = openStep();
    scroller.scrollTop = 900;
    at(tabs, -562, 2000);
    at(list, 38, 24);
    showPanelStart(tabs);
    expect(scroller.scrollTop).toBe(300);
  });

  it('does not scroll while the tabs are in their own place', () => {
    const { scroller, tabs, list } = openStep();
    scroller.scrollTop = 900;
    at(tabs, 120, 2000);
    at(list, 120, 24);
    showPanelStart(tabs);
    expect(scroller.scrollTop).toBe(900);
  });

  it('counts both headings above a line of an open step', () => {
    const { row, list, text, scroller } = openStep();
    at(row, 0, 38);
    at(list, 38, 24);
    expect(stepHeadingHeight(text)).toBe(62);
    expect(stepHeadingHeight(row)).toBe(0);
    expect(stepHeadingHeight(scroller)).toBe(0);
    row.parentElement!.style.setProperty('--step-row-top', '-3px');
    expect(stepHeadingHeight(text)).toBe(59);
    expect(stepHeadingHeight(row)).toBe(0);
  });
});
