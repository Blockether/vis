import { JSDOM } from 'jsdom';
import { expect, it } from 'vitest';
import { VISUALIZATION_SHELL } from '../src/lib/visualization';

it('switches named variants without losing local edits', async () => {
  const dom = new JSDOM(VISUALIZATION_SHELL + `
    <section data-variant="Compact"><input></section>
    <section data-variant="Detailed">Details</section>`, {
    runScripts: 'dangerously',
    beforeParse(window) {
      window.ResizeObserver = class { observe() {} };
    },
  });
  const { document } = dom.window;
  try {
    await new Promise((resolve) => document.addEventListener('DOMContentLoaded', resolve));
    const [first, second] = document.querySelectorAll('section');
    const [previous, next] = document.querySelectorAll('button');
    const menu = document.querySelector('select');
    expect(dom.window.getComputedStyle(document.querySelector('nav')).borderRadius).toBe('0px');
    expect(second.hidden).toBe(true);
    first.querySelector('input').value = 'edited';
    next.click();
    expect(first.hidden).toBe(true);
    expect(second.hidden).toBe(false);
    expect(menu.value).toBe('Detailed');
    expect(document.querySelector('output').textContent).toBe('2 / 2');
    menu.selectedIndex = 0;
    menu.dispatchEvent(new dom.window.Event('change'));
    expect(first.hidden).toBe(false);
    expect(first.querySelector('input').value).toBe('edited');
    previous.click();
    expect(menu.value).toBe('Detailed');
  } finally {
    dom.window.close();
  }
});
