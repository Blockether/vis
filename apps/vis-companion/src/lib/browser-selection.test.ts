// @vitest-environment jsdom
// The desktop host evaluates this file as text in the open page, so the text is under test.
import script from '../../native/desktop/browser_selection.js?raw';
import { afterEach, beforeEach, expect, it, vi } from 'vitest';

type Listen = typeof window.addEventListener;
type Host = {
  __visCancelPick?: () => void;
  location: { href: string };
  addEventListener: Listen;
  removeEventListener: Listen;
};

const START = 'https://example.test/';
let host: Host;
let live: Set<string>;
let under: Element | null;

const overlay = () => document.querySelector('vis-pick');
const run = () => { new Function('window', script)(host); };

/** Sends one input event to the overlay, as a browser does. Returns false when it was prevented. */
function send(type: string, x = 5, y = 5, button = 0) {
  const event = new MouseEvent(type, { bubbles: true, cancelable: true, clientX: x, clientY: y, button });
  return (overlay() ?? under ?? document.body).dispatchEvent(event);
}

function press(from: [number, number], to = from, button = 0) {
  send('pointerdown', ...from, button);
  send('mousedown', ...from, button);
  send('pointermove', ...to);
  send('pointerup', ...to, button);
  send('mouseup', ...to, button);
  send(button === 0 ? 'click' : 'auxclick', ...to, button);
}

function pick(selector: string) {
  under = document.querySelector(selector);
  press([5, 5]);
}

function sent() {
  const url = new URL(host.location.href);
  return {
    to: `${url.protocol}//${url.host}${url.pathname}`,
    label: url.searchParams.get('label'),
    path: url.searchParams.get('path'),
  };
}

function expectClean(before: string) {
  expect(document.documentElement.outerHTML).toBe(before);
  expect([...live]).toEqual([]);
  expect('__visCancelPick' in host).toBe(false);
}

beforeEach(() => {
  vi.useFakeTimers();
  vi.stubGlobal('CSS', { escape: (text: string) => text.replaceAll(':', '\\:') });
  live = new Set();
  under = null;
  // jsdom cannot navigate or replace `location`. This window records both sides of the boundary.
  host = {
    location: { href: START },
    addEventListener: ((type: string, fn: EventListener, options?: boolean) => {
      live.add(type);
      window.addEventListener(type, fn, options);
    }) as Listen,
    removeEventListener: ((type: string, fn: EventListener, options?: boolean) => {
      live.delete(type);
      window.removeEventListener(type, fn, options);
    }) as Listen,
  };
  // jsdom has no layout, so the test names the element below the pointer.
  document.elementsFromPoint = () =>
    [overlay(), under, document.body, document.documentElement].filter((el) => el !== null);
});

afterEach(() => {
  host.__visCancelPick?.();
  document.body.innerHTML = '';
  vi.useRealTimers();
  vi.unstubAllGlobals();
  Reflect.deleteProperty(document, 'elementsFromPoint');
});

it('sends nothing until the user picks', () => {
  document.body.innerHTML = '<button>Save</button>';
  run();
  under = document.querySelector('button');
  send('pointermove');
  vi.runAllTimers();
  expect(host.location.href).toBe(START);
  expect(overlay()).not.toBeNull();
});

it('highlights the element below the pointer', () => {
  document.body.innerHTML = '<button><b>Save</b></button>';
  const button = document.querySelector('button')!;
  button.getBoundingClientRect = () => new DOMRect(10, 20, 44, 30);
  run();
  under = document.querySelector('b');
  send('pointermove');
  const mark = overlay()!.firstElementChild as HTMLElement;
  expect([mark.style.left, mark.style.top, mark.style.width, mark.style.height])
    .toEqual(['10px', '20px', '44px', '30px']);
  under = null;
  send('pointermove');
  expect(mark.style.display).toBe('none');
});

it('reports a clicked element once and leaves the page as it was', () => {
  document.body.innerHTML = '<main id="a:b"><p>One</p><button><b>Save</b>\n all</button></main>';
  const before = document.documentElement.outerHTML;
  const clicked = vi.fn();
  document.addEventListener('click', clicked);
  run();
  pick('b');
  document.removeEventListener('click', clicked);
  expect(sent()).toEqual({
    to: 'vis-pick://selection/', label: 'Save all', path: 'main#a\\:b > button:nth-child(2)',
  });
  expect(clicked).not.toHaveBeenCalled();
  expectClean(before);
});

it('stays active when the click finds no element', () => {
  run();
  press([5, 5]);
  expect(host.location.href).toBe(START);
  expect(overlay()).not.toBeNull();
});

it('reports a dragged area in viewport coordinates, in any direction', () => {
  document.body.innerHTML = '<p>Text</p>';
  const before = document.documentElement.outerHTML;
  under = document.querySelector('p');
  run();
  press([110, 90], [10, 20]);
  // The click that follows the drag is still blocked.
  expect(overlay()).not.toBeNull();
  vi.runAllTimers();
  expect(sent()).toEqual({
    to: 'vis-pick://selection/', label: 'Area 100 × 70',
    path: `viewport(x=10, y=20, width=100, height=70) of ${innerWidth} × ${innerHeight}`,
  });
  expectClean(before);
});

it('keeps a dragged area inside the viewport', () => {
  run();
  press([30, 40], [-50, -60]);
  vi.runAllTimers();
  expect(sent().path).toContain('viewport(x=0, y=0, width=30, height=40)');
});

it('takes a small pointer movement as a click', () => {
  document.body.innerHTML = '<button>Save</button>';
  under = document.querySelector('button');
  run();
  press([10, 10], [12, 11]);
  expect(sent().label).toBe('Save');
});

it('blocks other buttons, menus and keyboard clicks without a report', () => {
  document.body.innerHTML = '<button>Save</button>';
  under = document.querySelector('button');
  run();
  press([5, 5], [5, 5], 2);
  expect(send('contextmenu')).toBe(false);
  const clicked = vi.fn();
  under!.addEventListener('click', clicked);
  (under as HTMLButtonElement).click();
  expect(clicked).not.toHaveBeenCalled();
  expect(host.location.href).toBe(START);
});

it('cancels with Escape, also during a drag, and hides the key from the page', () => {
  const before = document.documentElement.outerHTML;
  const keys = vi.fn();
  document.addEventListener('keydown', keys);
  run();
  send('pointerdown', 10, 10);
  send('pointermove', 90, 90);
  const escape = new KeyboardEvent('keydown', { key: 'Escape', bubbles: true, cancelable: true });
  document.body.dispatchEvent(escape);
  document.removeEventListener('keydown', keys);
  expect(host.location.href).toBe('vis-pick://cancel/');
  expect(escape.defaultPrevented).toBe(true);
  expect(keys).not.toHaveBeenCalled();
  expectClean(before);
});

it('cancels quietly for the host, also after a drag ended', () => {
  const before = document.documentElement.outerHTML;
  run();
  press([10, 10], [90, 90]);
  host.__visCancelPick?.();
  vi.runAllTimers();
  expect(host.location.href).toBe(START);
  expectClean(before);
});

it('starts again without a second overlay', () => {
  run();
  run();
  expect(document.querySelectorAll('vis-pick')).toHaveLength(1);
  expect(host.location.href).toBe(START);
});

it.each([
  ['an input', '<input value="secret">', 'input', 'input'],
  ['a named input', '<input placeholder="Card number" value="secret">', 'input', 'Card number'],
  ['a textarea', '<textarea>secret</textarea>', 'textarea', 'textarea'],
  ['a select', '<select><option>secret</option></select>', 'select', 'select'],
  ['an editor', '<div contenteditable="true"><p>secret</p></div>', 'p', 'p'],
  ['a form', '<form>Pay <textarea>secret</textarea><select><option>secret</option></select></form>', 'form', 'Pay'],
  ['hidden text', '<div>Shown<i style="display:none">secret</i><i style="visibility:hidden">secret</i></div>', 'div', 'Shown'],
])('sends no private text for %s', (_name, html, selector, label) => {
  document.body.innerHTML = html;
  run();
  pick(selector);
  expect(sent().label).toBe(label);
  expect(host.location.href).not.toContain('secret');
});

it('reads a form whose fields shadow DOM properties', () => {
  document.body.innerHTML = '<form title="Trip"><input name="title"><input name="id"><input name="children"></form>';
  run();
  pick('form');
  expect(sent()).toMatchObject({ label: 'Trip', path: 'form:nth-child(1)' });
});

it('limits the label and the path', () => {
  document.body.innerHTML = `<p id="${'x'.repeat(400)}">${'word '.repeat(100)}</p>`;
  run();
  pick('p');
  expect(sent().label).toHaveLength(80);
  expect(sent().path).toHaveLength(320);
});
