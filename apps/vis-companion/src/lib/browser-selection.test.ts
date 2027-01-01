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
const run = () => { new Function('window', `(${script})()`)(host); };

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
    to: 'vis-pick://selection/', label: 'Area',
    path: `viewport(x=10, y=20, width=100, height=70) of ${innerWidth} × ${innerHeight} page(10,20)`,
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

it('describes the highlighted node and sends bounded geometry without styles', () => {
  document.body.innerHTML = '<input id="user" value="secret" placeholder="Username" style="padding-left:12px;width:144px">';
  under = document.querySelector('input')!;
  under.getBoundingClientRect = () => new DOMRect(10, 20, 144, 30);
  run();
  send('pointermove');
  const label = overlay()!.querySelector('vis-pick-label')!;
  expect(label.textContent).toBe('input');
  expect(label.textContent).not.toContain('secret');
  press([30, 30]);
  const data = new URL(host.location.href).searchParams;
  expect(JSON.parse(data.get('rect')!)).toEqual({ x: 10, y: 20, width: 144, height: 30 });
  expect(data.has('styles')).toBe(false);
  expect(host.location.href).not.toContain('secret');
});

it('keeps an element selector when dragging inside one visible control', () => {
  document.body.innerHTML = '<button id="submit">Save</button>';
  under = document.querySelector('button')!;
  under.getBoundingClientRect = () => new DOMRect(10, 20, 144, 30);
  run();
  press([15, 25], [130, 48]);
  vi.runAllTimers();
  expect(sent()).toMatchObject({ label: 'Save', path: 'button#submit' });
});

it.each([true, false])('reopens the selected marker once after scrolling (click follows release: %s)', click => {
  document.body.innerHTML = '<button id="a">One</button><button id="b">Two</button>';
  const before = document.documentElement.outerHTML;
  let y = 90;
  under = document.querySelector('#b')!;
  under.getBoundingClientRect = () => new DOMRect(30, y, 80, 22);
  document.querySelector('#a')!.getBoundingClientRect = () => new DOMRect(30, 12, 80, 22);
  const emit = vi.fn();
  new Function('window', 'emit', `(${script})({currentPin:2,pins:[{index:1,path:"button#a"},{index:2,path:"button#b"}]},emit)`)(host, emit);
  const pins = overlay()!.querySelectorAll<HTMLElement>('vis-pick-pin');
  expect([...pins].map(pin => pin.textContent)).toEqual(['1', '2']);
  // A marker can sit over a different element from the one it describes.
  under = document.querySelector('#a');
  pins[1]!.dispatchEvent(new MouseEvent('pointermove', { bubbles: true, cancelable: true }));
  expect(overlay()!.querySelector('vis-pick-label')).toHaveTextContent(/^button$/);
  const top = parseFloat(pins[1]!.style.top);
  y -= 20;
  send('scroll');
  vi.advanceTimersByTime(20);
  expect(parseFloat(pins[1]!.style.top)).toBe(top - 20);
  expect(emit).toHaveBeenLastCalledWith({
    kind: 'position', path: 'button#b', rect: { x: 30, y: 70, width: 80, height: 22 },
  });
  emit.mockClear();
  pins[1]!.dispatchEvent(new MouseEvent('pointerdown', { bubbles: true, cancelable: true, clientX: 5, clientY: 5 }));
  send('pointerup');
  if (click) send('click');
  vi.advanceTimersByTime(1);
  expect(emit).toHaveBeenCalledExactlyOnceWith(expect.objectContaining({ kind: 'selection', pin: 2, path: 'button#b' }));
  expect(host.location.href).toBe(START);
  expectClean(before);
});

it('outlines the reviewed node without modifying the page', () => {
  document.body.innerHTML = '<div id="a" style="width: 10px !important">Hello</div>';
  const node = document.querySelector<HTMLElement>('#a')!;
  node.getBoundingClientRect = () => new DOMRect(10, 10, 50, 25);
  const emit = vi.fn();
  const options = { review: true, pins: [{ index: 1, path: 'div#a', changes: {
    width: '50px', fontWeight: '700', paddingTop: 'url(disallowed)', position: 'fixed', color: 'var(--unknown)',
  } }] };
  new Function('window', 'options', 'emit', `(${script})(options,emit)`)(host, options, emit);
  expect(node.style.width).toBe('10px');
  expect(node.style.fontWeight).toBe('');
  expect(node.style.position).toBe('');
  expect(node.style.color).toBe('');
  expect(node.style.paddingTop).toBe('');
  expect(overlay()!.querySelector<HTMLElement>('vis-pick-outline')!.style.width).toBe('50px');
  expect(send('click')).toBe(true);
  expect(emit).not.toHaveBeenCalled();
  host.__visCancelPick?.();
  expect(node.style.width).toBe('10px');
  expect(node.style.getPropertyPriority('width')).toBe('important');
  expect(node.style.fontWeight).toBe('');
});

it('accepts a touch release even when WebKit suppresses the following click', () => {
  document.body.innerHTML = '<button>Save</button>';
  under = document.querySelector('button');
  run();
  send('pointerdown');
  // Cancel the synthetic click before the overlay disappears on touch release.
  expect(send('touchstart')).toBe(false);
  const release = new MouseEvent('pointerup', { bubbles: true, cancelable: true, clientX: 5, clientY: 5 });
  Object.defineProperty(release, 'pointerType', { value: 'touch' });
  overlay()!.dispatchEvent(release);
  expect(sent().label).toBe('Save');
});

it('does not remove a replacement picker when a previous port closes', () => {
  const close = new Function('window', `return (${script})()`)(host);
  run();
  close();
  host.__visCancelPick?.();
  expect(overlay()).toBeNull();
});

it('picks the image itself inside a link and shows its HTML tag', () => {
  document.body.innerHTML = '<a href="/news" id="news"><img alt="Cover"></a>';
  run();
  under = document.querySelector('img');
  send('pointermove');
  expect(overlay()!.querySelector('vis-pick-label')).toHaveTextContent(/^img$/);
  press([5, 5]);
  expect(sent()).toMatchObject({ label: 'Cover', path: 'a#news > img:nth-child(1)' });
});

it('keeps independent markers while picking the next element', () => {
  document.body.innerHTML = '<button id="a">One</button><button id="b">Two</button><input id="c">';
  document.querySelector('#a')!.getBoundingClientRect = () => new DOMRect(30, 12, 80, 22);
  document.querySelector('#b')!.getBoundingClientRect = () => new DOMRect(30, 70, 90, 22);
  const emit = vi.fn();
  const options = { review: true, multiple: true, pins: [{ index: 3, path: '#a' }, { index: 4, path: '#b' }] };
  new Function('window', 'options', 'emit', `(${script})(options,emit)`)(host, options, emit);
  const pins = [...overlay()!.querySelectorAll<HTMLElement>('vis-pick-pin')];
  expect(pins.map(el => el.textContent)).toEqual(['3', '4']);
  expect(pins[0]!.style.backgroundColor).toBe(pins[0]!.style.borderColor);
  expect(parseInt(pins[0]!.style.height)).toBeGreaterThan(20);
  expect([...overlay()!.querySelectorAll<HTMLElement>('vis-pick-outline')].map(el => el.style.width))
    .toEqual(['80px', '90px']);
  pick('input');
  expect(emit).toHaveBeenCalledWith(expect.objectContaining({ kind: 'selection', path: 'input#c' }));
});

it('supports Escape while picking another element', () => {
  const emit = vi.fn();
  new Function('window', 'emit', `(${script})({ review: true, multiple: true }, emit)`)(host, emit);
  document.body.dispatchEvent(new KeyboardEvent('keydown', { key: 'Escape', bubbles: true }));
  expect(emit).toHaveBeenCalledWith({ kind: 'cancel' });
  expect(overlay()).toBeNull();
});

it('tracks layout shifts and never reuses stale screen coordinates for a missing element', () => {
  document.body.innerHTML = '<h2 id="story">Story</h2>';
  const story = document.querySelector('h2')!;
  let y = 44;
  story.getBoundingClientRect = () => new DOMRect(14, y, 100, 30);
  const rect = { x: 14, y, width: 100, height: 30 };
  const pins = [{ index: 1, path: 'h2#story', rect }, { index: 2, path: 'viewport(test)', rect }];
  new Function('window', 'pins', `(${script})({pins})`)(host, pins);
  const [storyBox, area] = overlay()!.querySelectorAll<HTMLElement>('vis-pick-outline');
  y += 86;
  vi.advanceTimersByTime(40);
  expect(storyBox!.style.top).toBe('130px');
  story.remove();
  send('scroll');
  expect(storyBox!.style.display).toBe('none');
  expect(area!.style.display).toBe('block');
});

it('keeps the selected story when another story is inserted before reopening the picker', () => {
  document.body.innerHTML = '<section><h2>Story</h2></section>';
  const story = document.querySelector('h2')!;
  story.getBoundingClientRect = () => new DOMRect(14, 122, 100, 30);
  run();
  pick('h2');
  const path = sent().path;
  story.insertAdjacentHTML('beforebegin', '<h2>New</h2>');
  new Function('window', 'path', `(${script})({pins:[{index:1,path}]})`)(host, path);
  expect(overlay()!.querySelector<HTMLElement>('vis-pick-outline')!.style.top).toBe('122px');
});

it('does not attach a restored marker to the first of several matching articles', () => {
  document.body.innerHTML = '<section><h2>A</h2></section><section><h2>B</h2></section>';
  document.querySelector('h2')!.getBoundingClientRect = () => new DOMRect(14, 122, 100, 30);
  new Function('window', `(${script})({pins:[{index:1,path:"h2:nth-child(1)"}]})`)(host);
  expect(overlay()!.querySelector<HTMLElement>('vis-pick-pin')!.style.display).toBe('none');
});

it('keeps a drawn rectangle inside a photo and scrolls its left marker with the page', () => {
  document.body.innerHTML = '<img alt="Cover">';
  under = document.querySelector('img')!;
  under.getBoundingClientRect = () => new DOMRect(0, 0, 500, 300);
  vi.stubGlobal('scrollY', 40);
  run();
  press([100, 110], [303, 204]);
  vi.runAllTimers();
  const path = sent().path;
  expect(path).toContain('viewport(x=100, y=110, width=203, height=94)');
  const pins = [{ index: 4, path, rect: { x: 100, y: 110, width: 203, height: 94 } }];
  new Function('window', 'pins', `(${script})({pins})`)(host, pins);
  const marker = overlay()!.querySelector<HTMLElement>('vis-pick-pin')!;
  expect(marker.style.left).toBe('88px');
  vi.stubGlobal('scrollY', 90);
  send('scroll');
  expect(marker.style.top).toBe('48px');
  expect(overlay()!.querySelector<HTMLElement>('vis-pick-outline')!.style.top).toBe('60px');
});

it('shows compact HTML targets without using visible content as the hover caption', () => {
  document.body.innerHTML = '<article><button class="primary wide">Save</button></article>';
  run();
  under = document.querySelector('button');
  send('pointermove');
  const label = overlay()!.querySelector<HTMLElement>('vis-pick-label')!;
  expect(label.textContent).toBe('button.primary');
  expect(label.style.maxWidth).toContain('320px');
  press([5, 5]);
  const data = new URL(host.location.href).searchParams;
  expect(data.get('target')).toBe('button.primary');
  expect(data.get('parent')).toBe('true');
  expect(data.get('label')).toBe('Save');
});

it('previews the active marker parent alongside all selected children, then picks it without a pin', () => {
  document.body.innerHTML = '<aside><i id="other"></i></aside><article class="card"><img id="image"></article>';
  const parent = document.querySelector('article')!;
  let width = 300;
  parent.getBoundingClientRect = () => new DOMRect(10, 20, width, 100);
  document.querySelector('#image')!.getBoundingClientRect = () => new DOMRect(22, 32, 90, 60);
  const emit = vi.fn();
  const options = { review: true, currentPin: 4, pins: [{ index: 4, path: '#image' }, { index: 1, path: '#other' }] };
  const install = new Function('window', 'options', 'emit', `(${script})(options, emit)`);
  install(host, { ...options, parentAction: 'preview' }, emit);
  const outline = overlay()!.querySelector<HTMLElement>('vis-pick-parent')!;
  expect(outline.style.width).toBe('300px');
  expect(overlay()!.querySelector<HTMLElement>('vis-pick-outline')!.style.width).toBe('90px');
  width = 280;
  vi.advanceTimersByTime(40);
  expect(outline.style.width).toBe('280px');
  expect(emit.mock.calls.every(([event]) => event.kind === 'position')).toBe(true);
  emit.mockClear();
  install(host, { ...options, parentAction: 'select' }, emit);
  expect(emit).toHaveBeenCalledExactlyOnceWith({
    kind: 'selection', label: 'article', path: 'article:nth-child(2)', target: 'article.card', parent: true,
    rect: { x: 10, y: 20, width: 280, height: 100 },
  });
  expect(overlay()).toBeNull();
});

it('ends parent selection at the body and never traverses an area', () => {
  document.body.innerHTML = '<button id="submit">Save</button>';
  const install = new Function('window', 'path', `(${script})({ review: true, currentPin: 1, parentAction: 'select', pins: [{ index: 1, path }] })`);
  install(host, '#submit');
  expect(sent().path).toBe('body');
  expect(new URL(host.location.href).searchParams.get('parent')).toBe('false');
  for (const path of ['body', 'viewport(test)', '#missing']) {
    host.location.href = START;
    install(host, path);
    expect(host.location.href).toBe(START);
  }
});
