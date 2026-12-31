import { browserScript } from './browser-script.ts';
import { JSDOM } from 'jsdom';
import { expect, it, vi } from 'vitest';

const script = browserScript();

function page(html) {
  const { window } = new JSDOM(html, { runScripts: 'outside-only', pretendToBeVisual: true, url: 'https://demo.test' });
  window.HTMLElement.prototype.getClientRects = () => [{}];
  window.HTMLElement.prototype.getBoundingClientRect = () => new window.DOMRect(0, 0, 50, 25);
  window.HTMLElement.prototype.scrollIntoView = () => {};
  // Desktop evaluates the script again for each command in the same child view.
  function run(command, done) {
    window.eval(`(() => { const run = ${script}; return run; })()`)(command, (ok, text) => done({ ok, text }));
  }
  function call(command) {
    let result;
    run(command, reply => { result = reply; });
    return result;
  }
  const wait = text => new Promise(resolve => run({ kind: 'wait', text }, resolve));
  const snapshot = () => new Promise(resolve => run({ kind: 'snapshot' }, resolve));
  return { window, call, wait, snapshot, document: window.document, evaluate: expression => new Promise(resolve => run({ kind: 'evaluate', expression }, resolve)) };
}

it('reads controls without field values and sends input to the live document', () => {
  const { window, call, document } = page(`
    <input placeholder="City" value="earlier">
    <input type="password" placeholder="Password" value="private">
    <input autocomplete="one-time-code" placeholder="Code">
    <button aria-label="Send"></button>
    <button hidden aria-label="Unseen"></button>
  `);
  const snapshot = call({ kind: 'snapshot' });
  expect(snapshot.text).toContain('City');
  expect(snapshot.text).not.toMatch(/earlier|private|Password|Code|Unseen/);
  const [field, button] = [...snapshot.text.matchAll(/\[([a-z0-9-]+)\]/g)].map(match => match[1]);
  const input = document.querySelector('input');
  let value;
  input.addEventListener('input', () => { value = input.value; });
  expect(call({ kind: 'fill', ref: field, text: 'Poznań' }).ok).toBe(true);
  expect(value).toBe('Poznań');
  input.type = 'password';
  expect(call({ kind: 'fill', ref: field, text: 'other' }).ok).toBe(false);
  const send = document.querySelector('button');
  let clicks = 0;
  send.onclick = () => clicks++;
  expect(call({ kind: 'click', ref: button }).ok).toBe(true);
  send.replaceWith(send.cloneNode(true));
  expect(call({ kind: 'click', ref: button }).ok).toBe(false);
  expect(clicks).toBe(1);
  window.close();
});

it('keeps references across reads and rejects them after label, document or route changes', () => {
  const { window, call, document } = page('<button aria-label="Next"></button>');
  const read = () => call({ kind: 'snapshot' }).text.match(/\[([a-z0-9-]+)\]/)[1];
  const click = ref => call({ kind: 'click', ref }).ok;
  const first = read();
  const second = read();
  expect(second).toBe(first);
  expect(click(first)).toBe(true);
  const other = page('<button aria-label="Next"></button>');
  other.call({ kind: 'snapshot' });
  expect(other.call({ kind: 'click', ref: first }).ok).toBe(false);
  other.window.close();
  document.querySelector('button').setAttribute('aria-label', 'Remove');
  expect(click(second)).toBe(false);
  const third = read();
  window.history.pushState(null, '', '/changed');
  expect(click(third)).toBe(false);
  window.close();
});

it('searches beyond the bounded snapshot, including labels, without exposing field values', () => {
  const { call, window } = page(`
    <button>First</button>
    ${Array.from({ length: 220 }, (_, n) => `<p>Long content here ${n}</p>`).join('')}
    <input type="text" aria-label="Miasto" value="Łódź">
    <button hidden>Save order</button>
    <button>Save order</button>
    <button>Send</button>
  `);
  const first = call({ kind: 'snapshot' });
  expect(first.text.length).toBeLessThanOrEqual(8192);
  expect(first.text).toContain('truncated');
  expect(first.text).toContain('Save order');
  expect(first.text).not.toContain('Long content here 219');
  expect(call({ kind: 'find', text: 'here 219' }).text).toContain('Long content here 219');
  const found = call({ kind: 'find', text: 'save ORDER' });
  expect(found.ok).toBe(true);
  expect(found.text.split('\n')).toHaveLength(1);
  expect(found.text).toMatch(/\[.+\] button Save order/);
  expect(call({ kind: 'find', text: 'Miasto' }).text).toContain('Miasto');
  expect(call({ kind: 'find', text: 'Łódź' }).text).not.toContain('Łódź');
  expect(call({ kind: 'click', ref: first.text.match(/\[([^\]]+)\]/)[1] }).ok).toBe(true);
  expect(call({ kind: 'find', text: '  ' }).ok).toBe(false);
  window.close();
});

it('retains task instructions and resolves clickable leaves without duplicating parent controls', () => {
  const { window, call, document } = page(`
    <div>Enter "<span>City</span>" into the field.</div>
    <p>Click <span style="cursor:pointer">Map</span> to continue</p>
    <span id="event">Clear</span><h3 role="tab" aria-selected="true" aria-label="Details">A</h3>
    <button><span style="cursor:pointer">Save</span></button>
    <li role="tab"><a href="#details" role="presentation">Tab #1</a></li>
    <h3 role="tab"><button>Submit</button></h3>
  `);
  const click = vi.fn();
  document.querySelector('#event').onclick = click;
  document.querySelector('p span').addEventListener('click', click);
  const snapshot = call({ kind: 'snapshot' }).text;
  expect(snapshot).toContain('Enter "City" into the field.');
  expect(snapshot).toContain('tab Details selected');
  expect(snapshot.match(/Save/g)).toHaveLength(1);
  expect(snapshot.match(/Tab #1/g)).toHaveLength(1);
  expect(snapshot).toContain('link Tab #1');
  expect(snapshot.match(/Submit/g)).toHaveLength(1);
  expect(snapshot).toContain('button Submit');
  for (const name of ['Map', 'Clear']) {
    const ref = snapshot.split('\n').find(row => row.includes('button ' + name)).match(/\[([^\]]+)\]/)[1];
    expect(call({ kind: 'click', ref }).ok).toBe(true);
  }
  expect(click).toHaveBeenCalledTimes(2);
  window.close();
});

it('keeps distinct controls, collapses duplicate text and names fields from their accessible labels', () => {
  const { call, window, document } = page(`
    <h1>Delivery</h1><p>Choose city</p><p>Choose city</p>
    <span id="label">City</span><span id="hint">name</span>
    <input aria-labelledby="label hint" placeholder="Type here" value="Gdańsk">
    <label>Postcode <input placeholder="00-000" readonly></label>
    <input type="submit" value="Order"><button>Order</button>
    <a href="/info">More</a><button aria-pressed="true" aria-expanded="false">Details</button>
    <span id="private">One time code</span><input aria-labelledby="private" placeholder="Unsafe">
  `);
  const snapshot = () => call({ kind: 'snapshot' }).text;
  const first = snapshot();
  expect(first.match(/Choose city/g)).toHaveLength(1);
  expect(first.match(/\[e[a-z0-9]{1,12}\] button Order/g)).toHaveLength(2);
  expect(first).toContain('textbox City name filled');
  expect(first).toContain('textbox Postcode readonly');
  expect(first).toContain('link More');
  expect(first).toMatch(/button Details.*pressed.*collapsed/);
  expect(first).not.toMatch(/Gdańsk|Unsafe/);
  const input = document.querySelector('input');
  input.value = '';
  expect(snapshot()).not.toContain('filled');
  expect(call({ kind: 'find', text: 'City name' }).text).toContain('textbox City name');
  document.querySelector('#hint').textContent = 'code';
  expect(call({ kind: 'find', text: 'City name' }).text).toBe('No visible matches.');
  expect(call({ kind: 'find', text: 'City code' }).text).toContain('textbox City code');
  window.close();
});

it('tracks native and ARIA checkboxes, manual edits and virtualized controls without leaking values', () => {
  const { call, window, document } = page(`
    <label><input type="checkbox" value="internal">Ship now</label>
    <div role="switch" aria-checked="true" tabindex="0">Lights</div>
    <div role="radio" aria-checked="false" tabindex="0">Train</div>
  `);
  const snapshot = () => call({ kind: 'snapshot' }).text;
  const first = snapshot();
  expect(first).toContain('checkbox Ship now unchecked');
  expect(first).toContain('switch Lights checked');
  expect(first).toContain('radio Train unchecked');
  expect(first).not.toContain('internal');
  const ref = first.match(/\[([^\]]+)\] checkbox/)[1];
  const input = document.querySelector('input');
  expect(call({ kind: 'click', ref }).ok).toBe(true);
  expect(input.checked).toBe(true);
  expect(snapshot()).toContain(`[${ref}] checkbox Ship now checked`);
  expect(call({ kind: 'press', key: 'Space' }).ok).toBe(true);
  expect(input.checked).toBe(false);
  input.indeterminate = true;
  expect(snapshot()).toContain('Ship now mixed');
  input.name = 'different';
  expect(call({ kind: 'click', ref }).ok).toBe(false);
  window.close();
});

it('reads fresh geometry and visibility across cached reads, style changes and synchronous DOM replacement', async () => {
  const { window, call, document, snapshot } = page('<div><button>Choose</button></div>');
  const find = () => call({ kind: 'find', text: 'choose' }).text;
  const button = document.querySelector('button');
  const original = find();
  const ref = original.match(/\[([^\]]+)\]/)[1];
  expect(find()).toBe(original);
  let y = 0;
  button.getBoundingClientRect = () => new window.DOMRect(0, y, 80, 20);
  expect((await snapshot()).text).toBe(original);
  y = 3000;
  expect((await snapshot()).text).not.toContain('Choose');
  expect(find()).toBe(original);
  y = 0;
  button.parentElement.style.opacity = '0';
  expect(find()).not.toContain('Choose');
  expect(call({ kind: 'click', ref }).ok).toBe(false);
  button.parentElement.style.opacity = '1';
  button.replaceWith(button.cloneNode(true));
  expect(find()).toContain('Choose');
  expect(find()).not.toContain(ref);
  expect(call({ kind: 'click', ref }).ok).toBe(false);
  document.body.innerHTML = '<div role="button">Choose new</div>';
  expect(find()).toContain('button Choose new');
  window.close();
});

it('retries an empty snapshot briefly while a page mounts and answers synchronously once ready', async () => {
  const { window, document, call, snapshot } = page('<main></main>');
  const mounting = snapshot();
  window.setTimeout(() => { document.querySelector('main').innerHTML = '<button>Open</button>'; }, 60);
  const ready = await mounting;
  expect(ready.ok).toBe(true);
  expect(ready.text).toContain('button Open');
  expect(call({ kind: 'snapshot' })).toEqual(ready);
  document.body.replaceChildren();
  const cancelled = snapshot();
  call({ kind: 'detach' });
  expect((await cancelled).ok).toBe(false);
  window.close();
});

it('ends an empty snapshot without waiting for the full text timeout', async () => {
  const { window, snapshot } = page('<main></main>');
  const result = await snapshot();
  expect(result).toEqual({ ok: true, text: 'No readable elements on the page yet.' });
  window.close();
}, 1500);

it('checks only hidden matches when a stylesheet changes without an event or mutation', async () => {
  const { window, wait, document } = page('<button>Later</button><button>Other</button>');
  await new Promise(resolve => window.addEventListener('load', resolve, { once: true }));
  const [later, other] = document.querySelectorAll('button');
  let visible = false;
  later.getBoundingClientRect = () => new window.DOMRect(0, 0, visible ? 50 : 0, 20);
  const unrelated = vi.spyOn(other, 'getBoundingClientRect');
  const pending = wait('Later');
  window.setTimeout(() => { visible = true; }, 280);
  expect((await pending).text).toContain('button Later');
  expect(unrelated).not.toHaveBeenCalled();
  window.close();
}, 2000);

it('respects cancelled field edits and refuses controls hidden by a focus handler', () => {
  const { window, call, document } = page('<input placeholder="Name"><button>Save</button>');
  const [field, save] = [...call({ kind: 'snapshot' }).text.matchAll(/\[([^\]]+)\]/g)].map(match => match[1]);
  const input = document.querySelector('input');
  input.onbeforeinput = event => event.preventDefault();
  expect(call({ kind: 'fill', ref: field, text: 'Jan' }).ok).toBe(false);
  expect(input.value).toBe('');
  const button = document.querySelector('button');
  button.onfocus = () => { button.hidden = true; };
  button.onclick = vi.fn();
  expect(call({ kind: 'click', ref: save }).ok).toBe(false);
  expect(button.onclick).not.toHaveBeenCalled();
  window.close();
});

it('invalidates a repeated action in a reused row without exposing user input', () => {
  const { window, call, document } = page(`
    <table><tr><td>First</td><td><button>Delete</button></td></tr></table>
    <li data-id="one"><input placeholder="City"><button>Edit</button></li>
  `);
  const ref = text => call({ kind: 'find', text }).text.match(/\[([^\]]+)\]/)[1];
  const remove = ref('Delete');
  const edit = ref('Edit');
  document.querySelector('input').value = 'Manual entry';
  expect(ref('Edit')).toBe(edit);
  document.querySelector('li').dataset.id = 'two';
  document.querySelector('td').textContent = 'Second';
  expect(call({ kind: 'click', ref: remove }).ok).toBe(false);
  expect(call({ kind: 'click', ref: edit }).ok).toBe(false);
  expect(ref('Delete')).not.toBe(remove);
  window.close();
});

it('reports disabled and selected states without exporting form values or disabled refs', () => {
  const { window, call, document } = page(`
    <label>Country <select><option>Secret A</option><option>Secret B</option></select></label>
    <button disabled>Proceed</button>
    <textarea id="private" hidden>Secret C</textarea><button aria-labelledby="private">Send</button>
  `);
  const snapshot = () => call({ kind: 'snapshot' }).text;
  const first = snapshot();
  expect(first).toContain('combobox Country selected 1/2');
  expect(first).toMatch(/^button Proceed disabled$/m);
  expect(first).not.toContain('Secret');
  document.querySelector('select').selectedIndex = 1;
  expect(snapshot()).toContain('combobox Country selected 2/2');
  window.close();
});

it('presses only supported keys on the page and respects preventDefault', () => {
  const { call, window, document } = page('<input placeholder="City"><button>Go</button><input type="password">');
  const [field] = call({ kind: 'snapshot' }).text.match(/\[([a-z0-9-]+)\]/).slice(1);
  call({ kind: 'fill', ref: field, text: 'Gdańsk' });
  const button = document.querySelector('button');
  const clicks = vi.fn();
  button.onclick = clicks;
  expect(call({ kind: 'press', key: 'Tab' }).ok).toBe(true);
  expect(document.activeElement).toBe(button);
  button.onkeydown = event => event.preventDefault();
  call({ kind: 'press', key: 'Enter' });
  expect(clicks).not.toHaveBeenCalled();
  button.onkeydown = null;
  call({ kind: 'press', key: 'Enter' });
  expect(clicks).toHaveBeenCalledTimes(1);
  expect(call({ kind: 'press', key: 'Meta+V' }).ok).toBe(false);
  document.querySelector('input[type="password"]').focus();
  expect(call({ kind: 'press', key: 'Enter' }).ok).toBe(false);
  window.close();
});

it('scrolls in a validated direction and waits for visible content', async () => {
  const { call, wait, window, document } = page('<div hidden>Done</div>');
  window.scrollBy = vi.fn();
  expect(call({ kind: 'scroll', direction: 'down' }).ok).toBe(true);
  expect(window.scrollBy).toHaveBeenCalledWith(0, expect.any(Number));
  expect(window.scrollBy.mock.calls[0][1]).toBeGreaterThan(0);
  expect(call({ kind: 'scroll', direction: 'other' }).ok).toBe(false);
  const pending = wait('done');
  document.querySelector('div').hidden = false;
  expect((await pending).ok).toBe(true);
  const cancelled = wait('delayed');
  call({ kind: 'detach' });
  expect((await cancelled).ok).toBe(false);
  window.close();
});

it('wait returns a usable ref after body replacement and stops listening after success', async () => {
  const { call, wait, window, document } = page('<div>Loading</div>');
  const pending = wait('continue');
  const replacement = document.createElement('body');
  replacement.innerHTML = '<button>Continue</button>';
  document.body.replaceWith(replacement);
  const result = await pending;
  expect(result.ok).toBe(true);
  expect(result.text).toMatch(/^\[e\d{12}\] button Continue$/);
  const click = vi.fn();
  document.querySelector('button').onclick = click;
  const ref = result.text.match(/\[([^\]]+)\]/)[1];
  expect(call({ kind: 'click', ref }).ok).toBe(true);
  expect(click).toHaveBeenCalledOnce();
  const measure = vi.spyOn(document.querySelector('button'), 'getBoundingClientRect');
  document.dispatchEvent(new window.Event('transitionend'));
  await new Promise(resolve => setTimeout(resolve, 70));
  expect(measure).not.toHaveBeenCalled();
  window.close();
});

it('wakes on CSS visibility changes without polling a quiet page', async () => {
  const { wait, window, document } = page('<button>Later</button>');
  await new Promise(resolve => window.addEventListener('load', resolve, { once: true }));
  const button = document.querySelector('button');
  let visible = false;
  const measure = vi.fn(() => new window.DOMRect(0, 0, visible ? 50 : 0, 20));
  button.getBoundingClientRect = measure;
  const pending = wait('Later');
  await new Promise(resolve => setTimeout(resolve, 110));
  expect(measure).toHaveBeenCalledOnce();
  visible = true;
  button.dispatchEvent(new window.Event('animationend', { bubbles: true }));
  expect((await pending).text).toContain('button Later');
  expect(measure).toHaveBeenCalledTimes(2);
  window.close();
});

it('preserves direct instructions once and uses numeric refs even on a dense form', () => {
  const { call, window } = page(`
    <div>Write "<span>Denmark</span>" here</div>
    <p>Then press <button>Submit</button></p>
    ${'<button>Order</button>'.repeat(80)}
  `);
  const snapshot = call({ kind: 'snapshot' }).text;
  expect(snapshot.match(/Denmark/g)).toHaveLength(1);
  expect(snapshot).toContain('Then press');
  expect(snapshot).toContain('button Submit');
  const ids = snapshot.match(/\[e\d{12}\]/g);
  expect(new Set(ids).size).toBe(81);
  expect(call({ kind: 'snapshot' }).text).toBe(snapshot);
  window.close();
});

it('reports counts and resource timings without URLs, response data or JS errors', () => {
  const { window, call } = page('<p>Hello</p>');
  window.performance.getEntriesByType = () => [{
    name: 'https://example.test/secret.jpg?auth=hidden', initiatorType: 'img', duration: 9,
    responseStatus: 200, transferSize: 345, responseStart: 2, responseEnd: 10, startTime: 1,
  }];
  call({ kind: 'snapshot' });
  window.dispatchEvent(new window.ErrorEvent('error', { message: 'private' }));
  window.dispatchEvent(new window.Event('unhandledrejection'));
  const errors = call({ kind: 'console' });
  expect(errors.ok).toBe(true);
  expect(JSON.parse(errors.text)).toMatchObject({ errors: 1, unhandledRejections: 1 });
  const resources = call({ kind: 'network.list' });
  const [entry] = JSON.parse(resources.text);
  const detail = call({ kind: 'network.get', id: entry.id });
  expect(JSON.parse(detail.text)).toMatchObject({ id: entry.id, durationMs: 9, status: 200 });
  expect([errors, resources, detail].map(r => r.text).join('')).not.toMatch(/secret|hidden|private/);
  call({ kind: 'detach' });
  expect(call({ kind: 'network.get', id: entry.id }).ok).toBe(false);
  window.close();
});

it('measures activity within this document and checks heap support', () => {
  const { window, call, document } = page('<button>Start</button>');
  expect(call({ kind: 'trace.analyze' }).ok).toBe(false);
  expect(call({ kind: 'trace.start' }).ok).toBe(true);
  document.querySelector('button').click();
  expect(call({ kind: 'trace.stop' }).ok).toBe(true);
  expect(JSON.parse(call({ kind: 'trace.analyze' }).text)).toMatchObject({ clicks: 1 });
  expect(JSON.parse(call({ kind: 'heap.snapshot' }).text)).toMatchObject({ jsHeapAvailable: false });
  window.performance.memory = { usedJSHeapSize: 150, totalJSHeapSize: 250, jsHeapSizeLimit: 300 };
  expect(JSON.parse(call({ kind: 'heap.snapshot' }).text)).toMatchObject({ usedJSHeapSize: 150 });
  window.close();
});

function cooperatingPage(html) {
  const instance = page(html);
  const { window, document } = instance;
  const parent = { postMessage: vi.fn() };
  Object.defineProperty(window, 'parent', { value: parent });
  const tag = document.createElement('script');
  tag.dataset.visParent = 'https://owner.test';
  Object.defineProperty(document, 'currentScript', { value: tag, configurable: true });
  window.eval(script);
  Object.defineProperty(document, 'currentScript', { value: null });
  function offer(source, origin) {
    const port = { postMessage: vi.fn(), close: vi.fn() };
    window.dispatchEvent(Object.assign(new window.Event('message'), {
      source, origin, data: { kind: 'vis.browser' }, ports: [port],
    }));
    return port;
  }
  const connect = () => {
    const port = offer(parent, 'https://owner.test');
    let serial = 0;
    return (text, backwards = false) => {
      const id = String(++serial);
      port.onmessage({ data: { id, command: { kind: 'find-in-page', text, backwards } } });
      const [reply] = port.postMessage.mock.lastCall;
      expect(reply).toMatchObject({ kind: 'browser', id, ok: true });
      return JSON.parse(reply.text);
    };
  };
  return { ...instance, parent, offer, connect };
}

it('sends the title and resolved icon only to the configured parent when the document is ready', () => {
  const { parent, window } = cooperatingPage('<title>News</title><link rel="shortcut icon" href="/news.png">');
  window.dispatchEvent(new window.Event('DOMContentLoaded'));
  expect(parent.postMessage).toHaveBeenCalledOnce();
  expect(parent.postMessage).toHaveBeenCalledWith({
    kind: 'vis.history', url: 'https://demo.test/', title: 'News', icon: 'https://demo.test/news.png',
  }, 'https://owner.test');
  window.close();
});

it('accepts a cooperating frame port only from its configured parent', () => {
  const { parent, offer, window } = cooperatingPage('<button aria-label="Next"></button>');
  expect(offer(parent, 'https://other.test').onmessage).toBeUndefined();
  expect(offer({}, 'https://owner.test').onmessage).toBeUndefined();
  const port = offer(parent, 'https://owner.test');
  port.onmessage({ data: { id: 'one', command: { kind: 'snapshot' } } });
  expect(port.postMessage).toHaveBeenCalledWith({
    id: 'one', kind: 'browser', ok: true, text: expect.stringContaining('Next'),
  });
  port.onmessage({ data: { id: 'js', command: { kind: 'evaluate', expression: '1' } } });
  expect(port.postMessage).toHaveBeenLastCalledWith({
    id: 'js', kind: 'browser', ok: false, text: expect.stringContaining('data-vis-evaluate'),
  });
  port.onmessage({ data: { id: 'two', command: { kind: 'detach' } } });
  expect(port.close).toHaveBeenCalledOnce();
  window.close();
});

it('cycles visible page matches independently of agent find and clears on close', () => {
  const { window, document, call, connect } = cooperatingPage(`
    <p>First marker</p><p style="display:none">marker</p><p hidden>marker</p>
    <p>Next mar<strong>ker</strong></p><p style="opacity:0">marker</p>
    <textarea>marker</textarea><input type="password" value="marker">
    <script>const text = "marker";</script><p>Last MARKER</p>
  `);
  const body = document.body.innerHTML;
  const find = connect();
  expect(call({ kind: 'find-in-page', text: 'marker', backwards: false }).ok).toBe(false);
  expect(find('marker')).toEqual({ found: true, current: 1, total: 3 });
  expect(window.getSelection().toString()).toBe('marker');
  expect(call({ kind: 'find', text: 'marker' }).text).toContain('First marker');
  expect(find('marker')).toEqual({ found: true, current: 2, total: 3 });
  expect(window.getSelection().toString()).toBe('marker');
  expect(find('marker', true).current).toBe(1);
  expect(find('marker', true).current).toBe(3);
  expect(window.getSelection().toString()).toBe('MARKER');
  expect(find('marker').current).toBe(1);
  expect(find('')).toEqual({ found: false, current: 0, total: 0 });
  expect(window.getSelection().rangeCount).toBe(0);
  expect(find('marker', true).current).toBe(3);
  expect(find('nothing')).toEqual({ found: false, current: 0, total: 0 });
  expect(window.getSelection().rangeCount).toBe(0);
  expect(document.body.innerHTML).toBe(body);
  window.close();
});

it('matches literal Unicode text across inline markup and refreshes after edits', () => {
  const { window, document, connect } = cooperatingPage('<p>Łódź [a.b] <b>next</b></p><p>ŁÓDŹ [axb]</p>');
  const find = connect();
  expect(find('łódź [a.b] next')).toEqual({ found: true, current: 1, total: 1 });
  expect(window.getSelection().toString()).toBe('Łódź [a.b] next');
  expect(find('nextŁÓDŹ').found).toBe(false);
  expect(find('łódź').total).toBe(2);
  document.querySelector('p').remove();
  expect(find('łódź')).toEqual({ found: true, current: 1, total: 1 });
  connect();
  expect(window.getSelection().rangeCount).toBe(0);
  window.close();
});

it('leaves a manual text selection intact when clearing the search', () => {
  const { window, document, connect } = cooperatingPage('<p>First</p><p>Mine</p>');
  const find = connect();
  find('First');
  const manual = document.createRange();
  manual.selectNodeContents(document.querySelectorAll('p')[1]);
  const selection = window.getSelection();
  selection.removeAllRanges();
  selection.addRange(manual);
  find('');
  expect(selection.toString()).toBe('Mine');
  window.close();
});

it('skips collapsed text and leaves already visible matches in place', () => {
  const { window, document, connect } = cooperatingPage(`
    <details><summary>Visible result</summary><p>Hidden result</p></details>
    <p style="content-visibility:hidden">Hidden result</p>
    <p>Other result</p>
  `);
  const find = connect();
  const reveal = vi.spyOn(window.HTMLElement.prototype, 'scrollIntoView');
  window.Range.prototype.getBoundingClientRect = () => new window.DOMRect(30, 40, 100, 20);
  expect(find('result')).toEqual({ found: true, current: 1, total: 2 });
  expect(reveal).not.toHaveBeenCalledWith(expect.objectContaining({ block: 'center' }));
  document.querySelector('details').open = true;
  expect(find('result')).toEqual({ found: true, current: 2, total: 3 });
  window.close();
});

it('limits the snapshot to the viewport while find can reach a control below the fold', () => {
  const { window, call, document } = page('<button>Start</button><button>Finish</button>');
  document.querySelectorAll('button')[1].getBoundingClientRect = () => new window.DOMRect(0, 4000, 50, 25);
  expect(call({ kind: 'snapshot' }).text).not.toContain('Finish');
  expect(call({ kind: 'find', text: 'finish' }).text).toContain('Finish');
  window.close();
});

it('edits the selection with Backspace, but honors a cancelled beforeinput', () => {
  const { window, call, document } = page('<input type="text" placeholder="City">');
  const input = document.querySelector('input');
  const ref = call({ kind: 'snapshot' }).text.match(/\[([a-z0-9-]+)\]/)[1];
  call({ kind: 'fill', ref, text: 'Gdańsk' });
  input.setSelectionRange(3, 5);
  call({ kind: 'press', key: 'Backspace' });
  expect(input.value).toBe('Gdak');
  input.addEventListener('beforeinput', event => event.preventDefault());
  call({ kind: 'press', key: 'Backspace' });
  expect(input.value).toBe('Gdak');
  window.close();
});

it('evaluates a DOM expression or an async body exactly once in the attached document', async () => {
  const { window, document, call, evaluate } = page('<h1>Receipt</h1>');
  expect(await evaluate('1')).toMatchObject({ ok: false, text: expect.stringMatching(/snapshot/i) });
  call({ kind: 'snapshot' });
  expect(await evaluate('({title: document.querySelector("h1").textContent, n: 6 * 7})'))
    .toEqual({ ok: true, text: '{"title":"Receipt","n":42}' });
  expect(await evaluate('const x = await Promise.resolve(7); return x * 2')).toEqual({ ok: true, text: '14' });
  expect(await evaluate('await Promise.resolve("hello")')).toEqual({ ok: true, text: '"hello"' });
  expect(await evaluate('document.body.dataset.calls = (document.body.dataset.calls || "") + "x"; throw new SyntaxError("private")'))
    .toEqual({ ok: false, text: expect.not.stringContaining('private') });
  expect(document.body.dataset.calls).toBe('x');
  expect(await evaluate('document.title = "Updated";')).toEqual({ ok: true, text: 'null' });
  expect(document.title).toBe('Updated');
  window.history.pushState(null, '', '/new');
  expect((await evaluate('document.title')).ok).toBe(false);
  window.close();
});

it('rejects invalid results and abandons pending evaluation on detach', async () => {
  const { window, evaluate, call } = page('<h1>Page</h1>');
  call({ kind: 'snapshot' });
  expect((await evaluate('Array(4095).fill(0)')).text).toHaveLength(8191);
  expect((await evaluate('"a".repeat(8190)')).text).toHaveLength(8192);
  for (const expression of ['Array(2048).fill("a".repeat(4096))', '1n', 'document.body', '"a".repeat(9000)', 'let x = {}; x.x = x; return x',
    'return (', 'Promise.reject(new Error("not for output"))', ' ', 'a'.repeat(4097)]) {
    expect(await evaluate(expression)).toMatchObject({ ok: false, text: expect.not.stringContaining('not for output') });
  }
  const pending = evaluate('new Promise(() => {})');
  call({ kind: 'detach' });
  expect((await pending).ok).toBe(false);
  expect((await evaluate('1')).ok).toBe(false);
  window.close();
});

it('accepts annotation requests only from the configured parent and removes the picker on close', () => {
  const { parent, window } = cooperatingPage('<button>Save</button>');
  const port = { postMessage: vi.fn(), close: vi.fn() };
  const offer = origin => window.dispatchEvent(Object.assign(new window.Event('message'), {
    source: parent, origin, data: { kind: 'vis.annotate' }, ports: [port],
  }));
  offer('https://other.test');
  expect(port.postMessage).not.toHaveBeenCalled();
  offer('https://owner.test');
  expect(port.postMessage).toHaveBeenCalledWith({ kind: 'ready' });
  port.onmessage({ data: { active: true, pins: [] } });
  expect(window.document.querySelector('vis-pick')).not.toBeNull();
  port.onmessage({ data: { active: false } });
  expect(window.document.querySelector('vis-pick')).toBeNull();
  window.close();
});
