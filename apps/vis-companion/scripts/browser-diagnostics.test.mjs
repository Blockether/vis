import { browserScript } from './browser-script.ts';
import { JSDOM } from 'jsdom';
import { afterEach, expect, it, vi } from 'vitest';

const source = browserScript();
let window;
function page() {
  ({ window } = new JSDOM('<main><button>Next</button></main>', {
    runScripts: 'outside-only', pretendToBeVisual: true, url: 'https://demo.test',
  }));
  window.HTMLElement.prototype.getBoundingClientRect = () => new window.DOMRect(0, 0, 50, 25);
  function run(kind, args) {
    let output;
    window.eval(source)({ kind, ...args }, (ok, text) => { output = { ok, text }; });
    expect(output.ok, output.text).toBe(true);
    return output.text;
  }
  return (kind, args) => {
    const text = run(kind, args);
    return ['snapshot', 'trace.start', 'trace.stop', 'detach'].includes(kind) ? text : JSON.parse(text);
  };
}

afterEach(() => window?.close());

function waitResource(filter) {
  return new Promise(resolve => window.eval(source)({ kind: 'network.wait', filter },
    (ok, text) => resolve({ ok, text })));
}

function request(initiatorType, extension, startTime) {
  return {
    entryType: 'resource', name: '/private.' + extension + '?key=secret.json', initiatorType,
    startTime, duration: 10, responseEnd: startTime + 10, transferSize: 400, responseStatus: 200,
  };
}

function observeRequests() {
  const diagnostics = page();
  const queued = [];
  let emit;
  window.performance.now = () => 50;
  window.performance.getEntriesByType = vi.fn(() => [request('fetch', 'json', 1)]);
  window.PerformanceObserver = class {
    static supportedEntryTypes = ['resource'];
    constructor(callback) { emit = entries => callback({ getEntries: () => entries }); }
    observe() {}
    takeRecords() { return queued.splice(0); }
    disconnect() {}
  };
  diagnostics('trace.start');
  return { diagnostics, emit, queued };
}

it('distinguishes initiators and suffixes without inferring a request type from the URL', () => {
  const diagnostics = page();
  window.performance.getEntriesByType = () => [
    request('beacon', 'json', 1), request('fetch', 'JSON', 2), request('fetch', 'js', 3),
    request('other', 'json', 4), request('private-initiator', 'hidden', 5),
  ];
  const list = filter => diagnostics('network.list', { filter });
  const rows = list();
  expect(rows.map(row => row.type)).toEqual(['beacon', 'fetch', 'fetch', 'other', 'other']);
  expect(list('fetch')).toEqual([rows[1], rows[2]]);
  expect(list('json')).toEqual([rows[0], rows[1], rows[3]]);
  expect(list('fetch.json')).toEqual([rows[1]]);
  expect(list('beacon')).toEqual([rows[0]]);
  expect(list('other')).toEqual([rows[3], rows[4]]);
  expect(list('beacon.js')).toEqual([]);
  expect(list('js')).toEqual([rows[2]]);
  expect(list('private')).toEqual([]);
  const detail = diagnostics('network.get', { id: rows[0].id });
  expect(detail).toMatchObject({ type: 'beacon', extension: 'json', startMs: 1 });
  expect(JSON.stringify({ rows, detail })).not.toMatch(/hidden|key|secret|private/);
});

it('waits for the first matching request started during the active trace without polling', async () => {
  const { diagnostics, emit, queued } = observeRequests();
  const waiting = waitResource('fetch.json');
  emit([request('fetch', 'json', 49), request('beacon', 'json', 51), request('fetch', 'mjs', 52)]);
  emit([request('fetch', 'JSON', 53), request('fetch', 'json', 54)]);
  const found = await waiting;
  expect(found.ok).toBe(true);
  const row = JSON.parse(found.text);
  expect(row).toMatchObject({ type: 'fetch', extension: 'json' });
  expect(diagnostics('network.get', { id: row.id }).startMs).toBe(53);
  expect(diagnostics('network.list', { filter: 'fetch.json' })).toContainEqual(row);
  expect(await waitResource('json')).toEqual({
    ok: true, text: JSON.stringify(diagnostics('network.list', { filter: 'beacon' })[0]),
  });
  queued.push(request('xmlhttprequest', 'json', 60));
  expect((await waitResource('xmlhttprequest')).ok).toBe(true);
  emit(Array.from({ length: 42 }, (_, i) => request('img', 'png', 70 + i)));
  expect(await waitResource('fetch.json')).toEqual(found);
  expect(window.performance.getEntriesByType).toHaveBeenCalledOnce();
  diagnostics('trace.stop');
  expect(diagnostics('network.get', { id: row.id }).startMs).toBe(53);
  expect(diagnostics('trace.analyze')).toMatchObject({
    resources: 47, countsByType: { beacon: 1, fetch: 3, xmlhttprequest: 1, img: 42 },
  });
  expect(JSON.stringify(row)).not.toMatch(/secret|private/);
});

it('cancels a resource wait on stop and detach and never matches an earlier trace', async () => {
  const { diagnostics, emit } = observeRequests();
  emit([request('fetch', 'json', 60)]);
  const stopped = waitResource('beacon');
  diagnostics('trace.stop');
  expect(await stopped).toMatchObject({ ok: false, text: expect.stringMatching(/stop/i) });
  expect(await waitResource('fetch')).toMatchObject({ ok: false, text: expect.stringMatching(/trace/i) });
  diagnostics('trace.start');
  const detached = waitResource('fetch');
  diagnostics('detach');
  expect(await detached).toMatchObject({ ok: false, text: expect.stringMatching(/stop/i) });
});

it('declines live waits when the engine can only read a timing snapshot', async () => {
  const diagnostics = page();
  // Keep the trace and the synthetic resource timings on the same clock.
  window.performance.now = () => 50;
  window.performance.getEntriesByType = () => [request('img', 'png', 1), request('fetch', 'json', 60)];
  diagnostics('trace.start');
  expect(await waitResource('fetch')).toMatchObject({ ok: false, text: expect.stringMatching(/unavailable/i) });
  window.performance.now = () => 80;
  diagnostics('trace.stop');
  expect(diagnostics('trace.analyze').countsByType).toEqual({ fetch: 1 });
});

it('keeps bounded error locations and omits page error text and script URLs', () => {
  const diagnostics = page();
  diagnostics('console');
  for (let i = 0; i < 50; i++) {
    window.dispatchEvent(new window.ErrorEvent('error', {
      message: 'do not share', filename: 'https://example.test/hidden', lineno: i, colno: 9, error: new window.TypeError(),
    }));
  }
  const logs = diagnostics('console');
  expect(logs.errors).toBe(50);
  expect(logs.entries.length).toBeLessThanOrEqual(24);
  expect(logs.entries.at(-1)).toMatchObject({ kind: 'TypeError', line: 49, column: 9 });
  expect(JSON.stringify(logs)).not.toMatch(/do not share|hidden|https/);
});

it('preserves network IDs on refresh and attributes time to connection, wait and download', () => {
  const diagnostics = page();
  const entry = {
    name: '/a.js?private=1', initiatorType: 'script', responseStatus: 200, startTime: 50, duration: 32, transferSize: 345,
    connectStart: 51, connectEnd: 57, requestStart: 59, responseStart: 72, responseEnd: 82,
  };
  window.performance.getEntriesByType = () => [{ ...entry }];
  const [row] = diagnostics('network.list');
  expect(diagnostics('network.list')[0].id).toBe(row.id);
  const details = diagnostics('network.get', { id: row.id });
  expect(details).toMatchObject({ connectionMs: 6, waitingMs: 13, downloadMs: 10 });
  expect(JSON.stringify(details)).not.toContain('private');
});

it('provides actual document metrics when WebKit has no JS memory API', () => {
  const diagnostics = page();
  expect(diagnostics('heap.snapshot')).toMatchObject({ jsHeapAvailable: false, elements: 5, frames: 0 });
});

it('distinguishes hidden resource statuses from successful responses', () => {
  const diagnostics = page();
  window.performance.now = () => 10;
  window.performance.getEntriesByType = () => [
    { startTime: 6, duration: 10, responseStatus: 500 },
    { startTime: 20, duration: 10, responseStatus: 200 },
    { startTime: 30, duration: 50, responseStatus: 0 },
    { startTime: 100, duration: 10 },
  ];
  diagnostics('trace.start');
  diagnostics('trace.stop');
  expect(diagnostics('trace.analyze')).toMatchObject({
    resources: 3, failedRequests: 0, unknownStatuses: 2, slowestResourceMs: 50,
  });
});

it('collects late requests once across repeated lists, timeline clearing and trace stop', () => {
  const diagnostics = page();
  const make = (startTime, responseStatus = 200) => ({
    entryType: 'resource', name: '/private.json?code=secret', initiatorType: 'fetch', responseStatus,
    startTime, duration: 30, responseEnd: startTime + 30, transferSize: 200,
  });
  let buffer = [make(10)];
  window.performance.getEntriesByType = () => buffer;
  window.performance.now = () => 50;
  const queued = [];
  let emit;
  const stop = vi.fn();
  window.PerformanceObserver = class {
    static supportedEntryTypes = ['resource'];
    constructor(callback) { emit = entries => callback({ getEntries: () => entries }); }
    observe() {}
    takeRecords() { return queued.splice(0); }
    disconnect() { stop(); }
  };
  diagnostics('snapshot');
  expect(emit).toBeTypeOf('function');
  buffer = [];
  emit([make(20)]);
  const before = diagnostics('network.list');
  expect(before).toHaveLength(2);
  diagnostics('trace.start');
  const late = make(60);
  buffer = [late];
  emit([late]);
  expect(diagnostics('network.list')).toHaveLength(3);
  expect(diagnostics('network.list')).toHaveLength(3);
  buffer = [];
  queued.push(make(80, 404));
  diagnostics('trace.stop');
  const rows = diagnostics('network.list');
  expect(rows).toHaveLength(4);
  expect(rows.slice(0, 2)).toEqual(before);
  expect(diagnostics('trace.analyze')).toMatchObject({
    resources: 2, failedRequests: 1, transferBytes: 400, slowestResourceMs: 30,
  });
  const details = diagnostics('network.get', { id: rows.at(-1).id });
  expect(details).toMatchObject({ status: 404, extension: 'json', startMs: 80 });
  expect(JSON.stringify({ rows, details })).not.toMatch(/private|secret/);
  emit(Array.from({ length: 60 }, (_, i) => make(100 + i)));
  expect(diagnostics('network.list')).toHaveLength(36);
  diagnostics('detach');
  expect(stop).toHaveBeenCalledOnce();
});
