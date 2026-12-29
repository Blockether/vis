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
