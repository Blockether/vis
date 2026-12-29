import { browserScript } from './browser-script.ts';
import { JSDOM } from 'jsdom';
import { afterEach, expect, it } from 'vitest';

const source = browserScript();
let window;
function page() {
  ({ window } = new JSDOM('<main><button>Next</button></main>', {
    runScripts: 'outside-only', pretendToBeVisual: true, url: 'https://demo.test',
  }));
  function run(kind, args) {
    let output;
    window.eval(source)({ kind, ...args }, (ok, text) => { output = { ok, text }; });
    expect(output.ok, output.text).toBe(true);
    return output.text;
  }
  return (kind, args) => JSON.parse(run(kind, args));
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
