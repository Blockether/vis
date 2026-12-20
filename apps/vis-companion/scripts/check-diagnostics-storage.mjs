// Run with Playwright browsers installed: node scripts/check-diagnostics-storage.mjs [webkit]
import assert from 'node:assert/strict';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { chromium, webkit } from 'playwright';
import { createServer } from 'vite';

const launchers = { chromium, webkit };
const engine = process.argv[2] ?? 'chromium';
const cacheDir = await mkdtemp(join(tmpdir(), 'vis-diagnostics-check-'));
const server = await createServer({
  configFile: false,
  cacheDir,
  root: resolve(import.meta.dirname, '..'),
  logLevel: 'error',
  server: { host: '127.0.0.1', port: 0 },
  optimizeDeps: { entries: ['src/lib/diagnostics.ts'], include: ['@capacitor/filesystem'] },
});
await server.listen();
try {
  const browser = await launchers[engine].launch();
  try {
    const context = await browser.newContext();
    const url = `${server.resolvedUrls.local[0]}diagnostics-check`;
    await context.route(url, (route) => route.fulfill({ contentType: 'text/html', body: '<!doctype html>' }));
    await context.addInitScript(() => {
      Object.assign(window, {
        __VIS_APP_VERSION__: 'test',
        __VIS_APP_BUILD_NUMBER__: 'test',
        __VIS_APP_BUILD_COMMIT__: 'test',
        CompressionStream: undefined,
      });
      Object.defineProperty(navigator, 'share', { value: undefined });
      let downloaded;
      HTMLAnchorElement.prototype.click = function () {
        downloaded = fetch(this.href).then((response) => {
        if (!response.ok) throw new Error(`Download failed: ${response.status}`);
        return response.text();
      });
      };
      window.exportLog = async () => {
        const { exportDiagnostics } = await import(`${location.origin}/src/lib/diagnostics.ts`);
        await exportDiagnostics();
        const [manifest, ...lines] = (await downloaded).trimEnd().split('\n');
        return {
          manifest: JSON.parse(manifest),
          records: lines.map((line) => JSON.parse(line)),
          bytes: new TextEncoder().encode(`${lines.join('\n')}\n`).byteLength,
        };
      };
    });
    const page = await context.newPage();
    await page.goto(url);
    const bytes = await page.evaluate(async () => {
      // Seed a file as an old Companion would, before the new logger starts.
      const { Directory, Encoding, Filesystem } = await import('/node_modules/@capacitor/filesystem/dist/esm/index.js');
      await Filesystem.writeFile({
        path: 'diagnostics/vis-app-before-upgrade.jsonl',
        directory: Directory.LibraryNoCloud,
        encoding: Encoding.UTF8,
        recursive: true,
        data: '{"schema":1,"event":"old_format"}\n',
      });
      let written = 0;
      for (const method of ['put', 'add']) {
        const original = IDBObjectStore.prototype[method];
        IDBObjectStore.prototype[method] = function (value, ...args) {
          const text = value?.content ?? value?.text;
          if (typeof text === 'string') written += new TextEncoder().encode(text).byteLength;
          return original.call(this, value, ...args);
        };
      }
      const { recordDiagnostic, flushDiagnostics } = await import('/src/lib/diagnostics.ts');
      for (let i = 0; i < 1024; i++) {
        recordDiagnostic('info', 'test', 'record', { payload: 'x'.repeat(920) });
      }
      await flushDiagnostics();
      return written;
    });
    console.log(`${engine}: ${bytes.toLocaleString('en-US')} IndexedDB payload bytes for 1,024 records`);
    assert(bytes >= 1024 * 1024 && bytes < 1100 * 1024, 'write each record payload once');

    // Reload before exporting: a flush must survive navigation and import must not duplicate records.
    await page.reload();
    const first = await page.evaluate(() => window.exportLog());
    assert.equal(first.manifest.kind, 'vis-app-diagnostics');
    assert.equal(first.manifest.storage_error, undefined);
    const exportLine = `${JSON.stringify(first.records.at(-1))}\n`;
    assert.equal(first.bytes - new TextEncoder().encode(exportLine).byteLength, bytes);
    assert.equal(first.records.filter(({ event }) => event === 'old_format').length, 1);
    assert.deepEqual(
      first.records.filter(({ event }) => event === 'record').map(({ seq }) => seq),
      Array.from({ length: 1024 }, (_, i) => i + 1),
    );
    assert.equal(await page.evaluate(async () => {
      const { Directory, Filesystem } = await import('/node_modules/@capacitor/filesystem/dist/esm/index.js');
      return (await Filesystem.readdir({ path: 'diagnostics', directory: Directory.LibraryNoCloud })).files.length;
    }), 0, 'retire the old filesystem log after import');

    const other = await context.newPage();
    await other.goto(url);
    const writeBurst = async (label) => {
      const { recordDiagnostic, flushDiagnostics } = await import('/src/lib/diagnostics.ts');
      const payload = Array(4).fill('ą'.repeat(7000));
      for (let i = 0; i < 90; i++) recordDiagnostic('info', 'test', label, { i, payload });
      await flushDiagnostics();
    };
    await Promise.all([page.evaluate(writeBurst, 'first_tab'), other.evaluate(writeBurst, 'second_tab')]);
    const bounded = await page.evaluate(() => window.exportLog());
    const limit = 8 * 1024 * 1024;
    assert(bounded.bytes <= limit && bounded.bytes > limit - 64 * 1024, 'retain the newest records under the UTF-8 byte budget');
    assert(!bounded.records.some(({ event }) => event === 'record'));
    for (const label of ['first_tab', 'second_tab']) {
      assert(bounded.records.some(({ event, details }) => event === label && details.i === 89));
    }

    const expired = await page.evaluate(async () => {
      const now = Date.now;
      Date.now = () => now() + 8 * 24 * 60 * 60 * 1000;
      try {
        return await window.exportLog();
      } finally {
        Date.now = now;
      }
    });
    assert.deepEqual(expired.records.map(({ event }) => event), ['export_requested']);
    const afterPrune = await page.evaluate(() => window.exportLog());
    assert(afterPrune.records.every(({ event }) => event === 'export_requested'), 'delete expired payloads, not just hide them from export');
  } finally {
    await browser.close();
  }
} finally {
  await server.close();
  await rm(cacheDir, { recursive: true, force: true });
}
