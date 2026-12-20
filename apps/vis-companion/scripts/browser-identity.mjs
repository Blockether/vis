// Build browser_probe as in browser-crypto.mjs, then run this script with Node.
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { chromium, webkit } from 'playwright';
import ts from 'typescript';

const wasm = readFileSync(new URL('../../../target/wasm32-unknown-unknown/release/examples/browser_probe.wasm', import.meta.url));
const source = readFileSync(new URL('../src/lib/browser-identity.ts', import.meta.url), 'utf8');
const script = ts.transpileModule(source, { compilerOptions: { target: ts.ScriptTarget.ES2022, module: ts.ModuleKind.ESNext } }).outputText;
const origins = ['https://client.invalid', 'https://other.invalid'];

async function open(page, origin) {
  await page.goto(`${origin}/`);
  await page.evaluate(async () => {
    const [storage, response] = await Promise.all([import('/store.js'), fetch('/client.wasm')]);
    if (!response.ok) throw new Error(`Client failed: ${response.status}`);
    const module = await WebAssembly.compile(await response.arrayBuffer());
    let input;
    let output;
    const bytes = (ptr, size) => new Uint8Array(instance.exports.memory.buffer, ptr, size);
    const instance = await WebAssembly.instantiate(module, { browser: {
      random(ptr, size) {
        crypto.getRandomValues(bytes(ptr, size));
        return 1;
      },
      read_client(ptr, size, data, len) {
        if (input.seeds.length !== size || input.evidence.length !== len) return 0;
        bytes(ptr, size).set(input.seeds);
        bytes(data, len).set(input.evidence);
        return 1;
      },
      write_client(ptr, size) { output = bytes(ptr, size).slice(); },
    } });
    function proof(seeds, evidence, create) {
      input = { seeds, evidence };
      output = undefined;
      try {
        const ok = instance.exports.client_proof(create, evidence.length);
        if (create && !ok) throw new Error('Enrollment failed');
        return create ? output : Boolean(ok);
      } finally {
        input = undefined;
      }
    }
    const backend = {
      create: seeds => proof(seeds, new Uint8Array(), true),
      verify: (seeds, evidence) => proof(seeds, evidence, false),
    };
    const identify = async operation => {
      const evidence = await operation(backend);
      return evidence && Array.from(new Uint8Array(await crypto.subtle.digest('SHA-256', evidence)));
    };
    globalThis.enroll = () => identify(storage.enrollClient);
    globalThis.load = () => identify(storage.loadClient);
  });
}

async function probe(engine) {
  const browser = await engine.launch();
  try {
    const context = await browser.newContext({ serviceWorkers: 'block' });
    const unexpected = [];
    await context.route('**/*', route => {
      const url = new URL(route.request().url());
      if (origins.includes(url.origin)) {
        if (url.pathname === '/') return route.fulfill({ contentType: 'text/html', body: '<!doctype html>' });
        if (url.pathname === '/store.js') return route.fulfill({ contentType: 'text/javascript', body: script });
        if (url.pathname === '/client.wasm') return route.fulfill({ contentType: 'application/wasm', body: wasm });
      }
      unexpected.push(url.href);
      return route.abort();
    });
    const pages = await Promise.all([context.newPage(), context.newPage()]);
    await Promise.all(pages.map(page => open(page, origins[0])));
    const [page, other] = pages;
    assert.equal(await page.evaluate(() => load()), null);
    const attempts = await Promise.allSettled(pages.map(tab => tab.evaluate(() => enroll())));
    const enrolled = attempts.filter(result => result.status === 'fulfilled');
    assert.equal(enrolled.length, 1);
    const [{ value: first }] = enrolled;
    assert.equal(first.length, 32);
    await open(page, origins[0]);
    assert.deepEqual(await page.evaluate(() => load()), first);
    await open(other, origins[1]);
    assert.equal(await other.evaluate(() => load()), null);
    const second = await other.evaluate(() => enroll());
    assert.notDeepEqual(first, second);
    await page.evaluate(() => new Promise((resolve, reject) => {
      const request = indexedDB.open('vis-browser-identity');
      request.onerror = () => reject(request.error);
      request.onsuccess = () => {
        const db = request.result;
        const tx = db.transaction('clients', 'readwrite');
        const store = tx.objectStore('clients');
        const read = store.get('local');
        read.onsuccess = () => {
          const row = read.result;
          if (row.key.extractable || row.ciphertext.byteLength !== 80) return tx.abort();
          new Uint8Array(row.ciphertext)[0] ^= 1;
          store.put(row, 'local');
        };
        tx.oncomplete = () => resolve();
        tx.onabort = () => reject(new Error('Invalid stored record'));
        db.close();
      };
    }));
    await assert.rejects(page.evaluate(() => load()));
    await assert.rejects(page.evaluate(() => enroll()));
    await page.evaluate(() => new Promise((resolve, reject) => {
      const request = indexedDB.deleteDatabase('vis-browser-identity');
      request.onsuccess = () => resolve();
      request.onerror = () => reject(request.error);
    }));
    assert.equal(await page.evaluate(() => load()), null);
    assert.notDeepEqual(await page.evaluate(() => enroll()), first);
    assert.deepEqual(await other.evaluate(() => load()), second);
    assert.deepEqual(unexpected, []);
    console.log(`${engine.name()} ${browser.version()}: enrollment, competing tabs, reload, isolation, corruption and clearing passed`);
  } finally {
    await browser.close();
  }
}

for (const engine of [chromium, webkit]) await probe(engine);
