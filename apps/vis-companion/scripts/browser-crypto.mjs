// From the workspace root, with the pinned Rust toolchain and Companion dependencies:
// cargo build --locked -p vis-crypto --example browser_probe --target wasm32-unknown-unknown --release
// node apps/vis-companion/scripts/browser-crypto.mjs
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { chromium, webkit } from 'playwright';

const wasm = readFileSync(new URL('../../../target/wasm32-unknown-unknown/release/examples/browser_probe.wasm', import.meta.url));
const origin = 'https://crypto.invalid/';

async function probe(engine) {
  const browser = await engine.launch();
  try {
    const page = await browser.newPage({ serviceWorkers: 'block' });
    const unexpected = [];
    await page.route('**/*', route => {
      const url = route.request().url();
      if (url === origin) return route.fulfill({ contentType: 'text/html', body: '<!doctype html><title>Local probe</title>' });
      if (url === `${origin}probe.wasm`) return route.fulfill({ contentType: 'application/wasm', body: wasm });
      unexpected.push(url);
      return route.abort();
    });
    await page.goto(origin);
    const result = await page.evaluate(async () => {
      if (!globalThis.isSecureContext) throw new Error('Expected secure context');
      const response = await fetch('/probe.wasm');
      if (!response.ok) throw new Error(`Probe failed: ${response.status}`);
      const module = await WebAssembly.compile(await response.arrayBuffer());
      let calls = 0;
      let source;
      function random(ptr, len) {
        calls++;
        if (len !== 64 || !source) return 0;
        const bytes = new Uint8Array(instance.exports.memory.buffer, ptr, len);
        try {
          return source.getRandomValues(bytes) === bytes ? 1 : 0;
        } catch {
          return 0;
        }
      }
      const instance = await WebAssembly.instantiate(module, { browser: { random, read_client: () => 0, write_client: () => { throw new Error('unexpected client'); } } });
      instance.exports.vectors();
      const missing = instance.exports.sign_local();
      source = { getRandomValues() { throw new Error('entropy unavailable'); } };
      const failed = instance.exports.sign_local();
      source = globalThis.crypto;
      const success = instance.exports.sign_local();
      return { missing, failed, success, calls };
    });
    assert.deepEqual(result, { missing: 0, failed: 0, success: 1, calls: 3 });
    assert.deepEqual(unexpected, []);
    console.log(`${engine.name()} ${browser.version()}: vectors, entropy failure and local signatures passed`);
  } finally {
    await browser.close();
  }
}

await Promise.all([chromium, webkit].map(probe));
