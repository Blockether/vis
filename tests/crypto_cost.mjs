// Run from the workspace root after both release builds in docs/deps/vis-crypto.md.
import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { readFileSync } from 'node:fs';
import { createRequire } from 'node:module';

const { chromium, webkit } = createRequire(new URL('../apps/vis-companion/package.json', import.meta.url))('playwright');
const names = ['cost_baseline', 'signature_cost'];
const native = names.map(name => `target/release/examples/${name}`);
const modules = names.map(name => readFileSync(`target/wasm32-unknown-unknown/release/examples/${name}.wasm`));

function median(samples) {
  assert.equal(samples.length, 11);
  assert(samples.every(n => Number.isFinite(n) && n > 0));
  return samples.toSorted((a, b) => a - b)[5];
}

function sizes(label, [empty, probe]) {
  assert(probe.length > empty.length);
  console.log(label, { empty: empty.length, probe: probe.length, delta: probe.length - empty.length });
}

function report(label, startup, batches) {
  const [empty, probe] = startup.map(times => median(times.slice(1)));
  const [sign, verify] = [0, 1].map(i => median(batches.slice(1).map(row => row[i])));
  console.log(label, { empty, probe, delta: probe - empty, sign, verify });
}

sizes('Native bytes', native.map(path => readFileSync(path)));
sizes('WASM bytes', modules);
const startup = [[], []];
for (let i = 0; i < 12; i++) {
  for (const index of i % 2 ? [1, 0] : [0, 1]) {
    const start = performance.now();
    execFileSync(native[index]);
    startup[index].push(performance.now() - start);
  }
}
const [wire, ...samples] = execFileSync(native[1], ['run'], { encoding: 'utf8' }).trim().split('\n');
assert.equal(Number(wire), 4859);
console.log('General JWS bytes', Number(wire));
report(`Native ${process.platform} ${process.arch} ms`, startup, samples.map(line => line.split(' ').map(Number)));

for (const engine of [chromium, webkit]) {
  const browser = await engine.launch();
  try {
    const page = await browser.newPage();
    const result = await page.evaluate(async buffers => {
      const bytes = buffers.map(buffer => Uint8Array.from(buffer));
      const imports = { clock: { milliseconds: () => performance.now() } };
      // Start the engine before comparing modules, not during the empty load.
      await WebAssembly.instantiate(Uint8Array.of(0, 97, 115, 109, 1, 0, 0, 0));
      const compiled = [];
      const firstLoad = [];
      for (const buffer of bytes) {
        const start = performance.now();
        const { module } = await WebAssembly.instantiate(buffer, imports);
        firstLoad.push(performance.now() - start);
        compiled.push(module);
      }
      const startup = [[], []];
      let probe;
      for (let i = 0; i < 12; i++) {
        for (const index of i % 2 ? [1, 0] : [0, 1]) {
          const start = performance.now();
          let count = 0;
          do {
            const instance = await WebAssembly.instantiate(compiled[index], imports);
            if (index === 1) probe = instance.exports;
            count++;
          } while (performance.now() - start < 10 && count < 4096);
          startup[index].push((performance.now() - start) / count);
        }
      }
      const wire = probe.measure(0);
      const batches = Array.from({ length: 12 }, () => [probe.measure(1), probe.measure(2)]);
      return { startup, batches, wire, firstLoad };
    }, modules.map(buffer => [...buffer]));
    assert.equal(result.wire, Number(wire));
    console.log('First WASM load ms (empty, probe)', result.firstLoad);
    report(`${engine.name()} ${browser.version()} ms`, result.startup, result.batches);
  } finally {
    await browser.close();
  }
}
