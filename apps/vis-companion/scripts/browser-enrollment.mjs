// Run from the ignored companion_return_qr test. Only public test proofs cross stdin.
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { createInterface } from 'node:readline';
import { chromium, webkit } from 'playwright';
import ts from 'typescript';

// Fail both sides of the pipe if either browser stalls before the second scan.
const watchdog = setTimeout(() => { throw new Error('QR rehearsal timed out'); }, 45_000);
const lines = createInterface({ input: process.stdin })[Symbol.asyncIterator]();
const fixture = JSON.parse((await lines.next()).value);
const decoder = new URL('../node_modules/jsqr/dist/jsQR.js', import.meta.url);

async function decode(page, modules) {
  return page.evaluate(bits => {
    const width = Math.sqrt(bits.length);
    if (!Number.isInteger(width)) throw new Error('Invalid QR matrix');
    const scale = 5;
    const side = (width + 8) * scale;
    const canvas = document.createElement('canvas');
    canvas.width = canvas.height = side;
    const ctx = canvas.getContext('2d');
    ctx.fillStyle = 'white';
    ctx.fillRect(0, 0, side, side);
    ctx.fillStyle = 'black';
    bits.forEach((dark, i) => {
      if (dark) ctx.fillRect((4 + i % width) * scale, (4 + Math.floor(i / width)) * scale, scale, scale);
    });
    const image = ctx.getImageData(0, 0, side, side);
    const decoded = window.jsQR(image.data, side, side);
    if (!decoded) throw new Error('Unreadable QR');
    return decoded.data;
  }, modules);
}

const results = [];
let returned;

const source = ['enrollment', 'applicantQr'].map(name =>
  readFileSync(new URL(`../src/lib/${name}.ts`, import.meta.url), 'utf8')).join('\n');
const script = ts.transpileModule(source, {
  compilerOptions: { target: ts.ScriptTarget.ES2022, module: ts.ModuleKind.ESNext },
}).outputText;

async function probe(engine) {
  const browser = await engine.launch();
  try {
    const context = await browser.newContext({ serviceWorkers: 'block' });
    const unexpected = [];
    await context.route('**/*', route => {
      const url = route.request().url();
      if (url === 'https://client.invalid/') return route.fulfill({ contentType: 'text/html', body: '<!doctype html>' });
      if (url === 'https://client.invalid/enrollment.js') return route.fulfill({ contentType: 'text/javascript', body: script });
      unexpected.push(true);
      return route.abort();
    });
    const page = await context.newPage();
    await page.goto('https://client.invalid/');
    await page.addScriptTag({ content: readFileSync(decoder, 'utf8') });
    const scan = await decode(page, fixture.modules);
    assert.ok(scan === fixture.scan, 'Invitation QR mismatch');
    const result = await page.evaluate(async ({ data, scan }) => {
      const { prepareEnrollment, applicantPath } = await import('/enrollment.js');
      const offer = {
        mode: 'person', scan: data.scan, gatewayId: new Uint8Array(data.gatewayId),
        inviter: 'Owner', machine: 'Test', expiresAt: data.expiresAt,
        active: () => Date.now() < data.expiresAt,
        async begin() {
          return {
            mode: 'person', document: new Uint8Array(data.document),
            humanProof: new Uint8Array(data.humanProof), clientProof: new Uint8Array(data.clientProof),
          };
        },
      };
      if (await prepareEnrollment(scan, 'device', offer)) throw new Error('Wrong mode accepted');
      const prompt = await prepareEnrollment(scan, 'person', offer);
      if (!prompt || prompt.pendingQr() !== null) throw new Error('Unexpected initial state');
      if (!await prompt.join({ enroll: true, storeLocally: true })) throw new Error('Submission failed');
      const qr = prompt.pendingQr();
      const path = applicantPath(qr);
      if (!path) throw new Error('Missing local QR');
      const canvas = document.createElement('canvas');
      canvas.width = canvas.height = 225;
      const ctx = canvas.getContext('2d');
      ctx.fillStyle = 'white';
      ctx.fillRect(0, 0, 225, 225);
      ctx.scale(5, 5);
      ctx.fillStyle = 'black';
      ctx.fill(new Path2D(path));
      const pixels = ctx.getImageData(0, 0, 225, 225);
      const local = window.jsQR(pixels.data, 225, 225);
      if (!local || local.data !== qr) throw new Error('Local approval QR mismatch');
      prompt.dismiss();
      if (prompt.pendingQr() !== null) throw new Error('Dismissal failed');
      return local.data;
    }, { data: fixture, scan });
    assert.equal(unexpected.length, 0);
    assert.match(result, /^vis:\/\/applicant#[a-f0-9]{64}$/);
    results.push(result);
    if (results.length === 2) {
      assert.ok(results[0] === results[1], 'Browser results differ');
      process.stdout.write(result + '\n');
    }
    returned ??= lines.next();
    const decoded = await decode(page, JSON.parse((await returned).value));
    assert.ok(decoded === result, 'Return QR mismatch');
    assert.equal(unexpected.length, 0);
    return decoded;
  } finally {
    await browser.close();
  }
}

const [first, second] = await Promise.all([chromium, webkit].map(probe));
assert.ok(first === second, 'Browser results differ');
clearTimeout(watchdog);
process.stdout.write(first);
