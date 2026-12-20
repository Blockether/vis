// Run from the ignored companion_return_qr test. Only public test proofs cross stdin.
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { chromium, webkit } from 'playwright';
import ts from 'typescript';

const fixture = JSON.parse(readFileSync(0, 'utf8'));
const source = readFileSync(new URL('../src/lib/enrollment.ts', import.meta.url), 'utf8');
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
    const result = await page.evaluate(async data => {
      const { prepareEnrollment } = await import('/enrollment.js');
      const offer = {
        mode: 'person', scan: data.scan, gatewayId: new Uint8Array(data.gatewayId),
        inviter: 'Owner', machine: 'Test', expiresAt: data.expiresAt,
        async begin() {
          return {
            mode: 'person', document: new Uint8Array(data.document),
            humanProof: new Uint8Array(data.humanProof), clientProof: new Uint8Array(data.clientProof),
          };
        },
      };
      if (await prepareEnrollment(data.scan, 'device', offer)) throw new Error('Wrong mode accepted');
      const prompt = await prepareEnrollment(data.scan, 'person', offer);
      if (!prompt || prompt.pendingQr() !== null) throw new Error('Unexpected initial state');
      if (!await prompt.join({ enroll: true, storeLocally: true })) throw new Error('Submission failed');
      const qr = prompt.pendingQr();
      prompt.dismiss();
      if (prompt.pendingQr() !== null) throw new Error('Dismissal failed');
      return qr;
    }, fixture);
    assert.equal(unexpected.length, 0);
    assert.match(result, /^vis:\/\/applicant#[a-f0-9]{64}$/);
    return result;
  } finally {
    await browser.close();
  }
}

const [first, second] = await Promise.all([chromium, webkit].map(probe));
assert.ok(first === second, 'Browser results differ');
process.stdout.write(first);
