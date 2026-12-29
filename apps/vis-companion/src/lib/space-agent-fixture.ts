// Opt in with VIS_SPACE_AGENT_TEST_BIN pointing to the libtest executable from
// cargo test -p vis-gateway-server --features identity-bootstrap --lib --no-run.
// HTTP/1 over a private loopback port. Stdio carries test setup and fault controls only.
import { request } from 'node:http';
import { spawn } from 'node:child_process';
import { createInterface } from 'node:readline';
import { expect } from 'vitest';

export const binary = process.env.VIS_SPACE_AGENT_TEST_BIN;
const scenario = 'client_proof::tests::enrollment::credentials::removal::owner_removal_cuts_off_all_devices_and_outstanding_proofs_across_restart';

export function gateway(executable: string, mode: 'http' | 'controller') {
  const child = spawn(executable, ['--exact', scenario, '--nocapture'], {
    env: { ...process.env, VIS_TEST_STEERING_GATEWAY: '1', VIS_TEST_SPACE_AGENT: mode },
    timeout: 45_000,
  });
  const lines = createInterface({ input: child.stdout })[Symbol.asyncIterator]();
  let errors = '';
  child.stderr.setEncoding('utf8').on('data', chunk => { errors = (errors + chunk).slice(-2000); });
  child.stdin.on('error', error => { errors += error.message; });
  const closed = new Promise<number | null>(resolve => {
    child.on('error', error => { errors += error.message; });
    child.once('close', resolve);
  });
  async function next(kind: string): Promise<unknown> {
    for (;;) {
      const line = await lines.next();
      if (line.done) throw new Error(`Missing ${kind}: ${errors}`);
      if (!line.value.startsWith('MSG06 ')) continue;
      const prefix = `MSG06 ${kind} `;
      if (!line.value.startsWith(prefix)) throw new Error(`Unexpected frame while waiting for ${kind}`);
      return JSON.parse(line.value.slice(prefix.length));
    }
  }
  function send(packet: object | 'withdraw send' | 'restart' | 'logout', ack: string) {
    child.stdin.write(`${JSON.stringify(packet)}\n`);
    return next(ack);
  }
  let port = 0;
  async function connect() {
    const value = await next('port');
    if (typeof value !== 'number' || !Number.isInteger(value) || value < 1 || value > 65535) throw new Error('Invalid test port');
    port = value;
  }
  type Action = 'list' | 'attach' | 'detach' | 'discover' | 'offer' | 'ask' | 'read' | 'owner-view' | 'member-history' | 'owner-history';
  function post(action: Action, init: RequestInit, wrongOrigin = false): Promise<Response> {
    const headers = new Headers(init.headers);
    headers.set('Origin', wrongOrigin ? 'https://other.invalid' : `https://127.0.0.1:${port}`);
    const body = init.body;
    if (!port || init.method !== 'POST' || typeof body !== 'string') throw new Error('Invalid test request');
    return new Promise((resolve, reject) => {
      const req = request({ host: '127.0.0.1', port, path: `/${action}`, method: init.method,
        headers: Object.fromEntries(headers.entries()), agent: false, signal: init.signal ?? undefined }, res => {
        const chunks: Buffer[] = [];
        res.on('data', chunk => chunks.push(chunk));
        res.on('error', reject);
        res.on('end', () => resolve(new Response(new Uint8Array(Buffer.concat(chunks)), {
          status: res.statusCode, headers: { 'Content-Type': res.headers['content-type'] ?? '' },
        })));
      });
      req.on('error', reject);
      req.setTimeout(8000, () => req.destroy(new Error('HTTP fixture timed out')));
      req.end(body);
    });
  }
  async function view(kind: 'offer' | 'owner-view' | 'member-history' | 'owner-history', login: unknown) {
    if (typeof login !== 'string') throw new Error('Missing fixture login');
    const init = { method: 'POST', headers: { Authorization: login, 'Content-Type': 'application/json' }, body: '{}' };
    if (kind === 'offer') expect((await post(kind, init, true)).status).toBe(403);
    const response = await post(kind, init);
    expect(response.status).toBe(200);
    return JSON.parse(await response.text()) as unknown;
  }
  return { next, send, post, connect, view, disconnect() { child.stdin.end(); }, async finish() {
    if (!child.stdin.writableEnded) child.stdin.end();
    expect(await closed, errors).toBe(0);
  }, async stop() {
    if (child.exitCode === null) child.kill();
    await closed;
  } };
}
