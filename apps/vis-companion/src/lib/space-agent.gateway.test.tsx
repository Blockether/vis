// @vitest-environment jsdom
// Opt in with VIS_SPACE_AGENT_TEST_BIN pointing to the libtest executable from
// cargo test -p vis-gateway-server --features identity-bootstrap --lib --no-run.
// HTTP/1 over a private loopback port. Stdio carries test setup and fault controls only.
import { request } from 'node:http';
import { spawn } from 'node:child_process';
import { createInterface } from 'node:readline';
import { act, render, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { expect, it, vi } from 'vitest';
import { SpaceAgentPanel } from '../components/SpaceAgentPanel';
import { spaceAgentTransport } from './space-agent-transport';
import { spaceAgentWire, type SpaceAgentSnapshot } from './space-agent';

const binary = process.env.VIS_SPACE_AGENT_TEST_BIN;
const scenario = 'client_proof::tests::enrollment::credentials::removal::owner_removal_cuts_off_all_devices_and_outstanding_proofs_across_restart';

function gateway(executable: string) {
  const child = spawn(executable, ['--exact', scenario, '--nocapture'], {
    env: { ...process.env, VIS_TEST_STEERING_GATEWAY: '1', VIS_TEST_SPACE_AGENT: 'http' },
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
  type Action = 'offer' | 'ask' | 'read' | 'owner-view' | 'member-history' | 'owner-history';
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
  async function view(kind: Exclude<Action, 'ask' | 'read'>, login: unknown) {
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

// The two actors are authenticated by the Rust fixture. No identity or
// role is accepted from a UI action. Only the expected turn can write.
function panel(io: ReturnType<typeof gateway>, login: unknown, initial: SpaceAgentSnapshot, message?: number) {
  let current = initial;
  let connected = true;
  const listeners = new Set<() => void>();
  if (typeof login !== 'string') throw new Error('Missing fixture login');
  const channel = spaceAgentTransport({
    login: () => connected ? login : null,
    current: () => connected ? current : null,
    subscribe(listener) { listeners.add(listener); return () => { listeners.delete(listener); }; },
    async exchange(action, init) {
      const response = await io.post(action, init);
      expect(response.status).toBe(200);
      if (action === 'ask') {
        // A deliberate replay by the test, not a transport retry.
        expect((await io.post(action, init)).status).toBe(403);
      } else {
        const bytes = new Uint8Array(await response.clone().arrayBuffer());
        const { index } = JSON.parse(String(init.body)) as { index: number };
        if (index === 0) {
          expect(new TextDecoder().decode(bytes)).toMatch(/^%PDF-1\.7[\s\S]+%%EOF\n$/);
        } else {
          expect(Array.from(bytes)).toEqual(Array.from(atob('iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAIAAACQd1PeAAAADElEQVR4nGNgDT0BAAGFASOgl7CaAAAAAElFTkSuQmCC'), char => char.charCodeAt(0)));
        }
      }
      return response;
    },
  });
  const { space, scope } = initial.binding;
  const file = message === undefined ? undefined : { space, scope, message, label: 'notes.txt' };
  const view = render(<SpaceAgentPanel channel={channel} labels={new Map()} file={file} />);
  const ui = within(view.container);
  return { ui, close: view.unmount, retire() {
    act(() => {
      connected = false;
      for (const listener of listeners) listener();
    });
    expect(view.container).toBeEmptyDOMElement();
  }, async history(published: boolean) {
    const entries = await io.view(`${initial.role}-history`, login);
    if (!Array.isArray(entries) || !entries.every(spaceAgentWire.entry)) throw new Error('Invalid history');
    expect(entries).toHaveLength(published ? 1 : 0);
    act(() => {
      current = { ...current, entries };
      for (const listener of listeners) listener();
    });
    const list = ui.queryByRole('list', { name: 'Published agent history' });
    if (published) {
      expect(list).toBeVisible();
      expect(list).toHaveTextContent('answer');
      const files = within(ui.getByRole('list', { name: 'Reply attachments' }));
      const rows = files.getAllByRole('listitem');
      expect(rows).toHaveLength(2);
      expect(rows[0]).toHaveTextContent('document-1.pdf');
      expect(rows[1]).toHaveTextContent('image-1.png');
      expect(ui.queryByText('audio-2.bin')).toBeNull();
      const user = userEvent.setup();
      const downloads: string[] = [];
      const click = vi.spyOn(HTMLAnchorElement.prototype, 'click').mockImplementation(function (this: HTMLAnchorElement) {
        downloads.push(this.download);
      });
      vi.stubGlobal('URL', class extends URL { static createObjectURL = () => 'blob:result'; static revokeObjectURL = vi.fn(); });
      try {
        await user.click(files.getByRole('button', { name: 'Preview image-1.png' }));
        expect(await ui.findByRole('img', { name: 'image-1.png' })).toBeVisible();
        await user.click(files.getByRole('button', { name: 'Hide preview of image-1.png' }));
        await user.click(files.getByRole('button', { name: 'Download document-1.pdf' }));
        await vi.waitFor(() => expect(downloads).toEqual(['document-1.pdf']));
        await vi.waitFor(() => expect(URL.revokeObjectURL).toHaveBeenCalledTimes(2), { timeout: 2000 });
      } finally {
        click.mockRestore();
        vi.unstubAllGlobals();
      }
    } else expect(list).toBeNull();
    return entries;
  } };
}

it.skipIf(!binary)('exchanges agent-published Space replies over isolated loopback HTTP with two logins', async () => {
  if (!binary) throw new Error('Missing test binary');
  const io = gateway(binary);
  const user = userEvent.setup();
  try {
    await io.connect();
    // EOF must come last. The read side remains available for the test assertions.
    for (const question of ['chat file', 'withhold reply', 'withdraw send', 'restart', 'logout', 'disconnect'] as const) {
      const selected = await io.next('selected');
      if (typeof selected !== 'number' || !Number.isSafeInteger(selected) || selected < 1) throw new Error('Invalid selection');
      const login = await io.next('login');
      const frame = await io.view('offer', login);
      if (!spaceAgentWire.offer(frame) || !frame.message) throw new Error('Expected file offer');
      const { message, ...binding } = frame;
      expect(message).toBe(selected);
      const member = panel(io, login, { role: 'member', binding, frame }, selected);
      expect(member.ui.queryByRole('textbox')).toBeNull();
      await user.click(member.ui.getByRole('button', { name: 'Address agent' }));
      await user.type(member.ui.getByRole('textbox'), question);
      const send = member.ui.getByRole('button', { name: 'Send question' });
      expect(send).toBeDisabled();
      await user.click(member.ui.getByRole('checkbox', { name: 'Include reviewed file: notes.txt' }));
      await user.click(send);
      await member.ui.findByText('Question accepted.');
      if (question !== 'chat file' && question !== 'withhold reply') {
        expect(await io.next('streaming')).toBe(question);
        member.retire();
        if (question === 'disconnect') io.disconnect();
        const reader = await (question === 'disconnect' ? io.next('member-history') : io.send(question, 'member-history'));
        expect(await io.view('member-history', reader)).toEqual([]);
        expect(await io.view('owner-history', await io.next('owner-history'))).toEqual([]);
        member.close();
        continue;
      }
      const ownerLogin = await io.next('owner-login');
      if (typeof login !== 'string') throw new Error('Missing member login');
      const denied = await io.post('owner-view', { method: 'POST', body: '{}',
        headers: { Authorization: login, 'Content-Type': 'application/json' } });
      expect(denied.status).toBe(403);
      expect(await denied.text()).toBe('');
      const ownerView = await io.view('owner-view', ownerLogin);
      if (!spaceAgentWire.ownerView(ownerView)) throw new Error('Expected owner history view');
      expect(ownerView.scope).not.toBe(frame.scope);
      expect(ownerView).toEqual({ ...binding, scope: ownerView.scope });
      const owner = panel(io, ownerLogin, { role: 'owner', binding: ownerView, frame: ownerView });
      expect(owner.ui.queryByRole('button')).toBeNull();
      const shouldPublish = question === 'chat file';
      const published = await member.history(shouldPublish);
      expect(await owner.history(shouldPublish)).toEqual(published);
      expect(owner.ui.queryByRole('button', { name: 'Address agent' })).toBeNull();
      owner.close();
      member.close();
    }
    await io.finish();
  } finally {
    await io.stop();
  }
});
