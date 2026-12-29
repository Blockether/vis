// @vitest-environment jsdom
// Opt in with VIS_SPACE_AGENT_TEST_BIN pointing to the libtest executable from
// cargo test -p vis-gateway-server --features identity-bootstrap --lib --no-run.
// This is neither a gateway executable nor an HTTP endpoint.
import { spawn } from 'node:child_process';
import { createInterface } from 'node:readline';
import { act, render, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { expect, it } from 'vitest';
import { SpaceAgentPanel } from '../components/SpaceAgentPanel';
import { spaceAgentWire, type AuthenticatedSpaceAgentChannel, type SpaceAgentSnapshot } from './space-agent';

const binary = process.env.VIS_SPACE_AGENT_TEST_BIN;
const scenario = 'client_proof::tests::enrollment::credentials::removal::owner_removal_cuts_off_all_devices_and_outstanding_proofs_across_restart';

function gateway(executable: string) {
  const child = spawn(executable, ['--exact', scenario, '--nocapture'], {
    env: { ...process.env, VIS_TEST_STEERING_GATEWAY: '1', VIS_TEST_SPACE_AGENT: 'stdio' },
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
  return { next, send, disconnect() { child.stdin.end(); }, async finish() {
    if (!child.stdin.writableEnded) child.stdin.end();
    expect(await closed, errors).toBe(0);
  }, async stop() {
    if (child.exitCode === null) child.kill();
    await closed;
  } };
}

// The two actors are authenticated by the Rust fixture. No identity or
// role is accepted from a UI action. Only the expected turn can write.
function panel(io: ReturnType<typeof gateway>, initial: SpaceAgentSnapshot, message?: number) {
  let current = initial;
  let connected = true;
  const listeners = new Set<() => void>();
  const channel: AuthenticatedSpaceAgentChannel = {
    // Bind each view to its own role throughout this exchange.
    current: () => connected ? current : null,
    subscribe(listener) { listeners.add(listener); return () => { listeners.delete(listener); }; },
    async ask(request, pin) {
      if (!connected || current !== pin || pin.role !== 'member') throw new Error('Not the sender');
      return io.send(request, 'asked');
    },
    async decide(request, pin) {
      if (!connected || current !== pin || pin.role !== 'owner') throw new Error('Not the reviewer');
      return io.send(request, 'decided');
    },
  };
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
  }, async history(approved: boolean) {
    const entries = await io.next(`${initial.role}-history`);
    if (!Array.isArray(entries) || !entries.every(spaceAgentWire.entry)) throw new Error('Invalid history');
    expect(entries).toHaveLength(approved ? 1 : 0);
    act(() => {
      current = { ...current, entries };
      for (const listener of listeners) listener();
    });
    const list = ui.queryByRole('list', { name: 'Approved agent history' });
    if (approved) {
      expect(list).toBeVisible();
      expect(list).toHaveTextContent('answer');
    } else expect(list).toBeNull();
    return entries;
  } };
}

it.skipIf(!binary)('exchanges reviewed Space replies with the isolated Rust gateway and local provider', async () => {
  if (!binary) throw new Error('Missing test binary');
  const io = gateway(binary);
  const user = userEvent.setup();
  try {
    // EOF must come last. The read side remains available for the test assertions.
    for (const question of ['chat file', 'reject reply', 'withdraw send', 'restart', 'logout', 'disconnect'] as const) {
      const selected = await io.next('selected');
      if (typeof selected !== 'number' || !Number.isSafeInteger(selected) || selected < 1) throw new Error('Invalid selection');
      const frame = await io.next('offer');
      if (!spaceAgentWire.offer(frame) || !frame.message) throw new Error('Expected file offer');
      const { message, ...binding } = frame;
      expect(message).toBe(selected);
      const member = panel(io, { role: 'member', binding, frame }, selected);
      expect(member.ui.queryByRole('textbox')).toBeNull();
      await user.click(member.ui.getByRole('button', { name: 'Address agent' }));
      await user.type(member.ui.getByRole('textbox'), question);
      const send = member.ui.getByRole('button', { name: 'Send question' });
      expect(send).toBeDisabled();
      await user.click(member.ui.getByRole('checkbox', { name: 'Include reviewed file: notes.txt' }));
      await user.click(send);
      await member.ui.findByText('Question accepted.');
      if (question !== 'chat file' && question !== 'reject reply') {
        expect(await io.next('streaming')).toBe(question);
        member.retire();
        if (question === 'disconnect') {
          io.disconnect();
          expect(await io.next('member-history')).toEqual([]);
        } else {
          expect(await io.send(question, 'member-history')).toEqual([]);
        }
        expect(await io.next('owner-history')).toEqual([]);
        member.close();
        continue;
      }
      const approve = question === 'chat file';
      const review = await io.next('review');
      if (!spaceAgentWire.review(review)) throw new Error('Expected owner review');
      expect(review.scope).not.toBe(frame.scope);
      expect(review).toMatchObject({ ...binding, scope: review.scope, body: 'answer' });
      const owner = panel(io, { role: 'owner', binding: { ...binding, scope: review.scope }, frame: review });
      expect(member.ui.queryByText(review.body)).toBeNull();
      expect(member.ui.queryByRole('region', { name: 'Owner review' })).toBeNull();
      expect(owner.ui.queryByRole('button', { name: 'Address agent' })).toBeNull();
      expect(owner.ui.getByRole('group', { name: 'Exact reply text' }).textContent).toBe(review.body);
      const action = approve ? 'Approve publication' : 'Reject reply';
      await user.click(owner.ui.getByRole('button', { name: action }));
      await owner.ui.findByText('Decision accepted.');
      for (const name of ['Reject reply', 'Approve publication']) {
        expect(owner.ui.getByRole('button', { name })).toBeDisabled();
      }
      const published = await member.history(approve);
      expect(await owner.history(approve)).toEqual(published);
      owner.close();
      member.close();
    }
    await io.finish();
  } finally {
    await io.stop();
  }
});
