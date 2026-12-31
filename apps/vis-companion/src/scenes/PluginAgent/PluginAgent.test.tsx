// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { GatewayClient } from '@/lib/gateway';
import type { ClientCalls, PluginCommand, PluginSnapshot } from '@/lib/wire.generated';
import { mockGateway, reply } from '@/test-gateway';
import { PluginAgent } from './PluginAgent';

import { pluginExtensions } from '@/plugins/symbols';

const manifest = {
  id: 'kanban', digest: 'abc', title: 'Board', description: 'Tasks', version: '1.0.0', icon: 'kanban', surfaces: ['sidebar'],
  actions: [
    { kind: 'add', description: 'Add a card.', params: ['title'] },
    { kind: 'move', description: 'Move a card.', params: ['id', 'column'] },
  ],
};
const board = { revision: 1, cards: [{ id: 'a', title: 'Ship', column: 'todo' }] };
const snapshot = { installed: true, state: board } satisfies PluginSnapshot;

afterEach(() => {
  cleanup();
  vi.restoreAllMocks();
});

const agent = () => screen.getByRole('button', { name: 'Agent' });
const press = () => fireEvent.click(agent());

function harness({ lostReplies = 0 } = {}) {
  let calls: ClientCalls['calls'] = [{ id: 'one', name: 'kanban.add', args: ['Ship'], kwargs: {} }];
  const gateway = mockGateway({
    clientLease: { client_id: 'owner' }, clientRelease: { released: true }, clientExtensions: {},
    clientCalls: () => ({ calls }),
    runPlugin: snapshot,
    clientResult: ({ params }) => {
      if (lostReplies-- > 0) return reply(503);
      calls = calls.filter(call => call.id !== params.call_id);
      return {};
    },
  });
  const client = new GatewayClient({ url: 'https://gateway.test', token: 'test-token' });
  const view = render(<PluginAgent manifest={manifest} client={client} sid="first" />);
  return { gateway, view, open: (sid: string, app = manifest) => view.rerender(<PluginAgent manifest={app} client={client} sid={sid} />) };
}

/** A board request that stays open until the test finishes it. */
function heldWorker() {
  const { gateway, open, view } = harness();
  let finish!: () => void;
  gateway.answer({ runPlugin: () => new Promise(resolve => { finish = () => resolve(snapshot); }) });
  return { gateway, open, view, finish: () => finish() };
}

it('installs the tools only after a press and answers a call with the board', async () => {
  const { gateway } = harness();
  expect(agent()).toHaveAttribute('aria-pressed', 'false');
  expect(gateway.calls).toHaveLength(0);
  press();
  await waitFor(() => expect(gateway.to('clientResult')).toHaveLength(1));
  expect(gateway.to('clientLease')[0].body).toMatchObject({ name: expect.stringMatching(/^vis-plugin-/), kind: 'companion' });
  expect(gateway.to('clientCalls')[0].params.sid).toBe('first');
  expect(gateway.to('clientResult')[0]).toMatchObject({
    params: { sid: 'first', call_id: 'one' }, body: { status: 'success', result: board },
  });
  expect(agent()).toHaveAttribute('aria-pressed', 'true');
  expect(gateway.to('runPlugin')[0].body).toEqual({
    id: 'kanban', digest: 'abc', operation: 'worker', sid: 'first', action: { kind: 'add', title: 'Ship' },
  } satisfies PluginCommand);
  const [registration] = gateway.to('clientExtensions');
  expect(registration.params.sid).toBe('first');
  const tools = pluginExtensions(manifest);
  expect(registration.body).toEqual(tools);
  expect(tools.extensions.map(extension => extension.name)).toEqual(['kanban']);
  expect(tools.extensions[0].symbols.map(symbol => symbol.name)).toContain('kanban.add');
  press();
  await waitFor(() => expect(gateway.to('clientRelease')).toHaveLength(1));
  expect(agent()).toHaveAttribute('aria-pressed', 'false');
});

it('releases a late lease if the user cancels while connecting', async () => {
  const { gateway } = harness();
  let grant!: () => void;
  gateway.answer({ clientLease: () => new Promise(resolve => { grant = () => resolve({ client_id: 'late' }); }) });
  press();
  await waitFor(() => expect(gateway.to('clientLease')).toHaveLength(1));
  expect(agent()).toHaveAttribute('aria-busy', 'true');
  press();
  grant();
  await waitFor(() => expect(gateway.to('clientRelease')[0]?.params.cid).toBe('late'));
  expect(gateway.to('clientExtensions')).toHaveLength(0);
  expect(gateway.to('clientCalls')).toHaveLength(0);
  expect(agent()).toHaveAttribute('aria-pressed', 'false');
});

it('never repeats a board change after a lost acknowledgment', async () => {
  const { gateway } = harness({ lostReplies: 1 });
  press();
  await waitFor(() => expect(gateway.to('clientResult')).toHaveLength(2), { timeout: 3500 });
  expect(gateway.to('clientResult')[1].body).toEqual(gateway.to('clientResult')[0].body);
  expect(gateway.to('runPlugin')).toHaveLength(1);
});

it('returns a board error to the agent and stays on', async () => {
  const { gateway } = harness();
  gateway.answer({ runPlugin: reply(400, { error: { type: 'invalid_input', message: 'Unknown card.' } }) });
  press();
  await waitFor(() => expect(gateway.to('clientResult')[0]?.body).toEqual({
    status: 'failure', error: { type: 'PluginError', message: 'Unknown card.' },
  }));
  expect(agent()).toHaveAttribute('aria-pressed', 'true');
});

it.each<Omit<ClientCalls['calls'][number], 'id'>>([
  { name: 'kanban.move', args: ['a'], kwargs: { id: 'b' } },
  { name: 'ungranted.read', args: [], kwargs: {} },
])('rejects an invalid or ungranted $name call before reaching the worker', async call => {
  const { gateway } = harness();
  gateway.answer({ clientCalls: { calls: [
    { id: 'one', ...call },
  ] } satisfies ClientCalls });
  press();
  await waitFor(() => expect(gateway.to('clientResult')[0]?.body).toMatchObject({
    status: 'failure', error: { type: 'PluginError' },
  }));
  expect(gateway.to('runPlugin')).toHaveLength(0);
});

it('refuses a call while the page is hidden', async () => {
  vi.spyOn(document, 'hidden', 'get').mockReturnValue(true);
  const { gateway } = harness();
  press();
  await waitFor(() => expect(gateway.to('clientResult')[0]?.body).toMatchObject({ status: 'failure' }));
  expect(gateway.to('runPlugin')).toHaveLength(0);
});

it('aborts and releases on a session switch and does not enable either session again', async () => {
  const held = heldWorker();
  const { gateway, open } = held;
  press();
  await waitFor(() => expect(gateway.to('runPlugin')).toHaveLength(1));
  open('second');
  expect(gateway.to('runPlugin')[0].init.signal?.aborted).toBe(true);
  expect(agent()).toHaveAttribute('aria-pressed', 'false');
  await waitFor(() => expect(gateway.to('clientRelease')).toHaveLength(1));
  await act(async () => held.finish());
  open('first');
  expect(agent()).toHaveAttribute('aria-pressed', 'false');
  expect(gateway.to('clientLease')).toHaveLength(1);
  expect(gateway.to('clientResult')).toHaveLength(0);
});

it.each(['pagehide', 'unmount'])('aborts and releases once on %s', async kind => {
  const held = heldWorker();
  const { gateway, view } = held;
  press();
  await waitFor(() => expect(gateway.to('runPlugin')).toHaveLength(1));
  if (kind === 'unmount') view.unmount();
  else {
    fireEvent(window, new Event('pagehide'));
    expect(agent()).toHaveAttribute('aria-pressed', 'false');
  }
  expect(gateway.to('runPlugin')[0].init.signal?.aborted).toBe(true);
  await waitFor(() => expect(gateway.to('clientRelease')).toHaveLength(1));
  await act(async () => held.finish());
  expect(gateway.to('clientResult')).toHaveLength(0);
  expect(gateway.to('clientRelease')).toHaveLength(1);
});

it.each([[409, 'idle'], [403, 'Another client'], [500, 'Could not connect']])('shows a refusal with status %s', async (status, text) => {
  const { gateway } = harness();
  gateway.answer({ clientExtensions: reply(status) });
  press();
  expect(await screen.findByRole('alert')).toHaveTextContent(text);
  expect(agent()).toHaveAttribute('aria-pressed', 'false');
  expect(gateway.to('clientRelease')).toHaveLength(1);
  expect(gateway.to('clientCalls')).toHaveLength(0);
  gateway.answer({ clientExtensions: {}, clientCalls: { calls: [] } });
  press();
  expect(screen.queryByRole('alert')).toBeNull();
});

it('keeps the grant on a catalog refresh and revokes it on a package change', async () => {
  const { gateway, open } = harness();
  press();
  await waitFor(() => expect(gateway.to('clientResult')).toHaveLength(1));
  open('first', { ...manifest });
  expect(agent()).toHaveAttribute('aria-pressed', 'true');
  expect(gateway.to('clientRelease')).toHaveLength(0);
  open('first', { ...manifest, digest: 'replacement' });
  expect(agent()).toHaveAttribute('aria-pressed', 'false');
  await waitFor(() => expect(gateway.to('clientRelease')).toHaveLength(1));
  expect(gateway.to('clientLease')).toHaveLength(1);
});

it.each([null, false, 0, 'saved'])('sends the worker reply %j without exposing state', async result => {
  const { gateway } = harness();
  gateway.answer({ runPlugin: { ...snapshot, result } });
  press();
  await waitFor(() => expect(gateway.to('clientResult')[0]?.body).toEqual({ status: 'success', result }));
});

it('revokes access on disable and requires fresh consent on re-enable', async () => {
  const { gateway, view } = harness();
  const client = new GatewayClient({ url: 'https://gateway.test', token: 'test-token' });
  const control = (disabled: boolean) => <PluginAgent manifest={{ ...manifest, disabled }} client={client} sid="first" />;
  view.rerender(control(false));
  press();
  await waitFor(() => expect(gateway.to('clientLease')).toHaveLength(1));
  view.rerender(control(true));
  expect(screen.queryByRole('button', { name: 'Agent' })).toBeNull();
  await waitFor(() => expect(gateway.to('clientRelease')).toHaveLength(1));
  view.rerender(control(false));
  expect(agent()).toHaveAttribute('aria-pressed', 'false');
  expect(gateway.to('clientLease')).toHaveLength(1);
});

it('documents string arguments and names the offending field for numeric identifiers', async () => {
  const { gateway } = harness();
  gateway.answer({ clientCalls: { calls: [
    { id: 'one', name: 'kanban.move', args: [], kwargs: { id: 6, column: 'done' } },
  ] } });
  press();
  await waitFor(() => expect(gateway.to('clientResult')[0]?.body).toMatchObject({
    status: 'failure', error: { message: expect.stringMatching(/id.*string/) },
  }));
  expect(pluginExtensions(manifest).extensions[0].symbols[1].doc).toContain('strings');
  expect(gateway.to('runPlugin')).toHaveLength(0);
});
