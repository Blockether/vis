// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { GatewayClient } from '../lib/gateway';
import type { PluginSnapshot } from '../lib/wire.generated';
import { inOrder, mockGateway, reply } from '../test-gateway';
import { PluginPanel } from './PluginPanel';

const available = { installed: false, state: null } satisfies PluginSnapshot;
const installed = { installed: true, state: { revision: 0, cards: [] } } satisfies PluginSnapshot;
const edited = { installed: true, state: {
  revision: 1, cards: [{ id: 'task-1', title: 'Ship', column: 'todo' }],
} } satisfies PluginSnapshot;

afterEach(() => {
  cleanup();
  vi.restoreAllMocks();
});

function open() {
  const client = new GatewayClient({ url: 'https://gateway.test', token: 'test-token' });
  return render(<PluginPanel client={client} sid="kanban" />);
}

function click(name: string) {
  fireEvent.click(screen.getByRole('button', { name }));
}

function resume() {
  const panel = screen.getByRole('region', { name: 'Apps' });
  vi.spyOn(panel, 'getClientRects').mockReturnValue(Object.assign([new DOMRect()], { item: () => null }));
  fireEvent(document, new Event('visibilitychange'));
}

it('installs, keeps the same draft across surfaces and confirms uninstall', async () => {
  const gateway = mockGateway({ runPlugin: inOrder(available, installed, edited, available) });
  open();
  fireEvent.click(await screen.findByRole('button', { name: 'Install Kanban' }));
  const input = await screen.findByRole('textbox', { name: 'New task' });
  fireEvent.change(input, { target: { value: 'Ship' } });
  click('Full screen');
  expect(screen.getByRole('dialog')).toContainElement(input);
  click('Exit full screen');
  expect(screen.getByRole('textbox', { name: 'New task' })).toBe(input);
  expect(input).toHaveValue('Ship');
  click('Add');
  expect(await screen.findByText('Ship')).toBeVisible();
  click('App options');
  fireEvent.click(screen.getByRole('menuitem', { name: 'Uninstall Kanban' }));
  expect(gateway.to('runPlugin')).toHaveLength(3);
  click('Uninstall');
  expect(await screen.findByRole('button', { name: 'Install Kanban' })).toBeEnabled();
  expect(gateway.to('runPlugin').map(call => call.body)).toEqual([
    { id: 'kanban', operation: 'read' },
    { id: 'kanban', operation: 'install' },
    { id: 'kanban', operation: 'dispatch', revision: 0, action: { kind: 'add', title: 'Ship' } },
    { id: 'kanban', operation: 'uninstall' },
  ]);
});

it('picks up installation on a second device and ignores an earlier read after an edit', async () => {
  const gateway = mockGateway({ runPlugin: inOrder(available, installed) });
  open();
  await screen.findByRole('button', { name: 'Install Kanban' });
  resume();
  const input = await screen.findByRole('textbox', { name: 'New task' });
  let resolve!: (value: PluginSnapshot) => void;
  const held = new Promise<PluginSnapshot>(done => { resolve = done; });
  gateway.answer({ runPlugin: inOrder(held, edited) });
  resume();
  fireEvent.change(input, { target: { value: 'Ship' } });
  click('Add');
  expect(await screen.findByText('Ship')).toBeVisible();
  await act(async () => resolve(installed));
  expect(screen.getByText('Ship')).toBeVisible();
});

it('refreshes a board after a conflict and leaves the unsent title intact', async () => {
  const gateway = mockGateway({ runPlugin: inOrder(installed, reply(409), edited) });
  open();
  const input = await screen.findByRole('textbox', { name: 'New task' });
  fireEvent.change(input, { target: { value: 'Check the release' } });
  click('Add');
  await waitFor(() => expect(gateway.to('runPlugin')).toHaveLength(3));
  expect(await screen.findByText('Ship')).toBeVisible();
  expect(input).toHaveValue('Check the release');
  expect(screen.getByRole('alert')).toBeVisible();
});
