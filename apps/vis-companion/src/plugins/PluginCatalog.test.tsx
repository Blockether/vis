// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { GatewayClient } from '../lib/gateway';
import { mockGateway } from '../test-gateway';
import { PluginPanel } from './PluginPanel';

vi.mock('./views.generated', async importOriginal => {
  const generated = await importOriginal<typeof import('./views.generated')>();
  const notes = { manifest: { id: 'notes', title: 'Notes', description: 'Take notes.' } };
  return { ...generated, apps: { ...generated.apps, notes } };
});

afterEach(cleanup);

it('only reads the selected app and lets the user return to the catalog', async () => {
  const gateway = mockGateway({ runPlugin: { installed: false, state: null } });
  const client = new GatewayClient({ url: 'https://gateway.test', token: 'test-token' });
  render(<PluginPanel client={client} sid="catalog" />);
  expect(screen.getByRole('button', { name: /Notes/ })).toBeVisible();
  expect(gateway.to('runPlugin')).toHaveLength(0);
  fireEvent.click(screen.getByRole('button', { name: /Kanban/ }));
  expect(await screen.findByRole('button', { name: 'Install Kanban' })).toBeVisible();
  expect(gateway.to('runPlugin').map(call => call.body)).toEqual([{ id: 'kanban', operation: 'read' }]);
  fireEvent.click(screen.getByRole('button', { name: 'All apps' }));
  expect(screen.getByRole('button', { name: /Notes/ })).toBeVisible();
});
