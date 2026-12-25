// @vitest-environment jsdom
// Machine panels are warmed before settings open. Once they have answered,
// reopening that machine must paint the cached answer immediately instead of flickering.
import { cleanup, fireEvent, screen, waitFor } from '@testing-library/react';
import { mockGateway } from '../test-gateway';
import { renderOpenBands } from '../test-settings';
import { afterEach, describe, expect, it, vi } from 'vitest';

import { SettingsDialog } from './SettingsScreen';
import type { GatewayConn } from '../lib/types';

const MACHINE: GatewayConn = {
  url: 'http://10.0.0.5:7890',
  token: 't',
  id: 'be2c15686eaef0f4',
};

const SERVERS = {
  servers: [
    {
      name: 'files',
      transport: 'stdio',
      enabled: true,
      is_connected: true,
      is_managed: true,
      tools: 3,
      is_killed: false,
      command: 'mcp-files',
    },
  ],
};

/** A machine that answers everything the dialog asks it. */
const ANSWERS = { mcpServers: SERVERS, settings: { revision: 'cached-1', groups: [] }, router: { providers: [] } };

afterEach(() => {
  cleanup();
  globalThis.localStorage?.clear();
  vi.restoreAllMocks();
});

const open = () =>
  renderOpenBands(<SettingsDialog gateways={[MACHINE]} onAddMachine={async () => {}} onClose={() => {}} />);

describe('opening settings for a machine that already answered', () => {
  it('offers Add server after the last server and keeps the header clear', async () => {
    mockGateway(ANSWERS);
    open();
    fireEvent.click(screen.getByRole('button', { name: '10.0.0.5:7890', expanded: false }));
    fireEvent.click(await screen.findByRole('button', { name: 'MCP servers' }));
    const add = await screen.findByRole('button', { name: 'Add an MCP server' });
    const files = await screen.findByText('files');
    const current = document.querySelector('header [aria-current="page"]');
    expect(current).toHaveTextContent(/^MCP servers$/);
    expect(current).toHaveClass('emphasis-strong');
    expect(add.closest('header')).toBeNull();
    expect(add).toHaveTextContent('Add server');
    expect(files.compareDocumentPosition(add) & Node.DOCUMENT_POSITION_FOLLOWING).toBeTruthy();
    expect(screen.queryByRole('heading', { name: 'MCP servers' })).toBeNull();
    fireEvent.click(add);
    expect(screen.getByLabelText('Server name')).toBeVisible();
    expect(screen.queryByRole('button', { name: 'Add an MCP server' })).toBeNull();
    fireEvent.keyDown(screen.getByLabelText('Server name'), { key: 'Escape' });
    expect(screen.getByRole('button', { name: 'Add an MCP server' })).toBeVisible();
    fireEvent.click(screen.getByRole('button', { name: 'Models' }));
    expect(screen.queryByRole('button', { name: 'Add an MCP server' })).toBeNull();
  });

  it('paints the MCP servers and providers in the first open frame', async () => {
    mockGateway(ANSWERS);
    const first = open();
    fireEvent.click(screen.getByRole('button', { name: '10.0.0.5:7890', expanded: false }));
    fireEvent.click(await screen.findByRole('button', { name: 'MCP servers' }));
    await waitFor(() => expect(screen.getByText('files')).toBeVisible());
    first.unmount();

    // A recheck is pending, but the last online verdict and panels are still fresh.
    const quiet = () => new Promise(() => {});
    mockGateway({ mcpServers: quiet, settings: quiet, router: quiet });
    const second = open();
    fireEvent.click(screen.getByRole('button', { name: '10.0.0.5:7890', expanded: false }));
    fireEvent.click(screen.getByRole('button', { name: 'MCP servers' }));
    expect(screen.getByText('files')).toBeVisible();
    expect(screen.queryByText('Checking provider sign-in…')).toBeNull();
    second.unmount();
  });

  // The device route's own refusal is remembered the same way, and is proved
  // beside the panel that reads it
  // (`SettingsScreen.notifications.cache.test.tsx`): this build is the web one,
  // where notifications never ask a machine at all.
});
