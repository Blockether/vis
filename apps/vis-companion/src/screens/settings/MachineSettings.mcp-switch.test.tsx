// @vitest-environment jsdom
import { act, cleanup, fireEvent, screen, waitFor } from '@testing-library/react';
import { renderOpenBands } from '../../test-settings';
import { afterEach, expect, it, vi } from 'vitest';
import type { GatewayClient } from '../../lib/gateway';
import type { McpServer } from '../../lib/types';
import { McpServersPanel } from './MachineSettings';

const SERVER: McpServer = {
  name: 'linear',
  transport: 'streamable_http',
  enabled: true,
  is_connected: true,
  is_managed: true,
  is_killed: false,
  is_authorized: true,
  tools: 66,
  url: 'https://mcp.linear.app/mcp',
};

afterEach(cleanup);

async function openServer(patch: Partial<McpServer> = {}) {
  let server = { ...SERVER, ...patch };
  const client = {
    cachedMcpServers: () => [server],
    mcpServers: vi.fn(async () => [server]),
    setMcpServerEnabled: vi.fn(async (_name: string, enabled: boolean) => {
      server = { ...server, enabled };
      return server;
    }),
  };
  renderOpenBands(<McpServersPanel client={client as unknown as GatewayClient} />);
  await waitFor(() => expect(client.mcpServers).toHaveBeenCalledOnce());
  return {
    client,
    control: screen.getByRole('switch', { name: /^linear MCP server:/ }),
    row: screen.getByRole('group', { name: 'linear' }),
  };
}

// Regression: the requested leading switch replaces the status mark, rather than
// remaining after the disclosure and overflow actions at the far right.
it('puts one independent switch after the server name without a disclosure', async () => {
  const { client, control, row } = await openServer();
  expect(row.compareDocumentPosition(control) & Node.DOCUMENT_POSITION_FOLLOWING).not.toBe(0);
  expect(screen.getAllByRole('switch')).toHaveLength(1);
  expect(row.contains(control)).toBe(false);
  expect(control).toHaveAttribute('aria-checked', 'true');
  fireEvent.click(control);
  expect(screen.getByRole('status', { name: 'linear: Saving…' })).toBeVisible();
  await waitFor(() => expect(control).toHaveAttribute('aria-checked', 'false'));
  const indicator = await screen.findByRole('status', { name: 'linear: Saved' });
  expect(indicator).toBeVisible();
  expect(indicator.textContent).toBe('');
  expect(indicator).toHaveAttribute('title', 'Saved');
  expect(indicator.firstElementChild).not.toBeNull();
  expect(client.setMcpServerEnabled).toHaveBeenCalledExactlyOnceWith('linear', false, undefined);
  expect(row).not.toHaveAttribute('aria-expanded');
  fireEvent.click(row);
  expect(screen.queryByRole('region', { name: 'linear details' })).toBeNull();
  expect(client.setMcpServerEnabled).toHaveBeenCalledTimes(1);
});

it.each([true, false])('keeps a config-file switch read-only when enabled=%s', async (enabled) => {
  const { client, control, row } = await openServer({ is_managed: false, enabled });
  expect(control).toBeDisabled();
  expect(control).toHaveAttribute('aria-checked', String(enabled));
  expect(control).toHaveAccessibleDescription(/config file; edit it there/i);
  fireEvent.click(control);
  expect(client.setMcpServerEnabled).not.toHaveBeenCalled();
  fireEvent.click(row);
  expect(screen.queryByRole('region', { name: 'linear details' })).toBeNull();
});

it('uses the confirmed MCP row without waiting for the inventory refresh', async () => {
  const { client, control, row } = await openServer();
  client.mcpServers.mockImplementationOnce(() => new Promise(() => {}));
  fireEvent.click(control);
  await waitFor(() => expect(control).toBeEnabled());
  expect(control).not.toBeChecked();
  expect(row).toHaveAccessibleDescription('Disabled');
  expect(client.mcpServers).toHaveBeenCalledTimes(2);
});

// Regression: a server that never finishes connecting kept showing `connecting`
// even after the panel stopped polling. Each server needs its own deadline.
it('shows unhealthy after 30 seconds of silence without timing out another server', async () => {
  const first = {
    ...SERVER,
    name: 'iMCP',
    transport: 'stdio' as const,
    command: '/Applications/iMCP.app/Contents/MacOS/imcp-server',
    url: undefined,
    is_connected: false,
  };
  const second = { ...first, name: 'other' };
  let rows = [first];
  const client = {
    cachedMcpServers: () => rows,
    mcpServers: vi.fn(async () => [...rows]),
  };
  vi.useFakeTimers();
  try {
    renderOpenBands(<McpServersPanel client={client as unknown as GatewayClient} />);
    await act(async () => vi.advanceTimersByTimeAsync(0));
    expect(client.mcpServers).toHaveBeenCalledOnce();
    expect(screen.getByRole('group', { name: 'iMCP' })).toHaveAccessibleDescription('Connecting');
    await act(async () => vi.advanceTimersByTimeAsync(10_000));
    rows = [first, second];
    await act(async () => vi.advanceTimersByTimeAsync(1_500));
    expect(screen.getByRole('group', { name: 'other' })).toHaveAccessibleDescription('Connecting');
    await act(async () => vi.advanceTimersByTimeAsync(18_500));
    expect(screen.getByRole('group', { name: 'iMCP' })).toHaveAccessibleDescription('Unhealthy — could not connect');
    expect(screen.getByRole('group', { name: 'other' })).toHaveAccessibleDescription('Connecting');
    await act(async () => vi.advanceTimersByTimeAsync(11_500));
    expect(screen.getByRole('group', { name: 'other' })).toHaveAccessibleDescription('Unhealthy — could not connect');
    const calls = client.mcpServers.mock.calls.length;
    await act(async () => vi.advanceTimersByTimeAsync(30_000));
    expect(client.mcpServers).toHaveBeenCalledTimes(calls);
  } finally {
    vi.useRealTimers();
  }
});

it('shows unhealthy even when the inventory request itself never answers', async () => {
  const server = { ...SERVER, is_connected: false };
  const client = {
    cachedMcpServers: () => [server],
    mcpServers: vi.fn(() => new Promise<McpServer[]>(() => {})),
  };
  vi.useFakeTimers();
  try {
    renderOpenBands(<McpServersPanel client={client as unknown as GatewayClient} />);
    expect(screen.getByRole('group', { name: 'linear' })).toHaveAccessibleDescription('Connecting');
    await act(async () => vi.advanceTimersByTimeAsync(30_000));
    expect(screen.getByRole('group', { name: 'linear' })).toHaveAccessibleDescription('Unhealthy — could not connect');
    const calls = client.mcpServers.mock.calls.length;
    await act(async () => vi.advanceTimersByTimeAsync(30_000));
    expect(client.mcpServers).toHaveBeenCalledTimes(calls);
  } finally {
    vi.useRealTimers();
  }
});

it('shows enable intent while busy without changing runtime status, then rolls back on refusal', async () => {
  const { client, control, row } = await openServer();
  let reject!: (error: Error) => void;
  client.setMcpServerEnabled.mockImplementationOnce(
    () =>
      new Promise((_resolve, fail) => {
        reject = fail;
      }),
  );
  fireEvent.click(control);
  expect(control).toHaveAttribute('aria-busy', 'true');
  expect(control).not.toBeChecked();
  expect(row).toHaveAccessibleDescription('Connected');
  expect(control).toBeDisabled();
  fireEvent.click(control);
  expect(client.setMcpServerEnabled).toHaveBeenCalledTimes(1);
  reject(new Error('Could not save MCP server'));
  await screen.findByText('Could not save MCP server');
  expect(control).toHaveAttribute('aria-checked', 'true');
  expect(control).not.toBeDisabled();
  expect(row).not.toHaveAttribute('aria-expanded');
  fireEvent.click(control);
  await waitFor(() => expect(control).toHaveAttribute('aria-checked', 'false'));
  expect(client.setMcpServerEnabled).toHaveBeenCalledTimes(2);
  expect(screen.queryByText('Could not save MCP server')).toBeNull();
});

it('marks a failed switch on the server row and rolls back its state', async () => {
  const { client, control } = await openServer();
  client.setMcpServerEnabled.mockRejectedValueOnce(new Error('Unavailable'));
  fireEvent.click(control);
  expect(control).not.toBeChecked();
  expect(await screen.findByRole('status', { name: 'linear: Not saved' })).toBeVisible();
  expect(control).toBeChecked();
});
