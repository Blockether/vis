import { useMemo } from 'react';
import type { Meta, StoryObj } from '@storybook/react-vite';
import { expect, userEvent, waitFor, within } from 'storybook/test';
import type { McpServer } from '../../lib/types';
import { McpServersPanel } from './MachineSettings';
import { OpenBands } from '../../dev/OpenBands';

/**
 * MCP servers start with their enable switch, followed by the name and endpoint.
 * The trailing word reports connection status or the available tool count.
 * Config-file switches show their saved state but cannot edit that file; runtime
 * actions remain available through the row's swipe drawer or overflow menu.
 *
 * The gateway is replaced at the client's own boundary by a fixture that
 * answers the list from memory and echoes every action back into it.
 */
const SERVERS: McpServer[] = [
  {
    name: 'filesystem',
    transport: 'stdio',
    enabled: true,
    is_connected: true,
    is_managed: true,
    is_killed: false,
    tools: 14,
    command: 'npx',
    args: ['-y', '@modelcontextprotocol/server-filesystem', '/workspace'],
    cwd: '/workspace',
  },
  {
    name: 'linear',
    transport: 'streamable_http',
    enabled: true,
    is_connected: false,
    is_managed: true,
    is_killed: false,
    is_authorized: false,
    tools: 0,
    url: 'https://mcp.linear.app/mcp',
  },
  {
    name: 'company-tools',
    transport: 'streamable_http',
    enabled: true,
    is_connected: true,
    is_managed: true,
    is_killed: false,
    is_authorized: true,
    tools: 1,
    url: 'https://gateway.example.com/mcp',
  },
  {
    name: 'scratch',
    transport: 'stdio',
    enabled: true,
    is_connected: false,
    is_managed: true,
    is_killed: true,
    tools: 0,
    command: 'python',
    args: ['-m', 'scratch_mcp'],
  },
  {
    name: 'docs',
    transport: 'stdio',
    enabled: false,
    is_connected: false,
    is_managed: true,
    is_killed: false,
    tools: 0,
    command: 'uvx',
    args: ['mcp-server-docs'],
  },
  {
    name: 'sentry',
    transport: 'streamable_http',
    enabled: true,
    is_connected: false,
    is_managed: false,
    is_killed: false,
    is_authorized: true,
    tools: 0,
    url: 'https://mcp.sentry.dev/mcp',
  },
];

/** A gateway that answers from memory. Every verb lands in the list it serves. */
function fixtureClient(initial: McpServer[]): Parameters<typeof McpServersPanel>[0]['client'] {
  let servers = initial.map((server) => ({ ...server }));
  const update = (name: string, patch: Partial<McpServer>) => {
    servers = servers.map((server) => (server.name === name ? { ...server, ...patch } : server));
    return servers.find((server) => server.name === name)!;
  };
  const client = {
    cachedMcpServers: () => servers,
    mcpServers: async () => servers,
    setMcpServerEnabled: async (name: string, enabled: boolean) => update(name, { enabled }),
    killMcpServer: async (name: string) => update(name, { is_killed: true, is_connected: false }),
    startMcpServer: async (name: string) => update(name, { is_killed: false, is_connected: true }),
    deleteMcpServer: async (name: string) => {
      servers = servers.filter((server) => server.name !== name);
    },
    mcpAuthLogout: async (name: string) =>
      update(name, { is_authorized: false, is_connected: false }),
    testMcpServer: async (name: string) => ({ name, tools: [] }),
    saveMcpServer: async (name: string, spec: McpServer) => update(name, spec),
  };
  return client as unknown as Parameters<typeof McpServersPanel>[0]['client'];
}

/** One fixture gateway per mount, so a story's presses never leak into the next. */
function Panel({ servers }: { servers: McpServer[] }) {
  const client = useMemo(() => fixtureClient(servers), [servers]);
  return <McpServersPanel client={client} />;
}

const meta = {
  title: 'Settings/Machines/Machine settings',
  component: Panel,
  // These stories show what the bands hold, so every band starts open.
  decorators: [
    (Story) => (
      <OpenBands>
        <Story />
      </OpenBands>
    ),
  ],
  parameters: { layout: 'padded' },
} satisfies Meta<typeof Panel>;

export default meta;
type Story = StoryObj<typeof meta>;

/** Every reach a server can have: connected, waiting for sign-in, killed, off, and a config-file tier. */
export const AllStates: Story = {
  args: { servers: SERVERS },
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement);
    for (const server of SERVERS) {
      const control = canvas.getByRole('switch', {
        name: `${server.name} MCP server: ${server.enabled ? 'on' : 'off'}`,
      });
      const row = canvas.getByRole('button', { name: new RegExp(`^${server.name}`) });
      await expect(row.contains(control)).toBe(false);
      await expect(row.querySelector('svg[class*="lucide-circle"]')).toBeNull();
      await expect(control).toHaveAttribute('aria-checked', String(server.enabled));
      if (!server.is_managed) {
        await expect(control).toBeDisabled();
        await expect(control).toHaveAccessibleDescription(/config file; edit it there/i);
      }
    }
    // Issue 458: a signed-out server's Sign in is a button on the row itself, not a
    // status word beside the chevron with the verb hidden in the row menu.
    const signIn = canvas.getByRole('button', { name: 'Sign in to linear' });
    await expect(signIn).toBeVisible();
    await expect(canvas.getByRole('button', { name: /^linear/ }).contains(signIn)).toBe(false);
    await expect(signIn.closest('[role="group"]')).toBeNull();
    const control = canvas.getByRole('switch', { name: 'filesystem MCP server: on' });
    const row = canvas.getByRole('button', { name: /^filesystem/ });
    control.focus();
    await userEvent.keyboard('[Space]');
    await waitFor(() => expect(control).toHaveAttribute('aria-checked', 'false'));
    await waitFor(() => expect(control).not.toBeDisabled());
    await expect(row).toHaveAttribute('aria-expanded', 'false');
    control.focus();
    await userEvent.keyboard('[Enter]');
    await waitFor(() => expect(control).toHaveAttribute('aria-checked', 'true'));
    await userEvent.click(row);
    await expect(canvas.getByRole('region', { name: 'filesystem details' })).toBeVisible();
    await expect(control).toHaveAttribute('aria-checked', 'true');
    await userEvent.click(row);
  },
};

/** Removing asks in the row itself, at the row's own height. */
export const Removing: Story = {
  ...AllStates,
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement);
    await userEvent.click(canvas.getByRole('button', { name: 'Remove scratch from this machine' }));
    await expect(canvas.getByRole('group', { name: 'Remove scratch?' })).toBeVisible();
    await userEvent.click(canvas.getByRole('button', { name: 'No, keep' }));
    await expect(canvas.getByRole('button', { name: /^scratch/ })).toBeVisible();
  },
};

/** Home paths stay compact, and long detail values wrap without breaking every word. */
export const HomePaths: Story = {
  args: {
    servers: [
      {
        name: 'opennews',
        transport: 'stdio',
        enabled: true,
        is_connected: true,
        is_managed: false,
        is_killed: false,
        tools: 24,
        command: '/Users/ana/.vis/mcp-servers/opennews/.venv/bin/opennews-mcp',
        args: ['--label', 'daily news', '--collection', 'international-market-news-archive'.repeat(4)],
        cwd: '/Users/ana/.vis/mcp-servers/opennews',
      },
    ],
  },
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement);
    const row = canvas.getByRole('button', { name: /^opennews/ });
    await userEvent.click(row);
    const details = canvas.getByRole('region', { name: 'opennews details' });
    const command = within(details).getByText(/opennews-mcp$/);
    await expect(command).toHaveTextContent('~/.vis/mcp-servers/opennews/.venv/bin/opennews-mcp');
    // Prefer folder boundaries over a short first line ending at the first hyphen.
    await expect(command.querySelectorAll('wbr')).toHaveLength(6);
    await expect(
      within(row).getByText('~/.vis/mcp-servers/opennews/.venv/bin/opennews-mcp'),
    ).toBeVisible();
    await expect(details).toHaveTextContent('~/.vis/mcp-servers/opennews');
    await userEvent.click(row);
    await expect(canvas.queryByRole('region', { name: 'opennews details' })).not.toBeInTheDocument();
    await userEvent.click(row);
  },
};

/**
 * An edit shows each stored env or header name as one masked row. The gateway never
 * sends the values. A row that keeps the mask keeps its value; a deleted row removes it.
 */
export const EditStoredValues: Story = {
  args: {
    servers: [
      {
        name: 'search',
        transport: 'stdio',
        enabled: true,
        is_connected: true,
        is_managed: true,
        is_killed: false,
        tools: 6,
        command: 'npx',
        args: ['-y', '@example/search-mcp'],
        env_names: ['API_KEY', 'REGION', 'OLD_FLAG'],
      },
      {
        name: 'tickets',
        transport: 'streamable_http',
        enabled: true,
        is_connected: true,
        is_managed: true,
        is_killed: false,
        is_authorized: true,
        tools: 9,
        url: 'https://tickets.example.com/mcp',
        header_names: ['Authorization', 'X-Team'],
      },
    ],
  },
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement);
    await userEvent.click(canvas.getByRole('button', { name: 'Edit search' }));
    const env = canvas.getByLabelText(/^Environment variables/);
    await expect(env).toHaveValue('API_KEY=•••\nREGION=•••\nOLD_FLAG=•••');
    await expect(canvas.getByText(/••• keeps the stored value/)).toBeVisible();
  },
};
