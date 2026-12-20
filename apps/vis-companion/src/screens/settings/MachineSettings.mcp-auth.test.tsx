// @vitest-environment jsdom
import { cleanup, fireEvent, screen, waitFor } from '@testing-library/react';
import { renderOpenBands } from '../../test-settings';
import { afterEach, expect, it, vi } from 'vitest';
import type { GatewayClient } from '../../lib/gateway';
import type { McpServer, McpServerInput, SettingsTarget } from '../../lib/types';
import { McpServersPanel } from './MachineSettings';

const PROJECT: SettingsTarget = { scope: 'project', target_id: 'p1' };

const SERVER: McpServer = {
  name: 'work',
  transport: 'streamable_http',
  enabled: true,
  is_connected: false,
  status: 'disconnected',
  is_managed: true,
  is_killed: false,
  is_authorized: false,
  tools: 0,
  url: 'https://mcp.example.com/mcp',
  source: 'project',
};

afterEach(cleanup);

function gateway(server: McpServer) {
  return {
    cachedMcpServers: () => [server],
    mcpServers: vi.fn(async () => [server]),
    mcpAuthStart: vi.fn(() => new Promise(() => {})),
    testMcpServer: vi.fn(async (name: string) => ({ name, is_connected: true, needs_auth: false, tools: [] })),
    saveMcpServer: vi.fn(async (_name: string, _server: McpServerInput) => server),
  };
}

// Regression: project, group and session settings hid every OAuth verb, so a
// scoped server that asked for a sign-in could never connect.
it('offers sign-in for a project server that asks for it, and signs in at that scope', async () => {
  vi.spyOn(window, 'open').mockReturnValue(null);
  const client = gateway({ ...SERVER, needs_auth: true });
  renderOpenBands(<McpServersPanel client={client as unknown as GatewayClient} target={PROJECT} />);
  fireEvent.click(await screen.findByText('Sign in required'));
  expect(screen.queryByLabelText('Streamable HTTP endpoint')).toBeNull();
  await waitFor(() => expect(client.mcpAuthStart).toHaveBeenCalledExactlyOnceWith('work', PROJECT));
});

// Regression: a server with its own bearer token, or a public one, was told to sign in.
it.each([
  ['a bearer token', { header_names: ['Authorization'], needs_auth: false }],
  ['a public server', { needs_auth: false }],
  ['a connected public server', { needs_auth: false, is_connected: true, status: 'connected' }],
])('does not ask %s to sign in', async (_kind, patch) => {
  const client = gateway({ ...SERVER, is_override: true, ...patch } as McpServer);
  renderOpenBands(<McpServersPanel client={client as unknown as GatewayClient} target={PROJECT} />);
  await waitFor(() => expect(client.mcpServers).toHaveBeenCalledOnce());
  const menu = await screen.findByRole('button', { name: 'Actions for work', hidden: true });
  expect(menu.parentElement).toHaveClass('w-10', 'sm:w-12', 'justify-center');
  expect(screen.queryByRole('button', { name: 'Sign in to work' })).toBeNull();
  expect(screen.queryByRole('button', { name: 'Sign in to work with OAuth', hidden: true })).toBeNull();
});

// Regression: there was no bearer token field, and scoped forms had no headers at all.
it('saves a bearer token as the Authorization header of a project server', async () => {
  const client = gateway(SERVER);
  renderOpenBands(<McpServersPanel client={client as unknown as GatewayClient} target={PROJECT} />);
  const add = screen.getByRole('button', { name: 'Add an MCP server' });
  expect(add.className).not.toMatch(/(?:^|\s)translate-x-\d/);
  fireEvent.click(add);
  fireEvent.click(screen.getByRole('button', { name: 'Streamable HTTP' }));
  fireEvent.change(screen.getByLabelText('Server name'), { target: { value: 'api' } });
  fireEvent.change(screen.getByLabelText('Streamable HTTP endpoint'), {
    target: { value: 'https://api.example.com/mcp' },
  });
  fireEvent.change(screen.getByLabelText(/^Bearer token/), { target: { value: 'Bearer kb-test-token' } });
  fireEvent.change(screen.getByLabelText(/^Other headers/), { target: { value: 'X-Team: blue' } });
  fireEvent.pointerDown(document.body);
  const spec = {
    transport: 'streamable_http',
    url: 'https://api.example.com/mcp',
    headers: { 'X-Team': 'blue', Authorization: 'Bearer kb-test-token' },
  };
  await waitFor(() => expect(client.saveMcpServer).toHaveBeenCalledExactlyOnceWith('api', spec, PROJECT));
  expect(client.testMcpServer).toHaveBeenCalledExactlyOnceWith('api', spec, PROJECT);
});

// Regression: deleting the stored token row while entering new headers kept the token.
it('removes a stored token when its row is deleted', async () => {
  const client = gateway({ ...SERVER, header_names: ['Authorization'], needs_auth: false });
  renderOpenBands(<McpServersPanel client={client as unknown as GatewayClient} target={PROJECT} />);
  await waitFor(() => expect(client.mcpServers).toHaveBeenCalledOnce());
  fireEvent.click(screen.getByRole('button', { name: 'Edit work', hidden: true }));
  expect(screen.getByLabelText(/^Other headers/)).toHaveValue('Authorization: •••');
  fireEvent.change(screen.getByLabelText(/^Other headers/), { target: { value: 'X-Team: red' } });
  fireEvent.pointerDown(document.body);
  await waitFor(() =>
    expect(client.saveMcpServer).toHaveBeenCalledWith(
      'work',
      expect.objectContaining({ headers: { 'X-Team': 'red' } }),
      PROJECT,
    ),
  );
});

// Regression: a change to one stored value made the person enter all the others again.
it('keeps the masked stored values by name and sends only the changed ones', async () => {
  const stdio: McpServer = {
    ...SERVER,
    transport: 'stdio',
    url: undefined,
    command: 'npx',
    args: ['server'],
    env_names: ['API_KEY', 'REGION', 'OLD'],
    needs_auth: false,
  };
  const client = gateway(stdio);
  renderOpenBands(<McpServersPanel client={client as unknown as GatewayClient} target={PROJECT} />);
  await waitFor(() => expect(client.mcpServers).toHaveBeenCalledOnce());
  fireEvent.click(screen.getByRole('button', { name: 'Edit work', hidden: true }));
  const env = screen.getByLabelText(/^Environment variables/);
  expect(env).toHaveValue('API_KEY=•••\nREGION=•••\nOLD=•••');
  expect(document.body.innerHTML).not.toContain('kb-');
  fireEvent.change(env, { target: { value: 'API_KEY=•••\nREGION=eu-west-1' } });
  fireEvent.pointerDown(document.body);
  const spec = { enabled: true, transport: 'stdio', command: 'npx', args: ['server'], env: { REGION: 'eu-west-1' } };
  const keep = { keep_env: ['API_KEY'] };
  await waitFor(() => expect(client.saveMcpServer).toHaveBeenCalledExactlyOnceWith('work', spec, PROJECT, keep));
  expect(client.testMcpServer).toHaveBeenCalledExactlyOnceWith('work', spec, PROJECT, keep);
});

it.each([
  ['/Applications/iMCP.app/Contents/MacOS/imcp-server', 'imcp-server'],
  ['C:\\Tools\\MCP\\files.exe', 'files.exe'],
  ['npx', 'npx'],
])('keeps only the program name in the tooltip until editing %s', async (command, short) => {
  const client = gateway({ ...SERVER, transport: 'stdio', command, url: undefined });
  renderOpenBands(<McpServersPanel client={client as unknown as GatewayClient} target={PROJECT} />);
  expect(await screen.findByTitle(short)).toBeVisible();
  if (short !== command) expect(document.body.innerHTML).not.toContain(command);
  fireEvent.click(screen.getByTitle(short));
  expect(screen.getByLabelText('Executable')).toHaveValue(command);
  expect(screen.queryByRole('button', { name: 'Save here' })).toBeNull();
  expect(screen.queryByRole('button', { name: 'Cancel' })).toBeNull();
  fireEvent.change(screen.getByLabelText('Executable'), { target: { value: 'another' } });
  fireEvent.keyDown(screen.getByLabelText('Executable'), { key: 'Escape' });
  expect(client.testMcpServer).not.toHaveBeenCalled();
  expect(screen.queryByLabelText('Executable')).toBeNull();
  expect(screen.getByTitle(short)).toBeVisible();
});

it('keeps the endpoint path and port intact when opening the host for editing', async () => {
  const url = 'https://mcp.example.com:8443/tools/mcp';
  const client = gateway({ ...SERVER, url });
  renderOpenBands(<McpServersPanel client={client as unknown as GatewayClient} target={PROJECT} />);
  fireEvent.click(await screen.findByTitle('mcp.example.com:8443'));
  expect(screen.getByLabelText('Streamable HTTP endpoint')).toHaveValue(url);
});

it('opens the editor from the name and keeps the switch independent', async () => {
  const client = { ...gateway(SERVER), setMcpServerEnabled: vi.fn(async () => ({ ...SERVER, enabled: false })) };
  renderOpenBands(<McpServersPanel client={client as unknown as GatewayClient} target={PROJECT} />);
  const name = await screen.findByText('work');
  expect(name.closest('button')?.querySelector('.vis-icon-chevron-right')).toBeVisible();
  fireEvent.click(screen.getByRole('switch'));
  await waitFor(() => expect(client.setMcpServerEnabled).toHaveBeenCalledWith('work', false, PROJECT));
  expect(screen.queryByLabelText('Streamable HTTP endpoint')).toBeNull();
  fireEvent.click(screen.getByText('work'));
  expect(screen.getByLabelText('Streamable HTTP endpoint')).toHaveValue(SERVER.url);
  expect(screen.getByRole('group', { name: 'Edit work' })).toHaveClass('settings-expanded');
});

// Regression: a working server with its key in the URL said "Not signed in",
// and the screen showed the key.
it('shows no sign-in for a key-in-URL server and hides the key', async () => {
  const url = 'https://mcp.example.com/?access=kb-url-key';
  const client = gateway({ ...SERVER, url, needs_auth: false, is_connected: true, status: 'connected', tools: 4 } as McpServer);
  renderOpenBands(<McpServersPanel client={client as unknown as GatewayClient} target={PROJECT} />);
  await waitFor(() => expect(client.mcpServers).toHaveBeenCalledOnce());
  fireEvent.click(screen.getByText('work'));
  expect(screen.queryByRole('region', { name: 'work details' })).toBeNull();
  expect(screen.getByText('Connected')).toBeVisible();
  expect(screen.queryByText(/\d+ tools?/)).toBeNull();
  expect(screen.getByLabelText('Streamable HTTP endpoint')).toHaveValue('');
  expect(screen.queryByText('Sign-in')).toBeNull();
  expect(document.body).not.toHaveTextContent('kb-url-key');
  expect(document.body.innerHTML).not.toContain('kb-url-key');
  fireEvent.change(screen.getByLabelText(/^Other headers/), { target: { value: 'X-Team: red' } });
  fireEvent.pointerDown(document.body);
  await waitFor(() => expect(client.saveMcpServer).toHaveBeenCalledWith('work', expect.objectContaining({ url }), PROJECT));
});

// Regression: on a phone, closing the add form after a save left the page below
// the list, so the new server was out of view.
it('scrolls the saved server into view without opening a details panel', async () => {
  const added: McpServer = { ...SERVER, name: 'api', url: 'https://api.example.com/mcp', is_connected: true, status: 'connected', tools: 3 };
  const client = gateway(SERVER);
  client.mcpServers.mockResolvedValueOnce([SERVER]).mockResolvedValue([SERVER, added]);
  client.saveMcpServer.mockResolvedValue(added);
  const scroll = vi.spyOn(Element.prototype, 'scrollIntoView');
  renderOpenBands(<McpServersPanel client={client as unknown as GatewayClient} target={PROJECT} />);
  await waitFor(() => expect(client.mcpServers).toHaveBeenCalledOnce());
  fireEvent.click(screen.getByRole('button', { name: 'Add an MCP server' }));
  fireEvent.click(screen.getByRole('button', { name: 'Streamable HTTP' }));
  fireEvent.change(screen.getByLabelText('Server name'), { target: { value: 'api' } });
  fireEvent.change(screen.getByLabelText('Streamable HTTP endpoint'), { target: { value: added.url } });
  fireEvent.pointerDown(document.body);
  expect(screen.getByLabelText('Server name')).toBeDisabled();
  expect(await screen.findByText('api')).toBeVisible();
  expect(screen.getByText('Connected')).toBeVisible();
  expect(screen.queryByText(/\d+ tools?/)).toBeNull();
  expect(screen.queryByRole('region', { name: 'api details' })).toBeNull();
  await waitFor(() =>
    expect(scroll.mock.contexts).toContainEqual(document.querySelector('[data-mcp-server="api"]')),
  );
  scroll.mockRestore();
});

it('saves once when focus moves to another field and restores the draft on failure', async () => {
  const client = gateway(SERVER);
  client.testMcpServer.mockRejectedValueOnce(new Error('Host unavailable'));
  renderOpenBands(<McpServersPanel client={client as unknown as GatewayClient} target={PROJECT} />);
  fireEvent.click(await screen.findByText('work'));
  const endpoint = screen.getByLabelText('Streamable HTTP endpoint');
  const headers = screen.getByLabelText(/^Other headers/);
  const url = 'https://updated.example.com/mcp';
  fireEvent.change(endpoint, { target: { value: url } });
  const indicator = screen.getByRole('status', { name: 'work: Unsaved' });
  expect(indicator).toBeVisible();
  expect(indicator.textContent).toBe('');
  expect(indicator).toHaveAttribute('title', 'Unsaved');
  expect(indicator.firstElementChild).not.toBeNull();
  expect(screen.getByRole('status', { name: 'Streamable HTTP endpoint: Unsaved' })).toBeVisible();
  expect(screen.queryByRole('status', { name: 'Other headers: Unsaved' })).toBeNull();
  fireEvent.blur(endpoint, { relatedTarget: headers });
  expect(client.testMcpServer).toHaveBeenCalledTimes(1);
  expect(headers).toBeEnabled();
  fireEvent.blur(headers, { relatedTarget: document.body });
  expect(endpoint).toBeDisabled();
  expect(screen.getByRole('status', { name: 'work: Saving…' })).toBeVisible();
  expect(screen.getByRole('status', { name: 'Streamable HTTP endpoint: Saving…' })).toBeVisible();
  expect(await screen.findByText('Host unavailable')).toBeVisible();
  expect(endpoint).toHaveValue(url);
  expect(endpoint).toBeEnabled();
  expect(screen.getByRole('status', { name: 'work: Not saved' })).toBeVisible();
  expect(screen.getByRole('status', { name: 'Streamable HTTP endpoint: Not saved' })).toBeVisible();
  expect(client.testMcpServer).toHaveBeenCalledTimes(1);
  expect(client.saveMcpServer).not.toHaveBeenCalled();
  fireEvent.pointerDown(document.body);
  await waitFor(() => expect(client.saveMcpServer).toHaveBeenCalledTimes(1));
  expect(await screen.findByRole('status', { name: 'work: Saved' })).toBeVisible();
  expect(screen.queryByLabelText('Streamable HTTP endpoint')).toBeNull();
});

it('closes an unchanged server without probing it', async () => {
  const client = gateway(SERVER);
  renderOpenBands(<McpServersPanel client={client as unknown as GatewayClient} target={PROJECT} />);
  fireEvent.click(await screen.findByText('work'));
  fireEvent.pointerDown(document.body);
  expect(screen.queryByLabelText('Streamable HTTP endpoint')).toBeNull();
  expect(client.testMcpServer).not.toHaveBeenCalled();
});

it('rejects a malformed line even when another header is valid', async () => {
  const client = gateway(SERVER);
  renderOpenBands(<McpServersPanel client={client as unknown as GatewayClient} target={PROJECT} />);
  fireEvent.click(await screen.findByText('work'));
  fireEvent.change(screen.getByLabelText(/^Other headers/), { target: { value: 'X-Team: blue\nBroken' } });
  fireEvent.pointerDown(document.body);
  expect(screen.getByText('Write each header as Name: value.')).toBeVisible();
  expect(client.testMcpServer).not.toHaveBeenCalled();
});

it('saves a changed server exactly once on back even without a field blur', async () => {
  const client = gateway(SERVER);
  const view = renderOpenBands(<McpServersPanel client={client as unknown as GatewayClient} target={PROJECT} />);
  fireEvent.click(await screen.findByText('work'));
  const url = 'https://updated.example.com/mcp';
  fireEvent.change(screen.getByLabelText('Streamable HTTP endpoint'), { target: { value: url } });
  fireEvent.popState(window);
  expect(client.testMcpServer).toHaveBeenCalledTimes(1);
  view.unmount();
  await waitFor(() => expect(client.saveMcpServer).toHaveBeenCalledExactlyOnceWith('work', expect.objectContaining({ url }), PROJECT));
});

it('uses only the gateway icon in both the server row and editor', async () => {
  const favicon = 'data:image/png;base64,AAAA';
  const client = gateway({ ...SERVER, favicon });
  renderOpenBands(<McpServersPanel client={client as unknown as GatewayClient} target={PROJECT} />);
  const button = await screen.findByRole('button', { name: 'Edit work' });
  expect(button.querySelector('img')).toHaveAttribute('src', favicon);
  fireEvent.click(button);
  expect(screen.getByRole('button', { name: 'Collapse work' }).querySelector('img')).toHaveAttribute('src', favicon);
});

it.each([false, true])('tabs through MCP fields and saves while the next field stays editable (new %s)', async (creating) => {
  const client = gateway(SERVER);
  renderOpenBands(<McpServersPanel client={client as unknown as GatewayClient} target={PROJECT} />);
  if (creating) {
    fireEvent.click(screen.getByRole('button', { name: 'Add an MCP server' }));
    fireEvent.click(screen.getByRole('button', { name: 'Streamable HTTP' }));
    const name = screen.getByLabelText('Server name');
    name.focus();
    fireEvent.change(name, { target: { value: 'new-api' } });
    fireEvent.keyDown(name, { key: 'Tab' });
    expect(client.testMcpServer).not.toHaveBeenCalled();
    expect(screen.getByLabelText('Streamable HTTP endpoint')).toHaveFocus();
  } else fireEvent.click(await screen.findByText('work'));
  const endpoint = screen.getByLabelText('Streamable HTTP endpoint');
  endpoint.focus();
  fireEvent.change(endpoint, { target: { value: 'https://updated.example.com/mcp' } });
  fireEvent.keyDown(endpoint, { key: 'Tab' });
  const token = screen.getByLabelText('Bearer token');
  expect(token).toHaveFocus();
  expect(token).toBeEnabled();
  expect(client.testMcpServer).toHaveBeenCalledTimes(1);
  fireEvent.change(token, { target: { value: 'demo' } });
  expect(screen.getByRole('status', { name: 'Bearer token: Unsaved' })).toBeVisible();
  fireEvent.keyDown(token, { key: 'Tab' });
  expect(screen.getByLabelText('Other headers')).toHaveFocus();
  await waitFor(() => expect(client.saveMcpServer).toHaveBeenCalledTimes(2));
  expect(client.saveMcpServer).toHaveBeenLastCalledWith(creating ? 'new-api' : 'work', expect.objectContaining({ headers: { Authorization: 'Bearer demo' } }), PROJECT);
  fireEvent.pointerDown(document.body);
  expect(client.testMcpServer).toHaveBeenCalledTimes(2);
});

it('keeps auth beside the name and collapses the editor from the same row', async () => {
  const client = gateway({ ...SERVER, needs_auth: true });
  renderOpenBands(<McpServersPanel client={client as unknown as GatewayClient} target={PROJECT} />);
  const row = await screen.findByRole('button', { name: 'Edit work' });
  const auth = screen.getByRole('button', { name: 'Sign in to work' });
  expect(auth).toHaveTextContent('Sign in required');
  expect(auth.querySelector('.vis-icon-log-in')).toBeNull();
  expect(row).not.toContainElement(auth);
  expect(row).toHaveAttribute('aria-expanded', 'false');
  fireEvent.click(row);
  expect(row).toHaveAttribute('aria-expanded', 'true');
  expect(screen.getByRole('switch')).toBeVisible();
  fireEvent.change(screen.getByLabelText('Streamable HTTP endpoint'), { target: { value: 'https://updated.example.com/mcp' } });
  fireEvent.pointerDown(row);
  fireEvent.click(row);
  await waitFor(() => expect(row).toHaveAttribute('aria-expanded', 'false'));
  expect(client.saveMcpServer).toHaveBeenCalledOnce();
  expect(screen.queryByLabelText('Streamable HTTP endpoint')).toBeNull();
});

it('keeps the other servers in place and switches editors only after a successful write', async () => {
  const client = gateway(SERVER);
  client.mcpServers.mockResolvedValue([SERVER, { ...SERVER, name: 'other' }]);
  client.testMcpServer.mockRejectedValueOnce(new Error('Cannot reach work'));
  renderOpenBands(<McpServersPanel client={client as unknown as GatewayClient} target={PROJECT} />);
  const other = await screen.findByRole('button', { name: 'Edit other' });
  fireEvent.click(screen.getByRole('button', { name: 'Edit work' }));
  const endpoint = screen.getByLabelText('Streamable HTTP endpoint');
  fireEvent.change(endpoint, { target: { value: 'https://updated.example.com/mcp' } });
  fireEvent.click(other);
  expect(await screen.findByText('Cannot reach work')).toBeVisible();
  expect(endpoint).toHaveValue('https://updated.example.com/mcp');
  expect(other).toHaveAttribute('aria-expanded', 'false');
  fireEvent.click(other);
  await waitFor(() => expect(other).toHaveAttribute('aria-expanded', 'true'));
  expect(screen.getByRole('button', { name: 'Edit work' })).toHaveAttribute('aria-expanded', 'false');
  expect(screen.getByLabelText('Streamable HTTP endpoint')).toHaveValue(SERVER.url);
  expect(client.saveMcpServer).toHaveBeenCalledOnce();
});

it.each([
  [{ needs_auth: true }, 'Sign in required'],
  [{ needs_auth: false, status: 'unhealthy' }, 'Offline'],
  [{ needs_auth: false, status: 'disconnected' }, 'Not connected'],
  [{ is_connected: true, tools: 1 }, 'Connected'],
  [{ is_connected: true, tools: 150 }, 'Connected'],
])('keeps %j beside the name at the shared settings row height', async (patch, caption) => {
  const client = gateway({ ...SERVER, ...patch } as McpServer);
  renderOpenBands(<McpServersPanel client={client as unknown as GatewayClient} target={PROJECT} />);
  const edit = await screen.findByRole('button', { name: 'Edit work' });
  const group = screen.getByRole('group', { name: 'work' });
  expect(edit.parentElement).toBe(group);
  expect(group).toHaveClass('items-center', 'min-h-(--layout-row)');
  expect(group).not.toHaveClass('flex-col');
  expect(group).toContainElement(screen.getByText(caption));
  expect(edit).not.toContainElement(screen.getByText(caption));
  expect(group).not.toHaveTextContent(/\d+ tools?/);
});
