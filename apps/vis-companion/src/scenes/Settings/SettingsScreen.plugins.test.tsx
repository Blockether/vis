// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { clientFor } from '@/lib/gateway';
import { PIN, ROLE } from '@/lib/identity-transport';
import type { PluginManifest } from '@/lib/wire.generated';
import { mockGateway, reply } from '@/test-gateway';
import { SessionSidebar } from '@/scenes/SessionSidebar/SessionSidebar';
import { PluginSettings } from './PluginSettings';
import { SettingsDialog } from './SettingsScreen';

const conn = { url: 'https://owner.test', label: 'Studio', token: 'test-token' };
const notes = { id: 'notes', title: 'Notes', description: 'Take notes', version: '1.0', digest: 'abc',
  icon: 'notes', surfaces: ['sidebar'], actions: [{ kind: 'add', params: ['title'], description: 'Add a note.' }] };
const board = { ...notes, title: 'Board', id: 'board', description: 'Plan work', disabled: true, digest: 'def', actions: [] };
const pkg = { manifest: notes, web: 'init()', backend: 'main()' };
const installed = { installed: true, state: { revision: 1 } };

afterEach(() => {
  cleanup();
  localStorage.clear();
  vi.restoreAllMocks();
});

function settings() {
  render(<SettingsDialog gateways={[conn]} onAddMachine={async () => {}} onClose={vi.fn()} />);
  fireEvent.click(screen.getByRole('button', { name: 'Plugins' }));
  return within(screen.getByRole('main', { name: 'Plugins' }));
}

function upload(source: string) {
  const file = new File([source], 'test.visplugin');
  Object.assign(file, { text: async () => source });
  fireEvent.change(screen.getByLabelText('Plugin package'), { target: { files: [file] } });
}

it('searches installed plugins including disabled items and inspects declared agent actions', async () => {
  const gateway = mockGateway({ plugins: { plugins: [notes, board] } });
  const page = settings();
  expect(await page.findByRole('switch', { name: 'Board: off' })).toBeVisible();
  expect(page.queryByRole('button', { name: 'Open Board' })).toBeNull();
  const search = page.getByRole('searchbox', { name: 'Search plugins' });
  fireEvent.change(search, { target: { value: 'Plan work' } });
  expect(page.queryByRole('switch', { name: 'Notes: on' })).toBeNull();
  fireEvent.change(search, { target: { value: 'notes' } });
  fireEvent.click(page.getByRole('button', { name: 'About Notes' }));
  expect(screen.getByText('Add a note.')).toBeVisible();
  expect(screen.getByText(/session/i)).toBeVisible();
  expect(gateway.to('runPlugin')).toHaveLength(0);
});

it('disables a running tab and enables it with the rotated gateway fingerprint', async () => {
  let disabled = false;
  const gateway = mockGateway({
    plugins: () => ({ plugins: [{ ...notes, disabled, digest: disabled ? 'new' : 'abc' }] }), pluginPackage: pkg,
    runPlugin: ({ body }) => {
      if (body && typeof body === 'object' && 'operation' in body && body.operation !== 'read') {
        disabled = body.operation === 'disable';
      }
      return installed;
    },
  });
  const client = clientFor(conn);
  render(<SessionSidebar client={client} sid="plugins-test" plugins={client} selected="plugin:notes" onSelect={vi.fn()}
    onOpen={vi.fn()} onClose={vi.fn()} files={null} review={null} processes={null} live={null} />);
  await screen.findByTitle('Notes');
  const page = settings();
  fireEvent.click(await page.findByRole('switch', { name: 'Notes: on' }));
  await page.findByRole('switch', { name: 'Notes: off' });
  await waitFor(() => expect(document.querySelector('iframe')).toBeNull());
  expect(gateway.to('runPlugin').at(-1)?.body).toEqual({ operation: 'disable', id: 'notes', digest: 'abc' });
  fireEvent.click(page.getByRole('switch', { name: 'Notes: off' }));
  await page.findByRole('switch', { name: 'Notes: on' });
  expect(gateway.to('runPlugin').map(call => call.body)).toContainEqual({ operation: 'enable', id: 'notes', digest: 'new' });
});

it('blocks replacement with a different id and requires confirmation to remove while retaining data', async () => {
  let installed = true;
  const gateway = mockGateway({
    plugins: () => ({ plugins: installed ? [board] : [] }),
    runPlugin: () => { installed = false; return { installed, state: null }; },
  });
  const page = settings();
  fireEvent.click(await page.findByRole('button', { name: 'Update Board from file' }));
  upload(JSON.stringify(pkg));
  expect(await screen.findByRole('alert')).toHaveTextContent('board');
  fireEvent.click(screen.getByRole('button', { name: 'Cancel' }));
  fireEvent.click(page.getByRole('button', { name: 'Uninstall Board' }));
  expect(screen.getByText(/keeps|kept/i)).toBeVisible();
  expect(gateway.to('runPlugin')).toHaveLength(0);
  fireEvent.click(screen.getByRole('button', { name: 'Uninstall' }));
  expect(await page.findByText(/No plugins installed/)).toBeVisible();
  expect(gateway.to('runPlugin')[0].body).toEqual({ operation: 'uninstall', id: 'board', digest: 'def' });
});

it('keeps an enabled plugin active when the gateway rejects disabling it', async () => {
  mockGateway({ plugins: { plugins: [notes] }, runPlugin: reply(409) });
  const page = settings();
  fireEvent.click(await page.findByRole('switch', { name: 'Notes: on' }));
  expect(await page.findByRole('alert')).toBeVisible();
  expect(page.getByRole('switch', { name: 'Notes: on' })).toBeEnabled();
});

it('opens an isolated plugin without granting an agent when there is no session', async () => {
  mockGateway({ plugins: { plugins: [notes] }, runPlugin: installed, pluginPackage: pkg });
  const page = settings();
  fireEvent.click(await page.findByRole('button', { name: 'Open Notes' }));
  await waitFor(() => expect(document.querySelector('iframe[title="Notes"]')).toHaveAttribute('sandbox', 'allow-scripts'));
  expect(screen.queryByRole('button', { name: /Agent/ })).toBeNull();
});

it('opens a plugin in the current owner session and closes Settings', async () => {
  const gateway = mockGateway({ plugins: { plugins: [notes] } });
  const session = { current: { client: clientFor(conn), open: vi.fn() } };
  const close = vi.fn();
  render(<SettingsDialog gateways={[conn]} startOnPlugins pluginSession={session} onAddMachine={async () => {}} onClose={close} />);
  fireEvent.click(await screen.findByRole('button', { name: 'Open Notes' }));
  expect(session.current.open).toHaveBeenCalledWith('plugin:notes');
  expect(close).toHaveBeenCalledOnce();
  expect(gateway.to('runPlugin')).toHaveLength(0);
});

it('reloads a disabled plugin from file without executing it or opening a tab', async () => {
  let updated = false;
  const gateway = mockGateway({
    plugins: () => ({ plugins: [updated ? { ...board, version: '2.0', digest: 'ghi' } : board] }),
    runPlugin: () => { updated = true; return { installed: true, state: null }; },
  });
  const page = settings();
  fireEvent.click(await page.findByRole('button', { name: 'Update Board from file' }));
  const replacement = { ...pkg, manifest: { ...notes, title: 'Board', id: 'board', version: '2.0' } };
  upload(JSON.stringify(replacement));
  expect(await screen.findByText(/stays disabled/)).toBeVisible();
  fireEvent.click(screen.getByRole('button', { name: 'Install Board' }));
  expect(await page.findByText('2.0')).toBeVisible();
  expect(page.getByRole('switch', { name: 'Board: off' })).toBeVisible();
  expect(gateway.to('runPlugin').map(call => call.body)).toEqual([
    { operation: 'install', id: 'board', package: replacement, digest: 'def' },
  ]);
  expect(gateway.to('pluginPackage')).toHaveLength(0);
});

it('closes the selected plugin and removes its group action after a change in another window', async () => {
  let disabled = false;
  const gateway = mockGateway({
    plugins: () => ({ plugins: [{ ...notes, disabled }] }),
    pluginPackage: pkg,
    runPlugin: installed,
  });
  const client = clientFor(conn);
  const select = vi.fn();
  render(<SessionSidebar client={client} sid="other-window" plugins={client} selected="plugin:notes" onSelect={select}
    onOpen={vi.fn()} onClose={vi.fn()} files={null} review={null} processes={null} live={null} />);
  const frame = await screen.findByTitle('Notes');
  disabled = true;
  fireEvent(window, new StorageEvent('storage', { key: 'vis.plugins.changed' }));
  await waitFor(() => expect(frame).not.toBeInTheDocument());
  expect(select).toHaveBeenCalledWith('files');
  fireEvent.click(screen.getByRole('button', { name: 'Group actions' }));
  expect(await screen.findByRole('menuitem', { name: 'Install plugin…' })).toBeVisible();
  expect(screen.queryByRole('menuitem', { name: 'Notes' })).toBeNull();
  expect(gateway.to('pluginPackage')).toHaveLength(1);
});

const syncNotes: PluginManifest = {
  ...notes,
  actions: [
    { kind: 'fetch', description: 'Fetch the latest notes.', params: [] },
    { kind: 'publish', description: 'Send a note.', params: ['title'] },
  ],
  network: [
    { action: 'fetch', method: 'GET', url: 'https://public.example/notes' },
    { action: 'publish', method: 'POST', url: 'https://api.example/notes', bearer: true },
  ],
  grants: ['fetch'],
};

it('keeps network permissions and the package list unavailable to gateway members', () => {
  localStorage.setItem(PIN, 'test-gateway');
  localStorage.setItem(ROLE, 'member');
  const gateway = mockGateway({ plugins: { plugins: [syncNotes] } });
  render(<PluginSettings gateways={[{ url: location.origin, label: 'Shared' }]} />);
  fireEvent.click(screen.getByRole('button', { name: 'Show Plugins' }));
  expect(screen.getByText(/as its owner/)).toBeVisible();
  expect(screen.queryByRole('button', { name: /Network permissions/ })).toBeNull();
  expect(gateway.to('plugins')).toHaveLength(0);
});

it('shows each requested endpoint and the permission reset before updating, without granting anything', async () => {
  const gateway = mockGateway({ plugins: { plugins: [syncNotes] } });
  const page = settings();
  fireEvent.click(await page.findByRole('button', { name: 'Update Notes from file' }));
  upload(JSON.stringify({ ...pkg, manifest: { ...syncNotes, grants: undefined, digest: undefined, version: '2' } }));
  const dialog = within(await screen.findByRole('dialog', { name: 'Install plugin' }));
  expect(dialog.getByText('GET https://public.example/notes')).toBeVisible();
  expect(dialog.getByText('POST https://api.example/notes')).toBeVisible();
  expect(dialog.getByText(/gateway-managed token/i)).toBeVisible();
  expect(dialog.getByText(/resets.*network permissions/i)).toBeVisible();
  expect(dialog.queryByRole('switch')).toBeNull();
  expect(dialog.queryByRole('textbox')).toBeNull();
  expect(gateway.to('runPlugin')).toHaveLength(0);
});

it('sends the complete action list on each permission change and releases the active agent', async () => {
  let manifest = syncNotes;
  const gateway = mockGateway({
    plugins: () => ({ plugins: [manifest] }),
    pluginPackage: () => ({ ...pkg, manifest }),
    clientLease: { client_id: 'owner' }, clientRelease: { released: true }, clientExtensions: {}, clientCalls: { calls: [] },
    runPlugin: ({ body }) => {
      if (body && typeof body === 'object' && 'operation' in body && body.operation === 'permissions') {
        manifest = manifest.digest === 'abc'
          ? { ...manifest, grants: ['fetch', 'publish'], digest: 'rotated' }
          : { ...manifest, grants: ['publish'], digest: 'latest' };
        return { installed: true, state: null };
      }
      return installed;
    },
  });
  const client = clientFor(conn);
  render(<SessionSidebar client={client} sid="network-example" plugins={client} selected="plugin:notes" onSelect={vi.fn()}
    onOpen={vi.fn()} onClose={vi.fn()} files={null} review={null} processes={null} live={null} />);
  fireEvent.click(await screen.findByRole('button', { name: 'Agent' }));
  await waitFor(() => expect(gateway.to('clientLease')).toHaveLength(1));
  const page = settings();
  fireEvent.click(await page.findByRole('button', { name: 'Network permissions for Notes' }));
  const dialog = within(screen.getByRole('dialog', { name: 'Network permissions for Notes' }));
  expect(dialog.getByRole('switch', { name: 'Allow fetch: on' })).toBeVisible();
  expect(dialog.getByText('POST https://api.example/notes')).toBeVisible();
  expect(dialog.getByText(/gateway-managed token/i)).toBeVisible();
  fireEvent.click(dialog.getByRole('button', { name: 'Token setup' }));
  expect(dialog.getByText('$VIS_HOME/plugin-tokens/notes/publish.json')).toBeVisible();
  expect(dialog.getByText(/"token": "REPLACE_LOCALLY"/)).toBeVisible();
  expect(dialog.queryByRole('textbox')).toBeNull();
  fireEvent.click(dialog.getByRole('switch', { name: 'Allow publish: off' }));
  await waitFor(() => expect(gateway.to('clientRelease')).toHaveLength(1));
  await waitFor(() => expect(dialog.getByRole('switch', { name: 'Allow publish: on' })).not.toHaveAttribute('aria-disabled', 'true'));
  fireEvent.click(dialog.getByRole('switch', { name: 'Allow fetch: on' }));
  await waitFor(() => expect(dialog.getByRole('switch', { name: 'Allow fetch: off' })).not.toHaveAttribute('aria-disabled', 'true'));
  const commands = gateway.to('runPlugin').map(c => c.body).filter(body =>
    body && typeof body === 'object' && 'operation' in body && body.operation === 'permissions');
  expect(commands).toEqual([
    { operation: 'permissions', id: 'notes', digest: 'abc', grants: ['fetch', 'publish'] },
    { operation: 'permissions', id: 'notes', digest: 'rotated', grants: ['publish'] },
  ]);
  expect(gateway.to('clientLease')).toHaveLength(1);
});

it('keeps the previous permissions on refusal and can revoke the last grant while disabled', async () => {
  let manifest = { ...syncNotes, disabled: true };
  const gateway = mockGateway({ plugins: () => ({ plugins: [manifest] }), runPlugin: reply(409) });
  const page = settings();
  fireEvent.click(await page.findByRole('button', { name: 'Network permissions for Notes' }));
  const dialog = within(screen.getByRole('dialog', { name: 'Network permissions for Notes' }));
  const revoke = () => fireEvent.click(dialog.getByRole('switch', { name: 'Allow fetch: on' }));
  revoke();
  expect(await dialog.findByRole('alert')).toBeVisible();
  expect(dialog.getByRole('switch', { name: 'Allow fetch: on' })).toBeEnabled();
  gateway.answer({ runPlugin: () => {
    manifest = { ...manifest, grants: [], digest: 'rotated' };
    return { installed: true, state: null };
  } });
  revoke();
  expect(await dialog.findByRole('switch', { name: 'Allow fetch: off' })).toBeVisible();
  expect(gateway.to('runPlugin').at(-1)?.body).toEqual({ operation: 'permissions', id: 'notes', digest: 'abc', grants: [] });
  expect(gateway.to('pluginPackage')).toHaveLength(0);
});

it('blocks stale writes when the permission save succeeds but reloading its fingerprint fails', async () => {
  const gateway = mockGateway({ plugins: { plugins: [syncNotes] }, runPlugin: { installed: true, state: null } });
  const page = settings();
  fireEvent.click(await page.findByRole('button', { name: 'Network permissions for Notes' }));
  const dialog = within(screen.getByRole('dialog', { name: 'Network permissions for Notes' }));
  gateway.answer({ plugins: reply(503) });
  const toggle = dialog.getByRole('switch', { name: 'Allow fetch: on' });
  toggle.focus();
  fireEvent.click(toggle);
  expect(toggle).toHaveAttribute('aria-disabled', 'true');
  fireEvent.click(toggle);
  expect(await dialog.findByRole('alert')).toHaveTextContent('Permissions saved');
  expect(dialog.getByRole('switch', { name: 'Allow fetch: off' })).toHaveFocus();
  expect(gateway.to('runPlugin')).toHaveLength(1);
  fireEvent.keyDown(toggle, { key: 'Escape' });
  expect(page.getByRole('button', { name: 'Open Notes' })).toBeDisabled();
  expect(page.getByRole('button', { name: 'Uninstall Notes' })).toBeDisabled();
  expect(page.getByRole('switch', { name: 'Notes: on' })).toBeDisabled();
  gateway.answer({ plugins: { plugins: [{ ...syncNotes, grants: [], digest: 'rotated' }] } });
  fireEvent.click(page.getByRole('button', { name: 'Reload plugins' }));
  await waitFor(() => expect(page.getByRole('switch', { name: 'Notes: on' })).toBeEnabled());
});
