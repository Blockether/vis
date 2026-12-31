// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { GatewayClient } from '@/lib/gateway';
import { inOrder, mockGateway } from '@/test-gateway';
import { PluginInstaller } from './PluginInstaller';
import { usePluginCatalog } from '@/plugins/use-plugin-catalog';

const manifest = { id: 'board', title: 'Board', description: 'Notes', version: '1.0',
  icon: 'board', surfaces: ['sidebar'], actions: [] };
const pkg = { manifest, web: 'app()', backend: 'main()' };

afterEach(cleanup);

function open() {
  const client = new GatewayClient({ url: 'https://gateway.test', token: 'test-token' });
  const select = vi.fn();
  function Fixture() {
    const catalog = usePluginCatalog(client, true, select);
    return <>
      <PluginInstaller catalog={catalog} />
      {Array.from(catalog.entries.values()).map(item => <span key={item.id}>{item.digest}</span>)}
    </>;
  }
  render(<Fixture />);
  return select;
}

function upload(source: string) {
  const file = new File([source], 'plugin.visplugin');
  Object.assign(file, { text: async () => source });
  fireEvent.change(screen.getByLabelText('Plugin package'), { target: { files: [file] } });
}

it('does not send invalid files to the gateway', async () => {
  const gateway = mockGateway({ plugins: { plugins: [] } });
  open();
  upload('{}');
  expect(await screen.findByRole('alert')).toHaveTextContent('.visplugin');
  expect(gateway.to('runPlugin')).toHaveLength(0);
});

it('confirms replacement with the previous fingerprint and opens the new install', async () => {
  const gateway = mockGateway({
    plugins: inOrder({ plugins: [{ ...manifest, digest: 'old' }] }, { plugins: [{ ...manifest, digest: 'new' }] }),
    runPlugin: { installed: true, state: { revision: 0 } },
  });
  const select = open();
  await screen.findByText('old');
  upload(JSON.stringify(pkg));
  expect(await screen.findByText(/This replaces/)).toBeVisible();
  expect(screen.getByText(/retained data/)).toBeVisible();
  expect(gateway.to('runPlugin')).toHaveLength(0);
  fireEvent.click(screen.getByRole('button', { name: 'Install Board' }));
  await waitFor(() => expect(select).toHaveBeenCalledWith('plugin:board'));
  expect(gateway.to('runPlugin')[0].body).toEqual({ operation: 'install', id: 'board', package: pkg, digest: 'old' });
  expect(screen.getByText('new')).toBeVisible();
});

it.each([
  { grants: ['sync'] },
  { network: { method: 'GET' } },
  { network: [{ action: 'sync', method: 'PUT', url: 'https://api.example/notes' }] },
  { network: [{ action: 'missing', method: 'GET', url: 'https://api.example/notes' }] },
  { network: [{ action: 'sync', method: 'GET', url: 'https://api.example/notes?secret=synthetic' }] },
])('refuses preapproved permissions and invalid endpoints before preview %#', async (value) => {
  const gateway = mockGateway({ plugins: { plugins: [] } });
  open();
  upload(JSON.stringify({ ...pkg, manifest: { ...manifest, actions: [{ kind: 'sync', params: [], description: 'Fetch.' }], ...value } }));
  expect(await screen.findByRole('alert')).toHaveTextContent('.visplugin');
  expect(screen.queryByText(/synthetic/)).toBeNull();
  expect(gateway.to('runPlugin')).toHaveLength(0);
});
