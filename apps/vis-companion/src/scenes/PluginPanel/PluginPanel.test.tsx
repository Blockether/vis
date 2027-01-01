// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { GatewayClient } from '@/lib/gateway';
import type { PluginSnapshot } from '@/lib/wire.generated';
import { inOrder, mockGateway, reply } from '@/test-gateway';
import { PluginPanel } from './PluginPanel';
import type { HostMessage } from '@/plugins/client';

const manifest = { id: 'notes', digest: 'abc', title: 'Notes', description: 'Take notes', version: '1.0', icon: 'notes',
  surfaces: ['sidebar', 'fullscreen'], actions: [{ kind: 'add', params: ['title'], description: 'Add a note.' }] };
const pkg = { manifest, backend: 'main()', web: 'app()' };
const installed = { installed: true, state: { revision: 0 } } satisfies PluginSnapshot;
const edited = { installed: true, state: { revision: 1 } } satisfies PluginSnapshot;
const action = { kind: 'add', title: 'Ship' };
const channels: MessageChannel[] = [];

afterEach(() => {
  cleanup();
  channels.splice(0).forEach(({port1, port2}) => { port1.close(); port2.close(); });
  vi.restoreAllMocks();
});

function open() {
  const client = new GatewayClient({ url: 'https://gateway.test', token: 'test-token' });
  const remove = vi.fn();
  const view = render(<PluginPanel client={client} sid="notes" manifest={manifest} active onUninstalled={remove} />);
  return { view, remove };
}

function connect(source: Window | null) {
  const channel = new MessageChannel();
  channels.push(channel);
  const responses: HostMessage[] = [];
  channel.port2.onmessage = event => responses.push(event.data);
  fireEvent(window, Object.assign(new Event('message'), {
    source, origin: 'null', data: { kind: 'ready' }, ports: [channel.port1],
  }));
  return { responses, review: (text: string) => channel.port2.postMessage({ kind: 'review', text, destination: 'x' }),
    send: (action: object) => channel.port2.postMessage({ kind: 'dispatch', id: 1, action }) };
}

function click(name: string) {
  fireEvent.click(screen.getByRole('button', { name }));
}

it('keeps one isolated frame across surfaces and confirms uninstall', async () => {
  const gateway = mockGateway({ pluginPackage: pkg, runPlugin: inOrder(installed, { installed: false, state: null }) });
  const { remove } = open();
  const frame = await screen.findByTitle('Notes');
  expect(frame).toHaveAttribute('sandbox', 'allow-scripts');
  expect(frame.getAttribute('srcdoc')).toContain("frame-src 'none'");
  click('Full screen');
  expect(screen.getByTitle('Notes')).toBe(frame);
  click('Exit full screen');
  expect(screen.getByTitle('Notes')).toBe(frame);
  click('Plugin options');
  fireEvent.click(screen.getByRole('menuitem', { name: 'Uninstall Notes' }));
  expect(gateway.to('runPlugin')).toHaveLength(1);
  click('Uninstall');
  await waitFor(() => expect(remove).toHaveBeenCalledWith('notes'));
  expect(gateway.to('runPlugin')[1].body).toEqual({ operation: 'uninstall', id: 'notes', digest: 'abc' });
});

it('ignores a foreign channel, rejects undeclared commands and dispatches with host revision and id', async () => {
  const gateway = mockGateway({ pluginPackage: pkg, runPlugin: inOrder(installed, edited) });
  const { view } = open();
  const frame = await screen.findByTitle<HTMLIFrameElement>('Notes');
  const foreign = connect(window);
  foreign.send(action);
  const { responses, send } = connect(frame.contentWindow);
  send({ kind: 'uninstall' });
  await waitFor(() => expect(responses).toContainEqual({ kind: 'result', id: 1, error: 'Invalid action.' }));
  expect(foreign.responses).toHaveLength(0);
  expect(gateway.to('runPlugin')).toHaveLength(1);
  send(action);
  await waitFor(() => expect(responses).toContainEqual(expect.objectContaining({ kind: 'render', state: edited.state })));
  expect(gateway.to('runPlugin')[1].body).toEqual({ id: 'notes', digest: 'abc', operation: 'dispatch', revision: 0, action });
  view.unmount();
  send(action);
  await act(async () => new Promise(resolve => setTimeout(resolve, 10)));
  expect(gateway.to('runPlugin')).toHaveLength(2);
});

it('refreshes after a conflict without replacing the unsaved view', async () => {
  mockGateway({ pluginPackage: pkg, runPlugin: inOrder(installed, reply(409), edited) });
  open();
  const frame = await screen.findByTitle<HTMLIFrameElement>('Notes');
  const { responses, send } = connect(frame.contentWindow);
  send(action);
  await waitFor(() => expect(responses).toContainEqual(expect.objectContaining({ kind: 'render', state: edited.state })));
  expect(screen.getByTitle('Notes')).toBe(frame);
  expect(screen.getByRole('alert')).toBeVisible();
});

it('sends the host layout size to the sandbox at startup without scaling', async () => {
  mockGateway({ pluginPackage: pkg, runPlugin: installed });
  open();
  const frame = await screen.findByTitle<HTMLIFrameElement>('Notes');
  vi.spyOn(frame, 'clientWidth', 'get').mockReturnValue(390);
  vi.spyOn(frame, 'clientHeight', 'get').mockReturnValue(752);
  const post = vi.spyOn(frame.contentWindow!, 'postMessage').mockImplementation(() => {});
  connect(frame.contentWindow);
  expect(post).toHaveBeenCalledWith({ kind: 'viewport', width: 390, height: 752 }, '*');
});

it('ignores a pending read when a later dispatch succeeds', async () => {
  let resolve!: (value: PluginSnapshot) => void;
  const held = new Promise<PluginSnapshot>(done => { resolve = done; });
  const gateway = mockGateway({ pluginPackage: pkg, runPlugin: inOrder(installed, held, edited) });
  open();
  const frame = await screen.findByTitle<HTMLIFrameElement>('Notes');
  const { responses, send } = connect(frame.contentWindow);
  click('Plugin options');
  fireEvent.click(screen.getByRole('menuitem', { name: 'Refresh plugin' }));
  await waitFor(() => expect(gateway.to('runPlugin')).toHaveLength(2));
  send(action);
  await waitFor(() => expect(responses).toContainEqual(expect.objectContaining({ kind: 'render', state: edited.state })));
  await act(async () => resolve(installed));
  expect(responses.filter(message => message.kind === 'render').at(-1)?.state).toEqual(edited.state);
});

it('keeps X handoff in the host and requires a press on the exact text reviewed', async () => {
  mockGateway({ pluginPackage: pkg, runPlugin: installed });
  const external = vi.spyOn(window, 'open').mockReturnValue(null);
  try {
    open();
    const frame = await screen.findByTitle<HTMLIFrameElement>('Notes');
    frame.focus();
    const { review } = connect(frame.contentWindow);
    const text = 'Vis & X? #one\nZażółć';
    review(text);
    expect(await screen.findByRole('dialog')).toBeTruthy();
    review('Replace it');
    await act(async () => new Promise(resolve => setTimeout(resolve, 10)));
    expect(external).not.toHaveBeenCalled();
    expect(screen.getByRole('dialog').textContent).toContain(text);
    click('Open in X');
    expect(external).toHaveBeenCalledTimes(1);
    const link = new URL(String(external.mock.calls[0][0]));
    expect(link.origin + link.pathname).toBe('https://x.com/intent/tweet');
    expect(link.searchParams.get('text')).toBe(text);
  } finally {
    external.mockRestore();
  }
});

it('allows embedded fonts and keeps the selected appearance in the isolated view', async () => {
  mockGateway({ pluginPackage: pkg, runPlugin: installed });
  open();
  const frame = await screen.findByTitle<HTMLIFrameElement>('Notes');
  expect(frame.srcdoc).toContain('font-src data:;');
  expect(frame.sandbox?.value ?? frame.getAttribute('sandbox')).toBe('allow-scripts');
  const { responses } = connect(frame.contentWindow);
  const old = document.documentElement.dataset.style;
  try {
    document.documentElement.dataset.style = 'modern';
    await waitFor(() => expect(responses).toContainEqual(expect.objectContaining({ kind: 'render', style: 'modern' })));
  } finally {
    if (old) document.documentElement.dataset.style = old;
    else delete document.documentElement.dataset.style;
  }
});

it('does not read or execute a disabled plugin, including on an already mounted tab', async () => {
  const gateway = mockGateway({ pluginPackage: pkg, runPlugin: installed });
  const client = new GatewayClient({ url: 'https://gateway.test', token: 'test-token' });
  const panel = (disabled: boolean) => <PluginPanel client={client} sid="notes" manifest={{ ...manifest, disabled }} active onUninstalled={vi.fn()} />;
  const view = render(panel(true));
  expect(gateway.to('runPlugin')).toHaveLength(0);
  expect(gateway.to('pluginPackage')).toHaveLength(0);
  view.rerender(panel(false));
  const frame = await screen.findByTitle('Notes');
  view.rerender(panel(true));
  expect(frame).not.toBeInTheDocument();
  expect(gateway.to('runPlugin')).toHaveLength(1);
  expect(gateway.to('pluginPackage')).toHaveLength(1);
});

it('renders an agent write in the same frame immediately without polling', async () => {
  const calls = [{ id: 'one', name: 'notes.add', args: [], kwargs: { title: 'Ship' } }];
  const gateway = mockGateway({
    pluginPackage: pkg, runPlugin: inOrder(installed, edited),
    clientLease: { client_id: 'owner' }, clientRelease: { released: true }, clientExtensions: {},
    clientCalls: () => ({ calls }), clientResult: () => { calls.pop(); return {}; },
  });
  open();
  const frame = await screen.findByTitle<HTMLIFrameElement>('Notes');
  const { responses } = connect(frame.contentWindow);
  click('Agent');
  await waitFor(() => expect(gateway.to('clientResult')).toHaveLength(1));
  await waitFor(() => expect(responses).toContainEqual(expect.objectContaining({ kind: 'render', state: edited.state })));
  expect(gateway.to('runPlugin')).toHaveLength(2);
  expect(screen.getByTitle('Notes')).toBe(frame);
});

it('binds a session action to the visible panel and rejects it outside a session', async () => {
  const scoped = { ...manifest, actions: [{ kind: 'save', params: ['sessionId'], description: 'Save for this session.' }] };
  const gateway = mockGateway({ pluginPackage: { ...pkg, manifest: scoped }, runPlugin: inOrder(installed, edited) });
  const client = new GatewayClient({ url: 'https://gateway.test', token: 'test-token' });
  const props = { client, manifest: scoped, onUninstalled: vi.fn(), active: true };
  const view = render(<PluginPanel {...props} />);
  const frame = await screen.findByTitle<HTMLIFrameElement>('Notes');
  const { responses, send } = connect(frame.contentWindow);
  const request = { kind: 'save', sessionId: '$vis.session' };
  frame.focus();
  send(request);
  await waitFor(() => expect(responses).toContainEqual(expect.objectContaining({ error: 'Open this plugin in an active session.' })));
  expect(gateway.to('runPlugin')).toHaveLength(1);
  view.rerender(<PluginPanel {...props} sid="current" />);
  screen.getByRole('button', { name: 'Full screen' }).focus();
  send(request);
  await waitFor(() => expect(responses.filter(response => response.kind === 'result' && response.error)).toHaveLength(2));
  expect(gateway.to('runPlugin')).toHaveLength(1);
  frame.focus();
  send(request);
  await waitFor(() => expect(gateway.to('runPlugin')[1]?.body).toMatchObject({
    operation: 'dispatch', revision: 0, action: { kind: 'save', sessionId: 'current' },
  }));
});

it('leaves the full sidebar to a session-bound panel', async () => {
  const scoped = { ...manifest, surfaces: ['sidebar'], actions: [{ kind: 'generate', params: ['sessionId'], description: 'Draft.' }] };
  mockGateway({ pluginPackage: { ...pkg, manifest: scoped }, runPlugin: installed });
  const client = new GatewayClient({ url: 'https://gateway.test', token: 'test-token' });
  render(<PluginPanel client={client} sid="current" manifest={scoped} onUninstalled={vi.fn()} active />);
  await screen.findByTitle('Notes');
  expect(screen.queryByText(/Notes ·/)).toBeNull();
  expect(screen.queryByRole('button', { name: 'Plugin options' })).toBeNull();
  expect(screen.queryByText('Agent')).toBeNull();
});

it('queues a Marketing scan without a foreground Browser or a focus change', async () => {
  const scoped = { ...manifest, id: 'marketing', actions: [{ kind: 'scan', params: [], description: 'Scan.' }] };
  const gateway = mockGateway({ pluginPackage: { ...pkg, manifest: scoped }, runPlugin: inOrder(installed, edited) });
  const client = new GatewayClient({ url: 'https://gateway.test', token: 'test-token' });
  render(<PluginPanel client={client} sid="current" manifest={scoped} active onUninstalled={vi.fn()} />);
  const frame = await screen.findByTitle<HTMLIFrameElement>('Notes');
  const { send } = connect(frame.contentWindow);
  frame.focus();
  send({ kind: 'scan' });
  await waitFor(() => expect(gateway.to('runPlugin')[1]?.body).toMatchObject({
    operation: 'dispatch', revision: 0, action: { kind: 'scan' },
  }));
  expect(document.activeElement).toBe(frame);
});
