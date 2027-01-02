// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { useContext, useLayoutEffect, useState } from 'react';
import { afterEach, expect, it, vi } from 'vitest';
import { SessionSidebar } from '@/scenes/SessionSidebar/SessionSidebar';
import { BrowserSession, BrowserDock } from './BrowserSession';
import type { ClientCalls, ClientCallResult } from '@/lib/wire.generated';
import { GatewayClient } from '@/lib/gateway';
import { BrowserContext } from '@/lib/browser-control';
import { mockGateway, reply } from '@/test-gateway';
import type { PageEvent } from '@/components/DesktopPage';

afterEach(() => {
  cleanup();
  vi.useRealTimers();
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
});

function harness(retryClick = false, sid = retryClick ? 'native-control' : 'control') {
  let retries = 0;
  let calls: ClientCalls['calls'] = [];
  const replies: ClientCallResult[] = [];
  const gateway = mockGateway({
    clientLease: { client_id: 'owner' }, clientRelease: { released: true }, clientExtensions: {},
    clientCalls: () => ({ calls }),
    clientResult: ({ body, params }) => {
      if (retryClick && params.call_id === '4' && retries++ === 0) return reply(503);
      replies.push(body as ClientCallResult);
      calls = calls.filter(c => c.id !== params.call_id);
      return {};
    },
  });
  const client = new GatewayClient({ url: 'https://gateway.test', token: 'test-token' }).browser(sid);
  let index = 0;
  async function send(name: string, kwargs: ClientCalls['calls'][number]['kwargs']) {
    const id = String(++index);
    calls.push({ name, kwargs, args: [], id });
    await waitFor(() => expect(replies.length).toBe(Number(id)), { timeout: 3500 });
    return replies[Number(id) - 1];
  }
  function Screen({ docked = false }: { docked?: boolean }) {
    const [open, show] = useState(true);
    const [selected, select] = useState('browser');
    return <BrowserSession transport={client} visible={open} running reveal={() => { select('browser'); show(true); }}>
      <BrowserDock docked={docked}><SessionSidebar client={{ suggestFiles: async () => [] }} sid={sid} selected={selected}
        onSelect={id => { select(id); show(true); }} onOpen={vi.fn()} onClose={() => show(false)} files={null} review={null} processes={null} live={null} /></BrowserDock>
    </BrowserSession>;
  }
  const view = render(<Screen />);
  return { gateway, send, view, resize: (docked: boolean) => view.rerender(<Screen docked={docked} />) };
}

function tabId(reply: ClientCallResult) {
  if (reply.status === 'success' && reply.result && typeof reply.result === 'object'
    && 'id' in reply.result && typeof reply.result.id === 'string') return reply.result.id;
  throw new Error('Expected a tab ID. Received ' + JSON.stringify(reply));
}

it('reopens the session Browser from a callback and leaves the same page in the panel', async () => {
  const { gateway, send, view } = harness();
  await waitFor(() => expect(gateway.to('clientCalls').length).toBeGreaterThan(0));
  const registration = gateway.to('clientExtensions')[0];
  expect(registration.headers.get('X-Vis-Client-Id')).toBe('owner');
  expect(registration.params.sid).toBe('control');
  expect(registration.body).toMatchObject({ extensions: [{ name: 'browser', symbols:
    expect.arrayContaining(['tabs.open', 'tabs.close', 'tabs.focus', 'tabs.list', 'navigate', 'snapshot', 'find', 'click', 'fill', 'press', 'wait', 'scroll']
      .map(method => expect.objectContaining({ name: 'browser.' + method }))) }] });
  fireEvent.click(screen.getByRole('button', { name: 'Close right sidebar' }));
  const pending = send('browser.tabs.open', { url: 'https://example.com/' });
  const page = await screen.findByTitle('Browser page');
  expect(page).toHaveAttribute('src', 'http://example.com.vis-page.localhost:17891/');
  fireEvent.load(page);
  expect(await pending).toMatchObject({ status: 'success' });
  expect(screen.getByTitle('Browser page')).toBe(page);
  expect(await send('browser.tabs.open', { url: 'javascript:alert(1)' })).toMatchObject({ status: 'failure' });
  expect(screen.getByTitle('Browser page')).toBe(page);
  view.unmount();
  await waitFor(() => expect(gateway.to('clientRelease')[0]?.params.cid).toBe('owner'));
});

it('releases a refused lease without stealing the current owner', async () => {
  const { gateway } = harness();
  gateway.answer({ clientExtensions: reply(409) });
  expect(await screen.findByRole('alert')).toHaveTextContent('idle');
  expect(gateway.to('clientRelease')).toHaveLength(1);
  expect(gateway.to('clientCalls')).toHaveLength(0);
});

it('addresses one visible native panel and never replays a click on a lost acknowledgment', async () => {
  let notify!: (event: PageEvent) => void;
  class Channel {
    constructor(handler: typeof notify) { notify = handler; }
  }
  const commands: string[] = [];
  let panel: unknown;
  const invoke = vi.fn(async (name: string, payload) => {
    if (name === 'browser_panel_open') {
      panel = payload.tab.panel;
      notify({ kind: 'load', url: payload.url, loading: false });
    }
    const action = payload.action;
    if (action?.kind === 'navigate') notify({ kind: 'load', url: action.url, loading: false });
    if (action?.kind === 'screenshot') return 'data:image/png;base64,iVBORw0KGgo=';
    if (action?.kind !== 'browser') return;
    expect(payload.panel).toEqual(panel);
    commands.push(action.command.kind);
    if (action.command.expression === 'Promise.reject()') {
      return notify({ kind: 'browser', id: action.id, ok: false, text: 'Promise rejected' });
    }
    notify({ kind: 'browser', id: 'wrong', ok: true, text: 'not the reply' });
    notify({ kind: 'browser', id: action.id, ok: true, text: action.command.kind });
  });
  vi.stubGlobal('__TAURI__', { core: { Channel, invoke } });
  vi.stubGlobal('ResizeObserver', class { observe() {} disconnect() {} });
  vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect').mockReturnValue(new DOMRect(100, 50, 400, 300));
  const { gateway, send } = harness(true);
  await waitFor(() => expect(gateway.to('clientCalls').length).toBeGreaterThan(0));
  const tab = tabId(await send('browser.tabs.open', { url: 'https://demo.test' }));
  expect(await send('browser.snapshot', { tab })).toMatchObject({ result: 'snapshot' });
  expect(await send('browser.fill', { tab, ref: 't-1', text: 'name' })).toMatchObject({ result: 'fill' });
  expect(await send('browser.click', { tab, ref: 't-2' })).toMatchObject({ result: 'click' });
  expect(commands).toEqual(['snapshot', 'fill', 'click']);
  // A page may update its path via pushState without a native load event.
  expect(await send('browser.navigate', { tab, url: 'https://demo.test/' })).toMatchObject({ status: 'success' });
  expect(invoke).toHaveBeenCalledWith('browser_panel_update', expect.objectContaining({
    action: { kind: 'navigate', url: 'https://demo.test/' },
  }));
  gateway.answer({ uploadAttachment: { upload_id: 'image', size: 8 } });
  expect(await send('browser.screenshot', { tab })).toMatchObject({ status: 'success', attachments: ['image'] });
  expect(gateway.to('uploadAttachment')[0].query.media_type).toBe('image/png');
  expect(JSON.stringify(gateway.to('clientResult').at(-1)?.body)).not.toContain('base64');
  const dialog = document.createElement('div');
  dialog.setAttribute('role', 'dialog');
  document.body.appendChild(dialog);
  try {
    expect(await send('browser.click', { tab, ref: 't-2' })).toMatchObject({ status: 'failure' });
    expect(commands).toEqual(['snapshot', 'fill', 'click']);
  } finally { dialog.remove(); }
  await send('browser.snapshot', { tab });
  const evaluate = (expression: string) => send('browser.evaluate', { tab, expression });
  expect(await evaluate('Promise.reject()')).toMatchObject({ status: 'failure' });
  expect(await evaluate('6 * 7')).toMatchObject({ result: 'evaluate' });
  expect(commands.slice(-3)).toEqual(['snapshot', 'evaluate', 'evaluate']);
  fireEvent(window, new Event('pagehide'));
  await waitFor(() => expect(gateway.to('clientRelease')).toHaveLength(1));
  act(() => notify({ kind: 'browser', id: 'late', ok: true, text: 'late reply' }));
  expect(gateway.to('clientResult')).toHaveLength(11);
});

it('keeps tab identities through manual focus, sidebar hiding, navigation and close', async () => {
  vi.stubGlobal('ResizeObserver', class { observe() {} disconnect() {} });
  const { gateway, send, resize } = harness();
  await waitFor(() => expect(gateway.to('clientCalls').length).toBeGreaterThan(0));
  async function visit(name: string, url: string, tab?: string) {
    const reply = send(name, tab ? { tab, url } : { url });
    const frame = await waitFor(() => {
      const match = screen.getAllByTitle('Browser page').find(e => e.getAttribute('src') === url);
      if (!match) throw new Error('Waiting for ' + url);
      return match;
    });
    fireEvent.load(frame);
    return { frame, reply: await reply };
  }
  const first = await visit('browser.tabs.open', 'https://a.test/');
  const a = tabId(first.reply);
  resize(true);
  expect(first.frame).toBeVisible();
  resize(false);
  expect(first.frame).toBeVisible();
  const second = await visit('browser.tabs.open', 'https://b.test/');
  const b = tabId(second.reply);
  expect(a).not.toEqual(b);
  expect(first.frame).not.toBeVisible();
  expect(await send('browser.tabs.list', {})).toMatchObject({ result: expect.arrayContaining([
    expect.objectContaining({ id: a, focused: false }), expect.objectContaining({ id: b, focused: true }),
  ]) });
  expect(await send('browser.click', { tab: a, ref: 'ref' })).toMatchObject({ status: 'failure' });
  expect(second.frame).toBeVisible();
  fireEvent.click(screen.getByRole('button', { name: 'Close right sidebar' }));
  expect(first.frame).toBeInTheDocument();
  expect(await send('browser.tabs.focus', { tab: a })).toMatchObject({ result: { id: a } });
  expect(first.frame).toBeVisible();
  expect(second.frame).not.toBeVisible();
  const next = await visit('browser.navigate', 'https://c.test/', a);
  expect(next.frame).toBe(first.frame);
  fireEvent.click(screen.getByRole('button', { name: 'Close right sidebar' }));
  expect(await send('browser.tabs.close', { tab: a })).toMatchObject({ status: 'success' });
  expect(first.frame).not.toBeInTheDocument();
  expect(second.frame).not.toBeVisible();
  expect(await send('browser.tabs.focus', { tab: b })).toMatchObject({ result: { id: b } });
  expect(await send('browser.tabs.focus', { tab: a })).toMatchObject({ status: 'failure' });
  expect(second.frame).toBeVisible();
});

function Control() {
  const control = useContext(BrowserContext);
  const setOpen = control?.setBrowserOpen;
  useLayoutEffect(() => {
    setOpen?.(true);
    return () => setOpen?.(false);
  }, [setOpen]);
  return null;
}

// Model two milliseconds per GET or POST. Take the snapshot when the request starts.
function timedSession() {
  vi.useFakeTimers({ toFake: ['Date', 'setTimeout', 'clearTimeout'] });
  const wait = () => new Promise(resolve => setTimeout(resolve, 2));
  let commands: ClientCalls['calls'] = [];
  const completed: number[] = [];
  let serial = 0;
  let reading = 0;
  let peak = 0;
  function enqueue(count: number) {
    for (let i = 0; i < count; i++) commands.push({ id: String(++serial), name: 'browser.tabs.list', args: [], kwargs: {} });
  }
  const gateway = mockGateway({
    clientLease: { client_id: 'owner' }, clientRelease: { released: true }, clientExtensions: {},
    clientCalls: async () => {
      const calls = [...commands];
      peak = Math.max(++reading, peak);
      await wait();
      reading--;
      return { calls };
    },
    clientResult: async ({ params }) => {
      await wait();
      completed.push(Date.now());
      commands = commands.filter(command => command.id !== params.call_id);
      // The next command arrives just after the first empty read of the burst.
      if (completed.length === 8) setTimeout(() => enqueue(1), 5);
      return {};
    },
  });
  const client = new GatewayClient({ url: 'https://gateway.test', token: 'test-token' });
  const first = client.browser('first');
  const second = client.browser('second');
  const session = (running: boolean, transport = first, executing = false) => (
    <BrowserSession visible running={running} executing={executing} transport={transport} reveal={vi.fn()}><Control /></BrowserSession>
  );
  const view = render(session(false));
  return {
    gateway, completed, enqueue, peak: () => peak,
    turn: () => view.rerender(session(true)),
    block: () => view.rerender(session(true, first, true)),
    switchSession: () => view.rerender(session(true, second)),
    advance: (ms: number) => act(async () => { await vi.advanceTimersByTimeAsync(ms); }),
  };
}

it('drains ready browser calls without timer gaps and backs off on an empty queue', async () => {
  const { gateway, completed, enqueue, turn, advance, peak } = timedSession();
  await advance(60_000);
  const idle = gateway.to('clientCalls').length;
  expect(idle).toBe(4);
  const start = Date.now();
  enqueue(8);
  turn();
  await advance(250);
  const polls = gateway.to('clientCalls').length - idle;
  expect(completed).toHaveLength(9);
  expect(completed[7] - start).toBe(32);
  expect(completed[8] - completed[7]).toBeLessThanOrEqual(20);
  expect(polls).toBeLessThanOrEqual(16);
  expect(peak()).toBe(1);
});

it('wakes on a running code block after backing off during model output', async () => {
  const { completed, enqueue, turn, block, advance, peak } = timedSession();
  turn();
  await advance(1000);
  const start = Date.now();
  enqueue(1);
  block();
  await advance(12);
  expect(completed).toEqual([start + 4]);
  expect(peak()).toBe(1);
});

it('remembers a turn starting during an idle poll without opening a second request', async () => {
  const { completed, enqueue, turn, advance, peak } = timedSession();
  await advance(1);
  const start = Date.now();
  enqueue(1);
  turn();
  await advance(160);
  expect(completed).toEqual([start + 5]);
  expect(peak()).toBe(1);
});

it('does not send a second result for a stale snapshot after a successful acknowledgment', async () => {
  const { gateway, turn, advance } = timedSession();
  const calls: ClientCalls['calls'] = [{ id: 'one', name: 'browser.tabs.list', args: [], kwargs: {} }];
  gateway.answer({ clientCalls: { calls } });
  turn();
  await advance(150);
  expect(gateway.to('clientResult')).toHaveLength(1);
  expect(gateway.to('clientCalls').length).toBeLessThanOrEqual(7);
});

it('drops a late poll from the previous lease and starts the next session independently', async () => {
  const { gateway, enqueue, switchSession, advance } = timedSession();
  enqueue(1);
  await advance(1);
  switchSession();
  await advance(100);
  expect(gateway.to('clientRelease')).toHaveLength(1);
  expect(gateway.to('clientResult').map(row => row.params.sid)).toEqual(['second']);
  expect(gateway.to('clientCalls').filter(row => row.params.sid === 'first')).toHaveLength(1);
});

it.each([false, true])('pagehide releases the lease before navigation (persisted=%s)', async persisted => {
  const { gateway, enqueue, advance, turn } = timedSession();
  enqueue(1);
  await advance(1);
  const poll = gateway.to('clientCalls')[0];
  expect(poll).toBeDefined();
  fireEvent(window, new PageTransitionEvent('pagehide', { persisted }));
  const [release] = gateway.to('clientRelease');
  expect(release).toMatchObject({
    origin: 'https://gateway.test', params: { cid: 'owner' },
    init: { method: 'DELETE', keepalive: true, redirect: 'error' },
  });
  expect(release.headers.get('Authorization')).toBe('Bearer test-token');
  expect(release.init.signal?.aborted).not.toBe(true);
  expect(poll.init.signal?.aborted).toBe(true);
  fireEvent(window, new PageTransitionEvent('pageshow', { persisted }));
  turn();
  await advance(30);
  if (persisted) {
    expect(gateway.to('clientLease')).toHaveLength(2);
    expect(gateway.to('clientResult')).toHaveLength(1);
    return;
  }
  expect(gateway.to('clientResult')).toHaveLength(0);
  expect(gateway.to('clientCalls')).toHaveLength(1);
  expect(gateway.to('clientLease')).toHaveLength(1);
  expect(gateway.to('clientRelease')).toHaveLength(1);
});

it('pagehide releases a known lease even while its registration is in flight', async () => {
  const { gateway, advance } = timedSession();
  let finish!: () => void;
  gateway.answer({ clientExtensions: () => new Promise(resolve => { finish = () => resolve({}); }) });
  await advance(1);
  expect(gateway.to('clientExtensions')).toHaveLength(1);
  fireEvent(window, new Event('pagehide'));
  expect(gateway.to('clientRelease')).toHaveLength(1);
  finish();
  await advance(1000);
  expect(gateway.to('clientCalls')).toHaveLength(0);
  expect(gateway.to('clientRelease')).toHaveLength(1);
});

it('waits immediately after opening a web tab without an extra snapshot', async () => {
  const { gateway, send } = harness(false, 'wait-after-open');
  await waitFor(() => expect(gateway.to('clientCalls').length).toBeGreaterThan(0));
  const opening = send('browser.tabs.open', { url: 'https://wait.test/' });
  const page = await screen.findByTitle('Browser page');
  fireEvent.load(page);
  const tab = tabId(await opening);
  if (!(page instanceof HTMLIFrameElement) || !page.contentWindow) throw new Error('No page.');
  vi.spyOn(page.contentWindow, 'postMessage').mockImplementation((_hello, options) => {
    const port = options?.transfer?.[0];
    if (!(port instanceof MessagePort)) throw new Error('No port.');
    port.onmessage = ({ data }) => {
      if (data.command.kind === 'detach') return port.close();
      port.postMessage({ kind: 'browser', id: data.id, ok: data.command.kind === 'wait', text: '[e7] button Continue' });
    };
  });
  expect(await send('browser.wait', { tab, text: 'button Continue' }))
    .toMatchObject({ status: 'success', result: '[e7] button Continue' });
});

it('runs JavaScript by default after observing the current document, including after reload', async () => {
  const { gateway, send } = harness(false, 'eval-page');
  await waitFor(() => expect(gateway.to('clientCalls').length).toBeGreaterThan(0));
  const opening = send('browser.tabs.open', { url: 'https://test-page.test/' });
  const page = await screen.findByTitle('Browser page');
  fireEvent.load(page);
  const tab = tabId(await opening);
  if (!(page instanceof HTMLIFrameElement) || !page.contentWindow) throw new Error('No page.');
  const received: string[] = [];
  vi.spyOn(page.contentWindow, 'postMessage').mockImplementation((_hello, options) => {
    const port = options?.transfer?.[0];
    if (!(port instanceof MessagePort)) throw new Error('No port.');
    port.onmessage = ({ data }) => {
      if (data.command.kind === 'detach') return port.close();
      received.push(data.command.kind);
      port.postMessage({ kind: 'browser', id: data.id, ok: true, text: '42' });
    };
  });
  const evaluate = () => send('browser.evaluate', { tab, expression: '6 * 7' });
  await send('browser.snapshot', { tab });
  fireEvent.click(screen.getByRole('button', { name: 'Browser options' }));
  expect(screen.queryByRole('menuitem', { name: /^(Allow|Stop) JS$/ })).toBeNull();
  fireEvent.keyDown(screen.getByRole('menu', { name: 'Browser options' }), { key: 'Escape' });
  expect(await evaluate()).toMatchObject({ status: 'success', result: '42' });
  fireEvent.load(page);
  expect(await evaluate()).toMatchObject({ status: 'failure' });
  await send('browser.snapshot', { tab });
  expect(await evaluate()).toMatchObject({ status: 'success', result: '42' });
  expect(received).toEqual(['snapshot', 'evaluate', 'snapshot', 'evaluate']);
});

it('releases control when the last Browser tab closes', async () => {
  const { gateway } = harness(false, 'close-browser');
  await waitFor(() => expect(gateway.to('clientCalls').length).toBeGreaterThan(0));
  fireEvent.click(screen.getByRole('button', { name: 'Close Browser tab' }));
  await waitFor(() => expect(gateway.to('clientRelease')).toHaveLength(1));
});

it('registers the browser automatically even with an old disabled preference', async () => {
  localStorage.setItem('vis.browserPreferences', JSON.stringify({ agentControl: false }));
  try {
    const { gateway, view } = harness(false, 'auto-control');
    await waitFor(() => expect(gateway.to('clientExtensions')).toHaveLength(1));
    expect(screen.queryByText('Stop agent control')).toBeNull();
    view.unmount();
    await waitFor(() => expect(gateway.to('clientRelease')).toHaveLength(1));
  } finally { localStorage.removeItem('vis.browserPreferences'); }
});

it('retries a busy session and stops retrying after pagehide', async () => {
  const { gateway, advance } = timedSession();
  gateway.answer({ clientExtensions: reply(409) });
  await advance(10);
  expect(gateway.to('clientRelease')).toHaveLength(1);
  gateway.answer({ clientExtensions: {} });
  await advance(5000);
  expect(gateway.to('clientLease')).toHaveLength(2);
  expect(gateway.to('clientCalls')).toHaveLength(1);
  fireEvent(window, new Event('pagehide'));
  await advance(15_000);
  expect(gateway.to('clientLease')).toHaveLength(2);
  expect(gateway.to('clientRelease')).toHaveLength(2);
});
