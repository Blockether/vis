// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { BrowserTools } from './BrowserTools';
import { BrowserPanel } from '@/scenes/BrowserPanel/BrowserPanel';
import type { PageEvent } from '@/components/DesktopPage/DesktopPage';

afterEach(() => { cleanup(); vi.unstubAllGlobals(); vi.restoreAllMocks(); });

function open(session: string) {
  render(<BrowserPanel active slot={session} session={session} scope={session} />);
  const field = screen.getByRole('textbox', { name: 'Address' });
  fireEvent.change(field, { target: { value: 'example.org' } });
  fireEvent.submit(field.closest('form')!);
}
function options() {
  fireEvent.click(screen.getByRole('button', { name: 'Page tools' }));
}

it('opens native DevTools on the current child, without an agent or a new webview', async () => {
  let load!: (event: PageEvent) => void;
  class Channel { constructor(handler: typeof load) { load = handler; } }
  const invoke = vi.fn(async (_command: string, _args: { tab: { panel: number[] } } | { panel: number[] }) => {});
  vi.stubGlobal('__TAURI__', { core: { invoke, Channel } });
  vi.stubGlobal('ResizeObserver', class { observe() {} disconnect() {} });
  vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect').mockReturnValue(new DOMRect(100, 50, 400, 300));
  open('native-inspector');
  await waitFor(() => expect(invoke).toHaveBeenCalledWith('browser_panel_open', expect.anything()));
  const opened = invoke.mock.calls.find(([name]) => name === 'browser_panel_open')?.[1];
  if (!opened || !('tab' in opened)) throw new Error('No child.');
  act(() => load({ kind: 'load', loading: false, url: 'https://example.org/' }));
  options();
  fireEvent.click(screen.getByText('Open DevTools'));
  await waitFor(() => expect(invoke).toHaveBeenCalledWith('browser_panel_update',
    expect.objectContaining({ panel: opened.tab.panel, action: { kind: 'devtools' } })));
  expect(invoke.mock.calls.filter(([name]) => name === 'browser_panel_open')).toHaveLength(1);
});

it('reads the embedded document in the diagnostics dock without granting agent control', async () => {
  open('web-inspector');
  const page = screen.getByTitle('Browser page');
  fireEvent.load(page);
  if (!(page instanceof HTMLIFrameElement) || !page.contentWindow) throw new Error('No page.');
  const connect = vi.spyOn(page.contentWindow, 'postMessage').mockImplementation((_hello, options) => {
    const port = options?.transfer?.[0];
    if (!(port instanceof MessagePort)) throw new Error('No port.');
    port.onmessage = ({ data }) => {
      if (data.command.kind === 'detach') return port.close();
      port.postMessage({ kind: 'browser', id: data.id, ok: true, text: data.command.kind === 'snapshot' ? '[e1] button Next' : '[]' });
    };
  });
  options();
  fireEvent.click(screen.getByText('Page diagnostics'));
  expect(await screen.findByText('[e1] button Next')).toBeVisible();
  fireEvent.click(screen.getByRole('tab', { name: 'Network' }));
  expect(await screen.findByText('No resources recorded.')).toBeVisible();
  expect(connect).toHaveBeenCalledTimes(1);
  fireEvent.click(screen.getByRole('button', { name: 'Close page diagnostics' }));
  expect(screen.getByTitle('Browser page')).toBe(page);
  expect(screen.queryByText('Agent control on')).toBeNull();
});

it('distinguishes hidden HTTP statuses from failed requests in a trace', async () => {
  render(<BrowserTools inspect={async () => JSON.stringify({ failedRequests: 0, unknownStatuses: 2 })} onClose={vi.fn()} />);
  fireEvent.click(screen.getByRole('tab', { name: 'Trace' }));
  expect(await screen.findByText(/Failed requests\s+0/)).toHaveTextContent(/Unknown statuses\s+2/);
});
