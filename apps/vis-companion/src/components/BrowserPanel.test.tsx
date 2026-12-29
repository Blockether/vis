// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { useState } from 'react';
import { afterEach, expect, it, vi } from 'vitest';
import { setPrivateLinkRoute } from '../lib/private-links';
import { VisualizationPrompt } from '../lib/visualization-prompt';
import type { PageEvent } from './DesktopPage';
import { SessionSidebar } from './SessionSidebar';

function Sidebar({ sid }: { sid: string }) {
  const [selected, select] = useState('browser');
  return <SessionSidebar client={{ suggestFiles: async () => [] }} sid={sid} selected={selected}
    onSelect={select} onOpen={vi.fn()} onClose={vi.fn()} files={null} review={null} processes={null} live={null} />;
}

afterEach(async () => {
  cleanup();
  await setPrivateLinkRoute(null);
  vi.restoreAllMocks();
  vi.unstubAllGlobals();
});

const address = () => screen.getByRole('textbox', { name: 'Address' });
function enter(value: string) {
  fireEvent.change(address(), { target: { value } });
  fireEvent.submit(address().closest('form')!);
}
const click = (name: string) => fireEvent.click(screen.getByRole('button', { name }));
const page = () => screen.getByTitle('Browser page');

it('opens an interactive page, keeps it alive behind Files and separates sessions', () => {
  const panel = render(<Sidebar sid="a" />);
  expect(screen.getByRole('tab', { name: 'Browser' })).toHaveAttribute('aria-selected', 'true');
  expect(screen.queryByTitle('Browser page')).toBeNull();
  enter('localhost:5173/details');
  const first = page();
  expect(first).toHaveAttribute('src', 'http://localhost:5173/details');
  expect(first.getAttribute('sandbox')).not.toContain('allow-same-origin');
  fireEvent.click(screen.getByRole('tab', { name: 'Files' }));
  expect(first).not.toBeVisible();
  fireEvent.click(screen.getByRole('tab', { name: 'Browser' }));
  expect(page()).toBe(first);
  panel.rerender(<Sidebar sid="b" />);
  expect(screen.queryByTitle('Browser page')).toBeNull();
  expect(address()).toHaveValue('');
});

it('allows web addresses only and handles history, reload, and keyboard navigation', () => {
  render(<Sidebar sid="history" />);
  for (const unsafe of ['javascript:alert(1)', 'data:text/html,page', 'file:///tmp/foo', 'https://user:pass@example.org']) {
    enter(unsafe);
    expect(screen.getByRole('alert')).toBeVisible();
    expect(screen.queryByTitle('Browser page')).toBeNull();
  }
  enter('example.org');
  expect(page()).toHaveAttribute('src', 'https://example.org/');
  enter('http://[::1]:8000/');
  click('Back');
  expect(page()).toHaveAttribute('src', 'https://example.org/');
  click('Forward');
  const frame = page();
  click('Reload');
  expect(page()).not.toBe(frame);
  fireEvent.keyDown(window, { key: 'l', metaKey: true });
  expect(address()).toHaveFocus();
  fireEvent.change(address(), { target: { value: 'elsewhere' } });
  fireEvent.keyDown(address(), { key: 'Escape' });
  expect(address()).toHaveValue('http://[::1]:8000/');
});

it('uses the active gateway route in the desktop view and hides it on tab changes', async () => {
  const invoke = vi.fn(async (command: string, _args?: unknown) => command === 'proxy_browser_available');
  let notify: (event: PageEvent) => void;
  class Channel {
    constructor(handler: typeof notify) { notify = handler; }
  }
  vi.stubGlobal('__TAURI__', { core: { invoke, Channel } });
  vi.stubGlobal('ResizeObserver', class { observe() {} disconnect() {} });
  vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect').mockReturnValue(new DOMRect(100, 50, 400, 300));
  const route = { host: 'gateway.test', port: 7891, token: 'test-token', allowed_domains: ['site.test'], denied_domains: [], ports: [443] };
  await setPrivateLinkRoute(route, invoke);
  const prepare = vi.fn();
  const panel = render(<VisualizationPrompt value={prepare}><Sidebar sid="native" /></VisualizationPrompt>);
  enter('site.test');
  await waitFor(() => expect(invoke).toHaveBeenCalledWith('browser_panel_open', expect.objectContaining({
    url: 'https://site.test/', route: { proxyHost: 'gateway.test', proxyPort: 7891, token: 'test-token',
      allowedDomains: ['site.test'], deniedDomains: [], ports: [443] },
  })));
  expect(screen.queryByTitle('Browser page')).toBeNull();
  act(() => notify({ kind: 'load', url: 'https://site.test/details', loading: false }));
  expect(address()).toHaveValue('https://site.test/details');
  expect(screen.getByRole('button', { name: 'Back' })).toBeDisabled();
  const pick = { kind: 'selection', url: 'https://site.test/updated?draft=private', label: 'Save', path: 'button#save' } as const;
  act(() => notify(pick));
  expect(screen.queryByRole('textbox', { name: 'Comment' })).toBeNull();
  click('Annotate');
  await waitFor(() => expect(invoke).toHaveBeenCalledWith('browser_panel_update', { action: { kind: 'annotate', active: true } }));
  act(() => notify(pick));
  fireEvent.change(screen.getByRole('textbox', { name: 'Comment' }), { target: { value: 'Change the label' } });
  click('Save comment');
  expect(prepare).not.toHaveBeenCalled();
  click('Add to chat');
  expect(prepare).toHaveBeenCalledWith(expect.stringContaining('button#save'), expect.stringContaining('Save'));
  expect(prepare.mock.calls[0][0]).toContain('Change the label');
  expect(prepare.mock.calls[0][0]).toContain('https://site.test/updated');
  expect(prepare.mock.calls[0][0]).not.toContain('draft=private');
  await act(async () => setPrivateLinkRoute({ ...route }, invoke));
  expect(invoke.mock.calls.filter(([name]) => name === 'browser_panel_open')).toHaveLength(1);
  await act(async () => setPrivateLinkRoute({ ...route, port: 7892 }, invoke));
  await waitFor(() => expect(invoke).toHaveBeenCalledWith('browser_panel_update', {
    action: { kind: 'route', route: expect.objectContaining({ proxyPort: 7892 }) },
  }));
  expect(invoke.mock.calls.filter(([name]) => name === 'browser_panel_open')).toHaveLength(1);
  fireEvent.click(screen.getByRole('tab', { name: 'Files' }));
  await waitFor(() => expect(invoke).toHaveBeenCalledWith('browser_panel_update', { action: { kind: 'hide' } }));
  panel.unmount();
  await waitFor(() => expect(invoke).toHaveBeenCalledWith('browser_panel_update', { action: { kind: 'close' } }));
});
