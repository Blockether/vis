// @vitest-environment jsdom
import { browserCovered } from '../lib/browser-control';
import { act, cleanup, fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { BrowserPanel } from './BrowserPanel';
import type { PageEvent } from './DesktopPage';

afterEach(() => {
  cleanup();
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
});

function open(session: string) {
  render(<BrowserPanel active slot={session} session={session} scope={session} />);
  const field = screen.getByRole('textbox', { name: 'Address' });
  fireEvent.change(field, { target: { value: 'example.org' } });
  fireEvent.submit(field.closest('form')!);
}
function options() {
  fireEvent.click(screen.getByRole('button', { name: 'Browser options' }));
  return screen.getByRole('menu', { name: 'Browser options' });
}
function item(name: string) {
  fireEvent.click(screen.getByRole('menuitem', { name }));
}

it('groups Browser commands and adjusts zoom in place without navigating', () => {
  open('zoom-menu');
  const frame = screen.getByTitle('Browser page');
  fireEvent.load(frame);
  const menu = options();
  const commands = within(menu).getAllByRole('menuitem').map(el => el.textContent).filter(Boolean);
  expect(commands).toEqual(['Find in page', 'Print', 'Hide composer', 'Device toolbar', 'Take a screenshot',
    'Import passwords…', 'Passwords and autofill', 'Downloads', 'History', 'Clear browsing data', 'Browser settings']);
  item('Zoom in');
  expect(screen.getByText('125%')).toBeVisible();
  expect(frame.style.transform).toBe('scale(1.25)');
  item('Zoom out');
  expect(screen.getByText('100%')).toBeVisible();
  item('Zoom out');
  item('Reset zoom');
  expect(frame.style.transform).toBe('');
  item('Device toolbar');
  fireEvent.click(screen.getByRole('menuitemradio', { name: 'iPhone 15 Pro' }));
  expect(screen.getByLabelText('Viewport width')).toBeVisible();
  expect(screen.getByTitle('Browser page')).toBe(frame);
});

it('prints the current web view only and restores the screen after dismissal', async () => {
  open('print');
  const frame = screen.getByTitle('Browser page');
  fireEvent.load(frame);
  const print = vi.spyOn(window, 'print').mockImplementation(() => {
    expect(frame).toHaveAttribute('data-print-browser');
  });
  options();
  item('Print');
  await waitFor(() => expect(print).toHaveBeenCalledOnce());
  expect(frame).not.toHaveAttribute('data-print-browser');
  expect(screen.getByTitle('Browser page')).toBe(frame);
});

it('clears local history only after confirmation and preserves the page', () => {
  open('erase');
  const frame = screen.getByTitle('Browser page');
  fireEvent.load(frame);
  options();
  item('Clear browsing data');
  const key = 'vis.browserHistory.erase';
  expect(localStorage.getItem(key)).toContain('example.org');
  fireEvent.click(screen.getByRole('button', { name: 'Cancel' }));
  expect(localStorage.getItem(key)).toContain('example.org');
  options();
  item('Clear browsing data');
  fireEvent.click(screen.getByRole('button', { name: 'Clear data' }));
  expect(localStorage.getItem(key)).toBeNull();
  expect(screen.getByTitle('Browser page')).toBe(frame);
});

it('sends find, print and screenshot to the existing native panel and shows its downloads', async () => {
  let load!: (event: PageEvent) => void;
  class Channel { constructor(handler: typeof load) { load = handler; } }
  const file = { id: 'one', name: 'Page.png', bytes: 42, modifiedAt: 123 };
  const invoke = vi.fn(async (_command: string, payload: { action?: { kind: string } }) => {
    if (payload.action?.kind === 'findInPage') return true;
    if (payload.action?.kind === 'downloads') return [file];
    if (payload.action?.kind === 'saveScreenshot') return file;
  });
  vi.stubGlobal('__TAURI__', { core: { invoke, Channel } });
  vi.stubGlobal('ResizeObserver', class { observe() {} disconnect() {} });
  vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect').mockReturnValue(new DOMRect(100, 50, 400, 300));
  open('options-native');
  await waitFor(() => expect(invoke).toHaveBeenCalledWith('browser_panel_open', expect.anything()));
  act(() => load({ kind: 'load', loading: false, url: 'https://example.org/' }));
  const sent = (action: object) => waitFor(() => expect(invoke).toHaveBeenCalledWith('browser_panel_update', expect.objectContaining({ action })));
  options();
  item('Find in page');
  const input = screen.getByRole('searchbox', { name: 'Find in page' });
  fireEvent.change(input, { target: { value: 'hello' } });
  await sent({ kind: 'findInPage', text: 'hello', backwards: false });
  fireEvent.keyDown(input, { key: 'Enter', shiftKey: true });
  await sent({ kind: 'findInPage', text: 'hello', backwards: true });
  fireEvent.keyDown(input, { key: 'Escape' });
  await sent({ kind: 'stopFind' });
  options();
  item('Print');
  await sent({ kind: 'print' });
  options();
  item('Take a screenshot');
  await sent({ kind: 'saveScreenshot' });
  options();
  item('Downloads');
  const dialog = await screen.findByRole('dialog', { name: 'Downloads' });
  expect(await within(dialog).findByText(file.name)).toBeVisible();
  fireEvent.click(within(dialog).getByRole('button', { name: 'Show Page.png in Finder' }));
  await sent({ kind: 'revealDownload', id: 'one' });
  expect(invoke.mock.calls.filter(([name]) => name === 'browser_panel_open')).toHaveLength(1);
});

it('leaves cross-origin documents alone when recording history', () => {
  open('remote-title');
  const frame = screen.getByTitle('Browser page');
  const read = vi.fn(() => null);
  Object.defineProperty(frame, 'contentDocument', { get: read });
  fireEvent.load(frame);
  expect(read).not.toHaveBeenCalled();
});

it('hides the native surface behind a settings dialog until dismissal', () => {
  const panel = document.createElement('dialog');
  document.body.appendChild(panel);
  try {
    expect(browserCovered()).toBe(false);
    panel.open = true;
    expect(browserCovered()).toBe(true);
    panel.open = false;
    expect(browserCovered()).toBe(false);
  } finally { panel.remove(); }
});

it('uses the device preferences without recording a visit when history is off', () => {
  localStorage.setItem('vis.browserPreferences', JSON.stringify({ zoom: 1.1, history: false, searchEngine: 'duckduckgo' }));
  try {
    render(<BrowserPanel active slot="address-prefs" session="address-prefs" scope="address-prefs" />);
    const address = screen.getByRole('textbox', { name: 'Address' });
    fireEvent.change(address, { target: { value: 'blue sky' } });
    fireEvent.submit(address.closest('form')!);
    const frame = screen.getByTitle('Browser page');
    expect(frame).toHaveAttribute('src', 'https://duckduckgo.com/?q=blue+sky');
    expect(frame.style.transform).toBe('scale(1.1)');
    fireEvent.load(frame);
    expect(localStorage.getItem('vis.browserHistory.address-prefs')).toBeNull();
  } finally { localStorage.removeItem('vis.browserPreferences'); }
});

it('uses the same native profile for system actions and clearing an empty tab', async () => {
  const invoke = vi.fn(async (_command: string, _payload: { panel: number[]; action: { kind: string } }) => null);
  vi.spyOn(navigator, 'platform', 'get').mockReturnValue('MacIntel');
  vi.stubGlobal('__TAURI__', { core: { invoke } });
  render(<BrowserPanel active slot="blank" session="blank" scope="blank" />);
  options();
  item('Import passwords…');
  const dialog = screen.getByRole('dialog', { name: 'Import passwords' });
  expect(within(dialog).getByText(/does not copy sign-in cookies/)).toBeVisible();
  expect(invoke).not.toHaveBeenCalled();
  fireEvent.click(within(dialog).getByRole('button', { name: 'Open Passwords' }));
  await waitFor(() => expect(invoke).toHaveBeenCalledTimes(1));
  fireEvent.click(within(dialog).getByRole('button', { name: 'Close Import passwords' }));
  options();
  item('Passwords and autofill');
  item('Autofill settings');
  await waitFor(() => expect(invoke).toHaveBeenCalledTimes(2));
  options();
  item('Clear browsing data');
  const sites = screen.getByRole('checkbox', { name: /Cookies, site data/ });
  expect(sites).not.toBeChecked();
  fireEvent.click(sites);
  expect(invoke).toHaveBeenCalledTimes(2);
  fireEvent.click(screen.getByRole('button', { name: 'Clear data' }));
  await waitFor(() => expect(invoke).toHaveBeenCalledTimes(3));
  const panel = invoke.mock.calls[0][1].panel;
  expect(panel).toHaveLength(16);
  expect(invoke.mock.calls).toEqual([
    ['browser_panel_update', { panel, action: { kind: 'passwords' } }],
    ['browser_panel_update', { panel, action: { kind: 'autofillSettings' } }],
    ['browser_panel_update', { panel, action: { kind: 'clearData', profile: expect.any(Array) } }],
  ]);
});

it('starts a native CSV import only on request, and only receives counts', async () => {
  const invoke = vi.fn(async () => ({ imported: 2, skipped: 1 }));
  vi.spyOn(navigator, 'platform', 'get').mockReturnValue('MacIntel');
  vi.stubGlobal('__TAURI__', { core: { invoke } });
  render(<BrowserPanel active slot="login" session="login" scope="profile" />);
  options();
  item('Import passwords…');
  const dialog = within(screen.getByRole('dialog', { name: 'Import passwords' }));
  expect(invoke).not.toHaveBeenCalled();
  fireEvent.click(dialog.getByRole('button', { name: 'Choose CSV file…' }));
  expect(await dialog.findByText('Imported 2. Skipped 1.')).toBeVisible();
  expect(invoke).toHaveBeenCalledWith('browser_panel_update', {
    panel: expect.any(Array), action: { kind: 'importPasswords', profile: expect.any(Array) },
  });
  expect(document.querySelector('input[type="file"]')).toBeNull();
});

it('keeps a protected login separate from tools even if the native fill times out', async () => {
  let load!: (event: PageEvent) => void;
  class Channel { constructor(handler: typeof load) { load = handler; } }
  vi.spyOn(navigator, 'platform', 'get').mockReturnValue('MacIntel');
  const invoke = vi.fn(async (_command: string, payload: { action?: { kind: string } }) =>
    payload.action?.kind === 'autofill' ? { error: 'Page changed.' } : null);
  vi.stubGlobal('__TAURI__', { core: { invoke, Channel } });
  vi.stubGlobal('ResizeObserver', class { observe() {} disconnect() {} });
  vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect').mockReturnValue(new DOMRect(100, 50, 400, 300));
  open('protected-native');
  await waitFor(() => expect(invoke).toHaveBeenCalledWith('browser_panel_open', expect.anything()));
  act(() => load({ kind: 'load', loading: false, url: 'https://example.org/' }));
  options();
  item('Passwords and autofill');
  item('AutoFill login…');
  expect(await screen.findByText('Page changed.')).toBeVisible();
  expect(screen.getByText(/AutoFill protects/)).toBeVisible();
  expect(screen.getByRole('button', { name: 'Annotate' })).toBeDisabled();
  expect(invoke).toHaveBeenCalledWith('browser_panel_update', {
    panel: expect.any(Array), action: { kind: 'autofill', profile: expect.any(Array) },
  });
  fireEvent.click(screen.getByRole('button', { name: 'Page tools' }));
  item('New page');
  expect(screen.queryByText(/AutoFill protects/)).toBeNull();
});

it('does not import into an ephemeral profile', async () => {
  vi.spyOn(navigator, 'platform', 'get').mockReturnValue('MacIntel');
  vi.spyOn(localStorage, 'setItem').mockImplementation(() => { throw new Error('full'); });
  const invoke = vi.fn();
  vi.stubGlobal('__TAURI__', { core: { invoke } });
  render(<BrowserPanel active slot="full" session="full" scope="full" />);
  options();
  item('Import passwords…');
  fireEvent.click(screen.getByRole('button', { name: 'Choose CSV file…' }));
  expect(await screen.findByText(/requires persistent storage/)).toBeVisible();
  expect(invoke).not.toHaveBeenCalled();
});
