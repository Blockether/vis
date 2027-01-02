// @vitest-environment jsdom
import { browserCovered } from '@/lib/browser-control';
import { act, cleanup, fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { BrowserPanel } from '@/scenes/BrowserPanel/BrowserPanel';
import type { PageEvent } from '@/components/DesktopPage';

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

it('selects the address on first press, allows editing and cancels without navigation', () => {
  open('address-focus');
  const field = screen.getByRole<HTMLInputElement>('textbox', { name: 'Address' });
  const frame = screen.getByTitle('Browser page');
  expect(field).toHaveClass('border-field-edge', 'focus:border-accent-edge');
  field.scrollLeft = 100;
  fireEvent.mouseDown(field, { button: 0 });
  expect(field.scrollLeft).toBe(0);
  expect(field).toHaveFocus();
  expect([field.selectionStart, field.selectionEnd]).toEqual([0, field.value.length]);
  field.setSelectionRange(3, 3);
  expect(fireEvent.mouseDown(field, { button: 0 })).toBe(true);
  expect(field.selectionStart).toBe(3);
  fireEvent.change(field, { target: { value: 'elsewhere' } });
  fireEvent.keyDown(field, { key: 'Escape' });
  expect(field).not.toHaveFocus();
  expect(field).toHaveValue('https://example.org/');
  expect(screen.getByTitle('Browser page')).toBe(frame);
});

it.each(['Browser options'])('gives each %s command a leading row icon', name => {
  open(name);
  fireEvent.click(screen.getByRole('button', { name }));
  const menu = within(screen.getByRole('menu', { name }));
  for (const command of menu.getAllByRole('menuitem')) {
    expect(command.firstElementChild).toHaveClass('size-(--icon-row)');
  }
});

it('toggles annotation mode directly without a separate acceptance bar', () => {
  open('annotation-bar');
  const toggle = screen.getByRole('button', { name: 'Annotate' });
  fireEvent.click(toggle);
  expect(toggle).toHaveAttribute('aria-pressed', 'true');
  expect(screen.queryByRole('button', { name: 'Accept' })).toBeNull();
  fireEvent.click(toggle);
  expect(toggle).toHaveAttribute('aria-pressed', 'false');
  expect(within(options()).queryByRole('menuitem', { name: /annotation bar/i })).toBeNull();
});

it('groups Browser commands and adjusts zoom in place without navigating', () => {
  open('zoom-menu');
  const frame = screen.getByTitle('Browser page');
  fireEvent.load(frame);
  const menu = options();
  expect(menu).not.toHaveClass('py-(--layout-xs)');
  const zoom = within(menu).getByRole('group', { name: 'Zoom' });
  expect(zoom).toHaveClass('min-h-(--layout-choice-height)');
  expect(zoom.firstElementChild).toHaveClass('size-(--icon-row)');
  for (const control of within(zoom).getAllByRole('menuitem')) {
    expect(control).toHaveClass('[&_svg]:size-(--icon-row)');
  }
  const commands = within(menu).getAllByRole('menuitem').map(el => el.textContent).filter(Boolean);
  expect(commands).toEqual(['Copy URL', 'Open in browser', 'Find in page', 'Print', 'Device toolbar', 'Take a screenshot',
    'Browser profiles', 'Import from browser…', 'Passwords and autofill', 'History', 'Clear browsing data', 'Browser settings']);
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
  const origin = 'http://example.org.vis-page.localhost:17891';
  fireEvent(window, new MessageEvent('message', { source: (frame as HTMLIFrameElement).contentWindow,
    origin, data: { kind: 'vis.history', url: origin + '/', title: 'Example' } }));
  options();
  item('Clear browsing data');
  expect(screen.queryByRole('dialog')).toBeNull();
  const panel = screen.getByRole('region', { name: 'Browser' });
  expect(within(panel).getByRole('heading', { name: 'Delete browsing data' })).toBeVisible();
  expect(frame).not.toBeVisible();
  const key = 'vis.browserHistory.erase';
  expect(localStorage.getItem(key)).toContain('example.org');
  fireEvent.click(screen.getByRole('button', { name: 'Cancel' }));
  expect(localStorage.getItem(key)).toContain('example.org');
  options();
  item('Clear browsing data');
  fireEvent.click(screen.getByRole('button', { name: 'Delete data' }));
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
    expect(frame).toHaveAttribute('src', 'http://duckduckgo.com.vis-page.localhost:17891/?q=blue+sky');
    expect(frame.style.transform).toBe('scale(1.1)');
    fireEvent.load(frame);
    expect(localStorage.getItem('vis.browserHistory.address-prefs')).toBeNull();
  } finally { localStorage.removeItem('vis.browserPreferences'); }
});

function openImport() {
  options();
  item('Import from browser…');
  return within(screen.getByRole('dialog', { name: 'Import from browser' }));
}

it('uses the same native panel for Mac settings and clearing an empty tab', async () => {
  const invoke = vi.fn(async (_command: string, _payload: { panel: number[]; action: { kind: string } }) => null);
  vi.spyOn(navigator, 'platform', 'get').mockReturnValue('MacIntel');
  vi.stubGlobal('__TAURI__', { core: { invoke } });
  render(<BrowserPanel active slot="blank" session="blank" scope="blank" />);
  options();
  item('Passwords and autofill');
  item('Password manager');
  await waitFor(() => expect(invoke).toHaveBeenCalledTimes(1));
  options();
  item('Passwords and autofill');
  item('Autofill settings');
  await waitFor(() => expect(invoke).toHaveBeenCalledTimes(2));
  options();
  item('Clear browsing data');
  fireEvent.click(screen.getByRole('radio', { name: 'All time' }));
  const sites = screen.getByRole('checkbox', { name: /Cookies and other site data/ });
  expect(sites).not.toBeChecked();
  fireEvent.click(sites);
  expect(invoke).toHaveBeenCalledTimes(2);
  fireEvent.click(screen.getByRole('button', { name: 'Delete data' }));
  await waitFor(() => expect(invoke).toHaveBeenCalledTimes(3));
  const panel = invoke.mock.calls[0][1].panel;
  expect(panel).toHaveLength(16);
  expect(invoke.mock.calls).toEqual([
    ['browser_panel_update', { panel, action: { kind: 'passwords' } }],
    ['browser_panel_update', { panel, action: { kind: 'autofillSettings' } }],
    ['browser_panel_update', { panel, action: { kind: 'clearData', profile: expect.any(Array), data: 'sites', since: 0 } }],
  ]);
});

it('offers a Safari ZIP or CSV when direct transfer is unavailable on Mac', async () => {
  const invoke = vi.fn(async (_command: string, { action }: { action: { kind: string } }) =>
    action.kind === 'passwordImportOptions' ? { exchange: false } : { imported: 2, skipped: 1 });
  vi.spyOn(navigator, 'platform', 'get').mockReturnValue('MacIntel');
  vi.stubGlobal('__TAURI__', { core: { invoke } });
  render(<BrowserPanel active slot="login" session="login" scope="profile" />);
  const dialog = openImport();
  expect(dialog.getByRole('radio', { name: 'Safari' })).toBeChecked();
  expect(await dialog.findByText(/Direct transfer.*unavailable/)).toBeVisible();
  expect(dialog.queryByRole('radio', { name: 'Transfer' })).toBeNull();
  expect(invoke).toHaveBeenCalledOnce();
  expect(invoke).toHaveBeenCalledWith('browser_panel_update', {
    panel: expect.any(Array), action: { kind: 'passwordImportOptions' },
  });
  fireEvent.click(dialog.getByRole('button', { name: 'Choose CSV or ZIP…' }));
  expect(await dialog.findByText('Imported 2. Skipped 1.')).toBeVisible();
  expect(invoke).toHaveBeenCalledWith('browser_panel_update', {
    panel: expect.any(Array), action: { kind: 'importPasswords', source: 'safari', profile: expect.any(Array) },
  });
  expect(document.querySelector('input[type="file"]')).toBeNull();
  fireEvent.click(dialog.getByRole('radio', { name: 'Chrome' }));
  expect(dialog.queryByText(/Imported 2/)).toBeNull();
  expect(dialog.getByRole('button', { name: 'Choose CSV file…' })).toBeEnabled();
});

it('waits for a user-authorized transfer and lets the user retry after cancellation', async () => {
  let cancel!: () => void;
  const pending = new Promise<null>(resolve => { cancel = () => resolve(null); });
  const invoke = vi.fn().mockResolvedValueOnce({ exchange: true }).mockReturnValueOnce(pending)
    .mockResolvedValueOnce({ imported: 3, skipped: 1 });
  vi.spyOn(navigator, 'platform', 'get').mockReturnValue('MacIntel');
  vi.stubGlobal('__TAURI__', { core: { invoke } });
  render(<BrowserPanel active slot="transfer" session="transfer" scope="transfer" />);
  const dialog = openImport();
  fireEvent.click(await dialog.findByRole('radio', { name: 'Transfer' }));
  expect(dialog.getByText(/supported password manager.*choose Vis/i)).toBeVisible();
  const receive = () => dialog.getByRole('button', { name: 'Import' });
  expect(invoke).toHaveBeenCalledOnce();
  expect(receive().parentElement).toHaveClass('justify-center');
  fireEvent.click(receive());
  await waitFor(() => expect(invoke).toHaveBeenCalledWith('browser_panel_update', {
    panel: expect.any(Array), action: { kind: 'receivePasswords', profile: expect.any(Array) },
  }));
  expect(dialog.getByRole('radio', { name: 'Chrome' })).toBeDisabled();
  await act(async () => cancel());
  expect(receive()).toBeEnabled();
  expect(dialog.queryByText(/Imported/)).toBeNull();
  fireEvent.click(receive());
  expect(await dialog.findByText('Imported 3. Skipped 1.')).toBeVisible();
});

it.each(['Win32', 'Linux x86_64'])('imports and clears passwords on %s without offering Mac system actions', async platform => {
  const invoke = vi.fn().mockResolvedValueOnce({ imported: 1, skipped: 0 }).mockResolvedValueOnce(null);
  vi.spyOn(navigator, 'platform', 'get').mockReturnValue(platform);
  vi.stubGlobal('__TAURI__', { core: { invoke } });
  render(<BrowserPanel active slot={platform} session={platform} scope={platform} />);
  const dialog = openImport();
  expect(dialog.getByRole('radio', { name: 'Chrome' })).toBeChecked();
  expect(dialog.queryByRole('radio', { name: 'Transfer' })).toBeNull();
  expect(dialog.queryByRole('button', { name: 'Open Passwords' })).toBeNull();
  fireEvent.click(dialog.getByRole('radio', { name: 'Safari' }));
  expect(dialog.getByRole('button', { name: 'Choose CSV or ZIP…' })).toBeVisible();
  fireEvent.click(dialog.getByRole('radio', { name: 'Chrome' }));
  expect(invoke).not.toHaveBeenCalled();
  fireEvent.click(dialog.getByRole('button', { name: 'Choose CSV file…' }));
  expect(await dialog.findByText('Imported 1. Skipped 0.')).toBeVisible();
  fireEvent.click(dialog.getByRole('button', { name: 'Close Import from browser' }));
  options();
  item('Clear browsing data');
  expect(screen.queryByRole('checkbox', { name: /Cookies/ })).toBeNull();
  fireEvent.click(screen.getByRole('radio', { name: 'All time' }));
  const passwords = screen.getByRole('checkbox', { name: /Imported passwords/ });
  expect(passwords).not.toBeChecked();
  fireEvent.click(passwords);
  const clear = screen.getByRole('button', { name: 'Delete data' });
  fireEvent.click(clear);
  expect(screen.queryByRole('dialog')).toBeNull();
  expect(invoke).toHaveBeenCalledTimes(1);
  fireEvent.click(screen.getByRole('button', { name: 'Back to data types' }));
  expect(passwords).toBeChecked();
  fireEvent.click(screen.getByRole('button', { name: 'Delete data' }));
  fireEvent.click(screen.getByRole('button', { name: 'Remove passwords' }));
  await waitFor(() => expect(screen.queryByRole('heading', { name: 'Delete browsing data' })).toBeNull());
  const { panel, action } = invoke.mock.calls[0][1];
  expect(action.kind).toBe('importPasswords');
  expect(action.source).toBe('chrome');
  expect(invoke).toHaveBeenLastCalledWith('browser_panel_update', {
    panel, action: { kind: 'clearPasswords', profile: action.profile },
  });
});

it('leaves password import to the browser on the web', () => {
  render(<BrowserPanel active slot="web" session="web" scope="web" />);
  const dialog = openImport();
  expect(dialog.getByText(/desktop app/)).toBeVisible();
  expect(dialog.queryByRole('radio')).toBeNull();
  expect(dialog.queryByRole('button', { name: /Choose|Receive/ })).toBeNull();
});

it.each(['MacIntel', 'Win32', 'Linux x86_64'])('keeps a protected login separate from tools on %s even if the native fill times out', async platform => {
  let load!: (event: PageEvent) => void;
  class Channel { constructor(handler: typeof load) { load = handler; } }
  vi.spyOn(navigator, 'platform', 'get').mockReturnValue(platform);
  const invoke = vi.fn(async (_command: string, payload: { action?: { kind: string } }) =>
    payload.action?.kind === 'autofill' ? { error: 'Page changed.' } : null);
  vi.stubGlobal('__TAURI__', { core: { invoke, Channel } });
  vi.stubGlobal('ResizeObserver', class { observe() {} disconnect() {} });
  vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect').mockReturnValue(new DOMRect(100, 50, 400, 300));
  open('protected-native-' + platform);
  await waitFor(() => expect(invoke).toHaveBeenCalledWith('browser_panel_open', expect.anything()));
  act(() => load({ kind: 'load', loading: false, url: 'https://example.org/' }));
  options();
  item('Passwords and autofill');
  if (platform !== 'MacIntel') {
    expect(screen.queryByRole('menuitem', { name: 'Password manager' })).toBeNull();
    expect(screen.queryByRole('menuitem', { name: 'Autofill settings' })).toBeNull();
  }
  item('AutoFill login…');
  expect(await screen.findByText('Page changed.')).toBeVisible();
  expect(screen.getByText(/AutoFill protects/)).toBeVisible();
  expect(screen.getByRole('button', { name: 'Annotate' })).toBeDisabled();
  expect(invoke).toHaveBeenCalledWith('browser_panel_update', {
    panel: expect.any(Array), action: { kind: 'autofill', profile: expect.any(Array) },
  });
  options();
  expect(screen.queryByRole('menuitem', { name: 'New page' })).toBeNull();
  expect(screen.queryByRole('menuitem', { name: 'Open DevTools' })).toBeNull();
});

it.each(['Safari', 'Transfer'])('does not import from %s into an ephemeral profile', async source => {
  vi.spyOn(navigator, 'platform', 'get').mockReturnValue('MacIntel');
  vi.spyOn(localStorage, 'setItem').mockImplementation(() => { throw new Error('full'); });
  const invoke = vi.fn().mockResolvedValue({ exchange: true });
  vi.stubGlobal('__TAURI__', { core: { invoke } });
  render(<BrowserPanel active slot="full" session="full" scope="full" />);
  const dialog = openImport();
  fireEvent.click(await dialog.findByRole('radio', { name: source }));
  fireEvent.click(dialog.getByRole('button', { name: /Choose CSV or ZIP|^Import$/ }));
  expect(await screen.findByText(/requires persistent storage/)).toBeVisible();
  expect(invoke).toHaveBeenCalledOnce();
});

it('filters history in the current Browser and keeps older and undated entries', () => {
  const key = 'vis.browserHistory.by-time';
  const recent = { url: 'https://recent.test/', visitedAt: Date.now() - 60_000 };
  const old = { url: 'https://old.test/', visitedAt: Date.now() - 3_600_000 * 3 };
  const undated = { url: 'https://undated.test/', visitedAt: null };
  localStorage.setItem(key, JSON.stringify([recent, old, undated]));
  render(<BrowserPanel active slot="by-time" session="by-time" scope="by-time" />);
  options();
  item('Clear browsing data');
  fireEvent.click(screen.getByRole('radio', { name: 'Last hour' }));
  expect(screen.getByText('1 item')).toBeVisible();
  fireEvent.click(screen.getByRole('button', { name: 'Delete data' }));
  expect(JSON.parse(localStorage.getItem(key)!)).toEqual([old, undated]);
});

it('limits cache deletion to the selected time and drops a previous all-time password selection', async () => {
  const invoke = vi.fn().mockResolvedValue(null);
  vi.spyOn(navigator, 'platform', 'get').mockReturnValue('MacIntel');
  vi.stubGlobal('__TAURI__', { core: { invoke } });
  render(<BrowserPanel active slot="partial" session="partial" scope="partial" />);
  options();
  item('Clear browsing data');
  fireEvent.click(screen.getByRole('radio', { name: 'All time' }));
  const login = screen.getByRole('checkbox', { name: /Imported passwords/ });
  fireEvent.click(login);
  fireEvent.click(screen.getByRole('radio', { name: 'Last 15 minutes' }));
  expect(login).toBeDisabled();
  expect(login).not.toBeChecked();
  fireEvent.click(screen.getByRole('checkbox', { name: /Cached images and files/ }));
  fireEvent.click(screen.getByRole('button', { name: 'Delete data' }));
  await waitFor(() => expect(invoke).toHaveBeenCalledWith('browser_panel_update', {
    panel: expect.any(Array), action: { kind: 'clearData', profile: expect.any(Array), data: 'cache', since: expect.any(Number) },
  }));
  expect(invoke).toHaveBeenCalledOnce();
});

it.each(['Browser options'])('keeps the page visible behind %s until Escape', async (name) => {
  class Channel { constructor(_handler: (event: PageEvent) => void) {} }
  let image: string | undefined = 'data:image/png;base64,AAAA';
  const invoke = vi.fn(async (_command: string, payload: { action?: { kind: string } }) =>
    payload.action?.kind === 'screenshot' ? image : undefined);
  vi.stubGlobal('__TAURI__', { core: { invoke, Channel } });
  vi.stubGlobal('ResizeObserver', class { observe() {} disconnect() {} });
  vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect').mockReturnValue(new DOMRect(100, 50, 400, 300));
  open('menu-' + name);
  await waitFor(() => expect(invoke).toHaveBeenCalledWith('browser_panel_open', expect.anything()));
  fireEvent.click(screen.getByRole('button', { name }));
  const menu = screen.getByRole('menu', { name });
  const actions = () => invoke.mock.calls.flatMap(([, args]) => args?.action?.kind ?? []);
  await waitFor(() => expect(actions()).toContain('hide'));
  expect(actions().slice(-2)).toEqual(['screenshot', 'hide']);
  const preview = screen.getByLabelText('Browser').querySelector('img');
  expect(preview).toHaveAttribute('src', image);
  fireEvent.keyDown(menu, { key: 'Escape' });
  await waitFor(() => expect(actions().at(-1)).toBe('place'));
  expect(preview).not.toHaveAttribute('src');

  // A missing frame must never obscure the menu or leave the native page hidden.
  image = undefined;
  fireEvent.click(screen.getByRole('button', { name }));
  await waitFor(() => expect(actions().at(-1)).toBe('hide'));
  expect(preview).not.toHaveAttribute('src');
  fireEvent.keyDown(screen.getByRole('menu', { name }), { key: 'Escape' });
  await waitFor(() => expect(actions().at(-1)).toBe('place'));
  expect(invoke.mock.calls.filter(([name]) => name === 'browser_panel_open')).toHaveLength(1);
});

it('keeps one annotation button and puts address actions in Browser options', () => {
  open('address-actions');
  expect(screen.queryByRole('button', { name: 'Page tools' })).toBeNull();
  expect(screen.getByRole('button', { name: 'Annotate' })).toBeVisible();
  fireEvent.click(screen.getByRole('button', { name: 'Browser options' }));
  for (const name of ['Copy URL', 'Open in browser']) expect(screen.getByRole('menuitem', { name })).toBeVisible();
  for (const name of ['New page', 'Annotate', 'Page diagnostics', 'Allow agent control', 'Stop agent control']) {
    expect(screen.queryByRole('menuitem', { name })).toBeNull();
  }
});

it('copies and opens the loaded URL even when the address field has an unsent edit', () => {
  open('address-source');
  const writeText = vi.fn().mockResolvedValue(undefined);
  vi.stubGlobal('navigator', Object.assign(Object.create(navigator), { clipboard: { writeText } }));
  const outside = vi.spyOn(window, 'open').mockReturnValue(null);
  fireEvent.change(screen.getByRole('textbox', { name: 'Address' }), { target: { value: 'another.test' } });
  options();
  item('Copy URL');
  expect(writeText).toHaveBeenCalledWith('https://example.org/');
  options();
  item('Open in browser');
  expect(outside).toHaveBeenCalledWith('https://example.org/', '_blank', 'noopener,noreferrer');
});

it('allows web downloads on the first load without a permission dialog or reload', () => {
  open('web-download');
  const frame = screen.getByTitle('Browser page');
  expect(frame.getAttribute('sandbox')?.split(' ')).toContain('allow-downloads');
  fireEvent.load(frame);
  const menu = options();
  expect(within(menu).queryByRole('menuitem', { name: 'Downloads' })).toBeNull();
  fireEvent.keyDown(menu, { key: 'Escape' });
  expect(screen.queryByRole('dialog')).toBeNull();
  expect(screen.getByTitle('Browser page')).toBe(frame);
});
