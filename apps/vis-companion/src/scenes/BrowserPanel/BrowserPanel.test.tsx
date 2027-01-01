// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { useState } from 'react';
import { afterEach, expect, it, vi } from 'vitest';
import { setPrivateLinkRoute } from '@/lib/private-links';
import { BrowserDraft, useBrowserDraft } from '@/lib/browser-review';
import type { ComposerPaste } from '@/lib/paste';
import type { PageEvent } from '@/components/DesktopPage/DesktopPage';
import { SessionSidebar } from '@/scenes/SessionSidebar/SessionSidebar';

function Sidebar({ sid, space }: { sid: string; space?: string }) {
  const [selected, select] = useState('browser');
  return <SessionSidebar client={{ suggestFiles: async () => [] }} sid={sid} spaceIds={space ? [space] : []} selected={selected}
    onSelect={select} onOpen={vi.fn()} onClose={vi.fn()} files={null} review={null} processes={null} live={null} />;
}

afterEach(async () => {
  cleanup();
  await setPrivateLinkRoute(null);
  vi.restoreAllMocks();
  vi.unstubAllGlobals();
  vi.unstubAllEnvs();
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
  expect(page()).toHaveAttribute('src', 'http://example.org.vis-page.localhost:17891/');
  enter('http://[::1]:8000/');
  click('Back');
  expect(page()).toHaveAttribute('src', 'http://example.org.vis-page.localhost:17891/');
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
  function Draft() {
    const [prompt, setPrompt] = useState('Draft');
    const [pastes, setPastes] = useState(new Map<string, ComposerPaste>());
    const draft = useBrowserDraft({ prompt, setPrompt, pastes, setPastes });
    return <BrowserDraft value={draft}><Sidebar sid="native" />
      <output>{prompt}</output>
      <pre>{[...pastes.values()].map(item => item.content).join('\n')}</pre>
    </BrowserDraft>;
  }
  const panel = render(<Draft />);
  enter('site.test');
  await waitFor(() => expect(invoke).toHaveBeenCalledWith('browser_panel_open', expect.objectContaining({
    url: 'https://site.test/', route: { proxyHost: 'gateway.test', proxyPort: 7891, token: 'test-token',
      allowedDomains: ['site.test'], deniedDomains: [], ports: [443] },
  })));
  expect(screen.queryByTitle('Browser page')).toBeNull();
  act(() => notify({ kind: 'load', url: 'https://site.test/details', loading: false }));
  expect(address()).toHaveValue('https://site.test/details');
  act(() => notify({ kind: 'title', url: 'https://site.test/details', title: 'Site details' }));
  click('Browser options');
  fireEvent.click(screen.getByRole('menuitem', { name: 'History' }));
  expect(screen.getByText('Site details')).toBeVisible();
  click('Close history');
  expect(screen.getByRole('button', { name: 'Back' })).toBeDisabled();
  const pick = { kind: 'selection', url: 'https://site.test/updated?draft=private', label: 'Save', path: 'button#save' } as const;
  act(() => notify(pick));
  expect(screen.queryByRole('textbox', { name: 'Comment' })).toBeNull();
  expect(screen.queryByRole('button', { name: 'Comments' })).toBeNull();
  click('Annotate');
  await waitFor(() => expect(invoke).toHaveBeenCalledWith('browser_panel_update', { panel: expect.any(Array), action: expect.objectContaining({ kind: 'annotate', active: true, pins: [] }) }));
  act(() => notify(pick));
  fireEvent.change(screen.getByRole('textbox', { name: 'Comment' }), { target: { value: 'Change the label' } });
  act(() => notify({ ...pick, path: 'img#icon', label: 'Logo' }));
  expect(screen.getByRole('textbox', { name: 'Comment' })).toHaveValue('');
  expect(screen.queryByRole('button', { name: 'Edit styles' })).toBeNull();
  fireEvent.change(screen.getByRole('textbox', { name: 'Comment' }), { target: { value: 'Resize logo' } });
  click('Add comment');
  expect(document.querySelector('output')!).toHaveTextContent('Browser · 2 Resize logo');
  expect(screen.queryByRole('button', { name: 'Accept' })).toBeNull();
  await waitFor(() => expect(invoke).toHaveBeenCalledWith('browser_panel_update', {
    panel: expect.any(Array), action: expect.objectContaining({
      kind: 'annotate', active: true, pins: [{ index: 1, path: 'button#save' }, { index: 2, path: 'img#icon' }],
    }),
  }));
  act(() => notify({ ...pick, path: 'button#send', label: 'Send' }));
  fireEvent.change(screen.getByRole('textbox', { name: 'Comment' }), { target: { value: 'Move this' } });
  click('Add comment');
  act(() => notify({ ...pick, pin: 1 }));
  expect(screen.getByRole('textbox', { name: 'Comment' })).toHaveValue('Change the label');
  fireEvent.change(screen.getByRole('textbox', { name: 'Comment' }), { target: { value: 'Rename it' } });
  click('Save comment');
  const draft = document.querySelector('output')!;
  expect(draft).toHaveTextContent('Draft');
  expect(draft).toHaveTextContent('Browser · 1 Rename it');
  expect(draft).toHaveTextContent('Browser · 3 Move this');
  expect(draft).not.toHaveTextContent('Change the label');
  expect(document.querySelector('pre')).toHaveTextContent('https://site.test/updated');
  expect(document.querySelector('pre')).not.toHaveTextContent('draft=private');
  act(() => notify({ ...pick, pin: 2 }));
  click('Delete comment');
  expect(draft).not.toHaveTextContent('Resize logo');
  act(() => notify({ ...pick, label: 'Photo', path: 'img', target: 'img.image', parent: true }));
  fireEvent.change(screen.getByRole('textbox', { name: 'Comment' }), { target: { value: 'Adjust group' } });
  click('Select parent element');
  act(() => notify({ ...pick, label: 'Group', path: 'div', target: 'div.group', parent: true }));
  expect(screen.getByRole('textbox', { name: 'Comment' })).toHaveValue('Adjust group');
  expect(draft).not.toHaveTextContent('Adjust group');
  click('Add comment');
  expect(draft).toHaveTextContent('Browser · 4 Adjust group');
  expect(document.querySelector('pre')).toHaveTextContent('"div"');
  click('Annotate');
  await act(async () => setPrivateLinkRoute({ ...route }, invoke));
  expect(invoke.mock.calls.filter(([name]) => name === 'browser_panel_open')).toHaveLength(1);
  await act(async () => setPrivateLinkRoute({ ...route, port: 7892 }, invoke));
  await waitFor(() => expect(invoke).toHaveBeenCalledWith('browser_panel_update', {
    panel: expect.any(Array), action: { kind: 'route', route: expect.objectContaining({ proxyPort: 7892 }) },
  }));
  expect(invoke.mock.calls.filter(([name]) => name === 'browser_panel_open')).toHaveLength(1);
  fireEvent.click(screen.getByRole('tab', { name: 'Files' }));
  await waitFor(() => expect(invoke).toHaveBeenCalledWith('browser_panel_update', { panel: expect.any(Array), action: { kind: 'hide' } }));
  panel.unmount();
  await waitFor(() => expect(invoke).toHaveBeenCalledWith('browser_panel_update', { panel: expect.any(Array), action: { kind: 'close' } }));
});

it('sends a search and allows embedded HTTPS sites to use their own storage', () => {
  vi.stubEnv('DEV', false);
  const open = vi.spyOn(window, 'open').mockReturnValue(null);
  render(<Sidebar sid="search" />);
  expect(address()).not.toHaveAttribute('list');
  enter('warszawa');
  expect(page()).toHaveAttribute('src', 'https://www.google.com/search?q=warszawa');
  // Only the person opens another browser, from the menu.
  expect(open).not.toHaveBeenCalled();
  enter('onet.pl');
  expect(page()).toHaveAttribute('src', 'https://onet.pl/');
  expect(page().getAttribute('sandbox')).toContain('allow-same-origin');
  enter(window.location.origin);
  expect(page().getAttribute('sandbox')).not.toContain('allow-same-origin');
});

it('uses the local proxy for public HTTPS pages across domains', () => {
  const open = vi.spyOn(window, 'open').mockReturnValue(null);
  render(<Sidebar sid="proxy" />);
  enter('warszawa');
  expect(page()).toHaveAttribute('src', 'http://www.google.com.vis-page.localhost:17891/search?q=warszawa');
  expect(page().getAttribute('sandbox')).toContain('allow-same-origin');
  expect(address()).toHaveValue('https://www.google.com/search?q=warszawa');
  enter('sport.wp.pl/a#b');
  expect(page()).toHaveAttribute('src', 'http://sport.wp.pl.vis-page.localhost:17891/a#b');
  enter('notwp.pl');
  expect(page()).toHaveAttribute('src', 'http://notwp.pl.vis-page.localhost:17891/');
  expect(open).not.toHaveBeenCalled();
});

it('shares recent pages within the same Space and supports removing one or clearing all', () => {
  vi.stubEnv('DEV', false);
  const panel = render(<Sidebar sid="history-first" space="alpha" />);
  enter('example.org/one');
  enter('example.org/two');
  enter('example.org/two');
  panel.rerender(<Sidebar sid="history-second" space="beta" />);
  expect(screen.queryByText('https://example.org/two')).toBeNull();
  panel.rerender(<Sidebar sid="history-third" space="alpha" />);
  expect(screen.getByText('https://example.org/two')).toBeVisible();
  click('More actions for https://example.org/two');
  fireEvent.click(screen.getByRole('menuitem', { name: 'Remove from history' }));
  expect(screen.queryByText('https://example.org/two')).toBeNull();
  expect(screen.getByText('https://example.org/one')).toBeVisible();
  click('History menu');
  fireEvent.click(screen.getByRole('menuitem', { name: 'Clear history' }));
  click('Delete');
  panel.rerender(<Sidebar sid="history-fourth" space="alpha" />);
  expect(screen.queryByText('https://example.org/one')).toBeNull();
});

it('offers one device list and changes size without replacing the live frame', () => {
  vi.stubGlobal('ResizeObserver', class { observe() {} disconnect() {} });
  vi.spyOn(HTMLElement.prototype, 'clientWidth', 'get').mockReturnValue(600);
  vi.spyOn(HTMLElement.prototype, 'clientHeight', 'get').mockReturnValue(720);
  render(<Sidebar sid="devices" />);
  enter('https://render.test');
  const first = page();
  click('Toggle device toolbar');
  expect(screen.getByText('Dimensions:')).toHaveClass('emphasis-heading');
  const toolbar = screen.getByRole('group', { name: 'Device toolbar' });
  expect(toolbar.firstElementChild).toBe(screen.getByRole('button', { name: 'Rotate viewport' }));
  expect(toolbar.querySelector('input')?.parentElement?.nextElementSibling?.tagName).toBe('svg');
  fireEvent.click(screen.getByRole('combobox', { name: 'Dimensions' }));
  fireEvent.click(screen.getByRole('option', { name: 'iPhone 15 Pro' }));
  expect(first).toHaveStyle({ width: '393px', height: '852px' });
  click('Rotate viewport');
  expect(first).toHaveStyle({ width: '852px', height: '393px' });
  expect(page()).toBe(first);
  click('Toggle device toolbar');
  expect(first.style.transform).toBe('');
});

it('keeps pages mounted across nested splits and scopes address shortcuts', () => {
  render(<Sidebar sid="workspace" />);
  enter('localhost:5173/first');
  const first = page();
  click('Group actions');
  fireEvent.click(screen.getByText('Split right'));
  expect(screen.getAllByRole('textbox', { name: 'Address' })).toHaveLength(2);
  fireEvent.keyDown(window, { key: 'l', metaKey: true });
  expect(screen.getAllByRole('textbox', { name: 'Address' })[1]).toHaveFocus();
  fireEvent.click(screen.getAllByRole('button', { name: 'Group actions' })[1]);
  fireEvent.click(screen.getByText('Split down'));
  expect(screen.getAllByRole('separator')).toHaveLength(2);
  expect(page()).toBe(first);
});

it('moves a tab to another header without recreating its page', () => {
  render(<Sidebar sid="move" />);
  enter('localhost:5173/move');
  const first = page();
  click('Group actions');
  fireEvent.click(screen.getByText('Split right'));
  const [source, target] = screen.getAllByRole('tab', { name: 'Browser' });
  source.setPointerCapture = vi.fn();
  const hit = document.elementFromPoint;
  document.elementFromPoint = () => target;
  try {
    fireEvent.pointerDown(source, { button: 0, pointerId: 1, clientX: 10 });
    fireEvent.pointerMove(source, { pointerId: 1, clientX: 300 });
    fireEvent.pointerUp(source, { pointerId: 1, clientX: 300 });
    expect(screen.getAllByRole('tablist')[1].querySelectorAll('[role=tab]')).toHaveLength(2);
    expect(page()).toBe(first);
  } finally {
    document.elementFromPoint = hit;
  }
});

it('opens two native views and targets only the second when closing it', async () => {
  const invoke = vi.fn(async (_command: string, _args: { tab: { panel: number[] } } | { panel: number[]; action: { kind: string } }) => true);
  vi.stubGlobal('__TAURI__', { core: { invoke, Channel: class {} } });
  vi.stubGlobal('ResizeObserver', class { observe() {} disconnect() {} });
  vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect').mockReturnValue(new DOMRect(100, 50, 400, 300));
  render(<Sidebar sid="two-native" />);
  enter('localhost:5173/first');
  click('Group actions');
  fireEvent.click(screen.getByText('Split right'));
  const second = screen.getAllByRole('textbox', { name: 'Address' })[1];
  fireEvent.change(second, { target: { value: 'localhost:5173/second' } });
  fireEvent.submit(second.closest('form')!);
  const opened = () => invoke.mock.calls.flatMap(([name, args]) =>
    name === 'browser_panel_open' && 'tab' in args ? [args.tab.panel] : []);
  await waitFor(() => expect(opened()).toHaveLength(2));
  expect(screen.queryByTitle('Browser page')).toBeNull();
  const [a, b] = opened();
  expect(a).toHaveLength(16);
  expect(a).not.toEqual(b);
  fireEvent.click(screen.getAllByRole('button', { name: 'Close Browser tab' })[1]);
  await waitFor(() => expect(invoke).toHaveBeenCalledWith('browser_panel_update', { panel: b, action: { kind: 'close' } }));
  expect(invoke).not.toHaveBeenCalledWith('browser_panel_update', { panel: a, action: { kind: 'close' } });
  expect(address()).toHaveValue('http://localhost:5173/first');
});

it('records real addresses after a gateway redirect and further navigation in the same frame', () => {
  render(<Sidebar sid="proxy-history" space="proxy-history" />);
  enter('wp.pl');
  const source = (page() as HTMLIFrameElement).contentWindow;
  const report = (site: string, path: string, title: string, sender = source) => {
    const origin = 'http://' + site + '.vis-page.localhost:17891';
    fireEvent(window, new MessageEvent('message', { source: sender, origin, data: {
      kind: 'vis.history', url: origin + path, title, icon: origin + '/brand.ico',
    } }));
  };
  report('www.wp.pl', '/', 'Wrong frame', window);
  fireEvent(window, new MessageEvent('message', { source, origin: 'http://notwp.pl.vis-page.localhost:17891',
    data: { kind: 'vis.history', url: 'http://wp.pl.vis-page.localhost:17891/forged', title: 'Wrong site' } }));
  report('www.wp.pl', '/', 'WP home');
  report('wiadomosci.wp.pl', '/story', 'Article');
  click('Browser options');
  fireEvent.click(screen.getByRole('menuitem', { name: 'History' }));
  expect(screen.getAllByRole('checkbox')).toHaveLength(2);
  expect(screen.getByText('Article').closest('button')).toHaveAttribute('title', 'https://wiadomosci.wp.pl/story');
  expect(screen.getByText('WP home').closest('button')?.querySelector('img')).toHaveAttribute('src',
    'http://www.wp.pl.vis-page.localhost:17891/brand.ico');
});

it('keeps form edits across the breakpoint and uses the new width on navigation', () => {
  let resize = () => {};
  vi.stubGlobal('ResizeObserver', class {
    constructor(run: () => void) { resize = run; }
    observe() {}
    disconnect() {}
  });
  const width = vi.spyOn(HTMLElement.prototype, 'clientWidth', 'get').mockReturnValue(420);
  vi.spyOn(HTMLElement.prototype, 'clientHeight', 'get').mockReturnValue(720);
  render(<Sidebar sid="fluid" />);
  enter('news.example.org');
  const origin = 'http://news.example.org.vis-page.localhost:17891';
  expect(page()).toHaveAttribute('src', origin + '/?__vis_mobile=1');
  const source = (page() as HTMLIFrameElement).contentWindow;
  fireEvent(window, new MessageEvent('message', { source, origin, data: {
    kind: 'vis.history', url: origin + '/story?q=1', mobile: true, title: 'News',
  } }));
  const input = source!.document.createElement('textarea');
  source!.document.append(input);
  input.value = 'Draft message';
  input.setSelectionRange(2, 6);
  vi.useFakeTimers();
  try {
    for (const size of [1100, 420, 1100]) {
      width.mockReturnValue(size);
      act(resize);
      act(() => vi.advanceTimersByTime(500));
      expect(page()).toHaveAttribute('src', origin + '/?__vis_mobile=1');
      expect((page() as HTMLIFrameElement).contentDocument?.querySelector('textarea')).toBe(input);
      expect([input.value, input.selectionStart, input.selectionEnd]).toEqual(['Draft message', 2, 6]);
    }
  } finally { vi.useRealTimers(); }
  click('Reload');
  expect(page()).toHaveAttribute('src', origin + '/story?q=1');
  width.mockReturnValue(420);
  act(resize);
  enter('news.example.org/next');
  expect(page()).toHaveAttribute('src', origin + '/next?__vis_mobile=1');
});

it('opens full-panel history and restores the same device preview on close', () => {
  render(<Sidebar sid="history-device" />);
  enter('https://render.test');
  const first = page();
  fireEvent.load(first);
  click('Toggle device toolbar');
  fireEvent.click(screen.getByRole('combobox', { name: 'Dimensions' }));
  fireEvent.click(screen.getByRole('option', { name: 'iPhone SE' }));
  click('Browser options');
  fireEvent.click(screen.getByRole('menuitem', { name: 'History' }));
  expect(screen.queryByRole('textbox', { name: 'Address' })).toBeNull();
  expect(screen.queryByRole('combobox', { name: 'Dimensions' })).toBeNull();
  click('Search history');
  expect(screen.getByRole('searchbox')).toBeVisible();
  click('Close search');
  click('Close history');
  expect(page()).toBe(first);
  expect(screen.getByRole('combobox', { name: 'Dimensions' })).toHaveTextContent('iPhone SE');
  click('Page tools');
  fireEvent.click(screen.getByRole('menuitem', { name: 'New page' }));
  expect(address()).toBeVisible();
  expect(screen.queryByRole('combobox', { name: 'Dimensions' })).toBeNull();
  expect(screen.getByRole('button', { name: 'Toggle device toolbar' })).toBeDisabled();
});

it('does not report a failed page when subresources delay the load event', () => {
  vi.useFakeTimers();
  try {
    render(<Sidebar sid="late-load" />);
    enter('https://render.test');
    const frame = page();
    act(() => vi.advanceTimersByTime(21000));
    expect(screen.queryByText(/taking too long/i)).toBeNull();
    fireEvent.load(frame);
    expect(screen.queryByRole('alert')).toBeNull();
    expect(page()).toBe(frame);
  } finally {
    vi.useRealTimers();
  }
});
