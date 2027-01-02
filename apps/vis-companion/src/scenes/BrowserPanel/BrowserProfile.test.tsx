// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, renderHook, waitFor, within } from '@testing-library/react';
import { createRef } from 'react';
import { afterEach, expect, it, vi } from 'vitest';
import { BrowserContext, browserTabs } from '@/lib/browser-control';
import { browserProfile } from '@/lib/browser-profile';
import { desktopInvoke } from '@/lib/desktop';
import { DesktopPage, type PageHandle } from '@/components/DesktopPage';
import { SessionSidebar } from '@/scenes/SessionSidebar/SessionSidebar';
import { useProfileAction } from '@/lib/useProfileAction';

type Open = { tab: { panel: number[]; profile: number[] }; url: string };
type Update = { panel: number[]; action: { kind: string; profile?: number[] } };

function desktop(onAction?: (payload: Update) => Promise<void>) {
  const invoke = vi.fn(async (_command: string, args: Open | Update) => {
    if ('action' in args) await onAction?.(args);
  });
  vi.stubGlobal('__TAURI__', { core: { invoke, Channel: class {} } });
  vi.stubGlobal('ResizeObserver', class { observe() {} disconnect() {} });
  vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect').mockReturnValue(new DOMRect(100, 50, 400, 300));
  const opened = () => invoke.mock.calls.flatMap(([name, args]) =>
    name === 'browser_panel_open' && 'tab' in args ? [{ ...args.tab, url: args.url }] : []);
  const actions = (kind: string) => invoke.mock.calls.flatMap(([name, args]) =>
    name === 'browser_panel_update' && 'action' in args && args.action.kind === kind ? [args] : []);
  return { invoke, opened, actions };
}

afterEach(() => {
  cleanup();
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
  localStorage.clear();
});

const base = 'https://gateway.test';

it('reuses the profile after a restart and replaces malformed storage with a fresh UUID', () => {
  const first = browserProfile('restart').id;
  expect(browserProfile('restart').id).toEqual(first);
  localStorage.setItem('vis.browserProfile.restart', '00000000-0000-0000-0000-000000000000');
  const next = browserProfile('restart').id;
  expect(next).not.toEqual(first);
  expect(next[6] >> 4).toBe(4);
  expect(browserProfile('restart').id).toEqual(next);
});

function sidebar(sid: string, spaceIds?: readonly string[], gateway = base) {
  return <SessionSidebar client={{ base: gateway, suggestFiles: async () => [] }} sid={sid} spaceIds={spaceIds}
    selected="browser" onSelect={vi.fn()} onOpen={vi.fn()} onClose={vi.fn()}
    files={null} review={null} processes={null} live={null} />;
}

function navigate(host: HTMLElement, value = 'https://example.test/') {
  const input = within(host).getByRole('textbox', { name: 'Address' });
  fireEvent.change(input, { target: { value } });
  fireEvent.submit(input.closest('form')!);
  return input;
}

it('shares a profile across sessions only for the same gateway and Space set', async () => {
  const { opened } = desktop();
  const first = render(sidebar('profile-a', ['one', 'two']));
  navigate(first.container);
  navigate(render(sidebar('profile-b', ['two', 'one', 'two'])).container);
  navigate(render(sidebar('profile-c', ['one'])).container);
  navigate(render(sidebar('profile-d', ['one', 'two'], 'https://other.test')).container);
  await waitFor(() => expect(opened()).toHaveLength(4));
  const [a, b, c, d] = opened();
  expect(a.profile).toHaveLength(16);
  expect(a.profile[6] >> 4).toBe(4);
  expect(a.profile[8] >> 6).toBe(2);
  expect(a.profile).not.toEqual(a.panel);
  expect(b.profile).toEqual(a.profile);
  expect(b.panel).not.toEqual(a.panel);
  expect(c.profile).not.toEqual(a.profile);
  expect(d.profile).not.toEqual(a.profile);
  first.unmount();
  navigate(render(sidebar('profile-e', ['one', 'two'])).container);
  await waitFor(() => expect(opened()[4]?.profile).toEqual(a.profile));
});

it('waits for the session and isolates sessions without a Space', async () => {
  const { opened } = desktop();
  const view = render(sidebar('profile-loading'));
  expect(within(view.container).queryByRole('textbox', { name: 'Address' })).toBeNull();
  expect(within(view.container).getByText('Loading Browser…')).toBeInTheDocument();
  view.rerender(sidebar('profile-loading', []));
  expect(within(view.container).queryByText('Loading Browser…')).toBeNull();
  navigate(view.container);
  fireEvent.click(within(view.container).getByRole('button', { name: 'Group actions' }));
  fireEvent.click(within(document.body).getByRole('menuitem', { name: 'Browser' }));
  navigate(view.container);
  navigate(render(sidebar('profile-empty', [])).container);
  await waitFor(() => expect(opened()).toHaveLength(3));
  const [a, b, c] = opened();
  expect(b.profile).toEqual(a.profile);
  expect(b.panel).not.toEqual(a.panel);
  expect(c.profile).not.toEqual(a.profile);
});

it('closes every live view first and queues a reopen until the native store is empty', async () => {
  let close!: () => void;
  let clear!: () => void;
  const closing = new Promise<void>(resolve => { close = resolve; });
  const clearing = new Promise<void>(resolve => { clear = resolve; });
  const { opened, actions } = desktop(async ({ action }) => {
    if (action?.kind === 'close') await closing;
    if (action?.kind === 'clearData') await clearing;
  });
  const first = render(sidebar('clear-a', ['clear']));
  const second = render(sidebar('clear-b', ['clear']));
  const third = render(sidebar('clear-c', ['separate']));
  const a = navigate(first.container);
  const b = navigate(second.container);
  const c = navigate(third.container);
  await waitFor(() => expect(opened()).toHaveLength(3));
  const [one, two] = opened();
  const invoke = desktopInvoke();
  const scope = JSON.stringify([base, ['clear']]);
  const caller = renderHook(() => useProfileAction('clear-blank', scope, invoke, vi.fn()));
  let done!: Promise<unknown>;
  act(() => { done = caller.result.current({ kind: 'clearData', data: 'both', since: 0 }); });
  expect(caller.result.current({ kind: 'clearData', data: 'both', since: 0 })).toBe(done);
  await expect(caller.result.current({ kind: 'clearData', data: 'cache', since: 1234 })).rejects.toThrow('already');
  await waitFor(() => expect(actions('close')).toHaveLength(2));
  expect(actions('close').map(call => call.panel)).toEqual(expect.arrayContaining([one.panel, two.panel]));
  expect(a).toHaveValue('');
  expect(b).toHaveValue('');
  expect(c).toHaveValue('https://example.test/');
  expect(actions('clearData')).toHaveLength(0);
  navigate(first.container, 'https://after.test/');
  close();
  await waitFor(() => expect(actions('clearData')).toHaveLength(1));
  expect(actions('clearData')[0].action).toEqual({ kind: 'clearData', data: 'both', since: 0, profile: one.profile });
  expect(opened()).toHaveLength(3);
  clear();
  await act(async () => { await done; });
  await waitFor(() => expect(opened()).toHaveLength(4));
  expect(opened()[3]).toMatchObject({ profile: one.profile, url: 'https://after.test/' });
});

it('does not erase site data if an attached view fails to close', async () => {
  const { opened, actions } = desktop(async ({ action }) => {
    if (action?.kind === 'close') throw new Error('View is still attached.');
  });
  navigate(render(sidebar('stuck', ['stuck'])).container);
  await waitFor(() => expect(opened()).toHaveLength(1));
  const invoke = desktopInvoke();
  const scope = JSON.stringify([base, ['stuck']]);
  const caller = renderHook(() => useProfileAction('stuck-blank', scope, invoke, vi.fn()));
  await act(async () => {
    await expect(caller.result.current({ kind: 'clearData', data: 'both', since: 0 })).rejects.toThrow('still attached');
  });
  expect(actions('clearData')).toHaveLength(0);
});

it('uses one profile for password actions, keeping each tab ID separate', async () => {
  const { opened, actions } = desktop();
  const invoke = desktopInvoke()!;
  const first = renderHook(() => useProfileAction('secret-a', 'secrets', invoke, vi.fn()));
  const second = renderHook(() => useProfileAction('secret-b', 'secrets', invoke, vi.fn()));
  const page = createRef<PageHandle>();
  render(<DesktopPage ref={page} session="secret-b" scope="secrets" active invoke={invoke}
    url="https://example.test/" userAgent={null} scale={1} onPage={vi.fn()} onError={vi.fn()} />);
  await waitFor(() => expect(opened()).toHaveLength(1));
  await first.result.current({ kind: 'passwordImportOptions' });
  await first.result.current({ kind: 'importPasswords', source: 'safari' });
  await first.result.current({ kind: 'receivePasswords' });
  await page.current!.perform({ kind: 'autofill' });
  await second.result.current({ kind: 'clearPasswords' });
  const profile = actions('importPasswords')[0].action?.profile;
  expect(profile).toHaveLength(16);
  expect(opened()[0].profile).toEqual(profile);
  expect(actions('passwordImportOptions')[0].action).toEqual({ kind: 'passwordImportOptions' });
  expect(actions('receivePasswords')[0].action).toEqual({ kind: 'receivePasswords', profile });
  expect(actions('autofill')[0].panel).toEqual(opened()[0].panel);
  expect(actions('autofill')[0].action?.profile).toEqual(profile);
  expect(actions('clearPasswords')[0].action?.profile).toEqual(profile);
  expect(actions('importPasswords')[0].panel).not.toEqual(actions('autofill')[0].panel);
});

it('cannot carry a tab into another Space when its scope changes', async () => {
  const { actions } = desktop();
  const invoke = desktopInvoke();
  const page = renderHook((scope: string) => useProfileAction('moving', scope, invoke, vi.fn()),
    { initialProps: 'before' });
  await page.result.current({ kind: 'clearPasswords' });
  page.rerender('after');
  await page.result.current({ kind: 'clearPasswords' });
  page.rerender('before');
  await page.result.current({ kind: 'clearPasswords' });
  const [before, after, restored] = actions('clearPasswords');
  expect(before.action?.profile).not.toEqual(after.action?.profile);
  expect(before.panel).not.toEqual(after.panel);
  expect(restored).toEqual(before);
});

it('switches named profiles without sharing site data and restores the default', async () => {
  const { opened } = desktop();
  const view = render(sidebar('profile-choice', ['named']));
  const ui = within(document.body);
  function profiles() {
    fireEvent.click(ui.getByRole('button', { name: 'Browser options' }));
    fireEvent.click(ui.getByRole('menuitem', { name: /Browser profiles/ }));
  }
  navigate(view.container, 'https://x.com/');
  await waitFor(() => expect(opened()).toHaveLength(1));
  profiles();
  fireEvent.change(ui.getByRole('textbox', { name: 'Profile name' }), { target: { value: 'Work X' } });
  fireEvent.click(ui.getByRole('button', { name: 'Create profile' }));
  expect(ui.getByRole('textbox', { name: 'Address' })).toHaveValue('');
  navigate(view.container, 'https://x.com/');
  await waitFor(() => expect(opened()).toHaveLength(2));
  expect(opened()[1].profile).not.toEqual(opened()[0].profile);
  profiles();
  fireEvent.click(ui.getByRole('button', { name: 'Default' }));
  await waitFor(() => expect(opened().at(-1)?.profile).toEqual(opened()[0].profile));
  profiles();
  fireEvent.click(ui.getByRole('button', { name: 'Work X' }));
  await waitFor(() => expect(opened().at(-1)?.profile).toEqual(opened()[1].profile));

  const tabs = browserTabs();
  view.rerender(<BrowserContext.Provider value={{ tabs, enabled: true, visible: true, browserOpen: true, error: '', setBrowserOpen: vi.fn() }}>
    {sidebar('profile-choice', ['named'])}
  </BrowserContext.Provider>);
  const signal = new AbortController().signal;
  const rows = await tabs.run({ kind: 'tabs.list' }, vi.fn(), signal);
  if (!Array.isArray(rows) || !rows[0] || typeof rows[0] === 'string') throw Error('Missing Browser tab');
  const tab = rows[0].id;
  expect(await tabs.run({ kind: 'profiles.list', tab }, vi.fn(), signal)).toEqual(['Work X', 'Default', 'X · Gateway']);
  await act(async () => {
    const next = await tabs.run({ kind: 'profiles.use', tab, profile: 'Default' }, vi.fn(), signal);
    expect(next).toMatchObject({ id: expect.any(String), focused: true });
    expect(next).not.toMatchObject({ id: tab });
  });
  await expect(tabs.run({ kind: 'profiles.list', tab }, vi.fn(), signal)).rejects.toThrow();
  await waitFor(() => expect(opened().at(-1)?.profile).toEqual(opened()[0].profile));
});

it('opens X in the shared store when the owner selects the gateway profile', async () => {
  const { opened } = desktop();
  render(sidebar('profile-x', ['team']));
  const ui = within(document.body);
  fireEvent.click(ui.getByRole('button', { name: 'Browser options' }));
  fireEvent.click(ui.getByRole('menuitem', { name: /Browser profiles/ }));
  fireEvent.click(ui.getByRole('button', { name: 'X · Gateway' }));
  await waitFor(() => expect(opened()[0]?.url).toBe('https://x.com/'));
});
