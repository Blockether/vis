// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, renderHook, screen, waitFor, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, expect, it, vi } from 'vitest';
import { getBrowserPreferences, useBrowserPreferences } from '@/lib/browser-preferences';
import { phone } from '@/test-phone';
import { SettingsDialog } from './SettingsScreen';

vi.mock('@capacitor/core');
vi.mock('@capacitor/preferences');

afterEach(() => {
  cleanup();
  vi.restoreAllMocks();
  localStorage.clear();
  phone.platform = 'web';
  phone.store.clear();
});

function settings(startOnBrowser = false) {
  return render(<SettingsDialog gateways={[]} startOnBrowser={startOnBrowser} onAddMachine={async () => {}} onClose={() => {}} />);
}

it('opens Browser beside Application and saves device choices independently of a machine', async () => {
  const user = userEvent.setup();
  const view = settings();
  await user.click(screen.getByRole('button', { name: 'Browser' }));
  const page = within(screen.getByRole('main', { name: 'Browser' }));
  for (const control of [...page.getAllByRole('combobox'), ...page.getAllByRole('switch')]) {
    expect(control.closest('[data-slot="form-label"]')).toContainElement(control);
  }
  expect(page.getByRole('combobox', { name: 'Search engine' })).toHaveTextContent('Google');
  expect(page.getByRole('combobox', { name: 'Page zoom' })).toHaveTextContent('100%');
  await user.click(page.getByRole('combobox', { name: 'Search engine' }));
  await user.click(screen.getByRole('option', { name: 'DuckDuckGo' }));
  await user.click(page.getByRole('combobox', { name: 'Page zoom' }));
  await user.click(screen.getByRole('option', { name: '125%' }));
  await user.click(page.getByRole('switch', { name: 'Save history: on' }));
  await user.click(page.getByRole('switch', { name: 'Agent control option: on' }));
  view.unmount();
  settings(true);
  expect(screen.getByRole('combobox', { name: 'Search engine' })).toHaveTextContent('DuckDuckGo');
  expect(screen.getByRole('combobox', { name: 'Page zoom' })).toHaveTextContent('125%');
  expect(screen.getByRole('switch', { name: 'Save history: off' })).toBeVisible();
  expect(screen.getByRole('switch', { name: 'Agent control option: off' })).toBeVisible();
});

it('opens Browser directly from a session and returns to the list on a phone', () => {
  settings(true);
  const main = screen.getByRole('main', { name: 'Browser' });
  expect(main).not.toHaveClass('hidden');
  expect(main).toHaveTextContent(/permission.*session/i);
  fireEvent.click(screen.getByRole('button', { name: 'All settings' }));
  expect(main).toHaveClass('hidden');
  fireEvent.click(screen.getByRole('button', { name: 'Application' }));
  expect(screen.getByRole('main', { name: 'Application' })).toBeVisible();
});

it('finds Browser preferences and guidance through the global settings search', () => {
  settings();
  const box = screen.getByRole('searchbox');
  for (const [query, label] of [['duckduckgo', 'Search engine'], ['autofill', 'Autofill'], ['downloads', 'Downloads'], ['history', 'Save history']]) {
    fireEvent.change(box, { target: { value: query } });
    const results = within(screen.getByRole('main', { name: 'Search results' }));
    expect(results.getByText(label)).toBeVisible();
    expect(results.getByText('Browser')).toBeVisible();
    expect(results.queryByText(/No application settings/)).toBeNull();
  }
});

it('updates open tabs together, including changes made in another window', () => {
  const first = renderHook(useBrowserPreferences);
  const second = renderHook(useBrowserPreferences);
  act(() => first.result.current[1]({ history: false, zoom: 4 }));
  expect(second.result.current[0]).toMatchObject({ history: false, zoom: 2 });
  act(() => second.result.current[1]({ searchEngine: 'bing', zoom: 0.1 }));
  expect(first.result.current[0]).toEqual({ history: false, zoom: 0.5, searchEngine: 'bing', agentControl: true });

  const key = 'vis.browserPreferences';
  localStorage.setItem(key, JSON.stringify({ agentControl: false, zoom: 1.5 }));
  fireEvent(window, new StorageEvent('storage', { key }));
  expect(first.result.current[0]).toMatchObject({ agentControl: false, zoom: 1.5 });
  expect(second.result.current[0]).toBe(first.result.current[0]);
});

it('ignores malformed preferences without discarding valid choices', () => {
  const key = 'vis.browserPreferences';
  localStorage.setItem(key, '{');
  expect(getBrowserPreferences()).toEqual({ searchEngine: 'google', history: true, zoom: 1, agentControl: true });
  localStorage.setItem(key, JSON.stringify({ searchEngine: 'other', zoom: '1.3', history: false, agentControl: 'false' }));
  expect(getBrowserPreferences()).toEqual({ searchEngine: 'google', history: false, zoom: 1, agentControl: true });
});

it('keeps storage reads out of browser renders', () => {
  const { rerender } = renderHook(useBrowserPreferences);
  const reads = vi.spyOn(localStorage, 'getItem');
  rerender();
  rerender();
  expect(reads).not.toHaveBeenCalledWith('vis.browserPreferences');
});

it('restores preferences from the device after a WebView reset', async () => {
  phone.platform = 'ios';
  const first = renderHook(useBrowserPreferences);
  await act(async () => first.result.current[1]({ searchEngine: 'bing', history: false, agentControl: false }));
  first.unmount();
  localStorage.clear();
  const restored = renderHook(useBrowserPreferences);
  await waitFor(() => expect(restored.result.current[0]).toEqual({
    searchEngine: 'bing', history: false, zoom: 1, agentControl: false,
  }));
});

it('keeps a local choice during restore without re-enabling history or agent controls', async () => {
  phone.platform = 'android';
  const key = 'vis.browserPreferences';
  phone.store.set(key, JSON.stringify({ searchEngine: 'bing', history: false, agentControl: false }));
  const page = renderHook(useBrowserPreferences);
  await act(async () => page.result.current[1]({ searchEngine: 'duckduckgo' }));
  const expected = { searchEngine: 'duckduckgo', zoom: 1, history: false, agentControl: false };
  expect(page.result.current[0]).toEqual(expected);
  expect(phone.store.get(key)).toBe(JSON.stringify(expected));
});
