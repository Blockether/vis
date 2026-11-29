// @vitest-environment jsdom
// The main settings dialog has one search for the application rows and each machine's settings.
import { cleanup, render, screen } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, beforeEach, expect, it, vi } from 'vitest';

import { SettingsDialog } from './SettingsScreen';

const URL_A = 'http://10.0.0.5:7890';

const catalog = {
  revision: 'search-1',
  groups: [
    {
      id: 'general',
      title: 'General',
      toggles: [
        { id: 'auto_compress', label: 'Auto compress', type: 'boolean', enabled: true, description: 'Fold old steps.' },
        { id: 'subagents', label: 'Subagents', type: 'boolean', enabled: false },
      ],
    },
  ],
};

let previousFetch: typeof fetch;

beforeEach(() => {
  previousFetch = globalThis.fetch;
  globalThis.fetch = vi.fn((input: RequestInfo | URL) =>
    Promise.resolve(
      Response.json(new URL(String(input), URL_A).pathname === '/v1/settings' ? catalog : {}),
    ),
  ) as unknown as typeof fetch;
});

afterEach(() => {
  cleanup();
  globalThis.fetch = previousFetch;
  globalThis.localStorage?.clear();
  vi.restoreAllMocks();
});

it('finds application and machine settings with one search, and Escape clears it', async () => {
  const user = userEvent.setup();
  const onClose = vi.fn();
  render(<SettingsDialog gateways={[{ url: URL_A, token: 't', label: 'tower' }]} onAddMachine={async () => {}} onClose={onClose} />);
  const search = screen.getByRole('searchbox', { name: 'Search settings' });

  await user.type(search, 'compress');
  expect(await screen.findByRole('switch', { name: 'Auto compress: on' })).toBeVisible();
  expect(screen.queryByRole('switch', { name: 'Subagents: off' })).toBeNull();
  expect(screen.queryByRole('switch', { name: /Code mode/ })).toBeNull();
  expect(screen.getByText('No application settings match “compress”.')).toBeVisible();

  await user.clear(search);
  await user.type(search, 'zen');
  expect(screen.getByRole('switch', { name: /Zen mode/ })).toBeVisible();
  expect(screen.queryByRole('switch', { name: /Compact mode/ })).toBeNull();
  expect(screen.getByText('No settings on this machine match “zen”.')).toBeVisible();

  await user.keyboard('{Escape}');
  expect(search).toHaveValue('');
  expect(onClose).not.toHaveBeenCalled();
});
