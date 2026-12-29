// @vitest-environment jsdom
// The main settings dialog has one search for the application rows and each machine's settings.
import { cleanup, render, screen } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, beforeEach, expect, it, vi } from 'vitest';

import { mockGateway } from '../test-gateway';
import { SettingsDialog } from './SettingsScreen';

const URL_A = 'http://10.0.0.5:7890';
const URL_B = 'http://10.0.0.6:7890';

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

const alerts = {
  revision: 'search-b',
  groups: [{ id: 'general', title: 'General', toggles: [{ id: 'alerts', label: 'Alerts', type: 'boolean', enabled: true }] }],
};

beforeEach(() => {
  mockGateway({ settings: ({ origin }) => (origin === URL_B ? alerts : catalog) });
});

afterEach(() => {
  cleanup();
  globalThis.localStorage?.clear();
  vi.restoreAllMocks();
});

it('finds application and machine settings with one search, and Escape clears it', async () => {
  const user = userEvent.setup();
  const onClose = vi.fn();
  render(<SettingsDialog gateways={[{ url: URL_A, token: 't', label: 'tower' }]} onAddMachine={async () => {}} onClose={onClose} />);
  const search = screen.getByRole('searchbox', { name: 'Search settings' });
  expect(search.closest('[data-slot=search-input]')).toHaveClass('m-(--layout-search-margin)');
  expect(search.closest('[data-slot=search-input]')).toHaveClass('search-band', 'focus-within:border-accent-edge');
  expect(search.closest('[data-slot=search-input]')!.className).not.toContain('ring-');
  expect(search.closest('[data-slot=search-input]')).not.toHaveClass('min-h-(--layout-field)');

  await user.type(search, 'compress');
  expect(await screen.findByRole('switch', { name: 'Auto compress: on' })).toBeVisible();
  expect(screen.queryByRole('switch', { name: 'Subagents: off' })).toBeNull();
  expect(screen.getByText('No application settings match “compress”.')).toBeVisible();

  await user.clear(search);
  await user.type(search, 'theme');
  // User request: one way to show steps, code and Activity, so no switch names them.
  expect(screen.queryByRole('switch', { name: /Code mode|Compact mode/ })).toBeNull();
  expect(await screen.findByText('Hidden without matches: tower')).toBeVisible();

  await user.keyboard('{Escape}');
  expect(search).toHaveValue('');
  expect(onClose).not.toHaveBeenCalled();
});

// With several machines, a search hides each machine whose settings have no match and names it.
it('hides the machines without a match and names them', async () => {
  const user = userEvent.setup();
  render(
    <SettingsDialog
      gateways={[{ url: URL_A, token: 't', label: 'tower' }, { url: URL_B, token: 't', label: 'laptop' }]}
      onAddMachine={async () => {}}
      onClose={() => {}}
    />,
  );
  const search = screen.getByRole('searchbox', { name: 'Search settings' });
  await screen.findByRole('button', { name: 'tower', expanded: false });

  await user.type(search, 'compress');
  expect(await screen.findByText('Hidden without matches: laptop')).toBeVisible();
  expect(screen.queryByText('laptop')).toBeNull();
  expect(await screen.findByRole('switch', { name: 'Auto compress: on' })).toBeVisible();

  await user.clear(search);
  await user.type(search, 'alerts');
  expect(await screen.findByText('Hidden without matches: tower')).toBeVisible();
  expect(await screen.findByRole('switch', { name: 'Alerts: on' })).toBeVisible();

  await user.clear(search);
  expect(screen.getByRole('button', { name: 'tower', expanded: false })).toBeVisible();
  expect(screen.queryByText(/Hidden without matches/)).toBeNull();
});
