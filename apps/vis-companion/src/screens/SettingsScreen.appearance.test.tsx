// @vitest-environment jsdom
import { cleanup, render, screen, waitFor, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, expect, it } from 'vitest';
import { SettingsDialog } from './SettingsScreen';
import { appearance, appearanceMatches } from '../lib/appearance';
import { paintStoredTheme } from '../lib/theme';

afterEach(() => {
  cleanup();
  localStorage.clear();
  paintStoredTheme();
});

it('keeps theme, font and accent in General and restores them on launch', async () => {
  const user = userEvent.setup();
  render(<SettingsDialog gateways={[]} onAddMachine={async () => {}} onClose={() => {}} />);
  expect(screen.queryByRole('button', { name: 'Appearance' })).toBeNull();
  const select = async (name: string, option: string) => {
    await user.click(screen.getByRole('combobox', { name }));
    const current = await screen.findByRole('option', { selected: true });
    expect(current).toHaveClass('aria-selected:bg-accent', 'aria-selected:text-accent-foreground');
    expect(current.querySelector('svg')).toBeNull();
    await user.click(screen.getByRole('option', { name: option }));
  };
  await select('Theme', 'Tokyo Night');
  await user.click(screen.getByRole('button', { name: 'Terminal' }));
  await user.click(screen.getByRole('button', { name: 'Blue' }));
  for (const label of ['Theme', 'Fonts', 'Accent']) {
    expect(await screen.findByRole('status', { name: `${label}: Saved` })).toBeVisible();
  }
  const root = document.documentElement;
  await waitFor(() => expect(root.dataset.theme).toBe('tokyonight-night'));
  expect(root.dataset.font).toBe('manrope');
  expect(root.dataset.accent).toBe('blue');
  delete root.dataset.font;
  delete root.dataset.accent;
  paintStoredTheme();
  expect(root.dataset.font).toBe('manrope');
  expect(root.dataset.accent).toBe('blue');
  await user.click(screen.getByRole('button', { name: 'Theme default' }));
  expect(root.dataset.accent).toBeUndefined();
});

it('uses the winning pair by default and keeps the accent from old settings', () => {
  expect(appearance(null).font).toBe('dm-fira');
  expect(appearance('{"font":"dm-sans"}').font).toBe('dm-sans');
  expect(appearance('{"font":"inter","codeFont":"mono","accent":"mint"}'))
    .toEqual({ font: 'dm-fira', accent: 'mint' });
});

it('shows only preset names but still finds fonts by family', async () => {
  const user = userEvent.setup();
  render(<SettingsDialog gateways={[]} onAddMachine={async () => {}} onClose={() => {}} />);
  const picker = screen.getByRole('group', { name: 'Fonts' });
  expect(within(picker).getAllByRole('button').map((row) => row.textContent)).toEqual([
    'Ember', 'Orbit', 'Atlas', 'Studio', 'Gazette', 'Terminal', 'Arcade', 'Journal',
  ]);
  expect(appearanceMatches('fira code', false).font).toBe(true);
  expect(appearanceMatches('dm sans', false).font).toBe(true);
  const option = within(picker).getByRole('button', { name: 'Arcade' });
  expect(option.querySelector('[data-font="rubik"]')).toHaveTextContent('Arcade');
  await user.click(option);
  await waitFor(() => expect(option).toHaveAttribute('aria-pressed', 'true'));
});

it('previews one preset at a time in a transcript and only applies it on confirmation', async () => {
  const user = userEvent.setup();
  render(<SettingsDialog gateways={[]} onAddMachine={async () => {}} onClose={() => {}} />);
  const open = screen.getByRole('button', { name: 'Preview fonts' });
  await user.click(open);
  const preview = await screen.findByRole('dialog', { name: 'Font preview' });
  await user.click(within(preview).getByRole('button', { name: 'Terminal' }));
  const feed = await within(preview).findByRole('feed');
  expect(feed.closest('[data-font]')).toHaveAttribute('data-font', 'manrope');
  expect(feed.querySelector('[data-turn-id] .type-request')).toBeInTheDocument();
  expect(feed.querySelector('[data-turn-id] pre')).toBeInTheDocument();
  await user.click(screen.getByRole('button', { name: 'Close Font preview' }));
  expect(screen.getByRole('button', { name: 'Ember', pressed: true })).toBeVisible();
  await user.click(open);
  await user.click(within(screen.getByRole('dialog', { name: 'Font preview' })).getByRole('button', { name: 'Journal' }));
  await user.click(screen.getByRole('button', { name: 'Apply preset' }));
  await waitFor(() => expect(document.documentElement.dataset.font).toBe('nunito'));
});
