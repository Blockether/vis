// @vitest-environment jsdom
import { cleanup, render, screen, waitFor, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, expect, it } from 'vitest';
import { SettingsDialog } from './SettingsScreen';
import { appearance } from '../lib/appearance';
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
  await select('Fonts', 'Terminal · Manrope + JetBrains Mono');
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

it('previews both faces in the font picker and the selected value', async () => {
  const user = userEvent.setup();
  render(<SettingsDialog gateways={[]} onAddMachine={async () => {}} onClose={() => {}} />);
  const picker = screen.getByRole('combobox', { name: 'Fonts' });
  await user.click(picker);
  expect(screen.getAllByRole('option').slice(0, 3).map((row) => row.textContent)).toEqual([
    'Ember · DM Sans + Fira Code',
    'Orbit · DM Sans + JetBrains Mono',
    'Atlas · DM Sans + IBM Plex Mono',
  ]);
  const option = screen.getByRole('option', { name: 'Arcade · Rubik + Fira Code' });
  expect(option.querySelector('[data-font="rubik"] .face-app')).toHaveTextContent('Rubik');
  expect(option.querySelector('.face-code')).toHaveTextContent('Fira Code');
  await user.click(option);
  await waitFor(() => expect(picker).toHaveTextContent('Arcade · Rubik + Fira Code'));
});

it('previews one preset at a time in a transcript and only applies it on confirmation', async () => {
  const user = userEvent.setup();
  render(<SettingsDialog gateways={[]} onAddMachine={async () => {}} onClose={() => {}} />);
  const open = screen.getByRole('button', { name: 'Preview fonts' });
  await user.click(open);
  const preview = await screen.findByRole('dialog', { name: 'Font preview' });
  expect(within(preview).getAllByRole('combobox')).toHaveLength(1);
  await user.click(within(preview).getByRole('combobox', { name: 'Preview preset' }));
  await user.click(screen.getByRole('option', { name: /Manrope/ }));
  const feed = await within(preview).findByRole('feed');
  expect(feed.closest('[data-font]')).toHaveAttribute('data-font', 'manrope');
  expect(feed.querySelector('[data-turn-id] .type-request')).toBeInTheDocument();
  expect(feed.querySelector('[data-turn-id] pre')).toBeInTheDocument();
  await user.click(screen.getByRole('button', { name: 'Close Font preview' }));
  expect(screen.getByRole('combobox', { name: 'Fonts' })).toHaveTextContent('Ember · DM Sans + Fira Code');
  await user.click(open);
  await user.click(screen.getByRole('combobox', { name: 'Preview preset' }));
  await user.click(screen.getByRole('option', { name: /Nunito/ }));
  await user.click(screen.getByRole('button', { name: 'Apply preset' }));
  await waitFor(() => expect(document.documentElement.dataset.font).toBe('nunito'));
});
