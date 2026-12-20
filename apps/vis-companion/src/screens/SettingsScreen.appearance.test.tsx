// @vitest-environment jsdom
import { cleanup, render, screen, waitFor } from '@testing-library/react';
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
  await select('Fonts', 'Manrope + JetBrains Mono');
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
  expect(appearance(null).font).toBe('dm-sans');
  expect(appearance('{"font":"inter","codeFont":"mono","accent":"mint"}'))
    .toEqual({ font: 'dm-sans', accent: 'mint' });
});

it('previews both faces in the font picker and the selected value', async () => {
  const user = userEvent.setup();
  render(<SettingsDialog gateways={[]} onAddMachine={async () => {}} onClose={() => {}} />);
  const picker = screen.getByRole('combobox', { name: 'Fonts' });
  await user.click(picker);
  const option = screen.getByRole('option', { name: 'Rubik + Fira Code' });
  expect(option.querySelector('[data-font="rubik"] .face-app')).toHaveTextContent('Rubik');
  expect(option.querySelector('.face-code')).toHaveTextContent('Fira Code');
  await user.click(option);
  await waitFor(() => expect(picker.querySelector('.face-code')).toHaveTextContent('Fira Code'));
});
