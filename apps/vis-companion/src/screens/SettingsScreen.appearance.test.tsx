// @vitest-environment jsdom
import { cleanup, render, screen, waitFor } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, expect, it } from 'vitest';
import { SettingsDialog } from './SettingsScreen';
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
    await user.click(await screen.findByRole('option', { name: option }));
  };
  await select('Theme', 'Tokyo Night');
  await select('Font', 'System');
  await user.click(screen.getByRole('button', { name: 'Blue' }));
  const root = document.documentElement;
  await waitFor(() => expect(root.dataset.theme).toBe('tokyonight-night'));
  expect(root.dataset.font).toBe('system');
  expect(root.dataset.accent).toBe('blue');
  delete root.dataset.font;
  delete root.dataset.accent;
  paintStoredTheme();
  expect(root.dataset.font).toBe('system');
  expect(root.dataset.accent).toBe('blue');
  await user.click(screen.getByRole('button', { name: 'Theme default' }));
  expect(root.dataset.accent).toBeUndefined();
});
