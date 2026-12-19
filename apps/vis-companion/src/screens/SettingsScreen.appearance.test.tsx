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
  await select('Text font', 'Serif');
  await select('Code font', 'System Mono');
  await user.click(screen.getByRole('button', { name: 'Blue' }));
  for (const label of ['Theme', 'Text font', 'Code font', 'Accent']) {
    expect(await screen.findByRole('status', { name: `${label}: Saved` })).toBeVisible();
  }
  const root = document.documentElement;
  await waitFor(() => expect(root.dataset.theme).toBe('tokyonight-night'));
  expect(root.dataset.font).toBe('serif');
  expect(root.dataset.codeFont).toBe('mono');
  expect(root.dataset.accent).toBe('blue');
  delete root.dataset.font;
  delete root.dataset.codeFont;
  delete root.dataset.accent;
  paintStoredTheme();
  expect(root.dataset.font).toBe('serif');
  expect(root.dataset.codeFont).toBe('mono');
  expect(root.dataset.accent).toBe('blue');
  await user.click(screen.getByRole('button', { name: 'Theme default' }));
  expect(root.dataset.accent).toBeUndefined();
});

it('keeps the previous font when a download fails', async () => {
  const user = userEvent.setup();
  render(<SettingsDialog gateways={[]} onAddMachine={async () => {}} onClose={() => {}} />);
  const picker = screen.getByRole('combobox', { name: 'Code font' });
  await user.click(picker);
  await user.click(screen.getByRole('option', { name: 'Roboto Mono' }));
  expect(await screen.findByText(/Could not download Roboto Mono/)).toBeVisible();
  expect(picker).toHaveTextContent('JetBrains Mono');
  expect(document.documentElement.dataset.codeFont).toBeUndefined();
});

it('only carries a monospaced legacy choice over to code', () => {
  expect(appearance(null)).toMatchObject({ font: 'system', codeFont: 'jetbrains' });
  expect(appearance('{"font":"mono"}')).toMatchObject({ font: 'mono', codeFont: 'mono' });
  expect(appearance('{"font":"serif"}')).toMatchObject({ font: 'serif', codeFont: 'jetbrains' });
});
