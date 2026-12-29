// @vitest-environment jsdom
import { cleanup, render, screen, waitFor } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, expect, it } from 'vitest';
import { readFileSync } from 'node:fs';
import { openStepDigests } from '../components/trace-harness';
import { SettingsDialog } from './SettingsScreen';
import { appearance, appearanceMatches } from '../lib/appearance';
import { paintStoredTheme } from '../lib/theme';

afterEach(() => {
  cleanup();
  localStorage.clear();
  paintStoredTheme();
});

it('groups theme and fonts in Application and restores them on launch', async () => {
  const user = userEvent.setup();
  render(<SettingsDialog gateways={[]} onAddMachine={async () => {}} onClose={() => {}} />);
  expect(screen.queryByRole('group', { name: 'Accent color' })).toBeNull();
  await user.click(screen.getByRole('combobox', { name: 'Theme' }));
  await user.click(await screen.findByRole('option', { name: 'Tokyo Night' }));
  expect(await screen.findByRole('status', { name: 'Theme: Saved' })).toBeVisible();
  await user.click(screen.getByRole('combobox', { name: 'Fonts' }));
  await user.click(await screen.findByRole('option', { name: /Terminal/ }));
  expect(await screen.findByRole('status', { name: 'Fonts: Saved' })).toBeVisible();
  const root = document.documentElement;
  await waitFor(() => expect(root.dataset.theme).toBe('tokyonight-night'));
  expect(root.dataset.font).toBe('manrope');
  delete root.dataset.font;
  paintStoredTheme();
  expect(root.dataset.font).toBe('manrope');
  expect(root.dataset.accent).toBeUndefined();
});

it('uses Main by default and ignores the accent from old settings', () => {
  expect(appearance('{"font":"dm-fira"}').font).toBe('dm-fira');
  expect(appearance(null).font).toBe('jetbrains-fira');
  expect(appearance('{"font":"dm-sans"}').font).toBe('dm-sans');
  expect(appearance('{"font":"inter","codeFont":"mono","accent":"mint"}'))
    .toEqual({ style: 'classic', font: 'jetbrains-fira', modernFont: 'geist' });
});

it('marks text spacing in the preset menu and finds fonts by family', async () => {
  const user = userEvent.setup();
  render(<SettingsDialog gateways={[]} onAddMachine={async () => {}} onClose={() => {}} />);
  const picker = screen.getByRole('combobox', { name: 'Fonts' });
  expect(picker.textContent).toBe('Main');
  await user.click(picker);
  expect(screen.getAllByRole('option')).toHaveLength(16);
  expect(screen.getAllByRole('option')[1]).toHaveAccessibleName(/^Braille Mono\s*\(Mono\)$/);
  expect(screen.getByRole('option', { name: /Geist.*Sans/ })).toBeVisible();
  expect(appearanceMatches('geist sans', false).font).toBe(true);
  expect(screen.getByRole('option', { name: /Main.*Mono/, selected: true })).toBeVisible();
  expect(screen.getAllByRole('option', { name: /\(Mono\)$/ })).toHaveLength(6);
  expect(screen.getByRole('option', { name: /Ember.*Sans/ })).toBeVisible();
  expect(screen.getByRole('option', { name: /Braille.*Sans/ })).toBeVisible();
  expect(appearanceMatches('atkinson hyperlegible', false).font).toBe(true);
  expect(appearanceMatches('atkinson hyperlegible mono', false).font).toBe(true);
  expect(appearanceMatches('fira code', false).font).toBe(true);
  expect(appearanceMatches('dm sans', false).font).toBe(true);
  const option = screen.getByRole('option', { name: /Arcade/ });
  expect(option.querySelector('[data-font="rubik"]')).toHaveTextContent('Arcade');
  await user.click(option);
  await waitFor(() => expect(picker).toHaveTextContent('Arcade'));
});

it('updates the inline transcript and keeps the selected font in Application', async () => {
  const user = userEvent.setup();
  render(<SettingsDialog gateways={[]} onAddMachine={async () => {}} onClose={() => {}} />);
  expect(screen.queryByRole('button', { name: 'Appearance' })).toBeNull();
  expect(screen.queryByRole('button', { name: 'Diagnostics' })).toBeNull();
  expect(screen.queryByText('Appearance')).toBeNull();
  const page = screen.getByRole('main', { name: 'Application' });
  expect(page).toContainElement(screen.getByRole('heading', { name: 'Diagnostics' }));
  expect(page).toContainElement(screen.getByRole('button', { name: 'Show memory overlay' }));
  expect(screen.queryByText(/sample conversation/i)).toBeNull();
  const preview = screen.getByRole('region', { name: 'Transcript preview' });
  expect(preview).toHaveClass('border', 'border-edge-strong', 'bg-ink', 'mx-(--layout-gutter)');
  const feed = screen.getByRole('feed', { name: 'Session turns' });
  expect(preview).toContainElement(feed);
  const group = preview.closest('.settings-expanded');
  expect(group).toContainElement(screen.getByRole('combobox', { name: 'Theme' }));
  expect(group).toContainElement(screen.getByRole('combobox', { name: 'Fonts' }));
  expect(page).toContainElement(preview);
  expect(feed.querySelector('[data-turn-id] .type-request')).toBeInTheDocument();
  expect(feed.querySelector('[data-turn-id] pre')).toBeInTheDocument();
  openStepDigests(feed);
  const activity = await screen.findByRole('tab', { name: 'Activity' });
  const tests = screen.getByText('Tests').closest('[data-activity-row]')!;
  expect(tests).toHaveTextContent('12 passed');
  expect(tests.querySelector('button')).toBeNull();
  const settingsCss = readFileSync('src/screens/settings/settings.css', 'utf8');
  const style = document.createElement('style');
  style.textContent = '[role="tab"] { padding-inline: 0; border-bottom: 1px solid; } ' +
    settingsCss.replaceAll('var(--layout-gutter)', '12px');
  document.head.append(style);
  try {
    expect(getComputedStyle(activity).paddingInline).not.toBe('12px');
    expect(getComputedStyle(activity).borderBottomWidth).toBe('1px');
    expect(screen.getByRole('tab', { name: 'Thinking' })).toBeVisible();
    expect(screen.queryAllByRole('button', { name: /^Copy / })).toHaveLength(0);
    await user.click(screen.getByRole('tab', { name: 'Code' }));
    expect(screen.queryAllByRole('button', { name: /^Copy / })).toHaveLength(0);
  } finally {
    style.remove();
  }
  await user.click(screen.getByRole('combobox', { name: 'Fonts' }));
  await user.click(await screen.findByRole('option', { name: /Journal/ }));
  expect(feed.closest('[data-font]')).toHaveAttribute('data-font', 'nunito');
  expect(document.documentElement.dataset.font).toBe('nunito');
});

it('switches presets, remembers each font and restores Modern on launch', async () => {
  const user = userEvent.setup();
  localStorage.setItem('vis.appearance', JSON.stringify({ font: 'dm-fira' }));
  paintStoredTheme();
  render(<SettingsDialog gateways={[]} onAddMachine={async () => {}} />);
  const root = document.documentElement;
  const classic = screen.getByRole('radio', { name: 'Classic' });
  const modern = screen.getByRole('radio', { name: 'Modern' });
  expect(classic).toBeChecked();
  expect(root.dataset.font).toBe('dm-fira');
  const theme = root.dataset.theme;
  await user.click(modern);
  expect(modern).toBeChecked();
  expect(root.dataset.style).toBe('modern');
  expect(root.dataset.font).toBe('geist');
  expect(root.dataset.theme).toBe(theme);
  expect(screen.getByRole('region', { name: 'Transcript preview' })).toHaveAttribute('data-font', 'geist');
  await user.click(screen.getByRole('combobox', { name: 'Fonts' }));
  await user.click(await screen.findByRole('option', { name: /Journal/ }));
  await user.click(classic);
  expect(root.dataset.style).toBe('classic');
  expect(root.dataset.font).toBe('dm-fira');
  await user.click(modern);
  delete root.dataset.style;
  delete root.dataset.font;
  paintStoredTheme();
  expect(root.dataset.style).toBe('modern');
  expect(root.dataset.font).toBe('nunito');
  expect(appearanceMatches('modern', false).style).toBe(true);
  expect(appearance('{"style":"unknown"}').style).toBe('classic');
});
