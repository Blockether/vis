// @vitest-environment jsdom
import { cleanup, render, screen, waitFor } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, expect, it } from 'vitest';
import { readFileSync } from 'node:fs';
import { openStepDigests } from '../components/trace-harness';
import { SettingsDialog } from './SettingsScreen';
import { appearanceMatches } from '../lib/appearance';
import { paintStoredTheme } from '../lib/theme';

afterEach(() => {
  cleanup();
  localStorage.clear();
  paintStoredTheme();
});

it('restores Modern from the single theme picker', async () => {
  const user = userEvent.setup();
  render(<SettingsDialog gateways={[]} onAddMachine={async () => {}} onClose={() => {}} />);
  expect(screen.queryByRole('group', { name: 'Accent color' })).toBeNull();
  await user.click(screen.getByRole('combobox', { name: 'Theme' }));
  expect(screen.getAllByRole('option').map((item) => item.textContent)).toEqual(['Modern', 'Blockether', 'Tokyo', 'Paper']);
  await user.click(await screen.findByRole('option', { name: 'Tokyo' }));
  await user.click(screen.getByRole('radio', { name: 'Dark' }));
  const root = document.documentElement;
  await waitFor(() => expect(root.dataset.theme).toBe('tokyonight-night'));
  expect(screen.queryByRole('radiogroup', { name: 'Style' })).toBeNull();
  expect(screen.queryByRole('combobox', { name: 'Fonts' })).toBeNull();
  await user.click(screen.getByRole('combobox', { name: 'Theme' }));
  await user.click(await screen.findByRole('option', { name: 'Modern' }));
  await waitFor(() => expect(root.dataset.style).toBe('modern'));
  expect(screen.getByText('Modern')).toHaveClass('type-picker-value', 'emphasis-strong');
  expect(screen.getByLabelText('Theme: Saved').querySelector('svg')).toBeNull();
  delete root.dataset.style;
  paintStoredTheme();
  expect(root.dataset.style).toBe('modern');
  expect(root.dataset.theme).toBe('modern-dark');
  expect(screen.getByRole('radio', { name: 'Dark' })).toHaveAttribute('aria-checked', 'true');
  await user.click(screen.getByRole('radio', { name: 'Light' }));
  expect(root.dataset.theme).toBe('modern-light');
  expect(root.dataset.style).toBe('modern');
  expect(root.dataset.accent).toBeUndefined();
  await user.click(screen.getByRole('combobox', { name: 'Theme' }));
  await user.click(await screen.findByRole('option', { name: 'Paper' }));
  await waitFor(() => expect(root.dataset.theme).toBe('paper'));
  expect(root.dataset.style).toBe('classic');
  await user.click(screen.getByRole('radio', { name: 'Dark' }));
  expect(paintStoredTheme().id).toBe('high-contrast-dark');
});

it('uses the search height and a single frame with full-height mode dividers', async () => {
  const user = userEvent.setup();
  render(<SettingsDialog gateways={[]} onAddMachine={async () => {}} onClose={() => {}} />);
  const mode = screen.getByRole('radiogroup', { name: 'Mode' });
  expect(mode).toHaveClass('picker-height', 'border', 'border-field-edge', 'gap-(--layout-pixel)');
  for (const selected of screen.getAllByRole('radio')) {
    await user.click(selected);
    expect(selected).toHaveAttribute('aria-checked', 'true');
    for (const option of screen.getAllByRole('radio')) {
      expect(option).toHaveClass('type-picker-value', option === selected ? 'emphasis-strong' : 'emphasis-regular');
    }
  }
  expect(screen.getByRole('combobox', { name: 'Theme' })).toHaveClass('picker-height');
  expect(screen.getByRole('searchbox').closest('[data-slot=search-input]')).toHaveClass('picker-height');
});

it('finds the theme by font name', () => {
  for (const query of ['fonts', 'modern', 'hanken grotesk', 'jetbrains mono', 'fira code']) {
    expect(appearanceMatches(query, false)).toBe(true);
  }
  expect(appearanceMatches('geist', false)).toBe(false);
});

it('updates the inline transcript and switches presets in Application', async () => {
  const user = userEvent.setup();
  render(<SettingsDialog gateways={[]} onAddMachine={async () => {}} onClose={() => {}} />);
  expect(screen.queryByRole('button', { name: 'Appearance' })).toBeNull();
  expect(screen.queryByRole('button', { name: 'Diagnostics' })).toBeNull();
  expect(screen.queryByText('Appearance')).toBeNull();
  const page = screen.getByRole('main', { name: 'Application' });
  expect(page).toContainElement(screen.getByRole('heading', { name: 'Diagnostics' }));
  expect(screen.getByRole('table', { name: 'Application diagnostics' }).parentElement).toHaveAttribute('data-table-frame');
  expect(screen.queryByText(/sample conversation/i)).toBeNull();
  const preview = screen.getByRole('region', { name: 'Transcript preview' });
  expect(preview).toHaveClass('border', 'border-edge-strong', 'bg-ink', 'mx-(--layout-gutter)');
  const feed = screen.getByRole('feed', { name: 'Session turns' });
  expect(preview).toContainElement(feed);
  expect(preview.closest('.settings-expanded')).toBeNull();
  expect(screen.getByRole('combobox', { name: 'Theme' })).toAppearBefore(preview);
  expect(screen.getByText('Mode').parentElement?.parentElement?.parentElement).toHaveClass('justify-between');
  for (const label of ['Theme', 'Mode']) {
    expect(screen.getByText(label).parentElement?.parentElement).not.toHaveClass('justify-between');
  }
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
    const footer = preview.querySelector('[data-search-side=reply] [data-message-actions]')!.parentElement!;
    expect(getComputedStyle(footer).display).toBe('none');
    expect(getComputedStyle(activity).paddingInline).not.toBe('12px');
    expect(getComputedStyle(activity).borderBottomWidth).toBe('1px');
    expect(screen.getByRole('tab', { name: 'Thinking' })).toBeVisible();
    expect(screen.queryAllByRole('button', { name: /^Copy / })).toHaveLength(0);
    await user.click(screen.getByRole('tab', { name: 'Code' }));
    expect(screen.queryAllByRole('button', { name: /^Copy / })).toHaveLength(0);
  } finally {
    style.remove();
  }
  for (const name of ['Modern', 'Blockether']) {
    await user.click(screen.getByRole('combobox', { name: 'Theme' }));
    await user.click(await screen.findByRole('option', { name }));
    expect(document.documentElement.dataset.style).toBe(name === 'Modern' ? 'modern' : 'classic');
    expect(screen.getByRole('region', { name: 'Transcript preview' })).toBe(preview);
  }
});

it('pairs the Vis website text and code faces in Modern', () => {
  const css = readFileSync('src/tokens.css', 'utf8');
  const modern = css.match(/:root\[data-style='modern'\]\s*\{([^}]+)\}/)?.[1];
  expect(modern).toContain("--vis-font-app: 'Hanken Grotesk Variable'");
  expect(modern).toContain("--vis-font-code: 'JetBrains Mono Variable', monospace");
});
