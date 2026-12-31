// @vitest-environment jsdom
import { cleanup, render, screen, waitFor } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, expect, it } from 'vitest';
import { readFileSync } from 'node:fs';
import { openStepDigests } from '@/scenes/ChatContent/trace-harness';
import { SettingsDialog } from './SettingsScreen';
import { appearanceMatches } from '@/lib/appearance';
import { paintStoredTheme } from '@/lib/theme';

const choices = ['Modern', 'Blockether', 'Tokyo', 'Solarized', 'E-Ink', 'High Contrast'];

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
  expect(screen.getAllByRole('option').map((item) => item.textContent)).toEqual(choices);
  await user.click(await screen.findByRole('option', { name: 'Tokyo' }));
  await user.click(screen.getByRole('radio', { name: 'Dark' }));
  const root = document.documentElement;
  await waitFor(() => expect(root.dataset.theme).toBe('tokyonight-moon'));
  expect(screen.getByRole('combobox', { name: 'Theme' })).toHaveTextContent('Tokyo');
  expect(appearanceMatches('tokyo', false)).toBe(true);
  expect(screen.queryByRole('radiogroup', { name: 'Style' })).toBeNull();
  expect(screen.queryByRole('combobox', { name: 'Fonts' })).toBeNull();
  await user.click(screen.getByRole('combobox', { name: 'Theme' }));
  await user.click(await screen.findByRole('option', { name: 'Modern' }));
  await waitFor(() => expect(root.dataset.style).toBe('modern'));
  expect(screen.getByText('Modern')).toHaveClass('type-picker-value', 'emphasis-strong');
  expect(screen.getByLabelText('Theme: Saved').querySelector('.lucide-check')).toBeVisible();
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
  await user.click(await screen.findByRole('option', { name: 'E-Ink' }));
  await waitFor(() => expect(root.dataset.theme).toBe('paper'));
  expect(root.dataset.style).toBe('classic');
  expect(screen.queryByRole('radiogroup', { name: 'Mode' })).toBeNull();
});

it('uses only Day and Moon for Tokyo in all three modes', async () => {
  const user = userEvent.setup();
  render(<SettingsDialog gateways={[]} onAddMachine={async () => {}} onClose={() => {}} />);
  const picker = screen.getByRole('combobox', { name: 'Theme' });
  const choose = async (label: string) => {
    await user.click(picker);
    await user.click(screen.getByRole('option', { name: label }));
  };
  const mode = async (name: string) => user.click(screen.getByRole('radio', { name }));
  await choose('Tokyo');
  for (const choice of ['Auto', 'Light', 'Dark']) {
    await mode(choice);
    expect(screen.queryByRole('radiogroup', { name: 'Dark variant' })).toBeNull();
    expect(screen.getAllByRole('radio').map((item) => item.textContent)).toEqual(['Auto', 'Light', 'Dark']);
    expect(picker).toHaveTextContent('Tokyo');
    if (choice !== 'Auto') expect(paintStoredTheme().id).toBe(choice === 'Light' ? 'tokyonight-day' : 'tokyonight-moon');
  }
  await user.click(picker);
  expect(screen.getAllByRole('option').map((item) => item.textContent)).toEqual(choices);
  await user.keyboard('{Escape}');
  for (const label of ['tokyo storm', 'tokyo night', 'dark variant']) {
    expect(appearanceMatches(label, false), label).toBe(false);
  }
  await choose('E-Ink');
  expect(paintStoredTheme().id).toBe('paper');
  expect(screen.queryByText('Mode')).toBeNull();
  await choose('Solarized');
  expect(screen.getByRole('radio', { name: 'Light' })).toHaveAttribute('aria-checked', 'true');
  await mode('Dark');
  expect(paintStoredTheme().id).toBe('solarized-dark');
  expect(screen.queryByRole('radiogroup', { name: 'Dark variant' })).toBeNull();
  await mode('Light');
  expect(paintStoredTheme().id).toBe('solarized-light');
  await choose('High Contrast');
  expect(paintStoredTheme().id).toBe('high-contrast-light');
  await mode('Dark');
  expect(picker).toHaveTextContent('High Contrast');
  expect(paintStoredTheme().id).toBe('high-contrast-dark');
  for (const label of ['tokyo day', 'tokyo moon', 'solarized', 'high contrast', 'e-ink', 'eink', 'paper']) {
    expect(appearanceMatches(label, false), label).toBe(true);
  }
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
  for (const query of ['fonts', 'modern', 'system font', 'jetbrains mono', 'fira code']) {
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
  const settingsCss = ['components/ScopedSettingsShell/ScopedSettingsShell', 'scenes/Settings/Settings']
    .map(sheet => readFileSync(`src/${sheet}.css`, 'utf8')).join('\n');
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

it('uses the Codex desktop font and the shared type scale in Modern', () => {
  const css = readFileSync('src/tokens.css', 'utf8');
  const modern = css.match(/:root\[data-style='modern'\]\s*\{([^}]+)\}/)?.[1];
  expect(modern).toContain('--font-app: -apple-system, BlinkMacSystemFont, "Segoe UI", sans-serif;');
  expect(modern).not.toMatch(/--(text|leading)-/);
  expect(modern).toContain("--font-code: 'JetBrains Mono Variable', monospace");
});
