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

it('groups theme and style in Application and restores them on launch', async () => {
  const user = userEvent.setup();
  render(<SettingsDialog gateways={[]} onAddMachine={async () => {}} onClose={() => {}} />);
  expect(screen.queryByRole('group', { name: 'Accent color' })).toBeNull();
  await user.click(screen.getByRole('combobox', { name: 'Theme' }));
  await user.click(await screen.findByRole('option', { name: 'Tokyo Night' }));
  expect(await screen.findByRole('status', { name: 'Theme: Saved' })).toBeVisible();
  expect(screen.queryByRole('combobox', { name: 'Fonts' })).toBeNull();
  await user.click(screen.getByRole('radio', { name: 'Modern' }));
  expect(await screen.findByRole('status', { name: 'Style: Saved' })).toBeVisible();
  const root = document.documentElement;
  await waitFor(() => expect(root.dataset.theme).toBe('tokyonight-night'));
  delete root.dataset.style;
  paintStoredTheme();
  expect(root.dataset.style).toBe('modern');
  expect(root.dataset.accent).toBeUndefined();
});

it('ignores obsolete font overrides while keeping the selected style', () => {
  expect(appearance(null)).toEqual({ style: 'classic' });
  expect(appearance('{"font":"dm-fira"}')).toEqual({ style: 'classic' });
  expect(appearance('{"style":"unknown"}')).toEqual({ style: 'classic' });
  expect(appearance('{"style":"modern","modernFont":"geist"}')).toEqual({ style: 'modern' });
  for (const query of ['fonts', 'modern', 'hanken grotesk', 'jetbrains mono', 'fira code']) {
    expect(appearanceMatches(query, false).style).toBe(true);
  }
  expect(appearanceMatches('geist', false).style).toBe(false);
});

it('updates the inline transcript and switches presets in Application', async () => {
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
  expect(preview.closest('.settings-expanded')).toBeNull();
  expect(screen.getByRole('combobox', { name: 'Theme' })).toAppearBefore(preview);
  expect(screen.getByRole('radiogroup', { name: 'Style' })).toAppearBefore(preview);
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
  for (const name of ['Modern', 'Classic']) {
    await user.click(screen.getByRole('radio', { name }));
    expect(document.documentElement.dataset.style).toBe(name.toLowerCase());
    expect(screen.getByRole('region', { name: 'Transcript preview' })).toBe(preview);
  }
});

it('pairs the Vis website text and code faces in Modern', () => {
  const css = readFileSync('src/typography.css', 'utf8');
  const modern = css.match(/:root\[data-style='modern'\]\s*\{([^}]+)\}/)?.[1];
  expect(modern).toContain("--font-sans: 'Hanken Grotesk Variable'");
  expect(modern).toContain('--font-mono: var(--font-jetbrains)');
});
