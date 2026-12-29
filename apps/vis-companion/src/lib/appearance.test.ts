// @vitest-environment jsdom
import { expect, it, vi } from 'vitest';
import html from '../../index.html?raw';
import { families, themeModes, themeSelection } from './appearance';
import { loadThemePrefSync } from './storage';
import { paintStoredTheme } from './theme';
import { THEMES } from './themes.generated';

const preferences = families.flatMap((family) =>
  themeModes(family).map((choice) => ({ family, ...choice })));

it('round trips each theme and mode through a distinct preference', () => {
  const palettes = new Set(THEMES.map((item) => item.id));
  expect(new Set(preferences.map((item) => item.pref)).size).toBe(preferences.length);
  for (const { family, mode, pref } of preferences) {
    expect(themeSelection(pref)).toEqual({ family, mode });
    expect(palettes.has(family.Light)).toBe(true);
    if (family.Dark) expect(palettes.has(family.Dark)).toBe(true);
  }
});

it('paints the same palette and browser chrome before and after the bundle loads', () => {
  const boot = new Function('document', 'localStorage', /<script>([\s\S]*?)<\/script>/.exec(html)![1]);
  const meta = document.createElement('meta');
  meta.name = 'theme-color';
  document.head.append(meta);
  try {
    for (const dark of [false, true]) {
      vi.stubGlobal('matchMedia', () => ({ matches: dark }));
      for (const saved of ['paper-auto', 'paper-dark']) {
        localStorage.setItem('vis.themePref', saved);
        boot(document, localStorage);
        expect(document.documentElement.dataset.theme).toBe('paper');
        expect(meta.content).toBe('#ffffff');
        expect(loadThemePrefSync()).toBe('paper');
        expect(paintStoredTheme().id).toBe('paper');
      }
      for (const suffix of ['night', 'storm']) {
        for (const [saved, canonical, id] of [
          ['tokyo-' + suffix, 'tokyo', dark ? 'tokyonight-moon' : 'tokyonight-day'],
          ['tokyo-' + suffix + '-light', 'tokyonight-day', 'tokyonight-day'],
          ['tokyonight-' + suffix, 'tokyonight-moon', 'tokyonight-moon'],
        ]) {
          localStorage.setItem('vis.themePref', saved);
          boot(document, localStorage);
          expect(document.documentElement.dataset.theme, saved).toBe(id);
          expect(loadThemePrefSync()).toBe(canonical);
          expect(paintStoredTheme().id).toBe(id);
        }
      }
      for (const { family, mode, pref } of preferences) {
        localStorage.setItem('vis.themePref', pref);
        meta.content = '';
        boot(document, localStorage);
        const first = { id: document.documentElement.dataset.theme, chrome: meta.content };
        const { id, chrome } = paintStoredTheme();
        const isDark = mode === 'Dark' || (mode === 'Auto' && dark);
        expect(first, pref).toEqual({ id, chrome });
        expect(id).toBe(isDark ? family.Dark : family.Light);
      }
    }
  } finally {
    localStorage.removeItem('vis.themePref');
    meta.remove();
    vi.unstubAllGlobals();
    paintStoredTheme();
  }
});
