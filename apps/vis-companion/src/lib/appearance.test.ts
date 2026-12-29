// @vitest-environment jsdom
import { expect, it, vi } from 'vitest';
import html from '../../index.html?raw';
import { families, modes, themeSelection } from './appearance';
import { paintStoredTheme } from './theme';
import { THEMES } from './themes.generated';

const preferences = families.flatMap((family) => (family.variants ?? [family]).flatMap((variant) =>
  modes.map((mode) => ({ family, variant, mode, pref: variant[mode] }))));

it('round trips every mode and dark variant through a distinct preference', () => {
  const palettes = new Set(THEMES.map((item) => item.id));
  expect(new Set(preferences.map((item) => item.pref)).size).toBe(preferences.length);
  for (const { family, mode, variant, pref } of preferences) {
    expect(themeSelection(pref)).toEqual({ family, mode, variant });
    expect(palettes.has(family.Light)).toBe(true);
    expect(palettes.has(variant.Dark)).toBe(true);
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
      for (const { family, variant, mode, pref } of preferences) {
        localStorage.setItem('vis.themePref', pref);
        meta.content = '';
        boot(document, localStorage);
        const first = { id: document.documentElement.dataset.theme, chrome: meta.content };
        const { id, chrome } = paintStoredTheme();
        const isDark = mode === 'Dark' || (mode === 'Auto' && dark);
        expect(first, pref).toEqual({ id, chrome });
        expect(id).toBe(isDark ? variant.Dark : family.Light);
      }
    }
  } finally {
    localStorage.removeItem('vis.themePref');
    meta.remove();
    vi.unstubAllGlobals();
    paintStoredTheme();
  }
});
