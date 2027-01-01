import { AUTO_THEME_PREF, DEFAULT_THEME, THEMES } from './themes.generated';

const modes = ['Auto', 'Light', 'Dark'] as const;

type ThemeFamily = {
  readonly label: string;
  readonly Light: string;
  readonly style?: 'modern';
} & (
  | { readonly Auto: string; readonly Dark: string }
  | { readonly Auto?: never; readonly Dark?: never }
);

export const defaultFamily: ThemeFamily = {
  label: 'Blockether', Auto: AUTO_THEME_PREF, Light: 'blockether-light', Dark: 'blockether-dark',
};

export const families: readonly ThemeFamily[] = [
  { label: 'Modern', Auto: 'modern', Light: 'modern-light', Dark: 'modern-dark', style: 'modern' },
  defaultFamily,
  { label: 'Tokyo', Auto: 'tokyo', Light: 'tokyonight-day', Dark: 'tokyonight-moon' },
  { label: 'Solarized', Auto: 'solarized', Light: 'solarized-light', Dark: 'solarized-dark' },
  { label: 'E-Ink', Light: 'paper' },
  { label: 'High Contrast', Auto: 'high-contrast', Light: 'high-contrast-light', Dark: 'high-contrast-dark' },
];

export function themeModes(family: ThemeFamily) {
  return modes.flatMap((mode) => {
    const pref = family[mode];
    return pref ? [{ mode, pref }] : [];
  });
}

export function themeSelection(pref: string) {
  for (const family of families) {
    const mode = modes.find((item) => family[item] === pref);
    if (mode) return { family, mode };
  }
  return undefined;
}

/** The stored id. An id that the theme picker does not offer is no choice: the default applies. */
export function normalizeThemePref(raw: string | null): string {
  const id = raw?.trim();
  if (id === 'paper-auto' || id === 'paper-dark') return 'paper';
  // Preserve the saved mode when collapsing the old Tokyo choices.
  if (id === 'tokyo-night' || id === 'tokyo-storm') return 'tokyo';
  if (id === 'tokyo-night-light' || id === 'tokyo-storm-light') return 'tokyonight-day';
  if (id === 'tokyonight-night' || id === 'tokyonight-storm') return 'tokyonight-moon';
  return id && themeSelection(id) ? id : AUTO_THEME_PREF;
}

/** The web standard for the color scheme of the system: browser, desktop shell and mobile webview. */
export const DARK_SCHEME = '(prefers-color-scheme: dark)';

export function themePalette(pref: string) {
  const selection = themeSelection(pref);
  if (!selection) return DEFAULT_THEME;
  const { family, mode } = selection;
  const shade = mode === 'Auto' ? (globalThis.matchMedia?.(DARK_SCHEME).matches ? 'Dark' : 'Light') : mode;
  const id = family[shade] ?? family.Light;
  return THEMES.find(choice => choice.id === id) ?? DEFAULT_THEME;
}

export function appearanceMatches(search: string, branded: boolean) {
  const match = (text: string) => text.toLowerCase().includes(search);
  return !branded && (
    match('Appearance Theme Mode Auto Light Dark Follows the system Tokyo Day Tokyo Moon EInk Paper Fonts System font JetBrains Mono Fira Code')
    || families.some((item) => match(item.label))
  );
}
