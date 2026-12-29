import { AUTO_THEME_PREF } from './themes.generated';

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

export function appearanceMatches(search: string, branded: boolean) {
  const match = (text: string) => text.toLowerCase().includes(search);
  return !branded && (
    match('Appearance Theme Mode Auto Light Dark Follows the system Tokyo Day Tokyo Moon EInk Paper Fonts System font JetBrains Mono Fira Code')
    || families.some((item) => match(item.label))
  );
}
