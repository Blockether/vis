import { AUTO_THEME_PREF } from './themes.generated';

export const modes = ['Auto', 'Light', 'Dark'] as const;

interface ThemeFamily {
  readonly label: string;
  readonly Auto: string;
  readonly Light: string;
  readonly Dark: string;
  readonly style?: 'modern';
}

export const defaultFamily: ThemeFamily = {
  label: 'Blockether', Auto: AUTO_THEME_PREF, Light: 'blockether-light', Dark: 'blockether-dark',
};

export const families: readonly ThemeFamily[] = [
  { label: 'Modern', Auto: 'modern', Light: 'modern-light', Dark: 'modern-dark', style: 'modern' },
  defaultFamily,
  { label: 'Tokyo', Auto: 'tokyo', Light: 'tokyonight-day', Dark: 'tokyonight-moon' },
  { label: 'Solarized', Auto: 'solarized', Light: 'solarized-light', Dark: 'solarized-dark' },
  { label: 'E-Ink', Auto: 'paper-auto', Light: 'paper', Dark: 'paper-dark' },
  { label: 'High Contrast', Auto: 'high-contrast', Light: 'high-contrast-light', Dark: 'high-contrast-dark' },
];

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
