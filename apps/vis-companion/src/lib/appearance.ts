import { AUTO_THEME_PREF } from './themes.generated';

export const modes = ['Auto', 'Light', 'Dark'] as const;

interface ThemeVariant {
  readonly label: string;
  readonly Auto: string;
  readonly Light: string;
  readonly Dark: string;
}

interface ThemeFamily extends ThemeVariant {
  readonly style?: 'modern';
  readonly variants?: readonly ThemeVariant[];
}

export const defaultFamily: ThemeFamily = {
  label: 'Blockether', Auto: AUTO_THEME_PREF, Light: 'blockether-light', Dark: 'blockether-dark',
};

// Each Light preference remembers its dark variant. All three paint the family's Day palette.
const tokyo = [
  { label: 'Moon', Auto: 'tokyo', Light: 'tokyonight-day', Dark: 'tokyonight-moon' },
  { label: 'Night', Auto: 'tokyo-night', Light: 'tokyo-night-light', Dark: 'tokyonight-night' },
  { label: 'Storm', Auto: 'tokyo-storm', Light: 'tokyo-storm-light', Dark: 'tokyonight-storm' },
];

export const families: readonly ThemeFamily[] = [
  { label: 'Modern', Auto: 'modern', Light: 'modern-light', Dark: 'modern-dark', style: 'modern' },
  defaultFamily,
  { ...tokyo[0], label: 'Tokyo', variants: tokyo },
  { label: 'Solarized', Auto: 'solarized', Light: 'solarized-light', Dark: 'solarized-dark' },
  { label: 'Paper', Auto: 'paper-auto', Light: 'paper', Dark: 'paper-dark' },
  { label: 'High Contrast', Auto: 'high-contrast', Light: 'high-contrast-light', Dark: 'high-contrast-dark' },
];

export function themeSelection(pref: string) {
  for (const family of families) {
    for (const variant of family.variants ?? [family]) {
      const mode = modes.find((item) => variant[item] === pref);
      if (mode) return { family, mode, variant };
    }
  }
  return undefined;
}

export function appearanceMatches(search: string, branded: boolean) {
  const match = (text: string) => text.toLowerCase().includes(search);
  return !branded && (
    match('Appearance Theme Mode Auto Light Dark Follows the system Dark variant Tokyo Day Fonts System font JetBrains Mono Fira Code')
    || families.some((item) => match(item.label) || item.variants?.some((variant) => match(item.label + ' ' + variant.label)))
  );
}
