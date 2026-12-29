import { AUTO_THEME_PREF } from './themes.generated';

export const modes = ['Auto', 'Light', 'Dark'] as const;

export const defaultFamily = { label: 'Blockether', Auto: AUTO_THEME_PREF, Light: 'blockether-light', Dark: 'blockether-dark' } as const;

export const families = [
  { label: 'Modern', Auto: 'modern', Light: 'modern-light', Dark: 'modern-dark' },
  defaultFamily,
  { label: 'Tokyo', Auto: 'tokyo', Light: 'tokyonight-day', Dark: 'tokyonight-night' },
  { label: 'Paper', Auto: 'paper-auto', Light: 'paper', Dark: 'high-contrast-dark' },
] as const;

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
    match('Appearance Theme Mode Auto Light Dark Follows the system Fonts Hanken Grotesk JetBrains Mono Fira Code')
    || families.some((item) => match(item.label))
  );
}
