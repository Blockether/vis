import { THEMES } from './themes.generated';

export const FONTS = [
  { value: 'jetbrains', label: 'JetBrains Mono' },
  { value: 'mono', label: 'System Mono' },
  { value: 'system', label: 'System' },
  { value: 'serif', label: 'Serif' },
];

export const ACCENTS = [
  { value: 'default', label: 'Theme default' },
  { value: 'amber', label: 'Amber' },
  { value: 'coral', label: 'Coral' },
  { value: 'violet', label: 'Violet' },
  { value: 'blue', label: 'Blue' },
  { value: 'mint', label: 'Mint' },
];

export type Appearance = { font: string; accent: string };

export function appearance(raw: string | null): Appearance {
  let saved: Partial<Appearance> | null = null;
  try {
    saved = JSON.parse(raw ?? 'null');
  } catch {
    // An unreadable preference falls back to the shipped font and palette.
  }
  return {
    font: FONTS.find((item) => item.value === saved?.font)?.value ?? 'jetbrains',
    accent: ACCENTS.find((item) => item.value === saved?.accent)?.value ?? 'default',
  };
}

export function appearanceMatches(search: string, branded: boolean) {
  const match = (text: string) => text.toLowerCase().includes(search);
  return {
    theme: !branded && (match('Appearance Theme Auto Follows the system') || THEMES.some((item) => match(item.label))),
    font: match('Appearance Font') || FONTS.some((item) => match(item.label)),
    accent: !branded && (match('Appearance Accent color') || ACCENTS.slice(1).some((item) => match(item.label))),
  };
}
