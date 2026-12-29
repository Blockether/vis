import { THEMES } from './themes.generated';

export type Appearance = { style: 'classic' | 'modern' };

export function appearance(raw: string | null): Appearance {
  let saved: Partial<Appearance> | null = null;
  try {
    saved = JSON.parse(raw ?? 'null');
  } catch {
    // An unreadable preference falls back to the shipped font and palette.
  }
  return { style: saved?.style === 'modern' ? 'modern' : 'classic' };
}

export function appearanceMatches(search: string, branded: boolean) {
  const match = (text: string) => text.toLowerCase().includes(search);
  return {
    style: match('Appearance Style Classic Modern Fonts Hanken Grotesk JetBrains Mono Fira Code'),
    theme: !branded && (match('Appearance Theme Auto Follows the system') || THEMES.some((item) => match(item.label))),
  };
}
