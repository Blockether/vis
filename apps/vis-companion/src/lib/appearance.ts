import { THEMES } from './themes.generated';
import { FONT_PAIRS } from './fonts';

export type Appearance = { font: string };

export function appearance(raw: string | null): Appearance {
  let saved: Partial<Appearance> | null = null;
  try {
    saved = JSON.parse(raw ?? 'null');
  } catch {
    // An unreadable preference falls back to the shipped font and palette.
  }
  return {
    font: FONT_PAIRS.find((item) => item.value === saved?.font)?.value ?? FONT_PAIRS[0].value,
  };
}

export function appearanceMatches(search: string, branded: boolean) {
  const match = (text: string) => text.toLowerCase().includes(search);
  return {
    theme: !branded && (match('Appearance Theme Auto Follows the system') || THEMES.some((item) => match(item.label))),
    font: match('Appearance Fonts Text font Code font') || FONT_PAIRS.some(({ label, text, code, spacing }) => [label, text, code, spacing].some(match)),
  };
}
