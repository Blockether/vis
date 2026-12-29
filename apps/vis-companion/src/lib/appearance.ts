import { THEMES } from './themes.generated';
import { FONT_PAIRS } from './fonts';

export type Appearance = {
  style: 'classic' | 'modern';
  // Existing installations store the Classic font in this field.
  font: string;
  modernFont: string;
};

export function activeFont(value: Appearance) {
  return value.style === 'modern' ? value.modernFont : value.font;
}

function savedFont(value: string | undefined, fallback: string) {
  return FONT_PAIRS.find(item => item.value === value)?.value ?? fallback;
}

export function appearance(raw: string | null): Appearance {
  let saved: Partial<Appearance> | null = null;
  try {
    saved = JSON.parse(raw ?? 'null');
  } catch {
    // An unreadable preference falls back to the shipped font and palette.
  }
  return {
    style: saved?.style === 'modern' ? 'modern' : 'classic',
    font: savedFont(saved?.font, 'jetbrains-fira'),
    modernFont: savedFont(saved?.modernFont, 'geist'),
  };
}

export function appearanceMatches(search: string, branded: boolean) {
  const match = (text: string) => text.toLowerCase().includes(search);
  return {
    style: match('Appearance Style Classic Modern'),
    theme: !branded && (match('Appearance Theme Auto Follows the system') || THEMES.some((item) => match(item.label))),
    font: match('Appearance Fonts Text font Code font') || FONT_PAIRS.some(({ label, text, code, spacing }) => [label, text, code, spacing].some(match)),
  };
}
