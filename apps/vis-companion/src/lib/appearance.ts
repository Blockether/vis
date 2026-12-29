import { THEMES } from './themes.generated';

export const MODERN_THEME_PREF = 'modern';

export function appearanceMatches(search: string, branded: boolean) {
  const match = (text: string) => text.toLowerCase().includes(search);
  return !branded && (
    match('Appearance Theme Auto Modern Follows the system Fonts Hanken Grotesk JetBrains Mono Fira Code')
    || THEMES.some((item) => match(item.label))
  );
}
