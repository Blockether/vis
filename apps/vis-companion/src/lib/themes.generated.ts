/* Edit the Companion theme catalog by hand. */

export interface ThemeChoice {
  readonly id: string;
  readonly label: string;
  readonly mode: 'light' | 'dark';
  /** This palette's `--vis-color-bg`, for the browser chrome's `theme-color` meta. */
  readonly chrome: string;
}

/** Painted before any stored preference is read, and the fallback for an unknown id. */
export const DEFAULT_THEME: ThemeChoice = { id: 'blockether-light', label: 'Blockether Light', mode: 'light', chrome: '#faf3eb' };

/** Includes bases for gateway brands. Application offers the families in appearance.ts. */
export const BRAND_THEMES: readonly ThemeChoice[] = [
  DEFAULT_THEME,
  { id: 'blockether-dark', label: 'Blockether Dark', mode: 'dark', chrome: '#0f1117' },
  { id: 'high-contrast-dark', label: 'High Contrast Dark', mode: 'dark', chrome: '#000000' },
  { id: 'paper', label: 'E-Ink', mode: 'light', chrome: '#ffffff' },
  { id: 'solarized-dark', label: 'Solarized Dark', mode: 'dark', chrome: '#002b36' },
  { id: 'solarized-light', label: 'Solarized Light', mode: 'light', chrome: '#fdf6e3' },
  { id: 'tokyonight-day', label: 'Tokyo Day', mode: 'light', chrome: '#faf9f7' },
  { id: 'tokyonight-moon', label: 'Tokyo Moon', mode: 'dark', chrome: '#222436' },
  { id: 'tokyonight-night', label: 'Tokyo Night', mode: 'dark', chrome: '#1a1b26' },
  { id: 'tokyonight-storm', label: 'Tokyo Storm', mode: 'dark', chrome: '#24283b' },
  { id: 'vis-dark', label: 'Vis Dark', mode: 'dark', chrome: '#0c0e12' },
  { id: 'vis-light', label: 'Vis Light', mode: 'light', chrome: '#ffffff' },
];

export const THEMES: readonly ThemeChoice[] = [
  ...BRAND_THEMES,
  { id: 'paper-dark', label: 'E-Ink Dark', mode: 'dark', chrome: '#202020' },
  { id: 'high-contrast-light', label: 'High Contrast Light', mode: 'light', chrome: '#ffffff' },
  { id: 'modern-light', label: 'Modern Light', mode: 'light', chrome: '#ffffff' },
  { id: 'modern-dark', label: 'Modern Dark', mode: 'dark', chrome: '#212121' },
];

/** The preference that follows the color scheme of the system. It names no palette. */
export const AUTO_THEME_PREF = 'auto';

/** The palette that `AUTO_THEME_PREF` paints for each color scheme of the system. */
export const AUTO_THEMES: Readonly<Record<ThemeChoice['mode'], ThemeChoice>> = {
  light: { id: 'blockether-light', label: 'Blockether Light', mode: 'light', chrome: '#faf3eb' },
  dark: { id: 'blockether-dark', label: 'Blockether Dark', mode: 'dark', chrome: '#0f1117' },
};
