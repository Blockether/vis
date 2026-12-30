import { currentBrand } from './brand';
import { themeSelection } from './appearance';
import { loadThemePrefSync } from './storage';
import {
  DEFAULT_THEME,
  THEMES,
  type ThemeChoice,
} from './themes.generated';

/** The web standard for the color scheme of the system: browser, desktop shell and mobile webview. */
const DARK_SCHEME = '(prefers-color-scheme: dark)';

/** The variables that the brand theme put on the root: a later paint without them removes them. */
let brandColors: string[] = [];

/** Only automatic choices should react to system changes. */
let automaticPref: string | null = null;

/**
 * Painting a theme is setting ONE attribute.
 *
 * Every palette ships as static CSS (`themes.generated.css`), so there is nothing to fetch, nothing to cache and no
 * per-variable write: `[data-theme='<id>']` already holds the whole palette.
 */
export function applyTheme(theme: ThemeChoice): void {
  const root = document.documentElement;
  if (root.dataset.theme !== theme.id) root.dataset.theme = theme.id;
  // No inline `color-scheme`: the stylesheet block of the palette holds it. The desktop
  // shell reads an inline value as an override and pins the appearance of the app. Then
  // `prefers-color-scheme` stops following the system, and so does the auto theme.

  // A brand theme is its base palette with some variables replaced on the root.
  const brand = currentBrand().theme;
  const colors = brand?.base === theme.id ? (brand.colors ?? {}) : {};
  const palette = new Map(Object.entries(colors).map(([name, value]) => [name.replace('--vis-color-', '--palette-'), value]));
  for (const name of brandColors) if (!palette.has(name)) root.style.removeProperty(name);
  for (const [name, color] of palette) root.style.setProperty(name, color);
  brandColors = [...palette.keys()];

  const chrome = palette.get('--palette-bg') ?? theme.chrome;
  const themeMeta = document.querySelector<HTMLMetaElement>('meta[name="theme-color"]');
  if (themeMeta && themeMeta.content !== chrome) themeMeta.content = chrome;
}

/** A brand fixes the palette. Otherwise resolve the shade within the selected family. */
export function resolveTheme(pref: string): ThemeChoice {
  const brand = currentBrand().theme;
  const selection = themeSelection(pref);
  let id = brand?.base ?? DEFAULT_THEME.id;
  if (!brand && selection) {
    const { family, mode } = selection;
    const shade = mode === 'Auto'
      ? (globalThis.matchMedia?.(DARK_SCHEME).matches ? 'Dark' : 'Light')
      : mode;
    id = family[shade] ?? family.Light;
  }
  const theme = THEMES.find((choice) => choice.id === id) ?? DEFAULT_THEME;
  return brand?.label ? { ...theme, label: brand.label } : theme;
}

export function paintThemePref(pref: string): ThemeChoice {
  const selection = themeSelection(pref);
  automaticPref = selection?.mode === 'Auto' ? pref : null;
  document.documentElement.dataset.style = selection?.family.style === 'modern' && !currentBrand().theme ? 'modern' : 'classic';
  const theme = resolveTheme(pref);
  applyTheme(theme);
  return theme;
}

export function followSystemTheme(): () => void {
  const query = globalThis.matchMedia?.(DARK_SCHEME);
  if (!query) return () => {};
  const repaint = () => {
    if (automaticPref) paintThemePref(automaticPref);
  };
  query.addEventListener?.('change', repaint);
  return () => query.removeEventListener?.('change', repaint);
}

/**
 * Paint the stored palette BEFORE React renders, without asking the bridge.
 *
 * `index.html` stamps `data-theme` from the same mirrored key during parse, so
 * the very first frame is already the right paper; this is the same decision
 * made against the shipped catalog — an id no longer in it resolves to the
 * default, and the browser chrome follows it here.
 */
export function paintStoredTheme(): ThemeChoice {
  return paintThemePref(loadThemePrefSync());
}
