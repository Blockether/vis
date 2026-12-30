import { themeProperties, type ThemeProperty } from './theme.generated';

export { globalProperties, semanticProperties, type GlobalProperty, type SemanticProperty } from './theme.generated';

export type ThemeRole = ThemeProperty extends `--${infer Role}` ? Role : never;

/** A live CSS reference. For optional overrides, supply a shared role as the fallback. */
export function theme(role: ThemeRole, fallback?: ThemeRole): string {
  return fallback ? `var(--${role}, var(--${fallback}))` : `var(--${role})`;
}

/** The transport key stays stable for independently installed frames. */
export const themeBindings = themeProperties.map(name => ({
  name,
  key: name.replace(/^--palette-/, '--color-').replace(/^--/, '--vis-'),
}));
