import type { ThemeProperty } from './theme.generated';

export type ThemeRole = ThemeProperty extends `--vis-${infer Role}` ? Role : never;

/** A live CSS reference. For optional overrides, supply a shared role as the fallback. */
export function theme(role: ThemeRole, fallback?: ThemeRole): string {
  return fallback ? `var(--vis-${role}, var(--vis-${fallback}))` : `var(--vis-${role})`;
}
