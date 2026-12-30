import type { ToggleScope } from '@/lib/wire.generated';

/** The settings dialog name of a scope: global settings are Machine settings. */
export function scopeTitle(scope: ToggleScope): string {
  return scope === 'global' ? 'Machine' : `${scope.charAt(0).toUpperCase()}${scope.slice(1)}`;
}
