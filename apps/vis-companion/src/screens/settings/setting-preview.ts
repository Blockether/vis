import type { Toggle, SettingValue } from '../../lib/types';

/** Preview the control only; the gateway still decides provenance, locks and dependent rows. */
export function settingPreview(toggle: Toggle, action: SettingAction, value?: SettingValue): boolean | string | undefined {
  if (toggle.inheritance === 'restrict') return undefined; // A wider scope may decide the effective value.
  if (action === 'toggle' && toggle.type === 'boolean') return !toggle.enabled;
  if (action === 'value' && toggle.type === 'enum' && typeof value === 'string') return value;
}

export type SettingAction = 'toggle' | 'value' | 'inherit';
