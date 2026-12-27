import type { JsonValue, PresetsEntry, PresetsOptions, PresetsValue, Setting, SettingValue } from '../../lib/wire.generated';

const presetsEntries = (value: JsonValue | undefined): PresetsEntry[] =>
  (Array.isArray(value) ? value : []).flatMap((entry) =>
    entry && typeof entry === 'object' && !Array.isArray(entry)
      && typeof entry.id === 'string' && typeof entry.label === 'string'
      ? [{
          id: entry.id,
          label: entry.label,
          ...(typeof entry.description === 'string' ? { description: entry.description } : {}),
        }]
      : [],
  );

/** The options of a presets row, with a missing or broken part read as empty. */
export function presetsOptions({ editor_options: raw }: Pick<Setting, 'editor_options'>): PresetsOptions {
  return {
    slots: presetsEntries(raw?.slots),
    builtin: presetsEntries(raw?.builtin),
    ...(raw?.is_previewable === true ? { is_previewable: true } : {}),
    ...(typeof raw?.max_custom === 'number' ? { max_custom: raw.max_custom } : {}),
  };
}

/** The value of a presets row, with a missing or broken part read as empty. */
export function presetsValue(value: SettingValue | undefined, options: PresetsOptions): PresetsValue {
  const object = value && typeof value === 'object' && !Array.isArray(value) ? value : {};
  const custom = (Array.isArray(object.custom) ? object.custom : []).flatMap((entry) => {
    if (!entry || typeof entry !== 'object' || Array.isArray(entry) || typeof entry.name !== 'string') return [];
    const raw = entry.slots && typeof entry.slots === 'object' && !Array.isArray(entry.slots) ? entry.slots : {};
    const slots = Object.fromEntries(
      Object.entries(raw).flatMap(([slot, text]) => (typeof text === 'string' ? [[slot, text]] : [])),
    );
    return [{ name: entry.name, slots }];
  });
  const active = typeof object.active === 'string' && object.active ? object.active : (options.builtin[0]?.id ?? '');
  return { active, custom };
}

/** The slot values that a new preset starts with: a built-in preset gives its own id to each slot. */
export function presetSlots(value: PresetsValue, options: PresetsOptions): Record<string, string> {
  const custom = value.custom.find((preset) => preset.name === value.active);
  return Object.fromEntries(
    options.slots.map((slot) => [slot.id, custom ? (custom.slots[slot.id] ?? '') : value.active]),
  );
}
