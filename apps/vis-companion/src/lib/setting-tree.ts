// Settings rows nest at any depth: a row can hold its own rows in `children`.

import type { SettingGroup } from './types';
import type { Setting, SettingValue } from './wire.generated';

/** Every row and the rows under it, in display order. */
export function flattenSettings(rows: readonly Setting[]): Setting[] {
  return rows.flatMap((row) => [row, ...flattenSettings(row.children ?? [])]);
}

/** Keep model selection independent of the switches in a machine or project catalog. */
export function settingsSections(groups: readonly SettingGroup[]): SettingGroup[] {
  const general = groups.find((group) => group.id === 'general');
  if (!general) return [...groups];
  const rows = general.toggles.filter((row) =>
    !['agent_name', 'council', 'subagents', 'subagent_models'].includes(row.id),
  );
  const sections = groups.map((group) => group === general ? { ...group, toggles: rows } : group);
  const models = flattenSettings(general.toggles).find((row) => row.id === 'subagent_models');
  if (!models) return sections;
  const providers = sections.find((group) => group.id === 'providers');
  if (!providers) return [...sections, { id: 'providers', title: 'Providers', toggles: [models] }];
  if (providers.toggles.some((row) => row.id === models.id)) return sections;
  return sections.map((group) => group === providers ? { ...group, toggles: [...group.toggles, models] } : group);
}

/** Put `updated` in place of the row with its id, at any depth. The rows under it stay. */
export function replaceSetting(rows: readonly Setting[], updated: Setting): Setting[] {
  return rows.map((row) => {
    const children = row.children && replaceSetting(row.children, updated);
    if (row.id === updated.id) return { ...updated, ...(children ? { children } : {}) };
    return children ? { ...row, children } : row;
  });
}

/** Keep the rows that match and the rows above a match. A matching row keeps all its rows. */
export function filterSettings(rows: readonly Setting[], matches: (row: Setting) => boolean): Setting[] {
  return rows.flatMap((row) => {
    if (matches(row)) return [row];
    const children = filterSettings(row.children ?? [], matches);
    return children.length > 0 ? [{ ...row, children }] : [];
  });
}

/** Send a rejected number back to its form. Remove secret values from other errors. */
export function settingWriteMessage(message: string, toggle: Setting, value?: SettingValue): string {
  if (toggle.type === 'number' && typeof value === 'number') throw new Error(message);
  return toggle.editor === 'secret' && typeof value === 'string' && value.trim()
    ? message.split(value).join('•••').split(value.trim()).join('•••')
    : message;
}
