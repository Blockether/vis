// Settings rows nest at any depth: a row can hold its own rows in `children`.

import type { SettingValue, Toggle } from './types';

/** Every row and the rows under it, in display order. */
export function flattenSettings(rows: readonly Toggle[]): Toggle[] {
  return rows.flatMap((row) => [row, ...flattenSettings(row.children ?? [])]);
}

/** Put `updated` in place of the row with its id, at any depth. The rows under it stay. */
export function replaceSetting(rows: readonly Toggle[], updated: Toggle): Toggle[] {
  return rows.map((row) => {
    const children = row.children && replaceSetting(row.children, updated);
    if (row.id === updated.id) return { ...updated, ...(children ? { children } : {}) };
    return children ? { ...row, children } : row;
  });
}

/** Keep the rows that match and the rows above a match. A matching row keeps all its rows. */
export function filterSettings(rows: readonly Toggle[], matches: (row: Toggle) => boolean): Toggle[] {
  return rows.flatMap((row) => {
    if (matches(row)) return [row];
    const children = filterSettings(row.children ?? [], matches);
    return children.length > 0 ? [{ ...row, children }] : [];
  });
}

/** Send a rejected number back to its form. Remove secret values from other errors. */
export function settingWriteMessage(message: string, toggle: Toggle, value?: SettingValue): string {
  if (toggle.type === 'number' && typeof value === 'number') throw new Error(message);
  return toggle.editor === 'secret' && typeof value === 'string' && value.trim()
    ? message.split(value).join('•••').split(value.trim()).join('•••')
    : message;
}
