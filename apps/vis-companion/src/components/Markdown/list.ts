import type { CSSProperties } from 'react';

// The widest number sets the column for the entire list, including lists starting above 1.
export function markerColumn(start: number, items: number) {
  return String(start + Math.max(items - 1, 0)).length + 2 + 'ch';
}

export function listProps(compact = false, start?: number, items = 0) {
  return {
    role: 'list',
    className: `${compact ? 'my-(--layout-sm)' : 'my-(--layout-md)'} markdown-list space-y-(--layout-hairline) mouse:pl-(--layout-xs)`,
    style: start === undefined ? undefined : { '--marker-column': markerColumn(start, items) } as CSSProperties,
  };
}
