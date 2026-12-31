import { styleFields, type Selection } from '@/lib/browser-annotations';

type Styles = NonNullable<Selection['styles']>;
export type StyleKey = keyof Styles;
export type Changes = Partial<Styles>;

export const fields = styleFields;
export const isColor = (key: StyleKey) => key === 'color' || key === 'backgroundColor' || key === 'borderColor';
export const cssName = (key: StyleKey) => key.replace(/[A-Z]/g, letter => '-' + letter.toLowerCase());

export function label(key: StyleKey) {
  if (key === 'color') return 'Text color';
  const words = cssName(key).replaceAll('-', ' ');
  return words[0].toUpperCase() + words.slice(1);
}

export function pixels(value: string) {
  return /^\d*\.?\d+px$/.test(value) ? parseFloat(value) : 0;
}

// The isolated picker previews only literal values. Keep other CSS out of the draft.
function valid(key: StyleKey, value: string) {
  if (key === 'fontWeight') return /^\d{1,4}$/.test(value) && Number(value) > 0 && Number(value) <= 1000;
  if (isColor(key)) return /^(?:#[a-f\d]{3,8}|rgba?\([\d.,% /]+\)|transparent)$/i.test(value) &&
    (typeof CSS === 'undefined' || !CSS.supports || CSS.supports('color', value));
  return /^(?:\d{1,5}(?:\.\d+)?|\.\d+)px$/.test(value);
}

// Keep page values as text. Only a reviewed difference goes into a draft.
export function review(original: Styles, edits: Changes) {
  const changes: Changes = {};
  const invalid = new Set<StyleKey>();
  for (const key of fields) {
    const raw = edits[key]?.trim();
    if (!raw) continue;
    const value = !isColor(key) && key !== 'fontWeight' && /^\d*\.?\d+$/.test(raw) ? raw + 'px' : raw;
    if (value === original[key]) continue;
    if (!valid(key, value)) invalid.add(key);
    else changes[key] = value;
  }
  return { changes, invalid };
}

// The Vis color picker accepts opaque hex colors. Other CSS colors stay editable as text.
export function hex(value: string) {
  if (/^#[0-9a-f]{6}$/i.test(value)) return value;
  const match = /^rgb\((\d{1,3}),\s*(\d{1,3}),\s*(\d{1,3})\)$/.exec(value);
  if (!match || match.slice(1).some(part => Number(part) > 255)) return;
  return '#' + match.slice(1).map(part => Number(part).toString(16).padStart(2, '0')).join('');
}
