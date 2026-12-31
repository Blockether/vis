import { optionalNumber, optionalText, record } from './unchecked';

export const styleFields = [
  'width', 'height', 'paddingTop', 'paddingRight', 'paddingBottom', 'paddingLeft',
  'borderWidth', 'borderColor', 'borderRadius',
  'color', 'backgroundColor', 'fontSize', 'fontWeight',
] as const;
type Styles = Record<typeof styleFields[number], string>;
type Bounds = { x: number; y: number; width: number; height: number };
export type Selection = { label: string; path: string; rect?: Bounds; styles?: Styles; pin?: number };
export type PagePin = { index: number; path: string; rect?: Bounds; changes?: Partial<Styles> };
export type Picker = {
  active: boolean;
  review?: boolean;
  multiple?: boolean;
  pins?: PagePin[];
  theme?: { accent: string; surface: string; ink: string; font: string };
};

export function pickerTheme() {
  const values = getComputedStyle(document.documentElement);
  const token = (name: string) => values.getPropertyValue(name).trim();
  return {
    accent: token('--palette-link-fg'), surface: token('--palette-surface'),
    ink: token('--palette-fg'), font: token('--font-app'),
  };
}

// A cooperating frame can describe a target. It cannot provide a URL, a comment or an action.
export function readSelection(input: unknown): Selection | undefined {
  const data = record<Selection>(input);
  const label = optionalText(data?.label)?.slice(0, 80);
  const path = optionalText(data?.path)?.slice(0, 320);
  if (!label || !path) return;
  const result: Selection = { label, path };
  const index = optionalNumber(data?.pin);
  if (index !== undefined && Number.isSafeInteger(index) && index > 0) result.pin = index;
  const box = record<Bounds>(data?.rect);
  const x = optionalNumber(box?.x);
  const y = optionalNumber(box?.y);
  const width = optionalNumber(box?.width);
  const height = optionalNumber(box?.height);
  if (x != null && y != null && width != null && height != null && width >= 0 && height >= 0) {
    result.rect = { x, y, width, height };
  }
  const styles = record<Styles>(data?.styles);
  if (styles && styleFields.every(key => typeof styles[key] === 'string' && styles[key].length <= 128)) {
    result.styles = Object.fromEntries(styleFields.map(key => [key, styles[key]])) as Styles;
  }
  return result;
}
