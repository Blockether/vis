import { optionalNumber, optionalText, record } from './unchecked';

type Bounds = { x: number; y: number; width: number; height: number };
export type ParentAction = 'preview' | 'select';
export type Selection = { target?: string; parent?: boolean; label: string; path: string; rect?: Bounds; pin?: number };
export type PickerPosition = { kind: 'position'; path: string; rect: Bounds | null };
export type PagePin = { index: number; path: string; rect?: Bounds };
export type Picker = {
  active: boolean;
  review?: boolean;
  multiple?: boolean;
  pins?: PagePin[];
  parentAction?: ParentAction;
  currentPin?: number;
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
  const target = optionalText(data?.target)?.slice(0, 80);
  if (target) result.target = target;
  if (typeof data?.parent === 'boolean') result.parent = data.parent;
  const index = optionalNumber(data?.pin);
  if (index !== undefined && Number.isSafeInteger(index) && index > 0) result.pin = index;
  const rect = readBounds(data?.rect);
  if (rect) result.rect = rect;
  return result;
}

export function readBounds(input: unknown): Bounds | undefined {
  const box = record<Bounds>(input);
  const x = optionalNumber(box?.x);
  const y = optionalNumber(box?.y);
  const width = optionalNumber(box?.width);
  const height = optionalNumber(box?.height);
  if (x != null && y != null && width != null && height != null && width >= 0 && height >= 0) {
    return { x, y, width, height };
  }
}
