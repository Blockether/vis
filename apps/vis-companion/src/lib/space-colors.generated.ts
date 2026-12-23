// The Space colors of the Companion app. This file is the source: edit it
// by hand, and keep it in step with the Space colors in `contract/schema/gateway.json`.

/** Every token a Space may carry, in the order a picker offers them. */
export const SPACE_COLORS = [
  'slate',
  'blue',
  'green',
  'amber',
  'red',
  'violet',
  'cyan',
  'pink',
] as const;

export type SpaceColor = (typeof SPACE_COLORS)[number];

/** What a Space with nothing said about its colour wears — the gateway's default too. */
export const DEFAULT_SPACE_COLOR: SpaceColor = 'slate';

/** The class that fills each token's swatch; its hue is `--color-space-<token>`. */
export const SPACE_SWATCHES: Readonly<Record<SpaceColor, string>> = {
  slate: 'bg-space-slate',
  blue: 'bg-space-blue',
  green: 'bg-space-green',
  amber: 'bg-space-amber',
  red: 'bg-space-red',
  violet: 'bg-space-violet',
  cyan: 'bg-space-cyan',
  pink: 'bg-space-pink',
};
