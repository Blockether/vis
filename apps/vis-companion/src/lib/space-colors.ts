/**
 * The hues a Space can wear, and the class that fills each one.
 *
 * The palette is CLOSED. The gateway contract (`contract/schema/gateway.json`) names
 * the tokens. `space-colors.generated.ts` lists them with their hues, and the
 * `--color-space-*` block of `themes.generated.css` paints them. A Space carries a TOKEN rather
 * than a colour, so the TUI inks a terminal cell and this app fills a swatch from
 * the same value. Anything else — a newer gateway, a hand-written PATCH that got
 * through — reads as the default, so a band always has a swatch instead of a hole
 * where one belongs.
 */

import {
  DEFAULT_SPACE_COLOR,
  SPACE_COLORS,
  SPACE_SWATCHES,
  type SpaceColor,
} from './space-colors.generated';

export { DEFAULT_SPACE_COLOR, SPACE_COLORS, type SpaceColor };

/** Is this one of the palette's own tokens? */
export function isSpaceColor(value: unknown): value is SpaceColor {
  return typeof value === 'string' && (SPACE_COLORS as readonly string[]).includes(value);
}

/** The token a wire value stands for, as a total function. */
export function spaceColor(value: string | null | undefined): SpaceColor {
  return isSpaceColor(value) ? value : DEFAULT_SPACE_COLOR;
}

/** The class that fills a Space's swatch: its dot, and the rail beside its band. */
export function spaceSwatch(value: string | null | undefined): string {
  return SPACE_SWATCHES[spaceColor(value)];
}
