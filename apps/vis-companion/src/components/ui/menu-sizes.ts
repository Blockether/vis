/**
 * The widths an anchored panel comes in, each paired with the class that paints
 * it. An anchored popover is PLACED from its own width before it has ever been
 * measured, so the number and the class have to travel together or they drift — and
 * a drifted pair is a menu that right-aligns to nothing. The class clamps itself to
 * the screen — `24px` is twice the margin the placement keeps — because a phone is
 * narrower than the browse panel is wide.
 */
export const PANEL_SIZES = {
  /** A list of verbs. */
  menu: { width: 320, className: 'w-[min(20rem,calc(100vw-24px))]' },
  /** A list of folders, which need room for a name and a hint on one line. */
  browse: { width: 384, className: 'w-[min(24rem,calc(100vw-24px))]' },
  /** Rows with a time, a title and a jump control. */
  rows: { width: 480, className: 'w-[min(30rem,calc(100vw-24px))]' },
} as const;

/** The width in px the panel paints where the screen has room for it. */
export const MENU_WIDTH = PANEL_SIZES.menu.width;

/** Session and project context menus share the same spacing. */
export const COMPACT_MENU = {
  width: 216,
  item: '[&_svg]:size-(--vis-icon-row)',
  separator: 'mx-(--layout-sm) border-edge',
} as const;
