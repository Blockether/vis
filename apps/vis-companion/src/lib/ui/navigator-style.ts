/**
 * THE INNER EDGE OF A PRESSABLE ROW, and the other half of `LIST_EDGE`.
 *
 * A row's pressable half is a HOVER SLAB: it fills the row from the leading edge up to
 * the trailing control cluster, and it PAINTS. Measured on a 390px iPhone, the session
 * row's own facts — the status badge, the timestamp — ended at 340 and the slab ended
 * at 340 too, so on hover the ink sat exactly on the boundary of its own highlight.
 * A slab needs the same air inside its trailing edge that `LIST_EDGE` gives its
 * leading one; the gap BETWEEN the slab and the cluster stays `LIST_TRAIL`'s business.
 */
export const LIST_EDGE_END = 'pr-(--layout-gutter)';

/** Header menus sit centered in the band, with the glyph on the shared edge. */
export const HEADER_TRAIL = `flex shrink-0 items-center gap-(--layout-gap) self-stretch mouse:gap-(--layout-control) ${LIST_EDGE_END}`;

/** Use the same status colors in session rows, group headers, and project headers. */
export function sessionStatusTone(status: string): string {
  switch (status.trim().split(/\s+/, 1)[0]?.toUpperCase()) {
    // One hue per state: a row says its status with a dot alone, so no two may look alike.
    case 'HITL': return 'text-status-input';
    case 'LIVE': return 'text-ok';
    case 'STOPPED': return 'text-err';
    case 'NEW': return 'text-status-new';
    case 'DIRTY': return 'text-status-draft';
    case 'ARCHIVED': return 'text-muted';
    default: return 'text-dialog-hint';
  }
}

// A right-click opens the same menu. Keep the trigger for touch and keyboard focus.
export const CONTEXT_TRIGGER = 'mouse:not-focus-visible:sr-only mouse:not-focus-visible:pointer-events-none';

/** Machine and project headers align their identity and disclosure marks. */
export const LIST_MARK = 'grid size-(--icon-row) shrink-0 place-items-center';

/** A mark a pointer sees only while it is over its header (`group/header`), or focused in it. */
export const HOVER_MARK =
  'mouse:opacity-0 mouse:group-hover/header:opacity-100 mouse:group-focus-within/header:opacity-100';

/** Keep compact project and group counts on one line beside the name. */
export const HEADER_COUNTS =
  'flex shrink-0 items-center justify-end gap-(--layout-xs) whitespace-nowrap face-app type-navigation-badge text-dialog-hint mouse:gap-(--layout-gap)';
