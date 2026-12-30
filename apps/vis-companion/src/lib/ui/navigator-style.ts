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
