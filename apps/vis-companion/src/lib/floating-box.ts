/** Where a popup stands and how big it is, in CSS pixels of the pane it floats in. */
export type Box = { x: number; y: number; w: number; h: number };

/** The pane that a popup floats in: the app frame, never the whole window. */
export type Room = { w: number; h: number };

/** A window never falls below the size that its bar, list and footer need. */
export const MIN_W = 420;
export const MIN_H = 320;
/** A window leaves this much of the pane free on every side. */
const GAP = 8;
/** A fresh window takes most of the pane, but never more than this. */
const OPEN_FILL = 0.78;
const OPEN_MAX_W = 1_040;
const OPEN_MAX_H = 780;

export function canFloat(room: Room) {
  return room.w >= MIN_W + GAP * 2 && room.h >= MIN_H + GAP * 2;
}

/**
 * The window that a fresh popup takes: most of `room`, and never wider or taller than it.
 *
 * `room` is the pane that holds the portal — the session surface on a desk — not
 * `window.innerWidth`: the pane starts beside the session list, so a box measured from the
 * whole window hangs off its right edge.
 */
export function openingBox(room: Room): Box {
  const w = Math.min(OPEN_MAX_W, room.w - GAP * 2, Math.max(MIN_W, Math.round(room.w * OPEN_FILL)));
  const h = Math.min(OPEN_MAX_H, room.h - GAP * 2, Math.max(MIN_H, Math.round(room.h * OPEN_FILL)));
  return {
    x: Math.max(0, Math.round((room.w - w) / 2)),
    y: Math.max(0, Math.round((room.h - h) / 2)),
    w: Math.max(0, w),
    h: Math.max(0, h),
  };
}

/**
 * The same window inside `room`: a drag or a resize that would leave the pane, or a pane that
 * grew smaller under the window, ends at its edge. The footer of the popup stays in view,
 * because the height can never pass the pane's.
 */
export function inside(box: Box, room: Room): Box {
  const w = Math.max(0, Math.min(Math.max(MIN_W, box.w), room.w - GAP));
  const h = Math.max(0, Math.min(Math.max(MIN_H, box.h), room.h - GAP));
  return {
    w,
    h,
    x: Math.min(Math.max(0, box.x), Math.max(0, room.w - w)),
    y: Math.min(Math.max(0, box.y), Math.max(0, room.h - h)),
  };
}
