import type { CSSProperties } from 'react';
import { EDGE_MARGIN, type MenuPosition } from '../../lib/anchored-menu';

/** The space for a field and its action beside the trigger. */
const MIN_KEYBOARD_ROOM = 80;

export function popoverPosition(at: MenuPosition | null, keyboardInset: number, viewportHeight: number) {
  // The portal stays still when the iOS keyboard moves the shell.
  // Lift the panel above the keys when there is too little space near its trigger.
  const place = at ?? { left: EDGE_MARGIN, top: EDGE_MARGIN };
  const keyboardEdge = viewportHeight - keyboardInset - EDGE_MARGIN;
  const top = keyboardInset > 0 && place.top !== undefined && keyboardEdge - place.top < MIN_KEYBOARD_ROOM
    ? undefined
    : place.top;
  const bottom = keyboardInset > 0 && top === undefined
    ? Math.max(place.bottom ?? 0, keyboardInset + EDGE_MARGIN)
    : place.bottom;
  return {
    '--menu-keyboard': `${keyboardInset}px`,
    '--menu-left': `${place.left}px`,
    // A framed panel takes the width of its field.
    '--menu-width': place.width === undefined ? undefined : `${place.width}px`,
    // Pin the vertical edge nearest the trigger and cap the height to fit.
    '--menu-top': top === undefined ? undefined : `${top}px`,
    '--menu-bottom': bottom === undefined ? undefined : `${bottom}px`,
    '--menu-max-height': place.maxHeight === undefined ? undefined : `${place.maxHeight}px`,
  } as CSSProperties;
}
