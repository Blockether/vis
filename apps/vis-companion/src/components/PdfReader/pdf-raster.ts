/**
 * The density a page is rasterised at for a zoom. A zoomed page is drawn again more
 * sharply once the zoom stops, and only in two steps, so a pinch never re-renders it
 * frame by frame.
 */
export function rasterScale(zoom: number): number {
  return zoom > 1.5 ? 4 : 2;
}
