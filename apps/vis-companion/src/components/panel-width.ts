import type { LiveView as LiveViewModel } from '../lib/live-view';

/**
 * The side panel width in CSS pixels, and the step of one arrow key. A new panel
 * takes `share` of the window between `fitMin` and `fitMax`, so a review toolbar fits on one row.
 */
export const LIVE_PANEL_WIDTH = { min: 280, max: 1200, step: 16, share: 0.42, fitMin: 360, fitMax: 560 } as const;

/** The extension that owns `view`. A view without an owner stands under `session`. */
export function liveViewOwner(view: LiveViewModel): string {
  return view.extension ?? 'session';
}

/** The width of a panel that the person has not resized, for a window `windowWidth` wide. */
export function initialPanelWidth(windowWidth: number): number {
  const { share, fitMin, fitMax } = LIVE_PANEL_WIDTH;
  return Math.round(Math.min(fitMax, Math.max(fitMin, windowWidth * share)));
}
