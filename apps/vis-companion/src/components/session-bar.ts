import { isIosNativeApp } from '../lib/host';

export function sessionBarClass() {
  return `${PANE_BAR} ${isIosNativeApp() ? 'sm:pt-0' : 'mouse:pt-0'}`;
}

const PANE_BAR =
  'flex shrink-0 items-stretch border-b border-edge bg-panel-2 box-content pt-(--layout-safe-top)';

/** The controls at both ends of the band stand over the edges of the reading column (`.transcript-column`). */
export const BAND_START = 'pl-(--layout-safe-left-wide) sm:pl-(--layout-safe-left-xxl)';
export const BAND_END = 'pr-(--layout-safe-right-wide) sm:pr-(--layout-safe-right-xxl)';
