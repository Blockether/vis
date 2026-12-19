import { isIosNativeApp } from '../lib/host';

export function sessionBarClass() {
  return `${PANE_BAR} ${isIosNativeApp() ? 'sm:pt-0' : 'mouse:pt-0'}`;
}

const PANE_BAR =
  'flex shrink-0 items-stretch border-b border-edge bg-panel-2 box-content pt-(--layout-safe-top)';
