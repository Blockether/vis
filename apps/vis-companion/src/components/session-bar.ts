import { isIosNativeApp } from '../lib/host';

export function sessionBarClass() {
  return `${PANE_BAR} ${isIosNativeApp() ? 'sm:pt-0' : 'mouse:pt-0'}`;
}

const PANE_BAR =
  'flex shrink-0 items-stretch border-b border-edge bg-panel-2 box-content pt-(--layout-safe-top)';

export const workspaceTabClass =
  'touch-pan-x select-none picker-height pl-(--layout-compact) pr-(--layout-xs) gap-(--layout-xs) face-app rhythm-tab';
