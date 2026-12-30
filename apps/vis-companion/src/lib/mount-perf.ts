import { createElement } from 'react';
import { PerfOverlay } from '@/components/PerfOverlay/PerfOverlay';
import { createRoot } from 'react-dom/client';

/**
 * Mount the overlay in its own root, outside the app's tree and layout. Its dot sits just
 * after the VIS wordmark, or at the middle of the right edge while the app bar is away.
 */
export function mountPerfOverlay(): void {
  if (document.getElementById('vis-perf')) return;
  const host = document.createElement('div');
  host.id = 'vis-perf';
  host.className =
    'pointer-events-none fixed inset-0 z-[2147483000] flex items-center justify-end pb-(--layout-safe-bottom-plus-sm) pl-(--layout-safe-left-plus-sm) pr-(--layout-safe-right-plus-sm) pt-(--layout-safe-top-plus-sm)';
  document.body.append(host);
  createRoot(host).render(createElement(PerfOverlay));
}
