import { onTestFinished, vi } from 'vitest';

/**
 * End each wait of this test at once: the clock jumps to the next timer.
 * `findBy*` and `waitFor` work as with the real clock.
 */
export function skipWaits(): void {
  vi.useFakeTimers().setTimerTickMode('nextTimerAsync');
  onTestFinished(() => {
    vi.useRealTimers();
  });
}
