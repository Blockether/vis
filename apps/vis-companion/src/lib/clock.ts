import { useSyncExternalStore } from 'react';

/**
 * The one clock of the app. Every view that shows a running time reads it, so all the
 * shown times change together, on the whole wall-clock second, from one timer. The
 * timer runs only while a view listens. A shown time can be up to one second behind: the
 * price of one clock for all views.
 */

const SECOND_MS = 1_000;

const listeners = new Set<() => void>();
let timer: ReturnType<typeof setTimeout> | undefined;
// The last whole second. The clock gives this value, not `Date.now()`: each tick
// then adds exactly one second, and a late timer cannot skip or repeat a shown second.
let second = floorTo(Date.now(), SECOND_MS);

function floorTo(ms: number, stepMs: number): number {
  return Math.floor(ms / stepMs) * stepMs;
}

function schedule() {
  // A timer that fires early reads the old second, and schedules again for the rest.
  timer = setTimeout(tick, SECOND_MS - (Date.now() % SECOND_MS));
}

function tick() {
  second = floorTo(Date.now(), SECOND_MS);
  schedule();
  for (const listener of listeners) listener();
}

function subscribe(listener: () => void): () => void {
  listeners.add(listener);
  if (timer === undefined) {
    second = floorTo(Date.now(), SECOND_MS);
    schedule();
  }
  return () => {
    listeners.delete(listener);
    if (listeners.size > 0 || timer === undefined) return;
    clearTimeout(timer);
    timer = undefined;
  };
}

function ignore(): () => void {
  return () => {};
}

/** The time of the clock: the last whole second. */
export function clockNow(): number {
  // Without a timer nothing moves `second`, so a read moves it.
  if (timer === undefined) second = floorTo(Date.now(), SECOND_MS);
  return second;
}

/** How many timers the clock runs: 0 or 1. For tests. */
export function clockTimers(): number {
  return timer === undefined ? 0 : 1;
}

/**
 * The time of the shared clock, rounded down to `stepMs`. While `active`, the view renders
 * again when this value changes: once a second, or once a minute for `stepMs` 60 000.
 * While not `active`, it reads the time when it renders, but the clock does not make it render.
 */
export function useClock(active = true, stepMs = SECOND_MS): number {
  const read = () => floorTo(clockNow(), stepMs);
  return useSyncExternalStore(active ? subscribe : ignore, read, read);
}
