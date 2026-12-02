import { useSyncExternalStore } from 'react';

/**
 * The one clock of the app. Every view that shows a running time reads it, so all the
 * shown times change together, on the whole wall-clock second, from one timer. The
 * timer runs only while a view listens, and wakes only when the time of a view changes. A shown time can be up to one second behind: the
 * price of one clock for all views.
 */

const SECOND_MS = 1_000;

// Each listener with the step of its view: 1 000 ms, or coarser for a view in minutes.
const listeners = new Map<() => void, number>();
const subscribers = new Map<number, (listener: () => void) => () => void>();
let timer: ReturnType<typeof setTimeout> | undefined;
// The finest step that a listener needs. Above one second, ticks do not move `second` each second.
let finest = Infinity;
// The last whole second. The clock gives this value, not `Date.now()`: each tick
// then adds exactly one step, and a late timer cannot skip or repeat a shown second.
let second = floorTo(Date.now(), SECOND_MS);

function floorTo(ms: number, stepMs: number): number {
  return Math.floor(ms / stepMs) * stepMs;
}

function schedule() {
  if (timer !== undefined) clearTimeout(timer);
  timer = undefined;
  finest = Math.min(...listeners.values());
  if (listeners.size === 0) return;
  // Wake at the next change of the finest view, not each second for views in minutes.
  // A timer that fires early reads the old second, and schedules again for the rest.
  const now = Date.now();
  let wait = Infinity;
  for (const stepMs of new Set(listeners.values())) wait = Math.min(wait, stepMs - (now % stepMs));
  timer = setTimeout(tick, wait);
}

function tick() {
  timer = undefined;
  second = floorTo(Date.now(), SECOND_MS);
  schedule();
  for (const listener of [...listeners.keys()]) listener();
}

function subscriber(stepMs: number): (listener: () => void) => () => void {
  let subscribe = subscribers.get(stepMs);
  if (!subscribe) {
    subscribe = (listener) => {
      listeners.set(listener, stepMs);
      second = floorTo(Date.now(), SECOND_MS);
      schedule();
      return () => {
        listeners.delete(listener);
        schedule();
      };
    };
    subscribers.set(stepMs, subscribe);
  }
  return subscribe;
}

function ignore(): () => void {
  return () => {};
}

/** The time of the clock: the last whole second. */
export function clockNow(): number {
  // Without a tick each second nothing else moves `second`, so a read moves it.
  if (finest > SECOND_MS) second = floorTo(Date.now(), SECOND_MS);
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
  return useSyncExternalStore(active ? subscriber(stepMs) : ignore, read, read);
}
