/**
 * A touch drag that jsdom can actually carry.
 *
 * jsdom implements `TouchEvent` but not `Touch`, so `fireEvent.touchStart(el, {
 * touches: [...] })` cannot describe a finger at all — the init dictionary
 * refuses a plain object, and an event built without one arrives with an empty
 * `TouchList`. These helpers dispatch the same events carrying the only two
 * things a gesture reads: how many fingers are down, and where the first one
 * is.
 */

/** A finger, in client coordinates. */
export interface TouchPoint {
  readonly x: number;
  readonly y: number;
}

export type TouchPhase = 'touchstart' | 'touchmove' | 'touchend' | 'touchcancel';

/**
 * Dispatch one touch event on `element` with `fingers` down. Answers the event, so a
 * test can also ask what the gesture under it was allowed to do. `timeStamp`, in ms,
 * is when the finger was there, for a gesture that reads the finger's speed. It
 * defaults to `performance.now()`, the clock a browser stamps events with; jsdom
 * stamps the wall clock instead, which fake timers do not hold still.
 */
export function fireTouch(
  element: Element,
  type: TouchPhase,
  fingers: TouchPoint[],
  timeStamp?: number,
): Event {
  const event = new Event(type, { bubbles: true, cancelable: true });
  const touches = fingers.map((finger) => ({ clientX: finger.x, clientY: finger.y }));
  Object.defineProperty(event, 'touches', { value: touches });
  Object.defineProperty(event, 'changedTouches', { value: touches });
  Object.defineProperty(event, 'timeStamp', { value: timeStamp ?? performance.now() });
  element.dispatchEvent(event);
  return event;
}

/**
 * A whole gesture: land at `from`, travel through `through`, and leave. A drag
 * that ends in `cancel` is the one the browser took away mid-flight, which is
 * never a release.
 */
export function drag(
  element: Element,
  from: TouchPoint,
  through: TouchPoint[],
  ending: 'lift' | 'cancel' = 'lift',
): void {
  fireTouch(element, 'touchstart', [from]);
  for (const at of through) fireTouch(element, 'touchmove', [at]);
  fireTouch(element, ending === 'lift' ? 'touchend' : 'touchcancel', []);
}
