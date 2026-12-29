/** What the readers of the event stream share. */
import { TURN_TERMINAL_EVENTS } from './gateway-vocabulary.generated';
import { isLiveViewEvent } from './live-view';
import type { EventOf, SseEvent } from './types';

/** The frame that ends a turn. */
export type TurnEndEvent = EventOf<(typeof TURN_TERMINAL_EVENTS)[number]>;

const TURN_ENDS: ReadonlySet<string> = new Set(TURN_TERMINAL_EVENTS);

export function isTurnEnd(event: SseEvent): event is TurnEndEvent {
  return TURN_ENDS.has(event.type);
}

/** The turn that a frame names, or '' when it names none. */
export function eventTurnId(event: SseEvent): string {
  return ('turn_id' in event && event.turn_id) || '';
}

/**
 * Prepare the session event batch without the Live View frames. Queue, lifecycle,
 * transcript and model-control frames pass through unchanged.
 */
export function sessionEventBatch(events: SseEvent[]): SseEvent[] {
  return events.filter((event) => !isLiveViewEvent(event));
}
