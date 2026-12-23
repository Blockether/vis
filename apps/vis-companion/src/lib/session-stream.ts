/**
 * Prepare the session event batch without the Live View frames. Queue, lifecycle,
 * transcript and model-control frames pass through unchanged.
 */
import { isLiveViewEvent } from './live-view';
import type { SseEvent } from './types';

export function eventString(event: SseEvent, key: string): string {
  const value = event[key];
  return typeof value === 'string' ? value : '';
}

export function sessionEventBatch(events: SseEvent[]): SseEvent[] {
  return events.filter((event) => !isLiveViewEvent(event));
}
