/**
 * Prepare the session event batch without the Live View frames.
 * Queue, lifecycle and model-control frames pass through unchanged; only adjacent
 * token deltas are coalesced before the screen applies the batch.
 */
import { isLiveViewEvent } from './live-view';
import type { SseEvent } from './types';

export function eventString(event: SseEvent, key: string): string {
  const value = event[key];
  return typeof value === 'string' ? value : '';
}

/** Read a typed content stream's string block id. */
export function eventBlockKey(event: SseEvent): string {
  return typeof event.block_id === 'string' ? event.block_id : '';
}

/** Read a form frame's numeric position as the transcript form key. */
export function eventFormKey(event: SseEvent): string {
  const value = event.form_index;
  return typeof value === 'number' && Number.isFinite(value) ? String(value) : '';
}

export function eventIterationPosition(event: SseEvent): number {
  const value = event.iteration;
  const parsed = typeof value === 'number' ? value : Number(value);
  return Number.isFinite(parsed) ? parsed : 0;
}

function eventOffset(event: SseEvent): number {
  const value = event.offset;
  return typeof value === 'number' && Number.isFinite(value) && value >= 0 ? value : 0;
}

/**
 * One delta frame with the text of `previous` and then `next` on the same block, or
 * `null` when `next` does not start inside the text span that `previous` covers.
 */
export function mergeBlockDeltas(previous: SseEvent, next: SseEvent): SseEvent | null {
  const start = eventOffset(previous);
  const text = eventString(previous, 'text');
  const offset = eventOffset(next);
  if (offset < start || offset > start + text.length) return null;
  return { ...next, offset: start, text: text.slice(0, offset - start) + eventString(next, 'text') };
}

function coalesceContentDeltas(events: SseEvent[]): SseEvent[] {
  const merged: SseEvent[] = [];
  for (const event of events) {
    const previous = merged.at(-1);
    const sameDelta =
      previous?.type === 'content.block.delta' &&
      event.type === 'content.block.delta' &&
      eventString(previous, 'field') === eventString(event, 'field') &&
      eventBlockKey(previous) === eventBlockKey(event) &&
      eventIterationPosition(previous) === eventIterationPosition(event);
    const joined = previous && sameDelta ? mergeBlockDeltas(previous, event) : null;

    if (!joined) {
      merged.push(event);
      continue;
    }

    merged[merged.length - 1] = joined;
  }
  return merged;
}

export function sessionEventBatch(events: SseEvent[]): SseEvent[] {
  return coalesceContentDeltas(events.filter((event) => !isLiveViewEvent(event)));
}
