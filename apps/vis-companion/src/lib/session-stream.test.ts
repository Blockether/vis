import { describe, expect, it } from 'vitest';

import { sessionEventBatch } from './session-stream';
import type { SseEvent } from './types';

function event(type: string, seq: number, kind?: 'live'): SseEvent {
  return { type, seq, ...(kind ? { kind } : {}) } as SseEvent;
}

// Stream-isolation contract, session 3d6dc388-a21c-4005-b498-87c02668cb34: Activity frames
// entered both reducers, making each visual update schedule a redundant running-turn pass.
describe('Activity stream isolation', () => {
  it('keeps live-view frames out of the turn reducer', () => {
    expect(
      sessionEventBatch([
        event('turn.started', 1),
        event('view.patch', 2, 'live'),
        event('content.block.delta', 3),
      ]).map((frame) => frame.type),
    ).toEqual(['turn.started', 'content.block.delta']);
  });

  it('joins the deltas of one stream into one frame from the first offset', () => {
    const first = {
      ...event('content.block.delta', 1),
      iteration: 1,
      block_id: 't:content:1',
      field: 'markdown',
      text: 'a',
      offset: 0,
    };
    const second = { ...first, seq: 2, text: 'b', offset: 1 };

    expect(sessionEventBatch([first, second])).toEqual([{ ...second, text: 'ab', offset: 0 }]);
    // A repeated frame changes nothing.
    expect(sessionEventBatch([first, second, second])).toEqual([{ ...second, text: 'ab', offset: 0 }]);
  });

  it('keeps a delta that starts after a gap as its own frame', () => {
    const first = {
      ...event('content.block.delta', 1),
      iteration: 1,
      block_id: 't:content:1',
      field: 'markdown',
      text: 'a',
      offset: 0,
    };
    const later = { ...first, seq: 2, text: 'z', offset: 5 };

    expect(sessionEventBatch([first, later])).toEqual([first, later]);
  });
});
