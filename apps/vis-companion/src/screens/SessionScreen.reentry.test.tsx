// @vitest-environment jsdom
import { describe, expect, it } from 'vitest';
import { screen } from '@testing-library/react';

import { renderSessionScreen, sessionFixture } from './session-screen-harness';
import type { SseEvent } from '../lib/types';

// A reader who returns to a live turn must see its current work on the first paint.
describe('a live session that the reader opens again', () => {
  it('paints the attached step without another stream frame', () => {
    const work = 'A step that ran while the reader was away.';
    const kept: SseEvent = {
      type: 'content.block.delta',
      turn_id: 'gw-1',
      seq: 10,
      iteration: 1,
      block_id: 'gw-1:content:1',
      field: 'markdown',
      text: work,
      offset: 0,
    };
    renderSessionScreen({
      session: sessionFixture({ live: true, status: 'running', current_turn_id: 'gw-1', running_request: 'run the checks' }),
      attachIteration: 1,
      attachFrames: [kept],
      client: { transcript: () => new Promise<never>(() => {}) },
    });
    expect(screen.getByText(work)).toBeInTheDocument();
  });
});
