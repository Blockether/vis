import { describe, expect, it } from 'vitest';
import type { HeldTurn } from '../lib/types';
import { visibleAnsweredTurnCount } from '../lib/unread';
import { sessionRow } from '../test-wire';

// Regression, issue #402ce442-abbf-40ae-b0c5-23b248bc4003: an answer that visibly
// finished in the running-turn bubble could still be marked NEW after returning to the list
// because the read mark ignored that bubble while its transcript row was persisting.
describe('session read mark', () => {
  it('counts a visibly settled live answer before its transcript row arrives', () => {
    const session = sessionRow({
      id: 'race',
      live: true,
      current_turn_id: 'running',
      status: 'running',
      turn_count: 2,
      answer_count: 1,
      server_time_ms: 0,
    });
    const persistedTurns = [
      { turn_id: 'previous', status: 'completed', steps: [], revisions: [] },
    ] satisfies HeldTurn[];

    expect(visibleAnsweredTurnCount(session, persistedTurns, 'running')).toBe(1);
    expect(visibleAnsweredTurnCount(session, persistedTurns, 'completed')).toBe(2);
  });
});
