// @vitest-environment jsdom
import { screen } from '@testing-library/react';
import { afterEach, describe, expect, it } from 'vitest';

import { listSession, renderSessionsScreen } from './sessions-screen-harness';

let restore = () => {};
afterEach(() => {
  restore();
});

// Reported: a gateway died mid-turn, and after the restart the sessions it had killed
// looked exactly like sessions the reader had finished with. The engine already knew —
// `db-sweep-orphaned-running-turns!` flips every orphaned turn to `interrupted` — but
// the list row flattened that to `idle`, and the gateway's unread count never moved
// either, so neither the dot nor the NEW badge said anything.
describe('a session whose last turn was cut off', () => {
  // Vis session 32bcc713: a Python timeout also marks an unread turn as STOPPED.
  it.each([
    ['interrupted', { id: 's-stopped', turn_count: 6, answer_count: 3, was_interrupted: true }],
    ['failed', { id: 's-failed', turn_count: 3, answer_count: 2, was_failed: true }],
  ])('marks an unread %s turn as STOPPED', async (outcome, session) => {
    const view = renderSessionsScreen({
      machines: [
        {
          sessions: [
            listSession({
              ...session,
              is_unread: true,
              unread_answers: 1,
            }),
          ],
        },
      ],
    });
    restore = view.restore;

    expect(await screen.findByText('STOPPED')).toBeInTheDocument();
    expect(screen.queryByText('NEW')).not.toBeInTheDocument();
    // A chip beside the title used to repeat the interrupted status.
    if (outcome === 'interrupted') {
      expect(screen.queryByText('stopped')).not.toBeInTheDocument();
    }
  });

  it('leaves a live session alone, whatever its last settled turn did', async () => {
    const view = renderSessionsScreen({
      machines: [
        {
          sessions: [
            listSession({
              id: 's-live',
              turn_count: 6,
              answer_count: 3,
              was_interrupted: true,
              live: true,
              status: 'running',
              current_turn_id: 't-9',
              is_unread: true,
              unread_answers: 1,
            }),
          ],
        },
      ],
    });
    restore = view.restore;

    expect(await screen.findByText('LIVE')).toBeInTheDocument();
    expect(screen.queryByText('STOPPED')).not.toBeInTheDocument();
  });
});
