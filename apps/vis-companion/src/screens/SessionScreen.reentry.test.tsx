// @vitest-environment jsdom
import { describe, expect, it } from 'vitest';
import { screen } from '@testing-library/react';

import { renderSessionScreen, sessionFixture, turnStep } from './session-screen-harness';

// A reader who returns to a live turn must see its current work on the first paint.
describe('a live session that the reader opens again', () => {
  it('paints the attached step without another stream frame', () => {
    const work = 'A step that ran while the reader was away.';
    renderSessionScreen({
      session: sessionFixture({ live: true, status: 'running', current_turn_id: 'gw-1', running_request: 'run the checks' }),
      attachSteps: [turnStep('gw-1', 1, { assistant_prose: work })],
      client: { transcript: () => new Promise<never>(() => {}) },
    });
    expect(screen.getByText(work)).toBeInTheDocument();
  });
});
