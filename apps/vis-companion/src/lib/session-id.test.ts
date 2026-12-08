import { describe, expect, it } from 'vitest';

import { markSessionId } from './session-id';

// The marker tells the recipient that the ID names a Vis session.
describe('the copied session id', () => {
  it('leads with the vis_session_id marker', () => {
    expect(markSessionId('123e4567-e89b-12d3-a456-426614174000')).toBe(
      'vis_session_id#123e4567-e89b-12d3-a456-426614174000',
    );
  });
});
