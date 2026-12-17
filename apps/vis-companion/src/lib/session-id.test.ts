import { describe, expect, it } from 'vitest';

import { copiedSessionId } from './session-id';

describe('the copied session id', () => {
  it('leads with the vis_session_id marker', () => {
    expect(copiedSessionId(' 123e4567-e89b-12d3-a456-426614174000 ')).toBe(
      'vis_session_id#123e4567-e89b-12d3-a456-426614174000',
    );
    expect(copiedSessionId(null)).toBe('');
    expect(copiedSessionId(' ')).toBe('');
  });
});
