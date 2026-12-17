import { describe, expect, it } from 'vitest';

import { copiedSessionId } from './session-id';

describe('the copied session id', () => {
  it('is the bare UUID', () => {
    expect(copiedSessionId(' 123e4567-e89b-12d3-a456-426614174000 ')).toBe(
      '123e4567-e89b-12d3-a456-426614174000',
    );
    expect(copiedSessionId(null)).toBe('');
  });
});
