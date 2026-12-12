// @vitest-environment jsdom
import { act, renderHook } from '@testing-library/react';
import { expect, it } from 'vitest';

import {
  clearDraftMessage,
  draftMessageHasUnsent,
  draftMessageKey,
  holdSending,
  useDraftMessages,
  writeDraftMessage,
} from './draft-messages';

const key = draftMessageKey('http://studio.local:7890', 'abc');

// Regression: Enter cleared the draft that named an untitled row, so the row read
// "Untitled session" until the gateway's title arrived.
it('names the row with the sent message until the POST settles', () => {
  const { result } = renderHook(() => useDraftMessages(true));
  act(() => writeDraftMessage(key, { text: 'fix the login page\nmore' }));

  let release = () => {};
  act(() => {
    release = holdSending(key, 'fix the login page\nmore');
    clearDraftMessage(key);
  });
  expect(result.current[key]?.text).toBe('fix the login page\nmore');
  expect(result.current[key]?.sending).toBe(true);
  // Sent words are not unsent work: no DIRTY mark.
  expect(draftMessageHasUnsent(result.current[key])).toBe(false);

  act(() => release());
  expect(result.current[key]).toBeUndefined();
});
