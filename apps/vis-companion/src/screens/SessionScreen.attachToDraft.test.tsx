// A file attached from Council while the session is open.
// @vitest-environment jsdom
import { act, cleanup, screen, waitFor } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';

import type { PendingAttachment } from '../lib/attachments';
import { addToDraft, clearDraftMessage, draftMessageKey, peekDraftMessage, writeDraftMessage } from '../lib/draft-messages';
import { renderSessionScreen, subscriptionHub } from './session-screen-harness';

const key = draftMessageKey('http://gateway.example.com', 's1');

afterEach(() => { cleanup(); clearDraftMessage(key); });

it('shows the file in the open composer, keeps the typed text and sends nothing', async () => {
  const submitTurn = vi.fn();
  writeDraftMessage(key, { text: 'Compare with last week' });
  renderSessionScreen({
    client: { submitTurn, stageTurnAttachment: vi.fn(), discardDraftUpload: vi.fn() },
    subscriptions: subscriptionHub(),
  });
  const base64 = 'data:text/markdown;base64,NDI=';
  const file: PendingAttachment = {
    id: 'shared', filename: 'activations.md', media_type: 'text/markdown', base64, previewUrl: base64, size: 2,
    origin: { author: 'Bob', delivery: 'note', version: 1 },
  };
  await waitFor(() => expect(document.body).toHaveTextContent('Compare with last week'));
  await act(async () => { expect(await addToDraft(key, file, 5)).toBe('added'); });
  expect((await screen.findAllByText(/activations\.md/)).length).toBeGreaterThan(0);
  await act(async () => { expect(await addToDraft(key, { ...file, id: 'again' }, 5)).toBe('present'); });
  await waitFor(() => expect(peekDraftMessage(key).attachments).toEqual([
    expect.objectContaining({ id: 'shared', origin: file.origin }),
  ]));
  expect(peekDraftMessage(key).text).toContain('Compare with last week');
  expect(submitTurn).not.toHaveBeenCalled();
});
