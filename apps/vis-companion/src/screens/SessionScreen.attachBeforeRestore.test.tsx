// A file attached from Council after the screen opened, but before it restored its draft.
// @vitest-environment jsdom
import { act, cleanup, fireEvent, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';

const gate = vi.hoisted(() => {
  let open = () => {};
  const restored = new Promise<void>((resolve) => { open = resolve; });
  return { restored, open: () => open() };
});
vi.mock('../lib/draft-messages', async (original) => {
  const real = await original<typeof import('../lib/draft-messages')>();
  return { ...real, readDraftMessage: async (key: string) => { await gate.restored; return real.readDraftMessage(key); } };
});

import { addToDraft, clearDraftMessage, draftMessageKey } from '../lib/draft-messages';
import { renderSessionScreen, subscriptionHub } from './session-screen-harness';

const key = draftMessageKey('http://gateway.example.com', 's1');

afterEach(() => { cleanup(); clearDraftMessage(key); });

it('keeps both the attached file and a file picked before the draft was restored', async () => {
  renderSessionScreen({
    client: { stageTurnAttachment: vi.fn(), discardDraftUpload: vi.fn() },
    subscriptions: subscriptionHub(),
  });
  const base64 = 'data:text/markdown;base64,NDI=';
  expect(await addToDraft(key, {
    id: 'shared', filename: 'activations.md', media_type: 'text/markdown', base64, previewUrl: base64, size: 2,
    origin: { author: 'Bob', delivery: 'note', version: 1 },
  }, 5)).toBe('added');
  fireEvent.change(screen.getByLabelText('Choose attachment files'), {
    target: { files: [new File(['own'], 'own.md', { type: 'text/markdown' })] },
  });
  await screen.findByRole('button', { name: 'Remove own.md' });
  expect(screen.queryByRole('button', { name: 'Remove activations.md' })).toBeNull();
  await act(async () => { gate.open(); });
  await screen.findByRole('button', { name: 'Remove activations.md' });
  expect(screen.getByRole('button', { name: 'Remove own.md' })).toBeInTheDocument();
});
