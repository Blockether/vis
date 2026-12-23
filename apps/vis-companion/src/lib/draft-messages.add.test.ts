// A file added from outside the composer joins the draft of one session.
import { afterEach, beforeEach, expect, it, vi } from 'vitest';

const saved = vi.hoisted(() => new Map<string, string>());
vi.mock('@capacitor/preferences', () => ({
  Preferences: {
    get: async ({ key }: { key: string }) => ({ value: saved.get(key) ?? null }),
    set: async ({ key, value }: { key: string; value: string }) => { saved.set(key, value); },
    remove: async ({ key }: { key: string }) => { saved.delete(key); },
  },
}));

import type { PendingAttachment } from './attachments';
import {
  addToDraft, clearDraftMessage, draftMessageKey, flushDraftMessages, holdLiveDraft, peekDraftMessage, writeDraftMessage,
} from './draft-messages';

const key = draftMessageKey('http://studio.local:7890', 'report');
const other = draftMessageKey('http://studio.local:7890', 'plans');

function file(id: string, version = 1, media_type = 'text/markdown'): PendingAttachment {
  const base64 = `data:${media_type};base64,NDI=`;
  return {
    id, filename: `${id}.md`, media_type, base64, previewUrl: base64, size: 2,
    origin: { author: 'Bob', delivery: 'note', version },
  };
}

beforeEach(() => { clearDraftMessage(key); clearDraftMessage(other); });
afterEach(() => { vi.resetModules(); });

it('keeps the text and files of the chosen draft and touches no other session', async () => {
  const own = { ...file('own'), origin: undefined };
  writeDraftMessage(key, { text: 'Compare this', attachments: [own] });
  expect(await addToDraft(key, file('shared'), 5)).toBe('added');
  const draft = peekDraftMessage(key);
  expect(draft.text).toBe('Compare this');
  expect(draft.attachments.map(({ id }) => id)).toEqual(['own', 'shared']);
  expect(peekDraftMessage(other).attachments).toEqual([]);
});

it('adds one version once and a newer version beside it', async () => {
  expect(await addToDraft(key, file('first'), 5)).toBe('added');
  expect(await addToDraft(key, file('again'), 5)).toBe('present');
  expect(await addToDraft(key, file('newer', 2), 5)).toBe('added');
  expect(peekDraftMessage(key).attachments.map(({ id }) => id)).toEqual(['first', 'newer']);
});

it('leaves a full draft unchanged', async () => {
  await addToDraft(key, file('first'), 1);
  expect(await addToDraft(key, file('second', 2), 1)).toBe('full');
  expect(peekDraftMessage(key).attachments).toHaveLength(1);
});

it('gives the file to an open composer, which owns its draft', async () => {
  const held: PendingAttachment[] = [];
  const release = holdLiveDraft(key, { attachments: () => held, add: added => held.push(added) });
  expect(await addToDraft(key, file('live'), 5)).toBe('added');
  expect(await addToDraft(key, file('live again'), 5)).toBe('present');
  expect(held.map(({ id }) => id)).toEqual(['live']);
  expect(peekDraftMessage(key).attachments).toEqual([]);
  release();
  await addToDraft(key, file('closed'), 5);
  expect(peekDraftMessage(key).attachments.map(({ id }) => id)).toEqual(['closed']);
});

it('restores the author and version after a restart', async () => {
  await addToDraft(key, file('shared', 3), 5);
  await flushDraftMessages();
  vi.resetModules();
  const fresh = await import('./draft-messages');
  const [restored] = (await fresh.readDraftMessage(key)).attachments;
  expect(restored.origin).toEqual({ author: 'Bob', delivery: 'note', version: 3 });
});
