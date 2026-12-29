import { afterEach, beforeEach, expect, it, vi } from 'vitest';

const drafts = vi.hoisted(() => ({
  addToDraft: vi.fn(), flushDraftMessages: vi.fn(),
  draftMessageKey: (base: string, sid: string) => `${base}|${sid}`,
}));
const storage = vi.hoisted(() => ({ loadConnections: vi.fn(), upsertConnection: vi.fn() }));
const capabilities = vi.hoisted(() => vi.fn());
vi.mock('./draft-messages', () => drafts);
vi.mock('./storage', () => storage);
vi.mock('./attachments', () => ({ attachmentLimits: (feature: unknown) => feature ?? null }));
vi.mock('./gateway', () => {
  const normalizeBase = (url: string) => url.replace(/\/+$/, '');
  return {
    normalizeBase,
    GatewayClient: class {
      base: string;
      capabilities = capabilities;
      constructor(conn: { url: string }) { this.base = normalizeBase(conn.url); }
    },
  };
});
import type { PendingAttachment } from './attachments';
import { attachToSession, loadSigner, openPeopleSettings, openSessions } from './identity-attach';
import { sessionHash } from './router';

const origin = 'https://gateway.example';
const file = { id: 'copy', filename: 'note.md' } as PendingAttachment;
let page: { origin: string; hash: string; reload: ReturnType<typeof vi.fn> };

beforeEach(() => {
  page = { origin, hash: '#/identity', reload: vi.fn() };
  vi.stubGlobal('location', page);
  storage.loadConnections.mockResolvedValue([
    { url: 'https://other.example', id: 'other' }, { url: `${origin}/`, id: 'here' },
  ]);
  capabilities.mockResolvedValue({ features: { attachments: { maxFiles: 5 } } });
  drafts.addToDraft.mockResolvedValue('added');
});
afterEach(() => { vi.unstubAllGlobals(); vi.resetAllMocks(); });

it.each(['added', 'present'])('saves the draft before it opens the session (%s)', async result => {
  drafts.addToDraft.mockResolvedValue(result);
  drafts.flushDraftMessages.mockImplementation(async () => { expect(page.reload).not.toHaveBeenCalled(); });
  expect(await attachToSession('report', file)).toBe(result);
  expect(drafts.addToDraft).toHaveBeenCalledExactlyOnceWith(`${origin}|report`, file, 5);
  expect(drafts.flushDraftMessages).toHaveBeenCalledOnce();
  expect(page.hash).toBe(sessionHash('report', 'here'));
  expect(page.reload).toHaveBeenCalledOnce();
});

it('stays on the page when the draft is full', async () => {
  drafts.addToDraft.mockResolvedValue('full');
  expect(await attachToSession('report', file)).toBe('full');
  expect(page).toMatchObject({ hash: '#/identity' });
  expect(page.reload).not.toHaveBeenCalled();
});

it('never guesses another gateway or skips its attachment limits', async () => {
  storage.loadConnections.mockResolvedValueOnce([{ url: 'https://other.example', id: 'other' }]);
  await expect(attachToSession('report', file)).rejects.toThrow('not paired');
  capabilities.mockResolvedValueOnce({ features: {} });
  await expect(attachToSession('report', file)).rejects.toThrow('no attachments');
  expect(drafts.addToDraft).not.toHaveBeenCalled();
  expect(page.reload).not.toHaveBeenCalled();
});

it('opens the ordinary Companion and saves this gateway only when it is missing', async () => {
  await openSessions();
  expect(storage.upsertConnection).not.toHaveBeenCalled();
  storage.loadConnections.mockResolvedValueOnce([{ url: 'https://other.example', id: 'other' }]);
  storage.upsertConnection.mockImplementation(async () => { expect(page.reload).toHaveBeenCalledOnce(); });
  Object.assign(page, { host: 'gateway.example' });
  await openSessions();
  expect(storage.upsertConnection).toHaveBeenCalledExactlyOnceWith({ url: origin, label: 'gateway.example' });
  expect(page.hash).toBe('#/');
  expect(page.reload).toHaveBeenCalledTimes(2);
});

it('replaces the enrollment entry when opening People so Back cannot reopen it', async () => {
  const replaceState = vi.fn((_state, _title, hash: string) => {
    expect(page.reload).not.toHaveBeenCalled();
    page.hash = hash;
  });
  vi.stubGlobal('history', { state: null, replaceState });
  await openPeopleSettings();
  expect(replaceState).toHaveBeenCalledExactlyOnceWith(null, '', '#/settings/people');
  expect(page.hash).toBe('#/settings/people');
  expect(page.reload).toHaveBeenCalledOnce();
});

it('does not open Settings after leaving the enrollment page', async () => {
  const controller = new AbortController();
  controller.abort();
  await expect(openPeopleSettings(controller.signal)).rejects.toMatchObject({ name: 'AbortError' });
  expect(page.reload).not.toHaveBeenCalled();
});

it('reports a build without the local signer', async () => {
  vi.stubGlobal('fetch', vi.fn(async () => new Response(null, { status: 404 })));
  await expect(loadSigner()).rejects.toThrow('no local signer');
});
