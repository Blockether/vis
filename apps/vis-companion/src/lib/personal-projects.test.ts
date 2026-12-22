import { expect, it, vi } from 'vitest';
import { personalProjects } from './personal-projects';

const data = { id: '729586bc-59e1-4c7e-80ee-c8c4ccf11d07', recipient: 'Alice' };
const ticket = 'a'.repeat(32);
const selection = 'b'.repeat(32);
const project = '11111111-2222-4333-8444-555555555555';
const path = 'folder/report.txt';
const shared = { project, selection, owner: 'Alice', name: 'Analytics', paths: [path] };
const attachment = { filename: 'report.txt', media_type: 'text/plain', size: 2, base64: 'NDI=', version: 1 };
const saved = 'note-' + 'e'.repeat(32) + '.txt';
const check = { provider: 'Activation report', expires_at: Date.now() + 60000 };

function fixture(...values: unknown[]) {
  const controller = new AbortController();
  const exchange = vi.fn(async (_body: unknown) => values.shift());
  const api = personalProjects(data, exchange, controller.signal);
  return { api, council: api.council!, exchange, controller };
}

it('keeps Personal writes and consent bound to the login and sends only on explicit request', async () => {
  const { api, council, exchange } = fixture({ saved }, { attachment }, true, 'joined',
    { ticket, attachment, check }, { sent: true }, { revoked: true });
  expect(api.personal).toBe(data.id);
  expect(await api.save('42', 'text')).toBe(saved);
  expect(await api.preview(data.id, saved)).toEqual(attachment);
  await council.invite();
  expect(await council.status()).toBe('joined');
  expect(await council.review(saved)).toEqual({ ticket, attachment, check });
  expect(exchange).toHaveBeenCalledTimes(5);
  await council.send(ticket, true);
  expect(await council.revokeCheck!(ticket)).toBe(true);
  expect(exchange.mock.calls.map(([body]) => body)).toEqual([
    { project: data.id, action: { save: { text: '42', format: 'text' } } },
    { project: data.id, action: { preview: { path: saved } } },
    { invite: true }, { status: true }, { project: data.id, action: { review: saved } },
    { project: data.id, action: { send: { ticket, allowCheck: true } } },
    { project: data.id, action: { revoke: ticket } },
  ]);
});

it('defaults to no check and verifies cancellation', async () => {
  const { council, exchange } = fixture({ cancelled: true }, { sent: true });
  await council.cancel(ticket);
  await council.send(ticket);
  expect(exchange).toHaveBeenLastCalledWith({ project: data.id, action: { send: { ticket, allowCheck: false } } });
});

it('only reads the selected listing and uses a separate ticket for the download', async () => {
  const { api, exchange } = fixture({ shared: null }, { shared }, { attachment }, { ticket }, { base64: 'NDI=' });
  expect(await api.discover!()).toBeNull();
  const listing = await api.discover!();
  expect(listing).toEqual(shared);
  await expect(api.preview(project, 'other.txt', selection)).rejects.toThrow();
  await expect(api.download!(project, path, ticket)).rejects.toThrow();
  expect(await api.preview(project, path, selection)).toEqual(attachment);
  expect((await api.download!(project, path, selection)).size).toBe(2);
  expect(exchange.mock.calls.map(([body]) => body)).toEqual([
    { discover: true }, { discover: true }, { project, action: { preview: { path, selection } } },
    { project, action: { prepare: { path, selection } } }, { project, action: { redeem: { ticket, selection } } },
  ]);
});

it.each(['preview', 'download'] as const)('expires the listing on %s denial', async action => {
  const { api, exchange } = fixture({ shared }, { denied: true });
  await api.discover!();
  await expect(api[action]!(project, path, selection)).rejects.toMatchObject({ status: 403 });
  await expect(api.preview(project, path, selection)).rejects.toThrow();
  expect(exchange).toHaveBeenCalledTimes(2);
});

it.each([{ paths: ['../x'] }, { paths: ['/home'] }, { paths: ['.vis-note-secret'] }, { paths: [1] },
  { project: data.id }, { selection: '' }, { owner: 'a\nb' }, { extra: 'private' }])('rejects bad listings %j', async patch => {
  const { api } = fixture({ shared: { ...shared, ...patch } });
  await expect(api.discover!()).rejects.toThrow();
});

it('rejects malformed or mixed responses without returning their contents', async () => {
  const { api, council } = fixture({ saved: '../file' }, { attachment: { ...attachment, size: 3 } },
    1, 'accepted', { ticket, attachment, check: { ...check, expires_at: -1 } },
    { cancelled: 'yes' }, { sent: true, extra: true }, { revoked: 1 });
  await expect(api.save('42', 'text')).rejects.toThrow();
  await expect(api.preview(data.id, saved)).rejects.toThrow();
  await expect(council.invite()).rejects.toThrow();
  await expect(council.status()).rejects.toThrow();
  await expect(council.review(saved)).rejects.toThrow();
  await expect(council.cancel(ticket)).rejects.toThrow();
  await expect(council.send(ticket)).rejects.toThrow();
  await expect(council.revokeCheck!(ticket)).rejects.toThrow();
});

it('rejects both late replies and new requests after logout', async () => {
  const { api, controller, exchange } = fixture({ shared });
  const result = api.discover!();
  controller.abort();
  await expect(result).rejects.toThrow();
  await expect(api.save('42', 'text')).rejects.toThrow();
  expect(exchange).toHaveBeenCalledTimes(1);
});

it('rejects a stale listing after refresh even if the same path is visible', async () => {
  const { api, exchange } = fixture({ shared }, { shared: { ...shared, selection: ticket } }, { attachment });
  const result = await api.discover!();
  result!.paths.push('added.txt');
  await expect(api.preview(project, 'added.txt', selection)).rejects.toThrow();
  await api.discover!();
  await expect(api.preview(project, path, selection)).rejects.toThrow();
  await expect(api.preview(project, path, ticket)).resolves.toEqual(attachment);
  expect(exchange).toHaveBeenCalledTimes(3);
});

it('does not turn a malformed download reply into a redeem request', async () => {
  const { api, exchange } = fixture({ shared }, { ticket, base64: 'AA==' });
  await api.discover!();
  await expect(api.download!(project, path, selection)).rejects.toThrow();
  expect(exchange).toHaveBeenCalledTimes(2);
});
