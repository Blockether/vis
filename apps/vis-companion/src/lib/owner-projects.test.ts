import { expect, it, vi } from 'vitest';
import { ownerProjects } from './owner-projects';

const config = { project: 'Analytics', person: 'Bob' };
const options = { ticket: 'ticket', sessions: [{ id: 's1', name: 'Reports' }] };
const invitation = { ...options, from: 'Bob', space: 'Report' };
const attachment = { filename: 'report.md', media_type: 'text/markdown', size: 2, base64: 'NDI=', version: 1 };
const opened = { attachment, sessions: ['s1'], delivery: 'delivery', openId: 'opening' };
const expires_at = 2000000000000;

function setup(...results: unknown[]) {
  const controller = new AbortController();
  const exchange = vi.fn(async (_body: unknown) => results.shift());
  const actions = ownerProjects({ ...config, createManaged: true }, exchange, controller.signal);
  return { ...actions, exchange, controller };
}

it('only enables creation for an explicit capability and confirms the gateway name', async () => {
  const result = { name: 'Local', id: '471cc507-cf71-4401-9e09-6658cf6cd6af' };
  const { exchange, managed, controller } = setup(result, { ...result, name: 'Other' }, { ...result, id: '/tmp' });
  expect(ownerProjects(config, exchange, controller.signal).managed).toBeUndefined();
  expect(() => ownerProjects({ ...config, createManaged: 'true' }, exchange, controller.signal)).toThrow();
  expect(() => ownerProjects({ person: '' }, exchange, controller.signal)).toThrow();
  await expect(managed!.create('Local')).resolves.toEqual(result);
  expect(exchange).toHaveBeenCalledExactlyOnceWith({ createManaged: { name: 'Local' } });
  await expect(managed!.create('Local')).rejects.toThrow();
  await expect(managed!.create('Local')).rejects.toThrow();
});

it('requires a separate positive acknowledgement for each sharing change', async () => {
  const { sharing, exchange } = setup(true, true, true, false, { denied: true }, 'yes');
  expect(sharing).toMatchObject(config);
  await sharing.accept();
  await sharing.share();
  await sharing.withdraw();
  expect(exchange.mock.calls).toEqual([[{ manage: true }], [{ share: true }], [{ withdraw: true }]]);
  await expect(sharing.accept()).rejects.toThrow();
  await expect(sharing.share()).rejects.toThrow();
  await expect(sharing.withdraw()).rejects.toThrow();
});

it('distinguishes a confirmed decline from joining selected sessions', async () => {
  const { council, exchange } = setup(null, invitation, true, 'space', true, 'space');
  expect(await council.check()).toBeNull();
  expect(await council.check()).toEqual(invitation);
  expect(await council.decide('ticket', null)).toBeNull();
  expect(await council.decide('ticket', ['s1'])).toBe('space');
  expect(exchange.mock.calls).toEqual([
    [{ check: true }], [{ check: true }], [{ ticket: 'ticket', session: null }], [{ ticket: 'ticket', session: ['s1'] }],
  ]);
  await expect(council.decide('ticket', ['s1'])).rejects.toThrow();
  await expect(council.decide('ticket', null)).rejects.toThrow();
  await expect(council.decide('ticket', [])).rejects.toThrow();
  expect(exchange).toHaveBeenCalledTimes(6);
});

it('supports explicit unlinking and refuses stale visits, unknown links and duplicate options', async () => {
  const management = { ...options, linked: ['s1'] };
  const { council, exchange } = setup(management, true, false, { ...options, linked: ['s2'] },
    { ...invitation, sessions: [...options.sessions, ...options.sessions] });
  expect(await council.manage!('space')).toEqual(management);
  expect(await council.replace!('ticket', [])).toBe(true);
  await expect(council.visit('space', 's1')).rejects.toThrow();
  expect(exchange.mock.calls).toEqual([
    [{ manageSpace: 'space' }], [{ replace: 'ticket', sessions: [] }], [{ visit: 'space', session: 's1' }],
  ]);
  await expect(council.manage!('space')).rejects.toThrow();
  await expect(council.check()).rejects.toThrow();
});

it('binds a direct check and a separate question to the reviewed opening', async () => {
  const receipt = { activations: 42, model_calls: 0 };
  const { council, exchange } = setup({ ...opened, expires_at }, receipt, '42', { ...opened, expires_at: null });
  const result = await council.open();
  expect(result).toMatchObject({ ...opened, check: { provider: 'Activation report', expires_at } });
  expect(exchange).toHaveBeenCalledExactlyOnceWith({ open: true });
  expect(await result.check!.run()).toEqual(receipt);
  expect(exchange).toHaveBeenLastCalledWith({ delivery: 'delivery', openId: 'opening' });
  expect(await council.ask!('s1', 'Count?', result.delivery, result.openId)).toBe('42');
  expect(exchange).toHaveBeenLastCalledWith({
    ask: { session: 's1', question: 'Count?', delivery: 'delivery', open: 'opening' },
  });
  expect(await council.open()).toEqual(opened);
});

it('rejects malformed or denied deliveries and misleading receipts', async () => {
  const { council } = setup(
    { ...opened, expires_at, denied: true }, { ...opened, expires_at, attachment: { ...attachment, size: 3 } },
    { ...opened, expires_at, openId: '' }, { ...opened, expires_at: 'tomorrow' },
    { ...opened, expires_at }, { activations: 42, model_calls: 1 },
  );
  for (let i = 0; i < 4; i++) await expect(council.open()).rejects.toThrow();
  const result = await council.open();
  await expect(result.check!.run()).rejects.toThrow();
});

it('drops late replies and disables previously opened checks after logout', async () => {
  const { council, controller, exchange } = setup({ ...opened, expires_at }, invitation);
  const result = await council.open();
  const late = council.check();
  controller.abort();
  await expect(late).rejects.toThrow();
  await expect(result.check!.run()).rejects.toThrow();
  await expect(council.visit('space', 's1')).rejects.toThrow();
  expect(exchange).toHaveBeenCalledTimes(2);
});

it('binds host choices to the exact approved names even if a rendered row changes', async () => {
  const controller = new AbortController();
  const exchange = vi.fn().mockResolvedValueOnce({ folders: ['Reports'] }).mockResolvedValue(true);
  const api = ownerProjects({ ...config, hostFolders: true }, exchange, controller.signal);
  const picker = await api.hostFolders!();
  const root = await picker.browse('/');
  root.entries[0].name = 'Private';
  root.entries[0].path = '/Private';
  await expect(picker.browse('/Private')).rejects.toThrow();
  await expect(picker.choose('/Private')).rejects.toThrow();
  await expect(picker.choose('/')).rejects.toThrow();
  await expect(picker.choose('/Reports/sub')).rejects.toThrow();
  controller.abort();
  await expect(picker.browse('/')).rejects.toThrow();
  await expect(picker.choose('/Reports')).rejects.toThrow();
  expect(exchange).toHaveBeenCalledExactlyOnceWith({ hostFolders: true });
});
