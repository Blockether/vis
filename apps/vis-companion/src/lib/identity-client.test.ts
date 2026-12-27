import { afterEach, beforeEach, expect, it, vi } from 'vitest';

const join = vi.hoisted(() => ({
  browserLogin: vi.fn(), enrollOwner: vi.fn(), localClientId: vi.fn(), signOwnerClaim: vi.fn(),
}));
const channel = vi.hoisted(() => ({ connectBrowser: vi.fn() }));
vi.mock('./browser-join', () => join);
vi.mock('./browser-channel', () => channel);
import type { BrowserPort } from './browser-channel';

type Client = typeof import('./identity-client');
let claimGateway: Client['claimGateway'], joinGateway: Client['joinGateway'], pinGateway: Client['pinGateway'];
let pinnedGateway: Client['pinnedGateway'], Refused: Client['Refused'], signIn: Client['signIn'];

const module = {} as WebAssembly.Module;
const gateway = 'ab'.repeat(32);
const secret = 'cd'.repeat(32);
const bytes = (text: string) => new TextEncoder().encode(text);
const id = Array.from({ length: 32 }, (_, i) => i);
const signal = () => new AbortController().signal;
let replies: Record<string, unknown>;
const request = vi.fn(async (path: string, _init: RequestInit) => {
  const reply = replies[path.replace('/v1/identity/', '')];
  return new Response(reply === undefined ? null : JSON.stringify(reply), { status: reply === undefined ? 403 : 200 });
});
const body = (index: number) => JSON.parse(String(request.mock.calls[index][1].body)) as Record<string, unknown>;

beforeEach(async () => {
  // The login lives as long as the module.
  vi.resetModules();
  ({ claimGateway, joinGateway, pinGateway, pinnedGateway, Refused, signIn } = await import('./identity-client'));
  localStorage.clear();
  vi.stubGlobal('BroadcastChannel', undefined);
  vi.stubGlobal('fetch', request);
  vi.stubGlobal('location', { host: 'gateway.example' });
  replies = {
    'claim/begin': { attempt: id, document: 'claim' }, 'claim/finish': { claimed: true },
    'login/begin': { attempt: id, document: 'login' }, 'login/finish': { ticket: 'ef'.repeat(64) },
    people: { people: [] }, session: {},
    status: { gateway: Array(32).fill(0xab), claimed: true },
    'join/begin': { attempt: id, document: 'join', epoch: 0, expires_at: 1 }, 'join/finish': { receipt: id },
  };
  join.localClientId.mockResolvedValue(id);
  join.browserLogin.mockResolvedValue(bytes('proof'));
  join.signOwnerClaim.mockResolvedValue(bytes('owner'));
  join.enrollOwner.mockImplementation(async (_module, _channel, exchange) => {
    expect(await exchange(['human', 'client', id])).toBe('claim');
    expect(await exchange(['human-proof', 'client-proof'])).toBe('ok');
  });
});
afterEach(() => { vi.unstubAllGlobals(); vi.clearAllMocks(); });

it('claims with the host link and pins that gateway', async () => {
  await claimGateway(module, `vis://owner/${gateway}#${secret}`, signal());
  expect(body(1)).toEqual({ secret: Array(32).fill(0xcd), human: 'human', client: 'client', nonce: id });
  expect(body(2)).toEqual({ attempt: id, owner: 'owner', human: 'human-proof', client: 'client-proof' });
  expect(pinnedGateway()).toEqual(new Uint8Array(32).fill(0xab));
});

it('refuses another link shape and a second gateway before it sends a claim proof', async () => {
  await expect(claimGateway(module, `https://owner/${gateway}#${secret}`, signal())).rejects.toThrow('Invalid owner link');
  expect(request).not.toHaveBeenCalled();
  pinGateway(new Uint8Array(32).fill(1), 'owner');
  await expect(claimGateway(module, `vis://owner/${gateway}#${secret}`, signal())).rejects.toThrow('another gateway');
  expect(request.mock.calls.map(([path]) => path)).toEqual(['/v1/identity/status', '/v1/identity/claim/begin']);
});

it('never sends the owner secret to a gateway that the link does not name', async () => {
  for (const other of [Array(32).fill(1), Array(31).fill(0xab), null]) {
    request.mockClear();
    replies.status = { gateway: other, claimed: false };
    await expect(claimGateway(module, `vis://owner/${gateway}#${secret}`, signal())).rejects.toThrow();
    expect(request.mock.calls.map(([path]) => path)).toEqual(['/v1/identity/status']);
  }
  expect(join.enrollOwner).not.toHaveBeenCalled();
  expect(pinnedGateway()).toBeNull();
});

it('logs in only to the pinned gateway and keeps the ticket out of storage', async () => {
  await expect(signIn(module, signal())).rejects.toThrow('has not joined');
  expect(request).not.toHaveBeenCalled();
  pinGateway(new Uint8Array(32).fill(0xab), 'owner');
  const call = await signIn(module, signal());
  expect(join.browserLogin.mock.calls[0][1].gatewayId).toEqual(new Uint8Array(32).fill(0xab));
  expect(await call('people', {})).toEqual({ people: [] });
  const { headers, credentials } = request.mock.calls[2][1];
  expect(headers).toMatchObject({ Authorization: `Vis-Identity ${id.map(n => n.toString(16).padStart(2, '0')).join('')}.${'ef'.repeat(64)}` });
  expect(credentials).toBe('omit');
  expect(JSON.stringify({ ...localStorage })).not.toContain('efef');
  await expect(call('projects', {})).rejects.toThrow('Request refused');
});

it('stops every call when the login ends', async () => {
  pinGateway(new Uint8Array(32).fill(0xab), 'owner');
  const session = new AbortController();
  const call = await signIn(module, session.signal);
  session.abort();
  await expect(call('people', {})).rejects.toThrow();
});

it('joins through the bound attempt and pins the gateway only when it applies', async () => {
  channel.connectBrowser.mockImplementation(async (_scan: string, port: BrowserPort) => {
    expect(port.gatewayId).toEqual(new Uint8Array(32).fill(0xab));
    expect(await port.begin('scan', 'human', 'client', id)).toEqual({ document: 'join', expiresAt: 1 });
    expect(pinnedGateway()).toBeNull();
    expect(await port.apply('human-proof', 'client-proof', 'Bob', 'signed-name')).toEqual(id);
    return null;
  });
  await joinGateway(module, 'scan', signal());
  expect(body(1)).toEqual({ scan: 'scan', human: 'human', client: 'client', nonce: id });
  expect(body(2)).toEqual({ attempt: id, human: 'human-proof', client: 'client-proof', name: 'Bob', profile: 'signed-name' });
  expect(pinnedGateway()).toEqual(new Uint8Array(32).fill(0xab));
});

it('never opens an invitation of another gateway or a changed key epoch', async () => {
  channel.connectBrowser.mockImplementation((_scan: string, port: BrowserPort) => port.begin('scan', 'human', 'client', id));
  replies['join/begin'] = { attempt: id, document: 'join', epoch: 1, expires_at: 1 };
  await expect(joinGateway(module, 'scan', signal())).rejects.toThrow('Invalid reply');
  channel.connectBrowser.mockClear();
  pinGateway(new Uint8Array(32).fill(1), 'owner');
  await expect(joinGateway(module, 'scan', signal())).rejects.toThrow('another gateway');
  expect(channel.connectBrowser).not.toHaveBeenCalled();
});

it('tells a refusal from a broken gateway', async () => {
  pinGateway(new Uint8Array(32).fill(0xab), 'owner');
  const call = await signIn(module, signal());
  await expect(call('projects', {})).rejects.toBeInstanceOf(Refused);
  request.mockResolvedValueOnce(new Response(null, { status: 502 }));
  await expect(call('people', {})).rejects.not.toBeInstanceOf(Refused);
});

it('renews an old login once and tries again after a failed renewal', async () => {
  const now = vi.spyOn(Date, 'now').mockReturnValue(1_000_000);
  const logins = () => request.mock.calls.filter(([path]) => path.endsWith('login/begin')).length;
  try {
    pinGateway(new Uint8Array(32).fill(0xab), 'owner');
    const call = await signIn(module, signal());
    await call('people', {});
    expect(logins()).toBe(1);
    now.mockReturnValue(1_000_000 + 4 * 60_000);
    await Promise.all([call('people', {}), call('people', {})]);
    expect(logins()).toBe(2);
    now.mockReturnValue(1_000_000 + 8 * 60_000);
    const saved = replies['login/begin'];
    delete replies['login/begin'];
    await expect(call('people', {})).rejects.toBeInstanceOf(Refused);
    replies['login/begin'] = saved;
    await call('people', {});
    expect(logins()).toBe(4);
  } finally {
    now.mockRestore();
  }
});

it('replaces a login that the gateway forgot, but keeps it after an ordinary refusal', async () => {
  const now = vi.spyOn(Date, 'now').mockReturnValue(1_000_000);
  const logins = () => request.mock.calls.filter(([path]) => path.endsWith('login/begin')).length;
  try {
    pinGateway(new Uint8Array(32).fill(0xab), 'owner');
    const call = await signIn(module, signal());
    now.mockReturnValue(1_000_000 + 60_000);
    await expect(call('projects', {})).rejects.toBeInstanceOf(Refused);
    expect(logins()).toBe(1);
    replies['login/finish'] = { ticket: '12'.repeat(64) };
    // A restarted gateway refuses the call and the login itself.
    for (let i = 0; i < 2; i++) request.mockResolvedValueOnce(new Response(null, { status: 403 }));
    expect(await call('people', {})).toEqual({ people: [] });
    expect(logins()).toBe(2);
  } finally {
    now.mockRestore();
  }
});

it('keeps the role of an owner until the gateway accepts the join', async () => {
  pinGateway(new Uint8Array(32).fill(0xab), 'owner');
  const role = () => localStorage.getItem('vis.identity.role');
  channel.connectBrowser.mockImplementation(async (_scan: string, port: BrowserPort) => {
    await port.begin('scan', 'human', 'client', id);
    await port.apply('human-proof', 'client-proof', 'Bob', 'signed-name');
  });
  delete replies['join/finish'];
  await expect(joinGateway(module, 'scan', signal())).rejects.toThrow();
  expect(role()).toBe('owner');
  replies['join/finish'] = { receipt: id };
  await joinGateway(module, 'scan', signal());
  expect(role()).toBe('member');
});
