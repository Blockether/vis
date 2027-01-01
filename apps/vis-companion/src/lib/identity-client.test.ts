import { afterEach, beforeEach, expect, it, vi } from 'vitest';

const join = vi.hoisted(() => ({
  browserLogin: vi.fn(), enrollDevice: vi.fn(), forgetDevice: vi.fn(async () => {}), enrollOwner: vi.fn(), localClientId: vi.fn(), signOwnerClaim: vi.fn(),
}));
const channel = vi.hoisted(() => ({ connectBrowser: vi.fn() }));
vi.mock('./browser-join', () => join);
vi.mock('./browser-channel', () => channel);
import type { BrowserPort } from './browser-channel';

type Client = typeof import('./identity-client');
let claimGateway: Client['claimGateway'], joinGateway: Client['joinGateway'], pinGateway: Client['pinGateway'];
let addDevice: Client['addDevice'];
let pinnedGateway: Client['pinnedGateway'], Refused: Client['Refused'], signIn: Client['signIn'];

const module = {} as WebAssembly.Module;
const gateway = 'ab'.repeat(32);
const secret = 'cd'.repeat(32);
const bytes = (text: string) => new TextEncoder().encode(text);
const gatewayNow = 1_800_000_000_000;
const id = Array.from({ length: 32 }, (_, i) => i);
const signal = () => new AbortController().signal;
let replies: Record<string, unknown>;
const request = vi.fn(async (path: string, _init: RequestInit) => {
  const reply = replies[path.replace('/v1/identity/', '')];
  return new Response(reply === undefined ? null : JSON.stringify(reply), {
    status: reply === undefined ? 403 : 200, headers: { 'x-vis-gateway-time-ms': String(gatewayNow) },
  });
});
const body = (index: number) => JSON.parse(String(request.mock.calls[index][1].body)) as Record<string, unknown>;

beforeEach(async () => {
  // The login lives as long as the module.
  vi.resetModules();
  ({ addDevice, claimGateway, joinGateway, pinGateway, pinnedGateway, Refused, signIn } = await import('./identity-client'));
  localStorage.clear();
  vi.stubGlobal('BroadcastChannel', undefined);
  vi.stubGlobal('fetch', request);
  vi.stubGlobal('location', { host: 'gateway.example' });
  replies = {
    'claim/begin': { attempt: id, document: 'claim' }, 'claim/finish': { claimed: true },
    'login/begin': { attempt: id, document: 'login' }, 'login/finish': { ticket: 'ef'.repeat(64) },
    'login/renew': { attempt: id, document: 'renewal' },
    people: { people: [] }, session: {},
    status: { gateway: Array(32).fill(0xab), claimed: true },
    'join/begin': { attempt: id, document: 'join', epoch: 0, expires_at: 1 }, 'join/finish': { receipt: id },
  };
  join.localClientId.mockResolvedValue(id);
  join.browserLogin.mockImplementation(async (_module, _channel, _document, _time, refresh) => ({
    proof: bytes('proof'), generation: refresh ? 1 : 0,
  }));
  join.signOwnerClaim.mockResolvedValue(bytes('owner'));
  join.enrollOwner.mockImplementation(async (_module, _channel, exchange) => {
    expect(await exchange(['human', 'client', id])).toBe('claim');
    expect(await exchange(['human-proof', 'client-proof'])).toBe('ok');
  });
});
afterEach(() => { vi.unstubAllGlobals(); vi.clearAllMocks(); });

// Production login. Please keep this distinction between outage and denial.
it.each([408, 503])('reports login outage %i separately from a refusal', async status => {
  pinGateway(new Uint8Array(32).fill(0xab), 'owner');
  request.mockResolvedValueOnce(new Response(null, { status }));
  await expect(signIn(module, signal())).rejects.toThrow('Login unavailable');
});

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
  expect(join.browserLogin.mock.calls[0][3]).toMatchObject({ at: gatewayNow });
  const { headers, credentials, mode, redirect } = request.mock.calls[2][1];
  expect({ mode, redirect }).toEqual({ mode: 'same-origin', redirect: 'error' });
  expect(headers).toMatchObject({ Authorization: `Vis-Identity ${id.map(n => n.toString(16).padStart(2, '0')).join('')}.${'ef'.repeat(64)}` });
  expect(credentials).toBe('omit');
  expect(JSON.stringify({ ...localStorage })).not.toContain('efef');
  await expect(call('projects', {})).rejects.toThrow('Request refused');
});

it.each([true, false])('blocks automatic login in all tabs after logout (confirmed: %s)', async confirmed => {
  pinGateway(new Uint8Array(32).fill(0xab), 'owner');
  const first = await import('./identity-client');
  const previous = await first.signIn(module, signal());
  const bearer = first.currentAgentLogin();
  vi.resetModules();
  const other = await import('./identity-client');
  await other.signIn(module, signal());
  request.mockClear();
  if (confirmed) replies.logout = { closed: true };
  else request.mockRejectedValueOnce(new TypeError('Offline'));
  expect(await first.logoutIdentity()).toBe(confirmed);
  expect(first.currentAgentLogin()).toBeNull();
  expect(other.currentAgentLogin()).toBeNull();
  await expect(previous('people', {})).rejects.toThrow();
  await expect(other.sharedLogin(module, bearer, true)).rejects.toThrow();
  vi.resetModules();
  const fresh = await import('./identity-client');
  await expect(fresh.sharedLogin(module)).rejects.toThrow();
  expect(request).toHaveBeenCalledTimes(1);
  expect(request.mock.calls[0][0]).toBe('/v1/identity/logout');
  expect(new Headers(request.mock.calls[0][1].headers).get('authorization')).toBe(bearer);
  expect(body(0)).toEqual({});
  expect(JSON.stringify({ ...localStorage })).not.toContain('efef');
  expect(fresh.pinnedGateway()).not.toBeNull();
  replies['login/finish'] = { ticket: '19'.repeat(64) };
  await fresh.signIn(module, signal(), undefined, 'interactive');
  expect(fresh.currentAgentLogin()).not.toBeNull();
  expect(other.currentAgentLogin()).toBeNull();
  await expect(previous('people', {})).rejects.toThrow();
});

it('waits for a delayed newer generation and blocks sign-in without Web Locks during logout', async () => {
  vi.stubGlobal('navigator', {});
  const client = await import('./identity-client');
  pinGateway(new Uint8Array(32).fill(0xab), 'owner');
  await signIn(module, signal());
  const newer = client.currentAgentLogin()!.replace('ef'.repeat(64), 'ab'.repeat(64));
  expect(newer).not.toBe(client.currentAgentLogin());
  vi.stubGlobal('BroadcastChannel', class {
    onmessage?: (message: { data: object }) => void;
    postMessage() {
      setTimeout(() => this.onmessage?.({ data: { bearer: newer, generation: 1, since: Date.now() } }), 15);
    }
    close() {}
  });
  replies.logout = { closed: true };
  request.mockClear();
  const closing = client.logoutIdentity();
  await expect(client.sharedLogin(module, null, false, 'interactive')).rejects.toThrow();
  expect(await closing).toBe(true);
  expect(request).toHaveBeenCalledOnce();
  expect(new Headers(request.mock.calls[0][1].headers).get('authorization')).toBe(newer);
});

it('refuses interactive sign-in from a tab opened during logout', async () => {
  localStorage.setItem('vis.identity.boundary', 'closing:');
  pinGateway(new Uint8Array(32).fill(0xab), 'owner');
  await expect(signIn(module, signal(), undefined, 'interactive')).rejects.toThrow();
  expect(request).not.toHaveBeenCalled();
});

it.each(['device', 'proof'])('stops a delayed %s lookup when another tab confirms logout', async stage => {
  vi.stubGlobal('navigator', {});
  pinGateway(new Uint8Array(32).fill(0xab), 'owner');
  const first = await import('./identity-client');
  await first.signIn(module, signal());
  vi.resetModules();
  const second = await import('./identity-client');
  let release!: () => void;
  const pause = new Promise<void>(resolve => { release = resolve; });
  let started!: () => void;
  const waiting = new Promise<void>(resolve => { started = resolve; });
  if (stage === 'device') join.localClientId.mockImplementationOnce(async () => { started(); await pause; return id; });
  else join.browserLogin.mockImplementationOnce(async () => { started(); await pause; return { proof: bytes('proof'), generation: 1 }; });
  const login = second.signIn(module, signal());
  await waiting;
  replies.logout = { closed: true };
  expect(await first.logoutIdentity()).toBe(true);
  request.mockClear();
  release();
  await expect(login).rejects.toThrow('Session changed');
  expect(request).not.toHaveBeenCalled();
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
    expect(await port.begin('scan', 'human', 'client', id)).toMatchObject({ document: 'join', expiresAt: 1, gatewayTime: { at: gatewayNow } });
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

it('signs one explicit renewal for concurrent calls and never starts fresh after denial', async () => {
  const now = vi.spyOn(Date, 'now').mockReturnValue(1_000_000);
  const operations = () => request.mock.calls.map(([path]) => path.replace('/v1/identity/', ''));
  try {
    pinGateway(new Uint8Array(32).fill(0xab), 'owner');
    const call = await signIn(module, signal());
    await call('people', {});
    const original = new Headers(request.mock.calls[2][1].headers).get('authorization');
    now.mockReturnValue(1_000_000 + 4 * 60_000);
    replies['login/finish'] = { ticket: '12'.repeat(64) };
    await Promise.all([call('people', {}), call('people', {})]);
    expect(operations()).toEqual(['login/begin', 'login/finish', 'people', 'login/renew', 'login/finish', 'people', 'people']);
    expect(request.mock.calls[3][1]).toMatchObject({ method: 'POST', body: '{}', headers: { Authorization: original } });
    expect(body(4)).toEqual({ attempt: id, proof: 'proof' });
    expect(join.browserLogin.mock.calls[1].slice(2)).toEqual(['renewal', expect.objectContaining({ at: gatewayNow }), true]);
    now.mockReturnValue(1_000_000 + 8 * 60_000);
    delete replies['login/renew'];
    await expect(call('people', {})).rejects.toBeInstanceOf(Refused);
    await expect(call('people', {})).rejects.toBeInstanceOf(Refused);
    expect(operations().slice(7)).toEqual(['login/renew', 'login/renew']);
  } finally {
    now.mockRestore();
  }
});

it('renews an ended login, but keeps it after an ordinary refusal', async () => {
  const now = vi.spyOn(Date, 'now').mockReturnValue(1_000_000);
  const logins = () => request.mock.calls.filter(([path]) => path.endsWith('login/begin')).length;
  try {
    pinGateway(new Uint8Array(32).fill(0xab), 'owner');
    const call = await signIn(module, signal());
    now.mockReturnValue(1_000_000 + 60_000);
    await expect(call('projects', {})).rejects.toBeInstanceOf(Refused);
    expect(logins()).toBe(1);
    replies['login/finish'] = { ticket: '12'.repeat(64) };
    // An expired access window refuses both the call and the probe.
    for (let i = 0; i < 2; i++) request.mockResolvedValueOnce(new Response(null, { status: 403 }));
    expect(await call('people', {})).toEqual({ people: [] });
    expect(logins()).toBe(1);
    expect(request.mock.calls.filter(([path]) => path.endsWith('login/renew'))).toHaveLength(1);
  } finally {
    now.mockRestore();
  }
});

it('starts fresh only on explicit sign-in after a refused renewal from another tab', async () => {
  pinGateway(new Uint8Array(32).fill(0xab), 'owner');
  const stale = { bearer: `Vis-Identity ${id.map(n => n.toString(16).padStart(2, '0')).join('')}.${'ab'.repeat(64)}`, generation: 1, since: 0, accessEnded: true };
  vi.stubGlobal('BroadcastChannel', class {
    onmessage?: (message: { data: typeof stale }) => void;
    postMessage() { this.onmessage?.({ data: stale }); }
  });
  delete replies['login/renew'];
  await expect(signIn(module, signal())).rejects.toBeInstanceOf(Refused);
  expect(request.mock.calls.map(([path]) => path)).toEqual(['/v1/identity/login/renew']);
  join.browserLogin.mockResolvedValueOnce({ proof: bytes('proof'), generation: 2 });
  const call = await signIn(module, signal(), undefined, 'interactive');
  await call('people', {});
  expect(request.mock.calls.slice(1).map(([path]) => path.replace('/v1/identity/', '')))
    .toEqual(['login/begin', 'login/finish', 'people']);
});

it.each(['people/remove', 'council/status'])('does not replay %s when a probe confirms access ended', async operation => {
  pinGateway(new Uint8Array(32).fill(0xab), 'owner');
  const call = await signIn(module, signal());
  request.mockResolvedValueOnce(new Response(null, { status: 403 }));
  request.mockResolvedValueOnce(new Response(null, { status: 403 }));
  replies['login/finish'] = { ticket: '12'.repeat(64) };
  await expect(call(operation, { human: id })).rejects.toBeInstanceOf(Refused);
  expect(request.mock.calls.map(([path]) => path.replace('/v1/identity/', '')))
    .toEqual(['login/begin', 'login/finish', operation, 'session', 'login/renew', 'login/finish']);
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

function deviceReplies(human: number[]) {
  replies['device/begin'] = { attempt: id, document: 'device' };
  replies['device/finish'] = { number: '012345' };
  join.enrollDevice.mockImplementation(async (_module, _channel, begin) => {
    expect(await begin('client', id)).toBe('device');
    return { human, proof: 'device-proof' };
  });
}

it('adds a device without a key of the person and logs in after the approval', async () => {
  vi.useFakeTimers();
  try {
    deviceReplies(Array(32).fill(7));
    delete replies['login/begin'];
    const added = await addDevice(module, secret, signal());
    expect(added.number).toBe('012345');
    expect(body(1)).toEqual({ secret, client: 'client', nonce: id });
    expect(body(2)).toEqual({ attempt: id, proof: 'device-proof' });
    expect(pinnedGateway()).toEqual(new Uint8Array(32).fill(0xab));
    const done = vi.fn();
    const approved = added.approved().then(done);
    await vi.advanceTimersByTimeAsync(1_000);
    expect(done).not.toHaveBeenCalled();
    replies['login/begin'] = { attempt: id, document: 'login' };
    await vi.advanceTimersByTimeAsync(2_000);
    await approved;
    expect(join.browserLogin.mock.calls[0][1].owner).toEqual(new Uint8Array(32).fill(7));
  } finally {
    vi.useRealTimers();
  }
});

it('stops waiting when nobody approves the device in time', async () => {
  vi.useFakeTimers();
  try {
    deviceReplies(Array(32).fill(7));
    delete replies['login/begin'];
    const { approved } = await addDevice(module, secret, signal());
    const refused = approved().catch((error: unknown) => error);
    await vi.advanceTimersByTimeAsync(63_000);
    expect(await refused).toBeInstanceOf(Refused);
  } finally {
    vi.useRealTimers();
  }
});

it('never moves a device to another person or gateway', async () => {
  deviceReplies(Array(32).fill(7));
  await (await addDevice(module, secret, signal())).approved();
  deviceReplies(Array(32).fill(8));
  await expect(addDevice(module, secret, signal())).rejects.toThrow('another person');
  replies.status = { gateway: Array(32).fill(1), claimed: true };
  request.mockClear();
  await expect(addDevice(module, secret, signal())).rejects.toThrow('another gateway');
  expect(request.mock.calls.map(([path]) => path)).toEqual(['/v1/identity/status']);
});

it('forgets the key and the gateway of a device that nobody approved', async () => {
  deviceReplies(Array(32).fill(7));
  delete replies['device/begin'];
  await expect(addDevice(module, secret, signal())).rejects.toBeInstanceOf(Refused);
  expect(join.forgetDevice).toHaveBeenCalledTimes(1);
  expect(localStorage).toHaveLength(0);
  // A finished request whose page was closed leaves the way free for a claim.
  deviceReplies(Array(32).fill(7));
  await addDevice(module, secret, signal());
  expect(pinnedGateway()).not.toBeNull();
  replies['claim/finish'] = { claimed: true };
  await claimGateway(module, `vis://owner/${gateway}#${secret}`, signal());
  expect(join.forgetDevice).toHaveBeenCalledTimes(2);
  expect(localStorage.getItem('vis.identity.owner')).toBeNull();
});

it('never forgets an approved device', async () => {
  deviceReplies(Array(32).fill(7));
  await (await addDevice(module, secret, signal())).approved();
  await expect(addDevice(module, secret, new AbortController().signal).then(() => { throw new Error('added twice'); })).rejects.toThrow('added twice');
  expect(join.forgetDevice).not.toHaveBeenCalled();
  expect(localStorage.getItem('vis.identity.owner')).toBe('07'.repeat(32));
});
