import { afterEach, beforeEach, expect, it, vi } from 'vitest';
import { gatewayCall } from '../test-gateway';

const join = vi.hoisted(() => ({
  browserLogin: vi.fn(), enrollOwner: vi.fn(), localClientId: vi.fn(), signOwnerClaim: vi.fn(),
}));
// The signer is WebAssembly from a real gateway.
vi.mock('./browser-join', () => join);

const id = Array.from({ length: 32 }, (_, i) => i);
const tickets: string[] = [];
let refusesLogin = false;
/** The gateway keeps one live login for each device, so a new one ends the last. */
const gateway = vi.fn(async (input: string, init: RequestInit = {}) => {
  const path = input.replace(location.origin, '');
  const json = (body: unknown, status = 200) => new Response(JSON.stringify(body), { status });
  if (path === '/v1/identity/signer') return new Response(new Uint8Array([0, 97, 115, 109, 1, 0, 0, 0]));
  if (path === '/v1/identity/login/begin') {
    return refusesLogin ? new Response(null, { status: 403 }) : json({ attempt: id, document: String(tickets.length) });
  }
  if (path === '/v1/identity/login/renew') {
    const bearer = new Headers(init.headers).get('authorization');
    return !refusesLogin && bearer?.endsWith(`.${tickets.at(-1)}`)
      ? json({ attempt: id, document: String(tickets.length) }) : new Response(null, { status: 403 });
  }
  if (path === '/v1/identity/login/finish') {
    tickets.push(String(tickets.length + 1).repeat(128).slice(0, 128));
    return json({ ticket: tickets.at(-1) });
  }
  const sent = new Headers(init.headers).get('authorization');
  if (path === '/healthz') return json({ sent });
  return sent?.endsWith(`.${tickets.at(-1)}`) ? json({ sent }) : json({ error: { type: 'unauthorized', message: 'no' } }, 401);
});
const calls = (path: string) => gateway.mock.calls.filter(([url]) => url.endsWith(path));
const sent = (path: string) => calls(path).map(([, init]) => new Headers(init?.headers).get('authorization'));

/** One tab has its own copy of the modules. */
async function openTab() {
  vi.resetModules();
  const { GatewayClient } = await import('./gateway');
  return (conn: { url?: string; token?: string } = {}) => new GatewayClient({ url: location.origin, ...conn });
}

/** The channel between the tabs. A tab does not hear itself. */
class Channel {
  static open = new Set<Channel>();
  onmessage: ((event: { data: unknown }) => void) | null = null;
  constructor() { Channel.open.add(this); }
  postMessage(data: unknown) {
    for (const other of Channel.open) if (other !== this) queueMicrotask(() => other.onmessage?.({ data }));
  }
}

beforeEach(() => {
  tickets.length = 0;
  refusesLogin = false;
  Channel.open.clear();
  vi.stubGlobal('location', { origin: 'https://gateway.example', host: 'gateway.example', protocol: 'https:' });
  vi.stubGlobal('window', globalThis);
  vi.stubGlobal('fetch', gateway);
  vi.stubGlobal('BroadcastChannel', Channel);
  localStorage.setItem('vis.identity.gateway', 'ab'.repeat(32));
  join.localClientId.mockResolvedValue(id);
  join.browserLogin.mockImplementation(async (_module, _channel, document) => ({
    proof: new TextEncoder().encode('proof'), generation: Number(document) || 0,
  }));
});
afterEach(() => { vi.unstubAllGlobals(); vi.useRealTimers(); vi.clearAllMocks(); localStorage.clear(); });

it('discards an ordinary response arriving after logout began', async () => {
  await openTab();
  const { identityLogin, signedFetch, LOGIN_BOUNDARY } = await import('./identity-transport');
  await identityLogin();
  gateway.mockImplementationOnce(async () => {
    localStorage.setItem(LOGIN_BOUNDARY, 'closing:');
    return new Response('stale');
  });
  await expect(signedFetch('/v1/settings', {})).rejects.toThrow('Session changed');
});

it('starts dictation with the login, then opens WSS with only the media ticket', async () => {
  const client = (await openTab())();
  const sid = 'session';
  const media = `/v1/sessions/${sid}/voice/live/voice/media`;
  const mediaTicket = 't'.repeat(43);
  const fallback = gateway.getMockImplementation()!;
  gateway.mockImplementation(async (input, init) => {
    const call = gatewayCall(input, init);
    if (call.route === 'startDictation') {
      expect(call.params.sid).toBe(sid);
      expect(call.headers.get('authorization')).toMatch(/^Vis-Identity /);
      return Response.json({ media_path: media, ticket: mediaTicket }, { status: 201 });
    }
    return fallback(input, init);
  });
  const handshakes: [string, string[]][] = [];
  class Socket {
    onopen: (() => void) | null = null;
    constructor(url: string, protocols: string[]) {
      handshakes.push([url, protocols]);
      queueMicrotask(() => this.onopen?.());
    }
  }
  vi.stubGlobal('WebSocket', Socket);
  try {
    await client.openDictation(sid);
    expect(handshakes).toEqual([[`wss://${location.host}${media}`, ['vis-voice.v1', `vis-ticket.${mediaTicket}`]]]);
    const { LOGIN_BOUNDARY } = await import('./identity-transport');
    localStorage.setItem(LOGIN_BOUNDARY, 'closing:');
    expect(() => client.liveVoiceMediaUrl(media)).toThrow('Sign in again');
    await expect(client.openDictation(sid)).rejects.toThrow('Session changed');
    expect(handshakes).toHaveLength(1);
  } finally {
    gateway.mockImplementation(fallback);
  }
});

it('signs the requests of the ordinary client with one login', async () => {
  const client = (await openTab())();
  await Promise.all([client.decisionModels(), client.generationModels()]);
  expect(tickets).toHaveLength(1);
  expect(sent('/v1/decisions/models')).toEqual([expect.stringMatching(/^Vis-Identity [0-9a-f]{64}\.1{128}$/)]);
  // The open health check waits for no login and gets none.
  await client.health();
  expect(sent('/healthz')).toEqual([null]);
});

it.each(['overview', 'group', 'unfiled'] as const)('reads a signed project page from %s without asking for host folders', async (source) => {
  const root = source === 'unfiled' ? '' : '/home/vis/project';
  const projectId = source === 'unfiled' ? '' : 'project-1';
  const target = source === 'group' ? { root, projectId } : root;
  const etag = 'W/"project-page"';
  const fallback = gateway.getMockImplementation()!;
  gateway.mockImplementation(async (input, init) => {
    const url = new URL(input, location.origin);
    if (url.pathname !== '/v1/sessions') return fallback(input, init);
    const headers = new Headers(init?.headers);
    expect(headers.get('Authorization')).toMatch(/^Vis-Identity /);
    if (!url.searchParams.has('spaces')) return Response.json({
      sessions: [], ...(source === 'overview' ? { overview: { projects: [{ root, project_id: projectId }] } } : {}),
    });
    if (url.searchParams.has('root')) return new Response(null, { status: 403 });
    expect(Object.fromEntries(url.searchParams)).toEqual({
      order: 'recent', project_id: projectId, limit: '15', spaces: 'aside', shelf_limit: '0',
    });
    if (headers.get('If-None-Match') === etag) return new Response(null, { status: 304 });
    return Response.json({ sessions: [], total: 0 }, { headers: { ETag: etag } });
  });
  try {
    const client = (await openTab())();
    await client.listSessions();
    const pins = new Map();
    const page = () => client.listProjectPage(target, 15, '', pins, undefined, true, 'exclude', undefined, false, 0);
    const first = await page();
    expect(first.total).toBe(0);
    expect(client.heldProjectPage(target, 15, '', new Map(), 'exclude', undefined, 0)).toEqual(first);
    expect(client.heldProjectPage({ root, projectId: 'other' }, 15, '', pins, 'exclude', undefined, 0)).toBeNull();
    expect((await page()).rows).toBe(first.rows);
    const reads = gateway.mock.calls.filter(([url]) => url.includes(`project_id=${projectId}`));
    expect(reads.map(([, init]) => new Headers(init?.headers).get('If-None-Match'))).toEqual([null, etag]);
    expect(tickets).toHaveLength(1);
  } finally {
    gateway.mockImplementation(fallback);
  }
});

it('does not ask for authenticated history by an unresolved folder', async () => {
  const client = (await openTab())();
  const root = '/home/vis/not-in-the-overview';
  const pins = new Map();
  expect(await client.listProjectPage(root, 15, '', pins)).toMatchObject({ rows: [], total: 0 });
  expect(client.heldProjectPage(root, 15, '', pins)).toBeNull();
  expect(gateway).not.toHaveBeenCalled();
});

it('gives the login to no other address and does not replace a token', async () => {
  const open = await openTab();
  await open({ url: 'https://elsewhere.example' }).decisionModels().catch(() => null);
  await open({ token: 'secret' }).decisionModels().catch(() => null);
  localStorage.removeItem('vis.identity.gateway');
  await open().decisionModels().catch(() => null);
  expect(sent('/v1/decisions/models')).toEqual([null, 'Bearer secret', null]);
  expect(tickets).toHaveLength(0);
});

it('shares one login between two tabs', async () => {
  const [first, second] = [(await openTab())(), (await openTab())()];
  await first.decisionModels();
  await second.decisionModels();
  await first.decisionModels();
  expect(tickets).toHaveLength(1);
  expect(sent('/v1/decisions/models')).toHaveLength(3);
});

it('renews once and shares the rotated login when the gateway ends access', async () => {
  vi.useFakeTimers({ toFake: ['Date'] });
  const [first, second] = [(await openTab())(), (await openTab())()];
  await first.decisionModels();
  await second.decisionModels();
  const original = sent('/v1/decisions/models')[0];
  vi.advanceTimersByTime(4 * 60_000);
  await Promise.all([first.decisionModels(), second.decisionModels()]);
  expect(tickets).toHaveLength(2);
  expect(calls('/login/begin')).toHaveLength(1);
  expect(sent('/login/renew')).toEqual([original]);
  expect(sent('/v1/decisions/models').slice(2)).toEqual([expect.stringMatching(/2{128}$/), expect.stringMatching(/2{128}$/)]);
});

it('uses the rotated bearer after a clock rollback and ignores a delayed older offer', async () => {
  vi.useFakeTimers({ toFake: ['Date'] });
  vi.resetModules();
  const first = await import('./identity-client');
  vi.resetModules();
  const second = await import('./identity-client');
  const signer = {} as WebAssembly.Module;
  const original = await first.sharedLogin(signer);
  expect(await second.sharedLogin(signer)).toBe(original);
  const originalTime = Date.now();
  vi.setSystemTime(originalTime - 60_000);
  expect(Date.now()).toBeLessThan(originalTime);
  const rotated = await first.sharedLogin(signer);
  expect(rotated).toMatch(/2{128}$/);
  new Channel().postMessage({ bearer: original, since: originalTime, generation: 0 });
  await Promise.resolve();
  expect(second.currentAgentLogin()).toBe(rotated);
  expect(await second.sharedLogin(signer)).toBe(rotated);
  expect(sent('/login/renew')).toEqual([original]);
});

it('takes the winning rotation when two tabs finish without Web Locks', async () => {
  vi.useFakeTimers({ toFake: ['Date'] });
  vi.stubGlobal('navigator', { locks: undefined });
  vi.resetModules();
  const first = await import('./identity-client');
  vi.resetModules();
  const second = await import('./identity-client');
  const signer = {} as WebAssembly.Module;
  const original = await first.sharedLogin(signer);
  expect(await second.sharedLogin(signer)).toBe(original);

  const fallback = gateway.getMockImplementation()!;
  let release = () => {};
  const racing = new Promise<void>(resolve => { release = resolve; });
  let renewals = 0;
  let finishes = 0;
  gateway.mockImplementation(async (path, init) => {
    if (path.endsWith('/login/renew')) {
      const reply = await fallback(path, init);
      if (++renewals === 2) release();
      await racing;
      return reply;
    }
    if (path.endsWith('/login/finish')) {
      if (++finishes > 1) return new Response(null, { status: 403 });
      // Make the loser receive its refusal before the winner broadcasts the rotation.
      await new Promise(resolve => setTimeout(resolve, 10));
    }
    return fallback(path, init);
  });
  vi.advanceTimersByTime(4 * 60_000);
  try {
    const [a, b] = await Promise.all([first.sharedLogin(signer), second.sharedLogin(signer)]);
    expect(a).toBe(b);
    expect(a).toMatch(/2{128}$/);
    expect(sent('/login/renew')).toEqual([original, original]);
    expect(calls('/login/begin')).toHaveLength(1);
    expect(tickets).toHaveLength(2);
  } finally {
    gateway.mockImplementation(fallback);
  }
});

it('renews an aged credential offered by another tab rather than starting fresh', async () => {
  vi.useFakeTimers({ toFake: ['Date'] });
  await (await openTab())().decisionModels();
  const original = sent('/v1/decisions/models')[0];
  vi.advanceTimersByTime(4 * 60_000);
  await (await openTab())().decisionModels();
  expect(calls('/login/begin')).toHaveLength(1);
  expect(sent('/login/renew')).toEqual([original]);
});

it('does not send an unsigned request or log in fresh after a denied renewal', async () => {
  vi.useFakeTimers({ toFake: ['Date'] });
  const client = (await openTab())();
  await client.decisionModels();
  vi.advanceTimersByTime(4 * 60_000);
  refusesLogin = true;
  await expect(client.decisionModels()).rejects.toMatchObject({ status: 401 });
  await expect((await openTab())().decisionModels()).rejects.toMatchObject({ status: 401 });
  expect(calls('/v1/decisions/models')).toHaveLength(1);
  expect(calls('/login/begin')).toHaveLength(1);
  expect(calls('/login/renew')).toHaveLength(2);
});

it('repairs the login after a refused write without replaying it', async () => {
  vi.useFakeTimers({ toFake: ['Date'] });
  vi.resetModules();
  const { signedFetch } = await import('./identity-transport');
  const url = `${location.origin}/v1/decisions/models`;
  await signedFetch(url, {});
  vi.advanceTimersByTime(60_000);
  gateway.mockResolvedValueOnce(new Response('refused', { status: 401 }));
  const result = await signedFetch(url, { method: 'POST', body: '{}' });
  expect(result.status).toBe(401);
  expect(await result.text()).toBe('refused');
  expect(calls('/v1/decisions/models')).toHaveLength(2);
  expect(sent('/login/renew')).toEqual([sent('/v1/decisions/models')[0]]);
  expect((await signedFetch(url, {})).ok).toBe(true);
  expect(sent('/v1/decisions/models').at(-1)).toMatch(/2{128}$/);
});

it('reports a refused login as unauthorized and does not ask again for each request', async () => {
  refusesLogin = true;
  const client = (await openTab())();
  await expect(client.decisionModels()).rejects.toMatchObject({ status: 401 });
  await expect(client.generationModels()).rejects.toMatchObject({ status: 401 });
  expect(calls('/login/begin')).toHaveLength(1);
});

it('shows a signed-in person nothing that a token saved here', async () => {
  const open = await openTab();
  const saved = { id: 'sid', title: 'private' };
  const owner = open({ token: 'secret' });
  gateway.mockResolvedValueOnce(new Response(JSON.stringify(saved)));
  await owner.session('sid');
  expect(owner.cachedSession('sid')).toMatchObject(saved);
  expect(open().cachedSession('sid')).toBeNull();
});

it('ends a request that its caller cancels during the login', async () => {
  let finish = (_: unknown) => {};
  join.localClientId.mockReturnValue(new Promise(resolve => { finish = resolve; }));
  const { signedFetch } = await import('./identity-transport');
  const caller = new AbortController();
  const request = signedFetch(`${location.origin}/v1/decisions/models`, { signal: caller.signal });
  const cancelled = request.catch((error: unknown) => error);
  await vi.waitFor(() => expect(join.localClientId).toHaveBeenCalled());
  caller.abort();
  expect(await cancelled).toMatchObject({ name: 'AbortError' });
  // The lock of the tabs is free again for the next test.
  finish(null);
  await navigator.locks?.request('vis.identity.login', () => {});
  expect(sent('/v1/decisions/models')).toEqual([]);
});

it('never takes back an older login that the gateway ended', async () => {
  vi.useFakeTimers({ toFake: ['Date'] });
  const client = (await openTab())();
  await client.decisionModels();
  const dead = sent('/v1/decisions/models')[0];
  const other = new Channel();
  // A sleeping tab answers with the login that it still holds.
  other.onmessage = () => other.postMessage({ bearer: dead, since: Date.now() - 1, generation: 0 });
  vi.advanceTimersByTime(60_000);
  gateway.mockResolvedValueOnce(new Response(null, { status: 401 }));
  await client.decisionModels();
  expect(tickets).toHaveLength(2);
  expect(sent('/login/renew')).toEqual([dead]);
});

it('takes no answer from the cache that another person can have filled', async () => {
  const open = await openTab();
  await open().decisionModels();
  await open({ token: 'secret' }).decisionModels().catch(() => null);
  expect(calls('/v1/decisions/models').map(([, init]) => init?.cache)).toEqual(['no-store', undefined]);
  // Without an accepted login, do not allow even a cached response.
  refusesLogin = true;
  Channel.open.clear();
  await expect((await openTab())().decisionModels()).rejects.toMatchObject({ status: 401 });
  expect(calls('/v1/decisions/models')).toHaveLength(2);
});

it('keeps the drafts of each person apart', async () => {
  const { draftMessageKey } = await import('./draft-messages');
  const keyOf = (reader: string) => {
    localStorage.setItem('vis.identity.reader', reader);
    return draftMessageKey(location.origin, 'sid');
  };
  expect(keyOf('alice')).not.toBe(keyOf('bob'));
  expect(keyOf('bob')).toBe(keyOf('bob'));
  expect(draftMessageKey('https://elsewhere.example', 'sid')).toBe('https://elsewhere.example\u0000sid');
});

it('takes no login back that another tab saw refused', async () => {
  vi.useFakeTimers({ toFake: ['Date'] });
  const client = (await openTab())();
  await client.decisionModels();
  const dead = sent('/v1/decisions/models')[0];
  const other = new Channel();
  other.postMessage({ dead });
  // A later refusal does not make the tab forget the first one.
  other.postMessage({ dead: 'another' });
  await Promise.resolve();
  other.onmessage = () => other.postMessage({ bearer: dead, since: Date.now(), generation: 0 });
  await client.decisionModels();
  expect(sent('/v1/decisions/models')[1]).not.toBe(dead);
});

it('gives up on a signer that never arrives', async () => {
  vi.resetModules();
  const stop = new AbortController();
  vi.spyOn(AbortSignal, 'timeout').mockReturnValue(stop.signal);
  const { identityLogin } = await import('./identity-transport');
  gateway.mockReturnValueOnce(new Promise(() => {}));
  const login = identityLogin().catch((error: unknown) => error);
  await vi.waitFor(() => expect(calls('/v1/identity/signer')).toHaveLength(1));
  stop.abort(new DOMException('late', 'TimeoutError'));
  expect(await Promise.race([login, new Promise(resolve => { setTimeout(resolve, 200, 'waits'); })])).toMatchObject({ name: 'TimeoutError' });
  vi.restoreAllMocks();
});

it('tells the gateway only about the drafts of this person', async () => {
  vi.resetModules();
  const { dirtySessionIds, draftMessageKey, writeDraftMessage } = await import('./draft-messages');
  for (const reader of ['alice', 'bob']) {
    localStorage.setItem('vis.identity.reader', reader);
    writeDraftMessage(draftMessageKey(location.origin, `sid-${reader}`), { text: 'words' });
  }
  expect(dirtySessionIds(location.origin)).toEqual(['sid-bob']);
});

it('names no session of another person in the memory report', async () => {
  const sources = new Map<string, () => Iterable<{ title?: string }>>();
  vi.doMock('./perf', async (original) => ({
    ...await original<typeof import('./perf')>(),
    registerMemorySource: (name: string, collect: () => Iterable<{ title?: string }>) => sources.set(name, collect),
  }));
  const open = await openTab();
  vi.doUnmock('./perf');
  await open().decisionModels();
  for (const [title, conn] of [['private', { token: 'secret' }], ['mine', {}]] as const) {
    gateway.mockImplementationOnce(async () => new Response(JSON.stringify({ id: title, title })));
    await open(conn).session(title);
  }
  const titles = Array.from(sources.get('gateway snapshots')!(), cell => cell.title).filter(Boolean);
  expect(titles).not.toContain('private');
  expect(titles).toContain('mine');
});

it('remembers a refusal that comes after a newer login', async () => {
  vi.resetModules();
  const { sharedLogin } = await import('./identity-client');
  const signer = {} as WebAssembly.Module;
  const other = new Channel();
  const login = (digit: string) => `Vis-Identity ${id.map(n => n.toString(16).padStart(2, '0')).join('')}.${digit.repeat(128)}`;
  tickets.push('b'.repeat(128));
  other.onmessage = () => other.postMessage({ bearer: login('b'), since: Date.now(), generation: 0 });
  expect(await sharedLogin(signer)).toBe(login('b'));
  expect(await sharedLogin(signer, login('a'))).toBe(login('b'));
  // The newer login ends, and a sleeping tab offers the old one.
  other.postMessage({ dead: login('b') });
  await Promise.resolve();
  other.onmessage = () => other.postMessage({ bearer: login('a'), since: Date.now(), generation: 0 });
  expect(await sharedLogin(signer)).not.toBe(login('a'));
});

it('refreshes the entire member batch when one upload expires', async () => {
  const fallback = gateway.getMockImplementation()!;
  let uploads = 0;
  let turns = 0;
  gateway.mockImplementation(async (input, init) => {
    const { route } = gatewayCall(new URL(input, location.origin), init);
    if (route === 'uploadAttachment') return Response.json({ upload_id: `file${++uploads}`, size: 3 }, { status: 201 });
    if (route === 'submitTurn') {
      if (++turns === 1) return Response.json({ error: { type: 'invalid-upload', message: 'Upload again', upload_ids: ['file1'] } }, { status: 400 });
      return Response.json({ turn_id: 't' }, { status: 202 });
    }
    return fallback(input, init);
  });
  localStorage.setItem('vis.identity.role', 'member');
  const client = (await openTab())();
  await client.submitTurn('s', 'Compare', {
    attachments: ['first.png', 'second.png'].map(filename => ({ filename, media_type: 'image/png', base64: 'AAAA' })),
  });
  expect(turns).toBe(2);
  expect(uploads).toBe(4);
});

it('sends a member attachment as an upload ID on the ordinary signed turn route', async () => {
  const fallback = gateway.getMockImplementation()!;
  gateway.mockImplementation(async (input, init) => {
    const call = gatewayCall(new URL(input, location.origin), init);
    if (call.route === 'uploadAttachment') return Response.json({ upload_id: 'photo', size: 3 }, { status: 201 });
    if (call.route === 'submitTurn') return Response.json({ turn_id: 't' }, { status: 202 });
    return fallback(input, init);
  });
  localStorage.setItem('vis.identity.role', 'member');
  const client = (await openTab())();
  await client.submitTurn('s', 'Describe it', {
    displayRequest: 'Look', idempotencyKey: 'key', model: 'm',
    extraBody: { custom: true }, turnFeatures: { voice_projection: true },
    comments: [{ view_id: 'view', node_id: 'node', thread_id: 'thread' }],
    attachments: [{ filename: 'shot.png', media_type: 'image/png', base64: 'AAAA', reference: '[IMAGE:aaaaaaaaaaaa]' }],
  });
  const calls = gateway.mock.calls.map(([url, init]) => gatewayCall(new URL(url, location.origin), init));
  const upload = calls.find(({ route }) => route === 'uploadAttachment');
  const turn = calls.find(({ route }) => route === 'submitTurn');
  expect(upload).toMatchObject({ params: { sid: 's' }, query: { filename: 'shot.png', media_type: 'image/png' } });
  expect(upload?.init.body).toBeInstanceOf(Blob);
  expect(upload?.headers.get('authorization')).toMatch(/^Vis-Identity /);
  expect(turn?.headers.get('authorization')).toBe(upload?.headers.get('authorization'));
  expect(turn?.body).toEqual({
    request: 'Describe it', display_request: 'Look', idempotency_key: 'key',
    attachments: [{ upload_id: 'photo' }],
  });
});

it('reads a stored member preview through the signed session attachment route', async () => {
  const fallback = gateway.getMockImplementation()!;
  gateway.mockImplementation(async (input, init) => {
    const call = gatewayCall(new URL(input, location.origin), init);
    if (call.route === 'turnAttachment' && call.headers.get('authorization')?.startsWith('Vis-Identity ')) {
      if (call.params.aid === 'missing') return Response.json({ error: { type: 'not-found', message: 'Gone' } }, { status: 404 });
      return new Response('Device notes', { headers: { 'Content-Type': 'text/plain' } });
    }
    return fallback(input, init);
  });
  localStorage.setItem('vis.identity.role', 'member');
  const client = (await openTab())();
  expect(await client.turnAttachmentStreamUrl('s', 't', 'a')).toBeNull();
  const file = await client.fetchAttachmentBlob('s', 't', 'a');
  expect(await file.text()).toBe('Device notes');
  const preview = gateway.mock.calls.map(([url, init]) => gatewayCall(new URL(url, location.origin), init))
    .find(({ route }) => route === 'turnAttachment');
  expect(preview?.params).toEqual({ sid: 's', tid: 't', aid: 'a' });
  await expect(client.fetchAttachmentBlob('s', 't', 'missing')).rejects.toMatchObject({ status: 404 });
  expect(gateway.mock.calls.map(([url, init]) => gatewayCall(new URL(url, location.origin), init))
    .some(({ route }) => route === 'turnAttachments')).toBe(false);
});

it('asks as a member only for what the gateway gives a member', async () => {
  const bodies: Record<string, unknown>[] = [];
  const urls: string[] = [];
  gateway.mockImplementation(async (input: string, init: RequestInit = {}) => {
    const path = input.replace(location.origin, '');
    const json = (body: unknown, status = 200) => new Response(JSON.stringify(body), { status });
    if (path === '/v1/identity/signer') return new Response(new Uint8Array([0, 97, 115, 109, 1, 0, 0, 0]));
    if (path.endsWith('/begin')) return json({ attempt: id, document: 'login' });
    if (path.endsWith('/finish')) return json({ ticket: '1'.repeat(128) });
    urls.push(path);
    if (init.method === 'POST') bodies.push(JSON.parse(String(init.body)) as Record<string, unknown>);
    if (path.endsWith('/turns')) return json({ turn_id: 't' }, 202);
    if (init.method === 'POST') return json({ id: 's', root: '/bob' }, 201);
    return json({
      id: 's', attach: { epoch: 'e', cursor: 3 }, queued_turns: [], queue_paused: null,
      transcript: { turns: [], total: 0, offset: 0, has_more: false },
    });
  });
  localStorage.setItem('vis.identity.role', 'member');
  const client = (await openTab())();
  expect(client.isMember).toBe(true);
  await client.createSession({ title: 'Mine', root: '/bob', extensions: ['x'], idempotencyKey: 'k' });
  await client.submitTurn('s', 'Hello', { model: 'm', displayRequest: 'Hello', idempotencyKey: 'k2' });
  expect(bodies).toEqual([
    { title: 'Mine', channel: 'web', idempotency_key: 'k' },
    { request: 'Hello', display_request: 'Hello', idempotency_key: 'k2' },
  ]);
  const opened = await client.openSession('s', new AbortController().signal);
  expect(opened).toMatchObject({ attach: { epoch: 'e', cursor: 3 }, model: { model: null }, liveViews: [] });
  expect(urls.at(-1)).toContain('?include=queued,transcript&');
  // A closed read answers empty and asks nothing.
  const count = urls.length;
  expect(await Promise.all([
    client.defaultModel(), client.fetchTurnAttachments('s', 't'), client.sessionArtifacts('s'),
    client.privateLinkRoute(), client.suggestFiles('s', 'a'), client.machineOrder(['b', 'a']),
    client.sessionAppLaunchers('s'),
  ])).toEqual([null, [], [], null, [], ['b', 'a'], []]);
  expect(urls).toHaveLength(count);
  // A token acts for the owner.
  expect((await openTab())({ token: 'secret' }).isMember).toBe(false);
});
