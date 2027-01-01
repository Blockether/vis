import { afterEach, expect, it, vi } from 'vitest';
import { browserLogin, signDeviceApproval } from './browser-join';
import { captureGatewayTime } from './identity-client-clock';
import { returnQr } from './enrollment';
import { joinGateway, pinGateway, saveRole, signIn, toHex } from './identity-client';
import { invitations } from './identity-people';

const gateway = Array(32).fill(1);
const issued = 1_800_000_000_000;
const module = {} as WebAssembly.Module;
const origin = 'https://gateway.example';
const bytes = (text: string) => new TextEncoder().encode(text);
const digest = async (data: Uint8Array<ArrayBuffer>) => new Uint8Array(await crypto.subtle.digest('SHA-256', data));
const evidenceId = async (genesis: string) => Array.from(await digest(bytes(`vis:identity:genesis\0${genesis}`)));
const operation = (path: string) => path.split('/').slice(3).join('/');
const loginChannel = () => ({
  gatewayId: new Uint8Array(gateway), gatewayEpoch: 0, closed: new AbortController().signal,
});
const loginDocument = JSON.stringify({
  action: 'authenticate', client: Array(32).fill(2),
  credential: { client_purpose: 'interactive', epochs: [0, 0, 0], generation: 0,
    human: Array(32).fill(3), refresh: false, surface: 'browser' },
  epoch: 0, expires_at: issued + 60_000, gateway, issued_at: issued, nonce: Array(32).fill(4),
});
afterEach(() => { vi.restoreAllMocks(); vi.unstubAllGlobals(); localStorage.clear(); });

it.each([0, 5_000])('lets a freshly issued login reach local key lookup with %i ms clock lag', async lag => {
  vi.spyOn(Date, 'now').mockReturnValue(issued - lag);
  const storage = new Error('Reached local key lookup');
  vi.stubGlobal('indexedDB', { open() { throw storage; } });
  await expect(browserLogin(module, loginChannel(), loginDocument, captureGatewayTime()(String(issued)))).rejects.toBe(storage);
});

it.each([null, '1800000000000, 1800000000000', '1e12', '9007199254740992', String(issued - 1)])(
  'will not use a missing, invalid or earlier timestamp (%s) to sign in', async header => {
    vi.spyOn(Date, 'now').mockReturnValue(issued - 5_000);
    const open = vi.fn();
    vi.stubGlobal('indexedDB', { open });
    await expect(browserLogin(module, loginChannel(), loginDocument, captureGatewayTime()(header))).rejects.toThrow('Invalid login');
    expect(open).not.toHaveBeenCalled();
  },
);

it('charges elapsed request time against a login even when the browser wall clock does not advance', async () => {
  vi.spyOn(Date, 'now').mockReturnValue(issued - 5_000);
  const mono = vi.spyOn(performance, 'now').mockReturnValue(100);
  const sample = captureGatewayTime();
  mono.mockReturnValue(110);
  const open = vi.fn();
  vi.stubGlobal('indexedDB', { open });
  await expect(browserLogin(module, loginChannel(), loginDocument, sample(String(issued + 59_990)))).rejects.toThrow('Inactive login');
  expect(open).not.toHaveBeenCalled();
});

// Stand in for only the browser storage and WASM edges. Use the actual keys' wrapping,
// document reconstruction, pinned invitation, channel state and receipt checks.
async function browserKeys() {
  vi.stubGlobal('isSecureContext', true);
  vi.stubGlobal('location', { origin, host: new URL(origin).host });
  async function wrap(role: 'client' | 'human') {
    const key = await crypto.subtle.generateKey({ name: 'AES-GCM', length: 256 }, false, ['encrypt', 'decrypt']);
    const iv = new Uint8Array(12);
    const evidence = bytes(JSON.stringify([role, '', '']));
    const ciphertext = await crypto.subtle.encrypt({ name: 'AES-GCM', iv, additionalData: bytes(`vis:${role}:${origin}`) }, key, new Uint8Array(64));
    return { key, iv, evidence, ciphertext };
  }
  const row = { ...await wrap('client'), human: await wrap('human') };
  const documents: string[] = [];
  vi.stubGlobal('indexedDB', {
    open() {
      const tx = { objectStore: () => ({ get: () => ({ result: row }) }), oncomplete: () => {} };
      const request = { result: { transaction: () => tx, close() {} }, onsuccess: () => {} };
      queueMicrotask(() => { request.onsuccess(); tx.oncomplete(); });
      return request;
    },
  });
  vi.spyOn(WebAssembly, 'Instance').mockImplementation(function (_module, imports) {
    const memory = new WebAssembly.Memory({ initial: 1 });
    const proof = bytes('proof');
    const sign = () => {
      new Uint8Array(memory.buffer).set(proof);
      (imports!.browser.write_proof as (ptr: number, len: number) => void)(0, proof.length);
      return 1;
    };
    function signDocument(size: number) {
      (imports!.browser.read_document as (ptr: number, len: number) => void)(0, size);
      documents.push(new TextDecoder().decode(new Uint8Array(memory.buffer, 0, size)));
      return sign();
    }
    return { exports: { memory, enrollment: (_human: boolean, _len: number, size: number) => size ? signDocument(size) : 1, application_profile: sign } };
  });
  return documents;
}

it('signs the exact Native Interactive enrollment target, never a browser fallback', async () => {
  vi.spyOn(Date, 'now').mockReturnValue(issued);
  const documents = await browserKeys();
  const human = await evidenceId('human');
  const client = Array(32).fill(5);
  const terms = { client_nonce: Array(32).fill(6), client_purpose: 'interactive', gateway_epoch: 0,
    human, human_epoch: 0, surface: 'native' };
  const challenge = { action: 'enroll', client, enrollment: terms, epoch: 0,
    expires_at: issued + 60_000, gateway, issued_at: issued, nonce: Array(32).fill(4) };
  const raw = JSON.stringify(challenge);
  const channel = loginChannel();
  const id = Uint8Array.from(client);
  await expect(signDeviceApproval(module, channel, raw, id, 'browser')).rejects.toThrow('Wrong challenge');
  for (const changed of [
    { ...challenge, enrollment: { ...terms, surface: 'browser' } },
    { ...challenge, enrollment: { ...terms, client_purpose: 'automation' } },
    { ...challenge, enrollment: { ...terms, human: client } },
    { ...challenge, client: gateway },
    { ...challenge, gateway: client },
  ]) {
    await expect(signDeviceApproval(module, channel, JSON.stringify(changed), id, 'native')).rejects.toThrow();
  }
  expect(documents).toEqual([]);
  await expect(signDeviceApproval(module, channel, raw, id, 'native')).resolves.toEqual(bytes('proof'));
  expect(documents).toEqual([raw]);
});

it.each([false, true])('signs only the requested renewal mode (refresh=%s)', async refresh => {
  vi.spyOn(Date, 'now').mockReturnValue(issued);
  const documents = await browserKeys();
  const challenge = JSON.stringify({
    action: 'authenticate', client: await evidenceId('client'),
    credential: { client_purpose: 'interactive', epochs: [0, 0, 0], generation: 1,
      human: await evidenceId('human'), refresh, surface: 'browser' },
    epoch: 0, expires_at: issued + 60_000, gateway, issued_at: issued, nonce: Array(32).fill(4),
  });
  const time = captureGatewayTime()(String(issued));
  await expect(browserLogin(module, loginChannel(), challenge, time, !refresh)).rejects.toThrow();
  expect(documents).toEqual([]);
  await expect(browserLogin(module, loginChannel(), challenge, time, refresh)).resolves.toEqual({ proof: bytes('proof'), generation: 1 });
  expect(documents).toEqual([challenge]);
});

it('signs in and issues an invitation with different timestamp samples on their own responses', async () => {
  vi.spyOn(Date, 'now').mockReturnValue(issued - 5_000);
  vi.stubGlobal('BroadcastChannel', undefined);
  await browserKeys();
  pinGateway(new Uint8Array(gateway), 'owner');
  const client = await evidenceId('client');
  const challenge = JSON.parse(loginDocument);
  challenge.client = client;
  challenge.credential.human = await evidenceId('human');
  const call = vi.fn(async (path: string, init: RequestInit) => {
    expect(init).toMatchObject({ mode: 'same-origin', redirect: 'error', cache: 'no-store' });
    switch (operation(path)) {
      case 'login/begin':
        expect(JSON.parse(String(init.body))).toEqual({ client });
        return Response.json({ attempt: gateway, document: JSON.stringify(challenge) }, {
          headers: { 'x-vis-gateway-time-ms': String(issued) },
        });
      case 'login/finish':
        expect(JSON.parse(String(init.body))).toEqual({ attempt: gateway, proof: 'proof' });
        return Response.json({ ticket: 'ab'.repeat(64) });
      case 'invite':
        expect(new Headers(init.headers).get('authorization')).toMatch(/^Vis-Identity /);
        return Response.json({ expires_at: issued + 61_000, pages: [] }, {
          headers: { 'x-vis-gateway-time-ms': String(issued + 1_000) },
        });
      default: throw new Error('Unexpected identity operation');
    }
  });
  vi.stubGlobal('fetch', call);
  const access = invitations(await signIn(module, new AbortController().signal), 'gateway');
  expect((await access.issue()).remainingMs()).toBeGreaterThan(0);
  expect(call.mock.calls.map(([path]) => operation(path))).toEqual(['login/begin', 'login/finish', 'invite']);
});

it.each(['fresh', 'slow gateway', 'missing time', 'expired in transit', 'future challenge', 'wrong nonce'] as const)(
  'handles a %s applicant reply with the browser clock behind', async scenario => {
    vi.spyOn(Date, 'now').mockReturnValue(issued - 5_000);
    const mono = vi.spyOn(performance, 'now').mockReturnValue(100);
    await browserKeys();
    const scan = `vis://invite/person/${toHex(await digest(new Uint8Array(gateway)))}#${'ab'.repeat(32)}`;
    const call = vi.fn(async (path: string, init: RequestInit) => {
      switch (operation(path)) {
        case 'status': return Response.json({ gateway });
        case 'join/begin': {
          const { human, client, nonce, scan: link } = JSON.parse(String(init.body));
          expect(link).toBe(scan);
          const id = (evidence: string) => evidenceId(JSON.parse(evidence)[0]);
          const expires_at = issued + 55_000;
          const issued_at = scenario === 'future challenge' ? issued + 1 : issued;
          const document = JSON.stringify({ action: 'enroll', client: await id(client), client_invitation: {
            enrollment: { client_nonce: scenario === 'wrong nonce' ? [] : nonce, client_purpose: 'interactive', gateway_epoch: 0,
              human: await id(human), human_epoch: 0, surface: 'browser' },
            expires_at, link, pinned_human: null,
          }, epoch: 0, expires_at: issued_at + 60_000, gateway, issued_at, nonce: Array(32).fill(4) });
          const qr = await returnQr({ mode: 'person', document: bytes(document), humanProof: bytes('proof'), clientProof: bytes('proof') });
          receipt = Array.from(await digest(bytes(qr)));
          if (scenario === 'expired in transit') mono.mockReturnValue(110);
          if (scenario === 'slow gateway') mono.mockReturnValue(30_110);
          const at = scenario === 'slow gateway' ? issued + 30_000 : scenario === 'expired in transit' ? expires_at - 10 : issued;
          return Response.json({ attempt: gateway, document, epoch: 0, expires_at }, {
            headers: scenario === 'missing time' ? {} : { 'x-vis-gateway-time-ms': String(at),
              'x-vis-gateway-work-ms': scenario === 'slow gateway' ? '30000' : '0' },
          });
        }
        case 'join/finish': return Response.json({ receipt });
        default: throw new Error('Unexpected identity operation');
      }
    });
    let receipt: number[];
    vi.stubGlobal('fetch', call);
    const prompt = await joinGateway(module, scan, new AbortController().signal);
    expect(prompt).not.toBeNull();
    expect(prompt!.existingIdentity).toBe(true);
    const consent = { enroll: true, storeLocally: false };
    const valid = scenario === 'fresh' || scenario === 'slow gateway';
    expect(await prompt!.join(consent)).toBe(valid);
    expect(await prompt!.join(consent)).toBe(false);
    expect(call.mock.calls.map(([path]) => operation(path))).toEqual([
      'status', 'join/begin', ...(valid ? ['join/finish'] : []),
    ]);
    if (valid) {
      expect(prompt!.pendingQr()).toMatch(/^vis:\/\/applicant#/);
      const retry = await joinGateway(module, scan, new AbortController().signal);
      expect(retry?.displayName).toBe('');
      localStorage.removeItem('vis.identity.firstJoin');
      const older = await joinGateway(module, scan, new AbortController().signal);
      expect(older?.uncertainJoin).toBe(true);
      expect(older?.displayName).toBeUndefined();
      saveRole('member');
      const returning = await joinGateway(module, scan, new AbortController().signal);
      expect(returning?.uncertainJoin).toBeUndefined();
      expect(returning?.displayName).toBeUndefined();
      mono.mockReturnValue(55_100);
      expect(prompt!.pendingQr()).toBeNull();
    } else {
      expect(prompt!.pendingQr()).toBeNull();
    }
  },
);
