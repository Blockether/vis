// Build the browser_join example for wasm32-unknown-unknown in release mode.
// This is an offline signer test, not a gateway or transport test.
import assert from 'node:assert/strict';
import { createHash, createHmac, verify } from 'node:crypto';
import { readFileSync } from 'node:fs';
import { transformSync } from 'oxc-transform-react';
import { chromium, webkit } from 'playwright';

const wasm = readFileSync(new URL('../../../target/wasm32-unknown-unknown/release/examples/browser_join.wasm', import.meta.url));
const scripts = new Map(['browser-join', 'browser-identity', 'enrollment', 'identity-client-clock'].map(name => {
  const source = readFileSync(new URL(`../src/lib/${name}.ts`, import.meta.url), 'utf8');
  return [`/${name}`, transformSync(`${name}.ts`, source).code];
}));

// Independently check both components against the public genesis with Node's OpenSSL.
function check(evidence, proof, document, typ) {
  const [genesis] = JSON.parse(evidence);
  const { identity } = JSON.parse(genesis);
  const envelope = JSON.parse(proof);
  assert.equal(envelope.payload, Buffer.from(document).toString('base64url'));
  const keys = [ ['ML-DSA-65', '308207b2300b0609608648016503040312038207a100'], ['Ed25519', '302a300506032b6570032100'] ];
  const id = createHash('sha256').update('vis:identity:genesis\0').update(genesis).digest();
  const hash = createHash('sha256').update('vis:jws:ML-DSA-65+Ed25519\0').update(id).update(Buffer.alloc(8));
  for (const [alg] of keys) hash.update(Buffer.from(identity[alg], 'base64url'));
  const kid = hash.digest('base64url');
  assert.equal(envelope.signatures.length, 2);
  const signatures = new Map(envelope.signatures.map(item => [item.protected, item.signature]));
  for (const [alg, prefix] of keys) {
    const header = Buffer.from(JSON.stringify({ alg, kid, typ })).toString('base64url');
    const signature = signatures.get(header);
    const key = Buffer.concat([Buffer.from(prefix, 'hex'), Buffer.from(identity[alg], 'base64url')]);
    assert(verify(null, Buffer.from(`${header}.${envelope.payload}`), { key, type: 'spki', format: 'der' }, Buffer.from(signature, 'base64url')));
  }
}

async function exercise(change) {
  const [{ prepareBrowserJoin }, response] = await Promise.all([import('/browser-join'), fetch('/join.wasm')]);
  if (!response.ok) throw new Error('Missing local signer');
  const module = await WebAssembly.compile(await response.arrayBuffer());
  const enc = new TextEncoder();
  const text = bytes => new TextDecoder().decode(bytes);
  const digest = async bytes => Array.from(new Uint8Array(await crypto.subtle.digest('SHA-256', bytes)));
  const id = evidence => digest(enc.encode(`vis:identity:genesis\0${JSON.parse(text(evidence))[0]}`));
  const gatewayId = new Uint8Array(32).fill(5);
  const scan = `vis://invite/person/${(await digest(gatewayId)).map(n => n.toString(16).padStart(2, '0')).join('')}#${'af'.repeat(32)}`;
  const expiresAt = Date.now() + 59000;
  let sent, client, human;
  const prompt = await prepareBrowserJoin(scan, {
    scan, gatewayId, expiresAt: expiresAt + 500, gatewayEpoch: 1, mode: 'person', inviter: 'Alice', machine: 'Home',
    active: () => true,
    async challenge(keys) {
      client = text(keys.client);
      human = text(keys.human);
      const issued_at = Date.now();
      const enrollment = { client_nonce: [...keys.clientNonce], client_purpose: 'interactive', gateway_epoch: 1,
        human: await id(keys.human), human_epoch: 0, surface: 'browser' };
      const document = { action: 'enroll', client: await id(keys.client),
        client_invitation: { enrollment, expires_at: expiresAt, link: scan, pinned_human: null },
        epoch: 0, expires_at: issued_at + 60000, gateway: [...gatewayId], issued_at, nonce: Array(32).fill(3) };
      if (change === 'role') enrollment.client_purpose = 'service';
      if (change === 'nonce') enrollment.client_nonce[0] ^= 1;
      if (change === 'pin') document.gateway[0] ^= 1;
      if (change === 'link') document.client_invitation.link += 'x';
      if (change === 'human') enrollment.human = document.client;
      if (change === 'client') document.client = enrollment.human;
      if (change === 'epoch') enrollment.gateway_epoch++;
      if (change === 'expiry') document.expires_at++;
      if (change === 'surface') enrollment.surface = 'native';
      if (change === 'dismiss') prompt.dismiss();
      const tick = performance.now();
      const end = change === 'late' ? expiresAt + 60000 : change === 'past' ? Date.now() - 1 : expiresAt;
      if (change === 'late' || change === 'past') document.client_invitation.expires_at = end;
      return { document: enc.encode(JSON.stringify(document) + (change === 'space' ? ' ' : '')), expiresAt: end,
        gatewayTime: { at: Date.now(), elapsed: () => performance.now() - tick } };
    },
    async submit({ document, humanProof, clientProof }) {
      sent = { document: text(document), humanProof: text(humanProof), clientProof: text(clientProof) };
      if (change === 'refuse') throw new Error('Rejected');
    },
  }, module);
  const ok = await prompt.join({ enroll: true, storeLocally: change !== 'consent' });
  return { ok, sent, human, client, qr: prompt.pendingQr() };
}

async function exerciseOwner(change) {
  const [{ enrollOwner }, response] = await Promise.all([import('/browser-join'), fetch('/join.wasm')]);
  if (!response.ok) throw new Error('Missing local module');
  const module = await WebAssembly.compile(await response.arrayBuffer());
  const lease = new AbortController();
  const gatewayId = new Uint8Array(32).fill(5);
  const id = async evidence => Array.from(new Uint8Array(await crypto.subtle.digest('SHA-256',
    new TextEncoder().encode(`vis:identity:genesis\0${JSON.parse(evidence)[0]}`))));
  let human, client, document, sent;
  const exchange = async args => {
    if (args.length === 2) {
      sent = args;
      return change === 'refuse' ? 'no' : 'ok';
    }
    [human, client] = args;
    const issued_at = Date.now() - (change === 'expired' ? 60000 : 0);
    const enrollment = { client_nonce: args[2], client_purpose: 'interactive', gateway_epoch: 1,
      human: await id(human), human_epoch: 0, surface: 'browser' };
    const body = { action: 'enroll', client: await id(client), enrollment,
      epoch: 0, expires_at: issued_at + 60000, gateway: [...gatewayId], issued_at, nonce: Array(32).fill(3) };
    if (change === 'nonce') enrollment.client_nonce[0] ^= 1;
    if (change === 'role') enrollment.client_purpose = 'automation';
    if (change === 'human') enrollment.human = body.client;
    if (change === 'gateway') body.gateway[0] ^= 1;
    if (change === 'invitation') body.client_invitation = { enrollment };
    if (change === 'closed') lease.abort();
    document = JSON.stringify(body);
    return document;
  };
  const ok = await enrollOwner(module, { gatewayId, gatewayEpoch: 1, closed: lease.signal }, exchange)
    .then(() => true, () => false);
  return { ok, sent, human, client, document };
}

// The browser derives the challenge itself. A module without the owner view must refuse.
async function exerciseClaim(human, view) {
  const [{ signOwnerClaim }, response] = await Promise.all([import('/browser-join'), fetch('/join.wasm')]);
  const module = await WebAssembly.compile(await response.arrayBuffer());
  if (!view) {
    const { Instance } = WebAssembly;
    WebAssembly.Instance = function (...args) {
      const { exports } = new Instance(...args);
      return { exports: { ...exports, installation_owner: undefined } };
    };
  }
  const secret = new Uint8Array(32).fill(9);
  return signOwnerClaim(module, new TextEncoder().encode(human), new Uint8Array(32).fill(5), secret)
    .then(proof => new TextDecoder().decode(proof), () => null);
}

// A new device of the owner has no key of the person.
async function exerciseDevice({ change, human }) {
  const [{ enrollDevice, browserLogin, signDeviceApproval }, response] = await Promise.all([import('/browser-join'), fetch('/join.wasm')]);
  const module = await WebAssembly.compile(await response.arrayBuffer());
  const lease = new AbortController();
  const gatewayId = new Uint8Array(32).fill(5);
  const channel = { gatewayId, gatewayEpoch: 1, closed: lease.signal };
  const id = async evidence => Array.from(new Uint8Array(await crypto.subtle.digest('SHA-256',
    new TextEncoder().encode(`vis:identity:genesis\0${JSON.parse(evidence)[0]}`))));
  const owner = await id(human);
  let client, document;
  const result = await enrollDevice(module, channel, async (evidence, nonce) => {
    client = evidence;
    const issued_at = Date.now() - (change === 'expired' ? 61000 : 0);
    const enrollment = { client_nonce: nonce, client_purpose: 'interactive', gateway_epoch: 1,
      human: owner, human_epoch: 0, surface: 'browser' };
    const body = { action: 'enroll', client: await id(evidence), enrollment,
      epoch: 0, expires_at: issued_at + 60000, gateway: [...gatewayId], issued_at, nonce: Array(32).fill(3) };
    if (change === 'nonce') enrollment.client_nonce = nonce.map(n => n ^ 1);
    if (change === 'human') enrollment.human = body.client;
    if (change === 'short') enrollment.human = [1];
    if (change === 'client') body.client = owner;
    if (change === 'gateway') body.gateway[0] ^= 1;
    if (change === 'invitation') body.client_invitation = { enrollment };
    if (change === 'closed') lease.abort();
    document = JSON.stringify(body);
    return document;
  }).catch(() => null);
  if (!result) return { ok: false, client };
  const device = await id(client);
  const login = async (pinned, refresh, expected = refresh) => {
    const tick = performance.now();
    const issued_at = Date.now();
    const document = JSON.stringify({
      action: 'authenticate', client: device,
      credential: { client_purpose: 'interactive', epochs: [1, 0, 0], generation: Number(refresh), human: owner, refresh, surface: 'browser' },
      epoch: 0, expires_at: issued_at + 60000, gateway: [...gatewayId], issued_at, nonce: Array(32).fill(4),
    });
    const signed = await browserLogin(module, { ...channel, owner: pinned && new Uint8Array(pinned) }, document,
      { at: issued_at, elapsed: () => performance.now() - tick }, expected).catch(() => null);
    return signed && { document, proof: new TextDecoder().decode(signed.proof), generation: signed.generation };
  };
  return { ok: true, client, device, document, proof: result.proof, isOwner: String(result.human) === String(owner),
    first: await login(owner, false), renewal: await login(owner, true),
    refused: [await login(device, false), await login(undefined, false), await login(owner, false, true), await login(owner, true, false)],
    approves: await signDeviceApproval(module, { gatewayId, gatewayEpoch: 1 }, document, new Uint8Array(device)).then(() => true, () => false) };
}

// The browser with the key of the person decides about devices.
async function exerciseApproval({ document, client }) {
  const [{ signDeviceApproval, signDeviceRemoval, enrollDevice }, response] = await Promise.all([import('/browser-join'), fetch('/join.wasm')]);
  const module = await WebAssembly.compile(await response.arrayBuffer());
  const gatewayId = new Uint8Array(32).fill(5);
  const channel = { gatewayId, gatewayEpoch: 1 };
  const text = proof => new TextDecoder().decode(proof);
  const refused = promise => promise.then(() => false, () => true);
  const id = new Uint8Array(client);
  let asked = false;
  return {
    approval: text(await signDeviceApproval(module, channel, document, id)),
    removal: text(await signDeviceRemoval(module, gatewayId, id)),
    refusals: [
      await refused(signDeviceApproval(module, channel, document, gatewayId)),
      await refused(signDeviceApproval(module, { gatewayId: id, gatewayEpoch: 1 }, document, id)),
      await refused(signDeviceApproval(module, channel, `${document} `, id)),
      await refused(enrollDevice(module, { ...channel, closed: new AbortController().signal }, async () => { asked = true; return ''; })),
      !asked,
    ],
  };
}

function ownerChallenge() {
  const hmac = (key, data) => createHmac('sha256', key).update(data).digest();
  const gateway = Buffer.alloc(32, 5);
  const challenge = hmac(hmac(Buffer.alloc(32, 9), gateway), 'vis:owner:proof');
  return JSON.stringify({ challenge: [...challenge], gateway: [...gateway] });
}

async function checkDeviceLogin(browserPage, human) {
  const added = await browserPage.evaluate(exerciseDevice, { change: 'valid', human });
  assert(added.ok && added.isOwner);
  check(added.client, added.proof, added.document, 'vis-client-proof+jws');
  check(added.client, added.first.proof, added.first.document, 'vis-client-proof+jws');
  check(added.client, added.renewal.proof, added.renewal.document, 'vis-client-proof+jws');
  assert.equal(added.first.generation, 0);
  assert.equal(added.renewal.generation, 1);
  assert.deepEqual(added.refused, [null, null, null, null]);
  return added;
}

for (const engine of [chromium, webkit]) {
  const browser = await engine.launch();
  try {
    const unexpected = [];
    const open = async () => {
    const page = await (await browser.newContext({ serviceWorkers: 'block' })).newPage();
    await page.route('**/*', route => {
      const { origin, pathname } = new URL(route.request().url());
      if (origin === 'https://join.invalid') {
        if (pathname === '/') return route.fulfill({ contentType: 'text/html', body: '<!doctype html>' });
        if (scripts.has(pathname)) return route.fulfill({ contentType: 'text/javascript', body: scripts.get(pathname) });
        if (pathname === '/join.wasm') return route.fulfill({ contentType: 'application/wasm', body: wasm });
      }
      unexpected.push(pathname);
      return route.abort();
    });
    await page.goto('https://join.invalid/');
    return page;
    };
    const page = await open();
    if (process.argv.includes('--login')) {
      const owner = await page.evaluate(exerciseOwner, 'valid');
      assert(owner.ok);
      await checkDeviceLogin(await open(), owner.human);
      assert.deepEqual(unexpected, []);
      console.log(`${engine.name()}: both hybrid signatures verified for login and renewal`);
      continue;
    }
    assert.equal((await page.evaluate(exercise, 'consent')).client, undefined);
    const first = await page.evaluate(exercise, 'valid');
    assert(first.ok);
    assert.match(first.qr, /^vis:\/\/applicant#[a-f0-9]{64}$/);
    check(first.client, first.sent.clientProof, first.sent.document, 'vis-client-proof+jws');
    check(first.human, first.sent.humanProof, first.sent.document, 'vis-client-enrollment+jws');
    await page.reload();
    for (const change of ['role', 'nonce', 'pin', 'link', 'human', 'client', 'epoch', 'expiry', 'surface', 'dismiss', 'space', 'late', 'past', 'refuse']) {
      const result = await page.evaluate(exercise, change);
      assert.equal(result.ok, false, change);
      assert.equal(result.qr, null);
      assert.equal(Boolean(result.sent), change === 'refuse');
      assert.equal(result.client, first.client);
      assert.equal(result.human, first.human);
    }
    const owner = await page.evaluate(exerciseOwner, 'valid');
    assert(owner.ok);
    check(owner.human, owner.sent[0], owner.document, 'vis-client-enrollment+jws');
    check(owner.client, owner.sent[1], owner.document, 'vis-client-proof+jws');
    for (const change of ['nonce', 'role', 'human', 'gateway', 'invitation', 'expired', 'closed', 'refuse']) {
      const result = await page.evaluate(exerciseOwner, change);
      assert.equal(result.ok, false, change);
      assert.equal(Boolean(result.sent), change === 'refuse', change);
    }
    const claim = await page.evaluate(({ run, human }) => (0, eval)(`(${run})`)(human, true), { run: exerciseClaim.toString(), human: owner.human });
    check(owner.human, claim, ownerChallenge(), 'vis-installation-owner+jws');
    assert.equal(await page.evaluate(({ run, human }) => (0, eval)(`(${run})`)(human, false), { run: exerciseClaim.toString(), human: owner.human }), null);
    const phone = await open();
    const added = await checkDeviceLogin(phone, owner.human);
    assert.equal(added.approves, false);
    await phone.reload();
    for (const change of ['nonce', 'human', 'short', 'client', 'gateway', 'invitation', 'expired', 'closed']) {
      const result = await phone.evaluate(exerciseDevice, { change, human: owner.human });
      assert.equal(result.ok, false, change);
      assert.equal(result.client, added.client, change);
    }
    const decided = await page.evaluate(exerciseApproval, { document: added.document, client: added.device });
    check(owner.human, decided.approval, added.document, 'vis-client-enrollment+jws');
    const hex = bytes => Buffer.from(bytes).toString('hex');
    check(owner.human, decided.removal, JSON.stringify({ action: 'remove-device', client: hex(added.device), gateway: hex(Buffer.alloc(32, 5)) }), 'vis-revocation+jws');
    assert.deepEqual(decided.refusals, [true, true, true, true, true]);
    // Only a device without a person can forget its key.
    const forget = async () => (await import('/browser-join')).forgetDevice();
    await phone.evaluate(forget);
    const fresh = await phone.evaluate(exerciseDevice, { change: 'valid', human: owner.human });
    assert(fresh.ok && fresh.client !== added.client);
    await page.evaluate(forget);
    const again = await page.evaluate(exerciseApproval, { document: added.document, client: added.device });
    check(owner.human, again.approval, added.document, 'vis-client-enrollment+jws');
    assert.deepEqual(unexpected, []);
    console.log(`${engine.name()}: both hybrid signatures, reload and refusal checks passed`);
  } finally {
    await browser.close();
  }
}
