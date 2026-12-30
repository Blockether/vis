// @vitest-environment jsdom
import { expect, it, vi } from 'vitest';
import {
  openSharedFile, reviewShare, sendShare, withdrawSharedFile,
  SpaceChatRefused, changeSessionSharing, interruptPrivateSessionTurn, permissionRight, privateSessionHistory,
  privateSessionStatus, sendPrivateSessionTurn, spaceHistory, spaceSessions, writeSpaceMessage,
  type SessionShareAction, type SharedSession,
} from './identity-chat';
import { PIN, READER } from './identity-transport';
import { binary, gateway } from './shared-session-fixture';
import type { SpaceRight, SpaceSessionRef, SpaceTurn } from './wire.generated';

// Rust proves both device identities. Substitute only the browser's key and login cache;
// signedFetch, login probes, and all Space requests still use the real transport.
const browser = vi.hoisted(() => ({ login: '' }));
vi.mock('./identity-attach', () => ({ loadSigner: async () => ({}) }));
vi.mock('./identity-client', async (original) => ({
  ...await original<typeof import('./identity-client')>(),
  sharedLogin: async () => browser.login,
}));

it.skipIf(!binary)('shares an ordinary Space session over loopback HTTP', async () => {
  if (!binary) throw new Error('Missing test binary');
  const io = gateway(binary);
  const lifetime = new AbortController();
  const { signal } = lifetime;
  const fetchLoopback = globalThis.fetch;
  const pin = localStorage.getItem(PIN);
  const reader = localStorage.getItem(READER);
  try {
    const { origin, owner, member, human, space, privateSession, turn, attachment } = await io.connect();
    vi.stubGlobal('fetch', (input: string, init?: RequestInit) => {
      const url = new URL(input, location.origin);
      if (url.origin !== location.origin) throw new Error('Unexpected browser origin');
      const headers = new Headers(init?.headers);
      headers.set('Origin', origin);
      return fetchLoopback(`${origin}${url.pathname}${url.search}`, { ...init, headers });
    });
    localStorage.setItem(PIN, 'fixture');
    const use = <T,>(login: string, request: () => Promise<T>) => {
      browser.login = login;
      localStorage.setItem(READER, login === owner ? 'owner' : 'member');
      return request();
    };
    const history = (login: string) => use(login, () => spaceHistory(space, undefined, signal));
    const ownerPage = await history(owner);
    const memberPage = await history(member);
    const { audience } = ownerPage;
    const ownerId = ownerPage.people.find(({ mine }) => mine)?.id;
    expect(ownerId).toMatch(/^[a-f0-9]{64}$/);
    expect(memberPage.people.find(({ mine }) => mine)?.id).toBe(human);
    expect(memberPage.audience).toBe(audience);
    const catalog = (login: string) => use(login, () => spaceSessions(space, audience, signal));
    const ownSession = async () => {
      const row = (await catalog(owner)).find(({ title }) => title === 'Shared planner');
      if (!row) throw new Error('The ordinary session is missing');
      return row;
    };
    const memberSession = async () => {
      const [row] = await catalog(member);
      if (!row) throw new Error('The shared session is missing');
      return row;
    };
    const scope = ({ session, revision }: SharedSession): SpaceSessionRef => ({ space, audience, session, revision });
    const share = (login: string, row: SharedSession, action: SessionShareAction, target?: string, right?: SpaceRight) =>
      use(login, () => changeSessionSharing({ ...scope(row), action, human: target, right }, signal));
    const directQuestion = 'Review the next step privately.';
    const directRequest = '580800a1-e443-48f4-a279-ff9934a98bca';
    const directBody = (ref: SpaceSessionRef) => ({ ...ref, request: directRequest, text: directQuestion });
    const direct = (ref: SpaceSessionRef) => use(member, () => sendPrivateSessionTurn(directBody(ref), signal));
    const status = (ref: SpaceSessionRef, turn: SpaceTurn['id']) =>
      use(member, () => privateSessionStatus(directBody(ref), turn, signal));
    const interrupt = (ref: SpaceSessionRef, turn: SpaceTurn['id']) =>
      use(member, () => interruptPrivateSessionTurn({ ...ref, turn }, signal));
    const read = (ref: SpaceSessionRef) => use(member, () => privateSessionHistory(ref, signal));
    const initial = await ownSession();
    expect(initial).toMatchObject({ owner: ownerId, mine: true, attached: false, permissions: [] });
    expect(initial.session).not.toBe(privateSession);
    expect(await catalog(member)).toEqual([]);
    await share(owner, initial, 'attach');
    const attached = await ownSession();
    expect(attached).toMatchObject({ session: initial.session, attached: true, send: true, permissions: [] });
    expect(await catalog(member)).toEqual([]);
    await share(owner, attached, 'invite', human);
    const [invitation] = await catalog(member);
    expect(invitation).toMatchObject({ mine: false, send: false, permissions: [{ human, state: 'invited' }] });
    expect((await ownSession()).permissions).toEqual([{ human, state: 'invited' }]);

    const plan = { filename: 'plan.txt', media_type: 'text/plain', base64: 'SGVsbG8=' };
    const mention = ({ session, revision }: SharedSession, request: string, file = plan) => use(member, () => writeSpaceMessage({
      space, audience, session, revision, request, mentions: [], text: 'Plan the review.', attachments: [file],
    }, signal));
    await expect(mention(invitation, '3b083b40-c8bb-4efb-925f-b2f4d15b660c')).rejects.toBeInstanceOf(SpaceChatRefused);
    await share(member, invitation, 'accept');
    const [granted] = await catalog(member);
    expect(granted).toMatchObject({ session: attached.session, send: true, permissions: [{ human, state: 'granted' }] });
    expect((await ownSession()).permissions).toEqual([{ human, state: 'granted' }]);
    await expect(direct(scope(granted))).rejects.toBeInstanceOf(SpaceChatRefused);
    await expect(read(scope(granted))).rejects.toBeInstanceOf(SpaceChatRefused);
    const request = 'e350d6a4-3a05-4d25-bd03-765a954e5e0b';
    const id = await mention(granted, request);
    expect(await mention(granted, request)).toBe(id);
    await expect(mention(granted, request, { ...plan, base64: 'T3RoZXI=' })).rejects.toBeInstanceOf(SpaceChatRefused);

    const result = { sender: 'Shared session', session: granted.session, text: 'Selected answer' };
    await vi.waitFor(async () => {
      const { messages } = await history(member);
      expect(messages).toHaveLength(2);
      expect(messages[0]).toMatchObject({ id, mine: true, target: granted.session, status: 'completed' });
      expect(messages[1]).toMatchObject(result);
      expect(JSON.stringify(messages)).not.toContain(privateSession);
    }, { timeout: 8_000 });
    const memberPost = (await history(owner)).messages;
    expect(memberPost).toEqual([expect.objectContaining({ id, mine: false }), expect.objectContaining(result)]);
    expect(memberPost[0]).not.toHaveProperty('status');
    expect(memberPost[0].files).toEqual([{ name: 'plan.txt', media_type: 'text/plain', size: 5 }]);
    const readPlan = () => use(owner, () => openSharedFile(space, id, 5, signal, vi.fn(), 0));
    expect((await readPlan()).size).toBe(5);
    await expect(use(owner, () => withdrawSharedFile(space, id, signal, vi.fn()))).rejects.toBeInstanceOf(SpaceChatRefused);
    await use(member, () => withdrawSharedFile(space, id, signal, vi.fn()));
    await expect(readPlan()).rejects.toBeInstanceOf(SpaceChatRefused);
    await expect(mention(granted, request)).rejects.toBeInstanceOf(SpaceChatRefused);

    const own = await ownSession();
    const ownerPost = () => use(owner, () => writeSpaceMessage({
      ...scope(own), request: '2734ab90-558f-404b-8173-3ce95514bfc5', mentions: [], text: 'Review the plan.',
    }, signal));
    const sent = await ownerPost();
    expect(await ownerPost()).toBe(sent);
    await vi.waitFor(async () => {
      const { messages } = await history(owner);
      expect(messages).toHaveLength(4);
      expect(messages[2]).toMatchObject({ id: sent, mine: true, target: own.session, status: 'completed' });
      expect(messages[3]).toMatchObject(result);
    }, { timeout: 8_000 });
    expect((await memberSession()).send).toBe(true);
    // Ordinary chat never targets the model. The fixture checks its exact call list at EOF.
    const write = (login: string, text: string) => use(login, () => writeSpaceMessage({
      space, audience, text, mentions: [], request: crypto.randomUUID(),
    }, signal));
    const first = await write(member, 'Ready for review.');
    const second = await write(owner, 'Here is the draft.');
    for (const login of [member, owner]) {
      const messages = (await history(login)).messages.slice(-2);
      expect(messages.map(message => message.id)).toEqual([first, second]);
      expect(messages.map(message => message.mine)).toEqual([login === member, login === owner]);
      expect(messages.every(message => !message.session && !message.target)).toBe(true);
    }
    const publicPage = (await history(owner)).messages;
    expect((await history(member)).messages[2]).not.toHaveProperty('status');

    await share(owner, await ownSession(), 'invite', human, 'direct');
    const invitedDirect = await memberSession();
    expect(invitedDirect.permissions).toContainEqual({ human, right: 'direct', state: 'invited' });
    await expect(direct(scope(invitedDirect))).rejects.toBeInstanceOf(SpaceChatRefused);
    await share(member, invitedDirect, 'accept', undefined, 'direct');
    await share(owner, await ownSession(), 'revoke', human);
    const directOnly = await memberSession();
    expect(directOnly).toMatchObject({ send: false, permissions: [{ human, right: 'direct', state: 'granted' }] });
    await expect(mention(directOnly, '25ad4553-009b-43f3-a514-e03980e50d20')).rejects.toBeInstanceOf(SpaceChatRefused);
    await expect(direct({ ...scope(directOnly), session: privateSession })).rejects.toBeInstanceOf(SpaceChatRefused);
    await expect(direct(scope(await ownSession()))).rejects.toBeInstanceOf(SpaceChatRefused);
    const directRef = scope(directOnly);
    await expect(status(directRef, directRequest)).rejects.toBeInstanceOf(SpaceChatRefused);
    const accepted = await direct(directRef);
    expect((await direct(scope(directOnly))).id).toBe(accepted.id);
    const changed = (ref: SpaceSessionRef) => use(member, () => sendPrivateSessionTurn({
      ...ref, request: directRequest, text: 'Different question.',
    }, signal));
    await expect(changed(scope(directOnly))).rejects.toBeInstanceOf(SpaceChatRefused);
    expect(['queued', 'streaming']).toContain(accepted.status);
    await expect(read(directRef)).rejects.toBeInstanceOf(SpaceChatRefused);
    await vi.waitFor(async () => {
      expect(await status(directRef, accepted.id)).toEqual({ id: accepted.id, status: 'streaming' });
    }, { timeout: 8_000 });

    await share(owner, await ownSession(), 'invite', human, 'read');
    const invitedRead = await memberSession();
    expect(invitedRead.permissions).toContainEqual({ human, right: 'read', state: 'invited' });
    await expect(read(scope(invitedRead))).rejects.toBeInstanceOf(SpaceChatRefused);
    await share(member, invitedRead, 'accept', undefined, 'read');
    const readable = scope(await memberSession());
    await expect(read({ ...readable, audience: 'wrong-audience' })).rejects.toBeInstanceOf(SpaceChatRefused);
    await expect(interrupt(readable, accepted.id)).rejects.toBeInstanceOf(SpaceChatRefused);
    const running = { id: accepted.id, question: directQuestion, status: 'streaming' };
    await vi.waitFor(async () => {
      const { turns } = await read(readable);
      expect(turns.find(turn => turn.id === accepted.id)).toEqual(running);
      const earlier = turns.find(turn => turn.question === 'Earlier display question.');
      expect(earlier).toMatchObject({ status: 'completed' });
      expect(earlier).not.toHaveProperty('answer');
      const mentionRows = turns.filter(turn => turn.id !== earlier?.id && turn.id !== accepted.id);
      expect(mentionRows).toEqual([]);
    }, { timeout: 8_000 });

    io.releaseReply();
    const completed = { ...running, status: 'completed', answer: '{"publish":"Direct reply canary","files":[]}' };
    await vi.waitFor(async () => {
      const { turns } = await read(readable);
      expect(turns.filter(turn => turn.question === directQuestion)).toEqual([completed]);
    }, { timeout: 8_000 });
    await expect(changed(readable)).rejects.toBeInstanceOf(SpaceChatRefused);
    expect(await direct(readable)).toMatchObject({ id: accepted.id, status: 'completed' });
    expect((await read(readable)).turns.filter(turn => turn.question === directQuestion)).toEqual([completed]);
    expect((await history(owner)).messages).toEqual(publicPage);
    expect((await history(member)).messages.map(message => message.id)).toEqual(publicPage.map(message => message.id));

    const interruptBody = {
      ...readable, request: '6813048c-570a-4f20-ae8e-87c4324e81ae', text: 'Wait for an interrupt.',
    };
    const active = await use(member, () => sendPrivateSessionTurn(interruptBody, signal));
    expect(active.id).not.toBe(accepted.id);
    await vi.waitFor(async () => {
      expect(await use(member, () => privateSessionStatus(interruptBody, active.id, signal)))
        .toEqual({ id: active.id, status: 'streaming' });
    }, { timeout: 8_000 });
    await share(owner, await ownSession(), 'invite', human, 'interrupt');
    const invitedInterrupt = await memberSession();
    expect(invitedInterrupt.permissions).toContainEqual({ human, right: 'interrupt', state: 'invited' });
    await expect(interrupt(scope(invitedInterrupt), active.id)).rejects.toBeInstanceOf(SpaceChatRefused);
    await share(member, invitedInterrupt, 'accept', undefined, 'interrupt');
    const interruptible = await memberSession();
    expect(interruptible.permissions).toContainEqual({ human, right: 'interrupt', state: 'granted' });
    const interruptRef = scope(interruptible);
    await expect(interrupt(interruptRef, accepted.id)).rejects.toBeInstanceOf(SpaceChatRefused);
    expect((await read(interruptRef)).turns.find(turn => turn.id === active.id)).toHaveProperty('interruptible', true);
    await interrupt(interruptRef, active.id);
    await vi.waitFor(async () => {
      const { turns } = await read(interruptRef);
      expect(turns.find(turn => turn.id === active.id)).toEqual({
        id: active.id, question: interruptBody.text, status: 'cancelled',
      });
    }, { timeout: 8_000 });
    expect((await history(owner)).messages).toEqual(publicPage);
    expect((await read(interruptRef)).turns).toContainEqual(completed);

    const holdBody = {
      ...interruptRef, request: 'c340e7e5-48ef-4ad7-b5bc-6c23803e3feb', text: 'Hold the Direct queue.',
    };
    const hold = await use(member, () => sendPrivateSessionTurn(holdBody, signal));
    await vi.waitFor(async () => {
      expect(await use(member, () => privateSessionStatus(holdBody, hold.id, signal)))
        .toEqual({ id: hold.id, status: 'streaming' });
    }, { timeout: 8_000 });
    const queueRequest = (n: number) => ({
      ...interruptRef, request: `58bf0b1c-b95e-4d4b-b880-${n.toString(16).padStart(12, '0')}`,
      text: 'Wait in the Direct queue.',
    });
    for (let n = 0; n < 100; n++) {
      const queued = await use(member, () => sendPrivateSessionTurn(queueRequest(n), signal));
      expect(queued.status).toBe('queued');
    }
    const excess = (ref: SpaceSessionRef) => fetchLoopback(`${origin}/v1/identity/chat/session-turn`, {
      method: 'POST', signal, headers: { Origin: origin, Authorization: member, 'Content-Type': 'application/json' },
      body: JSON.stringify({ ...queueRequest(100), ...ref }),
    });
    const full = await excess(interruptRef);
    expect(full.status).toBe(429);
    expect(full.headers.get('Cache-Control')).toBe('no-store');
    expect(await full.text()).toBe('');
    // Withdrawal hides the queue condition and prevents the queued turns from reaching the model.
    await share(owner, await ownSession(), 'revoke', human, 'direct');
    const revoked = await excess(scope(await memberSession()));
    expect(revoked.status).toBe(403);
    expect(await revoked.text()).toBe('');
    await share(owner, await ownSession(), 'revoke', human, 'interrupt');
    const readOnly = await memberSession();
    expect(readOnly.permissions.map(permissionRight)).toEqual(['read']);
    await expect(direct(readable)).rejects.toBeInstanceOf(SpaceChatRefused);
    await expect(direct(scope(readOnly))).rejects.toBeInstanceOf(SpaceChatRefused);
    await expect(status(scope(readOnly), accepted.id)).rejects.toBeInstanceOf(SpaceChatRefused);
    expect((await read(scope(readOnly))).turns).toContainEqual(expect.objectContaining({ id: hold.id, status: 'streaming' }));
    await share(owner, await ownSession(), 'revoke', human, 'read');
    expect(await catalog(member)).toEqual([]);
    await expect(read(scope(readOnly))).rejects.toBeInstanceOf(SpaceChatRefused);
    await share(owner, await ownSession(), 'detach');
    expect(await catalog(member)).toEqual([]);
    await expect(mention(granted, '808137e1-e362-4579-a68f-097fe667330e')).rejects.toBeInstanceOf(SpaceChatRefused);
    const source = { session: privateSession, turn, attachment };
    await expect(use(member, () => reviewShare(space, source, signal))).rejects.toBeInstanceOf(SpaceChatRefused);
    const reviewed = await use(owner, () => reviewShare(space, source, signal));
    expect(reviewed).toMatchObject({ name: 'review.txt', size: 5 });
    const fileId = await use(owner, () => sendShare(reviewed.ticket, signal));
    const shared = (await history(member)).messages.find(message => message.id === fileId);
    expect(shared?.file).toMatchObject({ name: 'review.txt', size: 5 });
    const open = () => use(member, () => openSharedFile(space, fileId, reviewed.size, signal, vi.fn()));
    expect((await open()).size).toBe(5);
    await use(owner, () => withdrawSharedFile(space, fileId, signal, vi.fn()));
    await expect(open()).rejects.toBeInstanceOf(SpaceChatRefused);
    expect((await history(member)).messages.find(message => message.id === fileId)?.file).toBeUndefined();
    await io.finish();
  } finally {
    lifetime.abort();
    vi.unstubAllGlobals();
    browser.login = '';
    if (pin === null) localStorage.removeItem(PIN); else localStorage.setItem(PIN, pin);
    if (reader === null) localStorage.removeItem(READER); else localStorage.setItem(READER, reader);
    await io.stop();
  }
}, 50_000);
