import { identityLogin, LoginUnavailable, readerAt, signedFetch, within } from './identity-transport';
import { list, record, text } from './identity-people';
import type { SpaceOpen, SpacePermission, SpacePosted, SpaceRight, SpaceRoom, SpaceSessionHistory,
  SpaceSessionInterrupt, SpaceSessionRef, SpaceSessions, SpaceSessionTurn, SpaceTurn, SpaceTurnView } from './wire.generated';
import type { SpaceFile as SharedFile, SpaceMessage, SpaceShare as SessionShare,
  SpaceShareAction as SessionShareAction, SpaceShared, SpaceSharing as SharedSession, SpaceWrite, TurnStatus } from './wire.generated';

export type { SharedFile, SharedSession, SessionShare, SessionShareAction, SpaceMessage, SpaceWrite };

const IDENTITY_CHAT_PATH = '/v1/identity/chat';
const SPACE_REQUEST_MS = 30_000;

export type SharedSpace = {
  id: string; name: string; publish: boolean;
  owner?: string; local?: string; people?: ChatParticipant[]; pins?: { id: string; title: string | null }[];
};
export type ShareSource = { session: string; turn: string; attachment: string };
export type ShareReview = SharedFile & { ticket: string; space: string; audience: string[] };
export type ChatParticipant = { id: string; name: string; mine: boolean };
export type SpaceAudience = { people: ChatParticipant[]; audience: string };

export type SpacePerson = { id: string; name: string; shared: boolean; admission: string };
export type SpaceAccess = { archived: boolean; name: string; people: SpacePerson[] };

type Action = 'list' | 'access' | 'share' | 'unshare' | 'review' | 'send' | 'history' | 'write' | 'open' | 'withdraw' |
  'sessions' | 'session-share' | 'session-turn' | 'session-history' | 'session-status' | 'session-interrupt';

/** A refusal invalidates a review. A missing reply allows retry with the same ticket or request. */
export class SpaceChatRefused extends Error {}
export class SpaceChatUnavailable extends Error {}
export class SpaceTurnQueueFull extends Error {}

/** Session writes and sharing decisions must never replay after a login refusal. */
async function postOnce(url: string, init: RequestInit, signal: AbortSignal, onRefusal?: () => void): Promise<Response> {
  const login = await within(identityLogin(), signal);
  signal.throwIfAborted();
  if (!login?.startsWith('Vis-Identity ')) {
    onRefusal?.();
    return new Response(null, { status: 401 });
  }
  const headers = new Headers(init.headers);
  headers.set('Authorization', login);
  const response = await within(fetch(url, { ...init, headers, cache: 'no-store' }), signal);
  signal.throwIfAborted();
  if (response.status === 401 || response.status === 403) onRefusal?.();
  return response;
}

async function call(action: Action, body: object, signal: AbortSignal, onRefusal?: () => void, delivery: 'renew-login' | 'once' = 'renew-login') {
  signal.throwIfAborted();
  if (delivery !== 'once') return request(action, body, signal, delivery, onRefusal);

  // Bound the whole attempt, including the body, without cancelling the caller's retry state.
  const deadline = new AbortController();
  const stop = () => deadline.abort(signal.reason);
  signal.addEventListener('abort', stop, { once: true });
  const timer = setTimeout(() => deadline.abort(new DOMException('Space request timed out', 'TimeoutError')), SPACE_REQUEST_MS);
  try {
    return await request(action, body, deadline.signal, delivery, onRefusal);
  } finally {
    clearTimeout(timer);
    signal.removeEventListener('abort', stop);
  }
}

async function request(action: Action, body: object, signal: AbortSignal, delivery: 'renew-login' | 'once', onRefusal?: () => void) {
  const origin = location.origin;
  if (!readerAt(origin)) {
    onRefusal?.();
    throw new SpaceChatRefused();
  }
  const reading = action === 'history' || action === 'list' || action === 'sessions' || action === 'session-history' || action === 'session-status';
  function failed(error: unknown): never {
    if (reading && (error instanceof TypeError || error instanceof LoginUnavailable ||
      (error instanceof DOMException && error.name === 'TimeoutError'))) throw new SpaceChatUnavailable();
    throw error;
  }
  const url = `${origin}${IDENTITY_CHAT_PATH}/${action}`;
  const init: RequestInit = {
    method: 'POST', body: JSON.stringify(body), signal,
    credentials: 'omit', redirect: 'error', mode: 'same-origin',
    headers: { 'Content-Type': 'application/json' },
  };
  const replayRead = reading || action === 'access' || action === 'open';
  const response = await (delivery === 'once' ? postOnce(url, init, signal, onRefusal)
    : signedFetch(url, init, 'private', onRefusal, replayRead)).catch(failed);
  // No login is not a decision on the ticket. Keep it when the send outcome is unknown.
  if (reading && (response.status === 408 || response.status >= 500)) throw new SpaceChatUnavailable();
  if (action === 'session-turn' && response.status === 429) throw new SpaceTurnQueueFull();
  if (response.status === 401 && action !== 'session-turn' && action !== 'session-history' && action !== 'session-status' && action !== 'session-interrupt') {
    throw new Error('Shared Space login unavailable');
  }
  if (response.status >= 400 && response.status < 500 &&
    !(response.status === 408 && (action === 'write' || action === 'session-turn' || action === 'session-interrupt'))) throw new SpaceChatRefused();
  if (!response.ok) throw new Error('Shared Space request failed');
  const raw = await within(response.text(), delivery === 'once' ? signal : undefined).catch(failed);
  signal.throwIfAborted();
  // Withdrawal at delivery yields an empty 200, not a second HTTP status.
  if (!raw) {
    onRefusal?.();
    throw new Error('Empty Space reply');
  }
  const value: unknown = JSON.parse(raw);
  return record(value);
}

function integer(value: unknown): number {
  if (typeof value !== 'number' || !Number.isSafeInteger(value) || value < 0) throw new Error('Invalid reply');
  return value;
}

function flag(value: unknown): boolean {
  if (typeof value !== 'boolean') throw new Error('Invalid reply');
  return value;
}

function participants(value: unknown): ChatParticipant[] {
  const people = list(value).map(({ id, name, mine }) => ({ id: text(id), name: text(name), mine: flag(mine) }));
  if (new Set(people.map(person => person.id)).size !== people.length || people.filter(person => person.mine).length !== 1) {
    throw new Error('Invalid chat audience');
  }
  return people;
}

function names(value: unknown): string[] {
  if (!Array.isArray(value)) throw new Error('Invalid reply');
  return value.map(text);
}

function file(value: ReturnType<typeof record>): SharedFile {
  const name = typeof value.name === 'string' && value.name && !value.name.trim() ? 'Attachment' : text(value.name);
  return { name, size: integer(value.size), media_type: text(value.media_type) };
}

export async function listSharedSpaces(signal: AbortSignal, onRefusal?: () => void): Promise<SharedSpace[]> {
  const { spaces } = await call('list', {}, signal, onRefusal);
  return list(spaces).map(({ id, name, publish, owner, local, people, pins }) => ({
    id: text(id), name: text(name), publish: flag(publish),
    ...(owner == null ? {} : { owner: text(owner) }),
    ...(local == null ? {} : { local: text(local) }),
    ...(pins == null ? {} : { pins: list(pins).map(pin => ({ id: text(pin.id), title: pin.title == null ? null : text(pin.title) })) }),
    ...(people == null ? {} : { people: participants(people) }),
  }));
}

function opaqueHex(value: unknown): string {
  const hex = text(value);
  if (!/^[0-9a-f]+$/i.test(hex)) throw new Error('Invalid reply');
  return hex;
}

export async function spaceAccess(local: string, signal: AbortSignal): Promise<SpaceAccess> {
  const { name, people, archived } = await call('access', { local }, signal);
  return { archived: archived === true, name: text(name), people: list(people).map(({ id, name, shared, admission }) => ({
    id: opaqueHex(id), name: text(name), shared: flag(shared), admission: opaqueHex(admission),
  })) };
}

export async function changeSpaceAccess(local: string, person: SpacePerson, signal: AbortSignal): Promise<void> {
  const { id, shared, admission } = person;
  if ((await call(shared ? 'unshare' : 'share', { local, person: id, admission }, signal)).ok !== true) {
    throw new Error('Invalid reply');
  }
}

export async function reviewShare(space: string, source: ShareSource, signal: AbortSignal): Promise<ShareReview> {
  const reply = await call('review', { space, ...source }, signal);
  if (reply.space !== space || !Array.isArray(reply.audience) || !reply.audience.length) throw new Error('Invalid review');
  return { ...file(reply), ticket: text(reply.ticket), space, audience: reply.audience.map(text) };
}

export async function sendShare(ticket: string, signal: AbortSignal): Promise<number> {
  return integer((await call('send', { ticket }, signal)).id);
}

function only(row: ReturnType<typeof record>, keys: readonly string[]): void {
  if (Object.keys(row).some(key => !keys.includes(key))) throw new Error('Invalid Space reply');
}

function humanKey(value: unknown): string {
  const id = text(value);
  if (id.length !== 64 || !/^[a-f0-9]{64}$/.test(id)) throw new Error('Invalid Space person');
  return id;
}

function spaceRight(value: unknown): SpaceRight {
  switch (value) {
    case 'send': case 'direct': case 'read': case 'interrupt': case 'approve': return value;
    default: throw new Error('Invalid Session right');
  }
}

export function permissionRight(permission: SpacePermission): SpaceRight {
  return permission.right ?? 'send';
}

function permission(row: ReturnType<typeof record>): SpacePermission {
  only(row, ['human', 'state', 'right']);
  const { human, state, right } = row;
  if (state !== 'invited' && state !== 'granted') throw new Error('Invalid Session permission');
  return { human: humanKey(human), state, ...(right === undefined ? {} : { right: spaceRight(right) }) };
}

function sharedSession(row: ReturnType<typeof record>): SharedSession {
  only(row, ['session', 'title', 'owner', 'mine', 'revision', 'send', 'attached', 'permissions']);
  const { title } = row;
  if (typeof title !== 'string') throw new Error('Invalid Session title');
  const owner = humanKey(row.owner);
  const mine = flag(row.mine);
  const send = flag(row.send);
  const attached = flag(row.attached);
  const permissions = list(row.permissions).map(permission);
  const people = new Set(permissions.map(({ human }) => human));
  const grants = new Set(permissions.map(entry => `${entry.human}:${permissionRight(entry)}`));
  const canSend = permissions.some(entry => permissionRight(entry) === 'send' && entry.state === 'granted');
  if (grants.size !== permissions.length || people.has(owner) ||
    (!mine && (!attached || people.size !== 1 || (send && !canSend)))) {
    throw new Error('Invalid Session permissions');
  }
  return { session: text(row.session), title, owner, mine, revision: text(row.revision), send, attached, permissions };
}

export async function spaceSessions(space: string, audience: string, signal: AbortSignal, onRefusal?: () => void): Promise<SharedSession[]> {
  const body: SpaceRoom = { space: text(space), audience: text(audience) };
  const reply = await call('sessions', body, signal, onRefusal);
  only(reply, ['sessions']);
  const parsed: SpaceSessions = { sessions: list(reply.sessions).map(sharedSession) };
  if (new Set(parsed.sessions.map(row => row.session)).size !== parsed.sessions.length) throw new Error('Duplicate Session');
  return parsed.sessions;
}

function targetRequired(action: SessionShareAction): boolean {
  switch (action) {
    case 'invite': case 'cancel': case 'revoke': return true;
    case 'attach': case 'detach': case 'accept': case 'decline': case 'leave': return false;
    default: throw new Error('Invalid Session sharing action');
  }
}

export async function changeSessionSharing(body: SessionShare, signal: AbortSignal, onRefusal?: () => void): Promise<void> {
  const { action, human, right } = body;
  if (targetRequired(action) !== (human !== undefined)) throw new Error('Invalid Session sharing target');
  if (right !== undefined && (action === 'attach' || action === 'detach')) throw new Error('Invalid Session sharing right');
  const change: SessionShare = {
    ...sessionScope(body), action, ...(human === undefined ? {} : { human: humanKey(human) }),
    ...(right === undefined ? {} : { right: spaceRight(right) }),
  };
  const reply = await call('session-share', change, signal, onRefusal, 'once');
  only(reply, ['ok']);
  if (reply.ok !== (true satisfies SpaceShared['ok'])) throw new Error('Invalid reply');
}

export async function writeSpaceMessage(body: SpaceWrite, signal: AbortSignal, onRefusal?: () => void): Promise<number> {
  const { space, audience, text: message, mentions, request, session, revision, attachments } = body;
  if (session === undefined && revision === undefined) return integer((await call('write', body, signal, onRefusal)).id);
  const shared: SpaceWrite = { space, audience, text: message, mentions, request, ...(attachments && { attachments }), session: text(session), revision: text(revision) };
  const reply = await call('write', shared, signal, onRefusal, 'once');
  only(reply, ['id']);
  const posted: SpacePosted = { id: integer(reply.id) };
  if (posted.id === 0) throw new Error('Invalid reply');
  return posted.id;
}

function turnStatus(value: unknown): TurnStatus {
  switch (value) {
    case 'queued': case 'streaming': case 'completed': case 'failed':
    case 'cancelled': case 'interrupted': case 'suspended': case 'sent': return value;
    default: throw new Error('Invalid turn status');
  }
}

function sessionScope({ space, audience, session, revision }: SpaceSessionRef): SpaceSessionRef {
  return { space: text(space), audience: text(audience), session: text(session), revision: text(revision) };
}

async function privateSessionReceipt(action: 'session-turn' | 'session-status', body: SpaceSessionTurn, signal: AbortSignal,
  onRefusal?: () => void): Promise<SpaceTurn> {
  const request = text(body.request);
  if (!/^[0-9a-f]{8}(?:-[0-9a-f]{4}){3}-[0-9a-f]{12}$/i.test(request)) throw new Error('Invalid request ID');
  const turn: SpaceSessionTurn = { ...sessionScope(body), request, text: text(body.text) };
  const reply = await call(action, turn, signal, onRefusal, 'once');
  only(reply, ['id', 'status']);
  return { id: text(reply.id), status: turnStatus(reply.status) };
}

export function sendPrivateSessionTurn(body: SpaceSessionTurn, signal: AbortSignal, onRefusal?: () => void): Promise<SpaceTurn> {
  return privateSessionReceipt('session-turn', body, signal, onRefusal);
}

/** Read only the accepted submission's receipt, never resubmit it. */
export async function privateSessionStatus(body: SpaceSessionTurn, expected: SpaceTurn['id'], signal: AbortSignal,
  onRefusal?: () => void): Promise<SpaceTurn> {
  const receipt = await privateSessionReceipt('session-status', body, signal, onRefusal);
  if (receipt.id !== expected) throw new Error('Invalid receipt');
  return receipt;
}

export async function interruptPrivateSessionTurn(body: SpaceSessionInterrupt, signal: AbortSignal, onRefusal?: () => void): Promise<void> {
  const interrupt: SpaceSessionInterrupt = { ...sessionScope(body), turn: text(body.turn) };
  const reply = await call('session-interrupt', interrupt, signal, onRefusal, 'once');
  only(reply, ['ok']);
  if (reply.ok !== (true satisfies SpaceShared['ok'])) throw new Error('Invalid reply');
}

export async function privateSessionHistory(body: SpaceSessionRef, signal: AbortSignal, onRefusal?: () => void): Promise<SpaceSessionHistory> {
  const reply = await call('session-history', sessionScope(body), signal, onRefusal, 'once');
  only(reply, ['turns']);
  const turns = list(reply.turns).map((row): SpaceTurnView => {
    only(row, ['id', 'status', 'question', 'answer', 'interruptible']);
    if (row.interruptible !== undefined && typeof row.interruptible !== 'boolean') throw new Error('Invalid interrupt flag');
    const { question, answer } = row;
    if (typeof question !== 'string' || (answer !== undefined && typeof answer !== 'string')) throw new Error('Invalid history');
    return { id: text(row.id), status: turnStatus(row.status), question, ...(row.interruptible === true ? { interruptible: true } : {}), ...(answer === undefined ? {} : { answer }) };
  });
  if (new Set(turns.map(turn => turn.id)).size !== turns.length) throw new Error('Duplicate turn');
  return { turns };
}

export async function spaceHistory(space: string, after: number | undefined, signal: AbortSignal, onRefusal?: () => void) {
  const reply = await call('history', { space, after }, signal, onRefusal);
  const audience = text(reply.audience);
  const people = participants(reply.people);
  let cursor = after ?? -1;
  const messages = list(reply.messages).map((row): SpaceMessage => {
    const { id, sender, sent_at, file: attachment, text: body, mentions, session, files, target, status } = row;
    const mine = flag(row.mine);
    if (session !== undefined || files !== undefined || target !== undefined || status !== undefined) {
      only(row, ['id', 'sender', 'mine', 'sent_at', 'file', 'text', 'mentions', 'session', 'files', 'target', 'status']);
    }
    if ((target !== undefined && session !== undefined) || (status !== undefined && (!mine || target === undefined))) {
      throw new Error('Invalid message target or status');
    }
    const next = integer(id);
    if (next <= cursor) throw new Error('Invalid message order');
    cursor = next;
    const sentAt = integer(sent_at);
    if (!Number.isFinite(new Date(sentAt).getTime())) throw new Error('Invalid message timestamp');
    return { id: next, sender: text(sender), mine, sent_at: sentAt,
      ...(attachment === undefined ? {} : { file: file(record(attachment)) }),
      ...(body === undefined || (typeof body === 'string' && !body.trim()) ? {} : { text: text(body) }),
      ...(mentions === undefined ? {} : { mentions: names(mentions) }),
      ...(session === undefined ? {} : { session: text(session) }),
      ...(target === undefined ? {} : { target: text(target) }),
      ...(status === undefined ? {} : { status: turnStatus(status) }),
      ...(files === undefined ? {} : { files: list(files).map(row => {
        only(row, ['name', 'size', 'media_type']);
        return file(row);
      }) }) };
  });
  const more = flag(reply.more);
  if (more && !messages.length) throw new Error('Invalid history page');
  return { messages, more, people, audience };
}

export async function openSharedFile(space: string, id: number, size: number, signal: AbortSignal, onRefusal: () => void, index?: number): Promise<Blob> {
  const body: SpaceOpen = { space, id, ...(index === undefined ? {} : { index: integer(index) }) };
  const { data } = await call('open', body, signal, onRefusal);
  // Refuse malformed data and verify the length against the reviewed metadata.
  if (typeof data !== 'string' || data.length !== 4 * Math.ceil(size / 3)) throw new Error('Invalid file');
  const bytes = atob(data);
  if (bytes.length !== size || btoa(bytes) !== data) throw new Error('Invalid file');
  return new Blob([Uint8Array.from(bytes, c => c.charCodeAt(0))], { type: 'application/octet-stream' });
}

export async function withdrawSharedFile(space: string, id: number, signal: AbortSignal, onRefusal: () => void): Promise<void> {
  if ((await call('withdraw', { space, id }, signal, onRefusal)).withdrawn !== true) throw new Error('Invalid reply');
}
