import { readerAt, signedFetch } from './identity-transport';
import { list, record, text } from './identity-people';

const IDENTITY_CHAT_PATH = '/v1/identity/chat';

export type SharedSpace = { id: string; name: string; publish: boolean };
export type SharedFile = { name: string; size: number; media_type: string };
export type ShareSource = { session: string; turn: string; attachment: string };
export type ShareReview = SharedFile & { ticket: string; space: string; audience: string[] };
export type SpaceMessage = { id: number; sender: string; mine: boolean; sent_at: number; file?: SharedFile; text?: string; mentions?: string[] };
export type ChatParticipant = { id: string; name: string; mine: boolean };
export type SpaceAudience = { people: ChatParticipant[]; audience: string };
export type SpaceWrite = { space: string; text: string; mentions: string[]; audience: string; request: string };

export type SpacePerson = { id: string; name: string; shared: boolean; admission: string };
export type SpaceAccess = { archived: boolean; name: string; people: SpacePerson[] };

type Action = 'list' | 'access' | 'share' | 'unshare' | 'review' | 'send' | 'history' | 'write' | 'open' | 'withdraw';

/** A refusal invalidates a review. A missing reply allows retry with the same ticket or request. */
export class SpaceChatRefused extends Error {}

async function call(action: Action, body: object, signal: AbortSignal) {
  if (!readerAt(location.origin)) throw new SpaceChatRefused();
  const response = await signedFetch(`${location.origin}${IDENTITY_CHAT_PATH}/${action}`, {
    method: 'POST', body: JSON.stringify(body), signal,
    credentials: 'omit', redirect: 'error', mode: 'same-origin',
    headers: { 'Content-Type': 'application/json' },
  }, 'private');
  // No login is not a decision on the ticket. Keep it when the send outcome is unknown.
  if (response.status === 401) throw new Error('Shared Space login unavailable');
  if (response.status >= 400 && response.status < 500 && !(action === 'write' && response.status === 408)) throw new SpaceChatRefused();
  if (!response.ok) throw new Error('Shared Space request failed');
  const value: unknown = await response.json();
  signal.throwIfAborted();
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

function names(value: unknown): string[] {
  if (!Array.isArray(value)) throw new Error('Invalid reply');
  return value.map(text);
}

function file(value: Record<string, unknown>): SharedFile {
  return { name: text(value.name), size: integer(value.size), media_type: text(value.media_type) };
}

export async function listSharedSpaces(signal: AbortSignal): Promise<SharedSpace[]> {
  const { spaces } = await call('list', {}, signal);
  return list(spaces).map(({ id, name, publish }) => ({ id: text(id), name: text(name), publish: flag(publish) }));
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

export async function writeSpaceMessage(body: SpaceWrite, signal: AbortSignal): Promise<number> {
  return integer((await call('write', body, signal)).id);
}

export async function spaceHistory(space: string, after: number | undefined, signal: AbortSignal) {
  const reply = await call('history', { space, after }, signal);
  const audience = text(reply.audience);
  const people = list(reply.people).map(({ id, name, mine }): ChatParticipant => ({ id: text(id), name: text(name), mine: flag(mine) }));
  if (new Set(people.map(person => person.id)).size !== people.length || people.filter(person => person.mine).length !== 1) {
    throw new Error('Invalid chat audience');
  }
  let cursor = after ?? -1;
  const messages = list(reply.messages).map(({ id, sender, mine, sent_at, file: attachment, text: body, mentions }): SpaceMessage => {
    const next = integer(id);
    if (next <= cursor) throw new Error('Invalid message order');
    cursor = next;
    const sentAt = integer(sent_at);
    if (!Number.isFinite(new Date(sentAt).getTime())) throw new Error('Invalid message timestamp');
    return { id: next, sender: text(sender), mine: flag(mine), sent_at: sentAt,
      ...(attachment === undefined ? {} : { file: file(record(attachment)) }),
      ...(body === undefined ? {} : { text: text(body) }),
      ...(mentions === undefined ? {} : { mentions: names(mentions) }) };
  });
  const more = flag(reply.more);
  if (more && !messages.length) throw new Error('Invalid history page');
  return { messages, more, people, audience };
}

export async function openSharedFile(space: string, id: number, size: number, signal: AbortSignal): Promise<Blob> {
  const { data } = await call('open', { space, id }, signal);
  // Refuse malformed data and verify the length against the reviewed metadata.
  if (typeof data !== 'string' || data.length !== 4 * Math.ceil(size / 3)) throw new Error('Invalid file');
  const bytes = atob(data);
  if (bytes.length !== size || btoa(bytes) !== data) throw new Error('Invalid file');
  return new Blob([Uint8Array.from(bytes, c => c.charCodeAt(0))], { type: 'application/octet-stream' });
}

export async function withdrawSharedFile(space: string, id: number, signal: AbortSignal): Promise<void> {
  if ((await call('withdraw', { space, id }, signal)).withdrawn !== true) throw new Error('Invalid reply');
}
