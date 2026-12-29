import { LoginUnavailable, readerAt, signedFetch } from './identity-transport';
import { list, record, text } from './identity-people';

const IDENTITY_CHAT_PATH = '/v1/identity/chat';

export type SharedSpace = {
  id: string; name: string; publish: boolean;
  owner?: string; local?: string; people?: ChatParticipant[]; pins?: { id: string; title: string | null }[];
};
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
export class SpaceChatUnavailable extends Error {}

async function call(action: Action, body: object, signal: AbortSignal, onRefusal?: () => void) {
  signal.throwIfAborted();
  if (!readerAt(location.origin)) {
    onRefusal?.();
    throw new SpaceChatRefused();
  }
  const reading = action === 'history' || action === 'list';
  function failed(error: unknown): never {
    if (reading && (error instanceof TypeError || error instanceof LoginUnavailable ||
      (error instanceof DOMException && error.name === 'TimeoutError'))) throw new SpaceChatUnavailable();
    throw error;
  }
  const response = await signedFetch(`${location.origin}${IDENTITY_CHAT_PATH}/${action}`, {
    method: 'POST', body: JSON.stringify(body), signal,
    credentials: 'omit', redirect: 'error', mode: 'same-origin',
    headers: { 'Content-Type': 'application/json' },
  }, 'private', onRefusal).catch(failed);
  // No login is not a decision on the ticket. Keep it when the send outcome is unknown.
  if (reading && (response.status === 408 || response.status >= 500)) throw new SpaceChatUnavailable();
  if (response.status === 401) throw new Error('Shared Space login unavailable');
  if (response.status >= 400 && response.status < 500 && !(action === 'write' && response.status === 408)) throw new SpaceChatRefused();
  if (!response.ok) throw new Error('Shared Space request failed');
  const raw = await response.text().catch(failed);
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

function file(value: Record<string, unknown>): SharedFile {
  return { name: text(value.name), size: integer(value.size), media_type: text(value.media_type) };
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

export async function writeSpaceMessage(body: SpaceWrite, signal: AbortSignal, onRefusal?: () => void): Promise<number> {
  return integer((await call('write', body, signal, onRefusal)).id);
}

export async function spaceHistory(space: string, after: number | undefined, signal: AbortSignal, onRefusal?: () => void) {
  const reply = await call('history', { space, after }, signal, onRefusal);
  const audience = text(reply.audience);
  const people = participants(reply.people);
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

export async function openSharedFile(space: string, id: number, size: number, signal: AbortSignal, onRefusal: () => void): Promise<Blob> {
  const { data } = await call('open', { space, id }, signal, onRefusal);
  // Refuse malformed data and verify the length against the reviewed metadata.
  if (typeof data !== 'string' || data.length !== 4 * Math.ceil(size / 3)) throw new Error('Invalid file');
  const bytes = atob(data);
  if (bytes.length !== size || btoa(bytes) !== data) throw new Error('Invalid file');
  return new Blob([Uint8Array.from(bytes, c => c.charCodeAt(0))], { type: 'application/octet-stream' });
}

export async function withdrawSharedFile(space: string, id: number, signal: AbortSignal, onRefusal: () => void): Promise<void> {
  if ((await call('withdraw', { space, id }, signal, onRefusal)).withdrawn !== true) throw new Error('Invalid reply');
}
