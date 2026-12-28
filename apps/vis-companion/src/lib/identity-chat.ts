import { readerAt, signedFetch } from './identity-transport';
import { list, record, text } from './identity-people';

const IDENTITY_CHAT_PATH = '/v1/identity/chat';

export type SharedSpace = { id: string; name: string; publish: boolean };
export type SharedFile = { name: string; size: number; media_type: string };
export type ShareSource = { session: string; turn: string; attachment: string };
export type ShareReview = SharedFile & { ticket: string; space: string; audience: string[] };
export type SpaceMessage = { id: number; sender: string; mine: boolean; sent_at: number; file?: SharedFile };

type Action = 'list' | 'review' | 'send' | 'history' | 'open' | 'withdraw';

/** A refusal invalidates a review. A missing reply allows retry with the same ticket. */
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
  if (response.status >= 400 && response.status < 500) throw new SpaceChatRefused();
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

function file(value: Record<string, unknown>): SharedFile {
  return { name: text(value.name), size: integer(value.size), media_type: text(value.media_type) };
}

export async function listSharedSpaces(signal: AbortSignal): Promise<SharedSpace[]> {
  const { spaces } = await call('list', {}, signal);
  return list(spaces).map(({ id, name, publish }) => ({ id: text(id), name: text(name), publish: flag(publish) }));
}

export async function reviewShare(space: string, source: ShareSource, signal: AbortSignal): Promise<ShareReview> {
  const reply = await call('review', { space, ...source }, signal);
  if (reply.space !== space || !Array.isArray(reply.audience) || !reply.audience.length) throw new Error('Invalid review');
  return { ...file(reply), ticket: text(reply.ticket), space, audience: reply.audience.map(text) };
}

export async function sendShare(ticket: string, signal: AbortSignal): Promise<number> {
  return integer((await call('send', { ticket }, signal)).id);
}

export async function spaceHistory(space: string, after: number | undefined, signal: AbortSignal) {
  const reply = await call('history', { space, after }, signal);
  let cursor = after ?? -1;
  const messages = list(reply.messages).map(({ id, sender, mine, sent_at, file: attachment }): SpaceMessage => {
    const next = integer(id);
    if (next <= cursor) throw new Error('Invalid message order');
    cursor = next;
    const sentAt = integer(sent_at);
    if (!Number.isFinite(new Date(sentAt).getTime())) throw new Error('Invalid message timestamp');
    return { id: next, sender: text(sender), mine: flag(mine), sent_at: sentAt,
      ...(attachment === undefined ? {} : { file: file(record(attachment)) }) };
  });
  const more = flag(reply.more);
  if (more && !messages.length) throw new Error('Invalid history page');
  return { messages, more };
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
