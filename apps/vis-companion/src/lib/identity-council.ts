// The owner's side of Council on the private identity endpoints. Each access
// covers one member session. The gateway checks every call again.
import type { PendingAttachment } from './attachments';
import { Refused, type Call } from './identity-client';
import type { SharedAttachment } from './shared-attachment';

export type CouncilLink = { session: string; human: string };
export type Attach = (session: string, file: PendingAttachment) => Promise<'added' | 'present' | 'full'>;

function record(value: unknown): Record<string, unknown> {
  if (!value || typeof value !== 'object' || Array.isArray(value)) throw new Error('Invalid reply');
  return value as Record<string, unknown>;
}

function text(value: unknown): string {
  if (typeof value !== 'string' || !value.trim()) throw new Error('Invalid reply');
  return value;
}

function list(value: unknown): unknown[] {
  if (!Array.isArray(value)) throw new Error('Invalid reply');
  return value;
}

function choices(value: unknown) {
  return list(value).map(row => {
    const { id, title } = record(row);
    return { id: text(id), name: typeof title === 'string' && title.trim() ? title : 'Untitled session' };
  });
}

function shared(value: unknown): SharedAttachment {
  const { name, media_type, version, text: content } = record(value);
  if (typeof content !== 'string' || typeof version !== 'number') throw new Error('Invalid reply');
  const bytes = new TextEncoder().encode(content);
  let binary = '';
  for (const byte of bytes) binary += String.fromCharCode(byte);
  return { filename: text(name), media_type: text(media_type), version, size: bytes.length, base64: btoa(binary) };
}

export async function councilLinks(call: Call): Promise<CouncilLink[]> {
  return list(record(await call('council', {})).links).map(row => {
    const { session, human } = record(row);
    return { session: text(session), human: text(human) };
  });
}

/** `from` is the signed name of the member, or a label when there is none. */
export function councilAccess(call: Call, { session }: CouncilLink, from: string, attach: Attach) {
  async function manage() {
    const reply = record(await call('council/manage', { session }));
    return { ticket: text(reply.ticket), sessions: choices(reply.sessions), linked: list(reply.linked).map(text) };
  }
  return {
    from,
    async check() {
      const reply = record(await call('council/check', { session }));
      return { ticket: text(reply.ticket), sessions: choices(reply.sessions), space: 'Council', from };
    },
    async decide(ticket: string, sessions: string[] | null) {
      const { state } = record(await call('council/decide', { session, ticket, sessions }));
      if (state !== (sessions ? 'joined' : 'declined')) throw new Error('Invalid reply');
      return sessions ? session : null;
    },
    manage,
    /** The link that the owner joined earlier, or null while there is none. */
    async resume() {
      try {
        return { id: session, space: 'Council', ...await manage() };
      } catch (error) {
        if (error instanceof Refused) return null;
        throw error;
      }
    },
    async replace(ticket: string, sessions: string[]) {
      const { state } = record(await call('council/replace', { session, ticket, sessions }));
      return state === 'updated';
    },
    async visit(_space: string, id: string) {
      return (await manage()).linked.includes(id);
    },
    async open() {
      const reply = record(await call('council/open', { session }));
      const { name } = record(reply.author);
      return {
        attachment: shared(reply.file),
        sessions: list(reply.sessions).map(text),
        author: typeof name === 'string' && name.trim() ? name : from,
        delivery: text(reply.delivery),
        openId: text(reply.open),
      };
    },
    attach,
  };
}

export type SentFile = { id: number; name: string; sentAt: number; mine: boolean };

/** The files of both people in one link, newest first. */
export async function councilFiles(call: Call, session: string): Promise<SentFile[]> {
  return list(record(await call('council/files', { session })).files).map(row => {
    const { id, name, sent_at: sentAt, mine } = record(row);
    if (!Number.isSafeInteger(id) || !Number.isSafeInteger(sentAt) || typeof mine !== 'boolean') {
      throw new Error('Invalid reply');
    }
    return { id: id as number, name: text(name), sentAt: sentAt as number, mine };
  });
}

/** The exact text of one sent file. */
export async function councilFile(call: Call, session: string, file: number): Promise<string> {
  const { text: content } = record(record(await call('council/open', { session, file })).file);
  if (typeof content !== 'string') throw new Error('Invalid reply');
  return content;
}

/** The gateway takes at most this many bytes in one share. */
const SHARE_BYTES = 256 * 1024;

export function fitsShare(content: string): boolean {
  return !!content.trim() && new TextEncoder().encode(content).length <= SHARE_BYTES;
}

/** The owner sends one text. Nothing leaves before `send` gets the ticket of the preview. */
export function councilShare(call: Call, session: string) {
  return {
    async prepare(content: string) {
      const { ticket, file } = record(await call('council/prepare', { session, text: content }));
      const { text: copy } = record(file);
      if (typeof copy !== 'string') throw new Error('Invalid reply');
      return { ticket: text(ticket), text: copy };
    },
    async discard(ticket: string): Promise<void> {
      await call('council/discard', { session, ticket });
    },
    async send(ticket: string): Promise<void> {
      if (record(await call('council/share', { session, ticket })).sent !== true) throw new Error('Not sent');
    },
  };
}

export type LinkState = 'none' | 'pending' | 'declined' | 'expired' | 'joined';

function linkState(value: unknown): LinkState {
  const { state } = record(value);
  if (state !== 'pending' && state !== 'declined' && state !== 'expired' && state !== 'joined') throw new Error('Invalid Council state');
  return state;
}

/** Council operations of a member for ONE of their Personal sessions. */
export function memberCouncil(call: Call, session: string) {
  return {
    async status(): Promise<LinkState> {
      const links = list(record(await call('council', {})).links);
      // The gateway refuses a status request for a session without an invitation.
      if (!links.some(row => record(row).session === session)) return 'none';
      return linkState(await call('council/status', { session }));
    },
    async invite(): Promise<LinkState> {
      return linkState(await call('council/invite', { session }));
    },
    /** Save the text and return the exact copy that Send would deliver. */
    async review(content: string) {
      const path = text(record(await call('council/save', { text: content })).path);
      const { ticket, file } = record(await call('council/review', { session, path }));
      const { name, text: copy } = record(file);
      if (typeof copy !== 'string') throw new Error('Invalid Council review');
      return { ticket: text(ticket), name: text(name), text: copy };
    },
    async cancel(ticket: string): Promise<void> {
      await call('council/cancel', { session, ticket });
    },
    async send(ticket: string): Promise<void> {
      if (record(await call('council/send', { session, ticket })).sent !== true) throw new Error('Not sent');
    },
  };
}
