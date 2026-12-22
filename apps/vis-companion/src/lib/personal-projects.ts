import type { PersonalAttachmentAccess, GuestAttachmentAccess } from '../components/PersonalAttachments';
import { sharedAttachment, type SharedAttachment } from './shared-attachment';
import { downloadSharedFile } from './shared-download';

type Listing = NonNullable<PersonalAttachmentAccess['shared']>;
type Exchange = (body: unknown) => Promise<unknown>;
const uuid = /^[0-9a-f]{8}-(?:[0-9a-f]{4}-){3}[0-9a-f]{12}$/;
const nonce = /^[0-9a-f]{32}$/;
const savedName = /^note-[0-9a-f]{32}\.(md|txt)$/;

function requireValid(value: unknown): asserts value {
  if (!value) throw new Error('Invalid project response');
}

function fields(value: unknown, ...keys: string[]): Record<string, unknown> {
  requireValid(value && typeof value === 'object' && !Array.isArray(value) &&
    Object.keys(value).length === keys.length && keys.every(key => Object.hasOwn(value, key)));
  return value as Record<string, unknown>;
}

function label(value: unknown): value is string {
  return typeof value === 'string' && !!value.trim() && value.length <= 256 &&
    !/[\p{Cc}\p{Bidi_Control}\p{Zl}\p{Zp}]/u.test(value);
}

function safePath(path: unknown): path is string {
  return typeof path === 'string' && !/[\\:\p{Cc}\p{Bidi_Control}\p{Zl}\p{Zp}]/u.test(path) &&
    new TextEncoder().encode(path).length <= 4096 &&
    path.split('/').every(part => !!part && part !== '.' && part !== '..' && !/^\.vis-note-/i.test(part));
}

function listing(value: unknown, personal: string | null): Listing | null {
  const { shared } = fields(value, 'shared');
  if (shared === null) return null;
  const { project, selection, name, owner, paths } = fields(shared, 'project', 'selection', 'name', 'owner', 'paths');
  requireValid(typeof project === 'string' && uuid.test(project) && project !== personal);
  requireValid(typeof selection === 'string' && nonce.test(selection) && label(name) && label(owner));
  requireValid(Array.isArray(paths) && paths.every(safePath));
  return { project, selection, name, owner, paths: [...paths] };
}

function attachment(value: unknown): SharedAttachment {
  fields(value, 'filename', 'media_type', 'base64', 'size', 'version');
  const raw = value as SharedAttachment;
  requireValid(sharedAttachment(raw));
  return raw;
}

function review(value: unknown) {
  const hasCheck = !!value && typeof value === 'object' && Object.hasOwn(value, 'check');
  const row = fields(value, 'ticket', 'attachment', ...(hasCheck ? ['check'] : []));
  const { ticket } = row;
  requireValid(typeof ticket === 'string' && nonce.test(ticket));
  const result = { ticket, attachment: attachment(row.attachment) };
  if (!hasCheck) return result;
  const { provider, expires_at } = fields(row.check, 'provider', 'expires_at');
  requireValid(label(provider) && typeof expires_at === 'number' && Number.isSafeInteger(expires_at) && expires_at > 0);
  return { ...result, check: { provider, expires_at } };
}

// One adapter per authenticated lease. The caller serializes the ticket exchange.
export function personalProjects(
  { id, recipient }: { id: string; recipient: string }, exchange: Exchange, signal: AbortSignal,
): PersonalAttachmentAccess {
  requireValid(typeof id === 'string' && uuid.test(id) && label(recipient));
  const { reads, send, request } = projectAccess(id, exchange, signal);
  return {
    personal: id,
    ...reads,
    council: {
      recipient,
      async invite() { requireValid(await send({ invite: true }) === true); },
      async status() {
        const status = await send({ status: true });
        requireValid(status === 'pending' || status === 'declined' || status === 'joined');
        return status;
      },
      async review(path) {
        requireValid(savedName.test(path));
        return review(await request(id, { review: path }));
      },
      async cancel(ticket) {
        requireValid(nonce.test(ticket));
        requireValid(fields(await request(id, { cancel: ticket }), 'cancelled').cancelled === true);
      },
      async revokeCheck(ticket) {
        requireValid(nonce.test(ticket));
        const { revoked } = fields(await request(id, { revoke: ticket }), 'revoked');
        requireValid(typeof revoked === 'boolean');
        return revoked;
      },
      async send(ticket, allowCheck = false) {
        requireValid(nonce.test(ticket) && typeof allowCheck === 'boolean');
        requireValid(fields(await request(id, { send: { ticket, allowCheck } }), 'sent').sent === true);
      },
    },
    async save(text, format) {
      const { saved } = fields(await request(id, { save: { text, format } }), 'saved');
      requireValid(typeof saved === 'string' && savedName.test(saved) && saved.endsWith(format === 'markdown' ? '.md' : '.txt'));
      return saved;
    },
  };
}

export function guestProjects(exchange: Exchange, signal: AbortSignal): GuestAttachmentAccess {
  const { reads } = projectAccess(null, exchange, signal);
  return { personal: null, ...reads };
}

function projectAccess(id: string | null, exchange: Exchange, signal: AbortSignal) {
  let current: Listing | null = null;

  async function send(body: unknown) {
    signal.throwIfAborted();
    const value = await exchange(body);
    signal.throwIfAborted();
    return value;
  }

  async function request(project: string, action: unknown) {
    const value = await send({ project, action });
    if (value && typeof value === 'object' && 'denied' in value && value.denied === true) {
      if (project !== id) current = null;
      throw Object.assign(new Error('Denied'), { status: 403 });
    }
    return value;
  }

  function selected(project: string, path: string, selection?: string) {
    requireValid(current && current.project === project && current.selection === selection && current.paths.includes(path));
  }

  const reads: Pick<PersonalAttachmentAccess, 'discover' | 'preview' | 'download'> = {
    async discover() {
      current = null;
      const result = listing(await send({ discover: true }), id);
      if (result) current = { ...result, paths: [...result.paths] };
      return result;
    },
    async preview(project, path, selection) {
      if (id !== null && project === id) requireValid(selection === undefined && savedName.test(path));
      else selected(project, path, selection);
      const result = await request(project, { preview: { path, selection } });
      return attachment(fields(result, 'attachment').attachment);
    },
    async download(project, path, selection) {
      return downloadSharedFile(async (target, action) => {
        selected(target, path, selection);
        const value = await request(target, action);
        if ('prepare' in action) {
          const { ticket } = fields(value, 'ticket');
          requireValid(typeof ticket === 'string');
          return { ticket };
        }
        const { base64 } = fields(value, 'base64');
        requireValid(typeof base64 === 'string');
        return { base64 };
      }, project, path, selection, signal);
    },
  };
  return { reads, send, request };
}
