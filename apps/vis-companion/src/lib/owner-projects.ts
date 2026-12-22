import type { BrowseListing } from './types';
import type { ComponentProps } from 'react';
import type { CouncilAttachments } from '../components/CouncilAttachments';
import type { ManagedProjectAccess } from '../components/ManagedProjects';
import type { ProjectSharing } from '../components/ProjectSharing';
import { sharedAttachment, type SharedAttachment } from './shared-attachment';

export type HostFolders = {
  browse: (path?: string) => Promise<BrowseListing>;
  choose: (path: string) => Promise<string>;
};

type OwnerProjects = {
  managed?: ManagedProjectAccess;
  sharing: ComponentProps<typeof ProjectSharing>['access'];
  council: ComponentProps<typeof CouncilAttachments>['access'];
};

function requireValid(condition: unknown): asserts condition {
  if (!condition) throw new Error('Project request unavailable');
}

function fields(value: unknown, ...keys: string[]): Record<string, unknown> {
  requireValid(value !== null && typeof value === 'object' && !Array.isArray(value));
  const allowed = new Set(keys);
  requireValid(Object.keys(value).every(key => allowed.has(key)));
  return value as Record<string, unknown>;
}

function text(value: unknown) {
  requireValid(typeof value === 'string' && value.trim());
  return value;
}

function ids(value: unknown) {
  requireValid(Array.isArray(value));
  const result = value.map(text);
  requireValid(new Set(result).size === result.length);
  return result;
}

function options({ ticket, sessions }: Record<string, unknown>) {
  requireValid(Array.isArray(sessions));
  const choices = sessions.map(session => {
    const { id, name } = fields(session, 'id', 'name');
    return { id: text(id), name: text(name) };
  });
  requireValid(new Set(choices.map(choice => choice.id)).size === choices.length);
  return { ticket: text(ticket), sessions: choices };
}

function attachment(value: unknown): SharedAttachment {
  const file = fields(value, 'filename', 'media_type', 'base64', 'size', 'version');
  const { size, version } = file;
  requireValid(typeof size === 'number' && typeof version === 'number');
  const result = {
    filename: text(file.filename), media_type: text(file.media_type), base64: text(file.base64), size, version,
  };
  requireValid(sharedAttachment(result));
  return result;
}

// Only the approved names cross this boundary. The root and child paths
// exist solely for the folder sheet and never become gateway browse requests.
function hostFolders(value: unknown, signal: AbortSignal, confirm: (body: unknown) => Promise<void>): HostFolders {
  const names = ids(fields(value, 'folders').folders);
  requireValid(names.every(name => name.trim() === name && name !== '.' && name !== '..' &&
    !/[/:\\\p{Cc}\p{Bidi_Control}\p{Zl}\p{Zp}]/u.test(name) && new TextEncoder().encode(name).length <= 255));
  const entries = names.map(name => ({ name, path: '/' + name, entry_count: null, is_repo: false }));
  return {
    async browse(path = '/') {
      signal.throwIfAborted();
      requireValid(path === '/' || entries.some(entry => entry.path === path));
      return {
        path, home: '/', parent: path === '/' ? null : '/', is_truncated: false,
        entries: path === '/' ? entries.map(entry => ({ ...entry })) : [],
      };
    },
    async choose(path) {
      const match = entries.find(entry => entry.path === path);
      requireValid(match);
      await confirm({ chooseFolder: match.name });
      return match.name;
    },
  };
}

function ownerActions(exchange: (body: unknown) => Promise<unknown>, signal: AbortSignal) {
  signal.throwIfAborted();

  async function send(body: unknown) {
    signal.throwIfAborted();
    const result = await exchange(body);
    signal.throwIfAborted();
    return result;
  }

  async function confirm(body: unknown) {
    requireValid(await send(body) === true);
  }

  return { send, confirm };
}

export function ownerHostFolders(exchange: (body: unknown) => Promise<unknown>, signal: AbortSignal) {
  const { send, confirm } = ownerActions(exchange, signal);
  return async () => hostFolders(await send({ hostFolders: true }), signal, confirm);
}

export function ownerProjects(
  management: unknown, exchange: (body: unknown) => Promise<unknown>, signal: AbortSignal,
): OwnerProjects {
  const { send, confirm } = ownerActions(exchange, signal);
  const config = fields(management, 'project', 'person', 'createManaged');
  requireValid(config.createManaged === undefined || typeof config.createManaged === 'boolean');
  return {
    managed: config.createManaged ? {
      async create(name) {
        const project = fields(await send({ createManaged: { name: text(name) } }), 'id', 'name');
        const id = text(project.id);
        requireValid(project.name === name && /^[a-f0-9]{8}(?:-[a-f0-9]{4}){3}-[a-f0-9]{12}$/i.test(id));
        return { id, name };
      },
    } : undefined,
    sharing: {
      project: text(config.project),
      person: text(config.person),
      accept: () => confirm({ manage: true }),
      share: () => confirm({ share: true }),
      withdraw: () => confirm({ withdraw: true }),
    },
    council: {
      async check() {
        const reply = await send({ check: true });
        if (reply === null) return null;
        const invite = fields(reply, 'ticket', 'from', 'space', 'sessions');
        return { ...options(invite), from: text(invite.from), space: text(invite.space) };
      },
      async decide(ticket, sessions) {
        if (sessions === null) {
          await confirm({ ticket: text(ticket), session: null });
          return null;
        }
        const session = ids(sessions);
        requireValid(session.length);
        return text(await send({ ticket: text(ticket), session }));
      },
      async manage(space) {
        const reply = fields(await send({ manageSpace: text(space) }), 'ticket', 'sessions', 'linked');
        const choices = options(reply);
        const linked = ids(reply.linked);
        const available = new Set(choices.sessions.map(choice => choice.id));
        requireValid(linked.every(id => available.has(id)));
        return { ...choices, linked };
      },
      async replace(ticket, sessions) {
        await confirm({ replace: text(ticket), sessions: ids(sessions) });
        return true;
      },
      async visit(space, session) {
        await confirm({ visit: text(space), session: text(session) });
        return true;
      },
      async open() {
        const reply = fields(await send({ open: true }), 'attachment', 'sessions', 'delivery', 'openId', 'expires_at');
        const delivery = text(reply.delivery);
        const openId = text(reply.openId);
        const opened = { attachment: attachment(reply.attachment), sessions: ids(reply.sessions), delivery, openId };
        const { expires_at } = reply;
        if (expires_at === null) return opened;
        requireValid(typeof expires_at === 'number' && Number.isSafeInteger(expires_at) && expires_at > 0 && expires_at <= 8640000000000000);
        return { ...opened, check: {
          provider: 'Activation report',
          expires_at,
          async run() {
            const result = fields(await send({ delivery, openId }), 'activations', 'model_calls');
            const { activations, model_calls } = result;
            requireValid(typeof activations === 'number' && Number.isSafeInteger(activations) && activations >= 0 && model_calls === 0);
            return { activations, model_calls };
          },
        } };
      },
      async ask(session, question, delivery, open) {
        const ask = { session: text(session), question: text(question), delivery: text(delivery), open: text(open) };
        return text(await send({ ask }));
      },
    },
  };
}
