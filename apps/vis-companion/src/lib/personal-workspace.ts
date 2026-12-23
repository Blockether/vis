import type { ComponentProps } from 'react';
import type { RemoveMember } from '../components/RemoveMember';
import { ownerHostFolders, ownerProjects } from './owner-projects';
import { guestProjects, personalProjects } from './personal-projects';

type Login = {
  role: 'Owner' | 'Member' | 'Guest';
  signal: AbortSignal;
  exchange: (body: unknown) => Promise<unknown>;
};

export type Workspace = {
  id: string | null;
  sessions: { id: string; title: string | null }[];
  signal: AbortSignal;
  create?: () => Promise<Workspace>;
  open?: (session: string) => Promise<{ title: string | null; messages: { turn_id: string; question: string; answer: string | null }[] }>;
  removal?: ComponentProps<typeof RemoveMember>['access'];
  personal?: ReturnType<typeof personalProjects | typeof guestProjects>;
  management?: ReturnType<typeof ownerProjects>;
  hostFolders?: ReturnType<typeof ownerHostFolders>;
};

function requireValid(value: unknown): asserts value {
  if (!value) throw new Error('Invalid Personal workspace');
}

function removalAccess(value: unknown, { signal, exchange }: Login): Workspace['removal'] {
  requireValid(value && typeof value === 'object' && Object.keys(value).sort().join() === 'human,person,role,surface');
  const { person, human, role, surface } = value as Record<string, unknown>;
  requireValid((person === null || typeof person === 'string') && role === 'Member' && surface === 'Browser');
  requireValid(Array.isArray(human) && human.length === 32);
  const bytes = Array.from(human);
  requireValid(bytes.every(byte => Number.isInteger(byte) && byte >= 0 && byte <= 255));
  const reviewed = bytes.map(byte => byte.toString(16).padStart(2, '0')).join('');
  return {
    person, role, surface, human: reviewed,
    async remove(id) {
      signal.throwIfAborted();
      requireValid(id === reviewed);
      const result = await exchange({ remove: [...bytes] });
      signal.throwIfAborted();
      return result === true;
    },
  };
}

export function personalWorkspace(input: unknown, login: Login): Workspace {
  const { role, signal, exchange } = login;
  signal.throwIfAborted();
  requireValid(input && typeof input === 'object' && !Array.isArray(input));
  const data = input as Record<string, unknown>;
  if (role === 'Guest') {
    requireValid(Object.keys(data).length === 1 && Object.hasOwn(data, 'guest') && data.guest === true);
    return { id: null, sessions: [], signal, personal: guestProjects(exchange, signal) };
  }
  requireValid(role === 'Member' || role === 'Owner');
  const owner = role === 'Owner';
  const { id, sessions, count, name } = data;
  const uuid = /^[0-9a-f]{8}-(?:[0-9a-f]{4}-){3}[0-9a-f]{12}$/;
  requireValid(name === 'Personal' && typeof id === 'string' && uuid.test(id));
  requireValid(Array.isArray(sessions) && sessions.length === count);
  const seen = new Set<string>();
  const rows = Array.from(sessions, (item: unknown) => {
    requireValid(item && typeof item === 'object' && Object.keys(item).sort().join() === 'id,title');
    const { id, title } = item as Record<string, unknown>;
    requireValid(typeof id === 'string' && uuid.test(id) && !seen.has(id));
    requireValid(title === null || typeof title === 'string');
    seen.add(id);
    return { id, title };
  });
  const extra = Object.keys(data).filter(key => !['id', 'name', 'sessions', 'count', 'hostFolders'].includes(key));
  requireValid(extra.length <= 1);
  const page: Workspace = {
    id, sessions: rows, signal,
    async open(session) {
      signal.throwIfAborted();
      requireValid(seen.has(session));
      const reply = await exchange({ history: session, project: id });
      signal.throwIfAborted();
      requireValid(reply && typeof reply === 'object' && Object.keys(reply).sort().join() === 'messages,project,session,title');
      const data = reply as Record<string, unknown>;
      requireValid(data.project === id && data.session === session);
      const { title, messages } = data;
      requireValid(title === null || typeof title === 'string');
      requireValid(Array.isArray(messages) && messages.length <= 20);
      const turns = new Set<string>();
      return { title, messages: Array.from(messages, (message: unknown) => {
        requireValid(message && typeof message === 'object' && Object.keys(message).sort().join() === 'answer,question,turn_id');
        const { turn_id, question, answer } = message as Record<string, unknown>;
        requireValid(typeof turn_id === 'string' && uuid.test(turn_id) && !turns.has(turn_id));
        turns.add(turn_id);
        requireValid(typeof question === 'string' && Array.from(question).length <= 4096);
        requireValid(answer === null || (typeof answer === 'string' && Array.from(answer).length <= 4096));
        return { turn_id, question, answer };
      }) };
    },
  };
  if (Object.hasOwn(data, 'hostFolders')) {
    requireValid(owner && typeof data.hostFolders === 'boolean');
    if (data.hostFolders) page.hostFolders = ownerHostFolders(exchange, signal);
  }
  if (extra.length === 1) {
    if (owner && extra[0] === 'management') {
      const management = ownerProjects(data.management, exchange, signal);
      // A linked project session can accept an attachment without granting Personal history.
      management.council.history = session => seen.has(session) ? page.open!(session) : undefined;
      return { ...page, management };
    }
    if (!owner && extra[0] === 'recipient' && typeof data.recipient === 'string') {
      return { ...page, personal: personalProjects({ id, recipient: data.recipient }, exchange, signal) };
    }
    requireValid(owner && extra[0] === 'member');
    page.removal = removalAccess(data.member, login);
  }
  page.create = async () => {
    signal.throwIfAborted();
    const update = await exchange({ project: id });
    signal.throwIfAborted();
    const updated = personalWorkspace(update, login);
    requireValid(updated.id === id);
    return updated;
  };
  return page;
}
