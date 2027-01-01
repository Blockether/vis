// People, project shares and Personal over one signed-in connection. The
// gateway checks every call again. These checks only refuse malformed replies.
import type { IdentitySession } from './wire.generated';
import { toHex, type Call } from './identity-client';
import { gatewayWindow, type GatewayTime } from './identity-client-clock';
import { downloadedBlob } from './shared-download';

type ModelAdmission = { admission: string; allow_models: boolean };
export type Person = { human: string; name: string | null; role: string }
  & (ModelAdmission | { admission?: never; allow_models?: never });
type Row = { id: string; title: string | null };
type Message = { turn_id: string; question: string; answer: string | null };

export function record(value: unknown): Record<string, unknown> {
  if (!value || typeof value !== 'object' || Array.isArray(value)) throw new Error('Invalid reply');
  return value as Record<string, unknown>;
}

export async function workspaceRole(call: Call) {
  const { role } = record(await call('session', {}));
  if (role === 'Guest') return 'guest';
  if (role === 'Member' || role === 'Admin') return 'member';
  throw new Error('Invalid role');
}

export async function ownIdentity(call: Call): Promise<{ id: string; role: IdentitySession['role'] }> {
  const { human, role } = record(await call('session', {}));
  if (role !== 'Owner' && role !== 'Admin' && role !== 'Member' && role !== 'Guest') throw new Error('Invalid role');
  if (!Array.isArray(human) || human.length !== 32 || !human.every(byte => Number.isInteger(byte) && byte >= 0 && byte <= 255)) {
    throw new Error('Invalid person');
  }
  return { id: toHex(human), role };
}

export function list(value: unknown): Record<string, unknown>[] {
  if (!Array.isArray(value)) throw new Error('Invalid reply');
  return value.map(record);
}

export function text(value: unknown): string {
  if (typeof value !== 'string' || !value.trim()) throw new Error('Invalid reply');
  return value;
}

function optional(value: unknown): string | null {
  if (value === null || typeof value === 'string') return value;
  throw new Error('Invalid reply');
}

export function key(value: unknown): string {
  const id = text(value);
  if (!/^[a-f0-9]{64}$/.test(id)) throw new Error('Invalid reply');
  return id;
}

function count(value: unknown): number {
  if (typeof value !== 'number' || !Number.isSafeInteger(value) || value < 0) throw new Error('Invalid reply');
  return value;
}

function rows(value: unknown): Row[] {
  return list(value).map(({ id, title }) => ({ id: text(id), title: optional(title) }));
}

function messages(value: unknown): Message[] {
  return list(value).map(({ turn_id, question, answer }) => {
    if (typeof question !== 'string') throw new Error('Invalid reply');
    return { turn_id: text(turn_id), question, answer: optional(answer) };
  });
}

export async function people(call: Call): Promise<Person[]> {
  return list(record(await call('people', {})).people)
    .map(({ human, name, role, admission, allow_models }) => {
      const person = { human: key(human), name: optional(name), role: text(role) };
      if (person.role === 'Member' && typeof admission === 'string' && /^[a-f0-9]{64}$/.test(admission)
        && typeof allow_models === 'boolean') return { ...person, admission, allow_models };
      return person;
    });
}

export async function setPeopleModels(call: Call, human: string, admission: string, allow: boolean): Promise<boolean> {
  const { allowed } = record(await call('people/models', { human, admission, allow }));
  if (typeof allowed !== 'boolean') throw new Error('Invalid reply');
  return allowed;
}

/** The addresses of a one-time code, each with its link and QR code. */
export function codePages(pages: unknown) {
  return list(pages).map(({ address, link, modules }) => {
    // Without HTTPS the address has no link.
    if (link === null) return { address: text(address), link, modules: [] };
    if (!Array.isArray(modules) || !modules.length || !modules.every(dark => typeof dark === 'boolean')) {
      throw new Error('Invalid reply');
    }
    return { address: text(address), link: text(link), modules: modules as boolean[] };
  });
}

export function invitations(call: Call, machine: string) {
  return {
    machine,
    async issue() {
      let gatewayTime: GatewayTime | null = null;
      const { pages, expires_at } = record(await call('invite', { page: location.origin }, time => { gatewayTime = time; }));
      const remainingMs = gatewayWindow(gatewayTime, count(expires_at));
      if (!remainingMs || !(remainingMs() > 0)) throw new Error('Invalid reply');
      return { remainingMs, pages: codePages(pages) };
    },
    async scan(code: string) {
      const { name, human, client, request, role, surface } = record(await call('invite/scan', { scan: code }));
      return {
        name: optional(name), human: key(human), client: key(client), request: key(request),
        role: text(role), surface: text(surface),
      };
    },
    async decide(request: string, allow: boolean) {
      return record(await call('invite/decide', { request, allow })).decided === true;
    },
  };
}

export async function removePerson(call: Call, human: string): Promise<boolean> {
  return record(await call('people/remove', { human })).removed === true;
}

/** A member receives only the projects shared with them, and no shares. */
export async function projects(call: Call) {
  const reply = record(await call('projects', {}));
  return {
    ...(reply.owner === undefined ? {} : { owner: text(reply.owner) }),
    projects: list(reply.projects).map(({ id, name, files }) => ({ id: text(id), name: text(name), files: files === true })),
    shares: reply.shares === undefined ? []
      : list(reply.shares).map(({ human, project, files }) => ({ human: key(human), project: text(project), files: files === true })),
  };
}

export function projectShare(call: Call, human: string, project: string) {
  async function send(operation: string, done: string) {
    if (record(await call(operation, { human, project }))[done] !== true) throw new Error('Invalid reply');
  }
  return {
    share: () => send('projects/share', 'shared'),
    async setFiles(allow: boolean) {
      const route = allow ? 'projects/allow-files' : 'projects/deny-files';
      if (record(await call(route, { human, project })).files !== allow) throw new Error('Invalid reply');
    },
    withdraw: () => send('projects/withdraw', 'withdrawn'),
  };
}

type ProjectSession = Row & { spaces?: string[] };

export async function projectSessions(call: Call, project: string): Promise<ProjectSession[]> {
  return list(record(await call('projects/sessions', { project })).sessions).map(({ id, title, spaces }) => {
    if (spaces !== undefined && !Array.isArray(spaces)) throw new Error('Invalid reply');
    return { id: text(id), title: optional(title), ...(spaces === undefined ? {} : { spaces: spaces.map(text) }) };
  });
}

export async function projectHistory(call: Call, project: string, session: string): Promise<Message[]> {
  return messages(record(await call('projects/history', { project, session })).messages);
}

/** Files of a shared project. Every path is relative to the project. */
export function projectFiles(call: Call, project: string) {
  return {
    /** The first matches. `more` says that other files match too. */
    async search(query: string): Promise<{ paths: string[]; more: boolean }> {
      const { paths, more } = record(await call('projects/files/search', { project, text: query }));
      if (!Array.isArray(paths) || typeof more !== 'boolean') throw new Error('Invalid reply');
      return { paths: paths.map(text), more };
    },
    /** The text can be empty. */
    async preview(path: string): Promise<string> {
      const reply = record(await call('projects/files/preview', { project, path }));
      if (typeof reply.text !== 'string') throw new Error('Invalid reply');
      return reply.text;
    },
    async download(path: string): Promise<Blob> {
      return downloadedBlob(record(await call('projects/files/download', { project, path })).base64);
    },
  };
}

/** Every page of the Personal list. A list that changes meanwhile must be read again. */
export async function personal(call: Call): Promise<{ id: string; sessions: Row[] }> {
  let id: string | undefined;
  const sessions = new Map<string, Row>();
  for (;;) {
    const reply = record(await call('personal', { offset: sessions.size }));
    const project = text(reply.id);
    const page = rows(reply.sessions);
    const total = count(reply.total);
    const before = sessions.size;
    if (id !== undefined && id !== project) throw new Error('Invalid reply');
    id = project;
    for (const row of page) sessions.set(row.id, row);
    if (sessions.size !== before + page.length || sessions.size > total || (!page.length && before < total)) {
      throw new Error('Invalid reply');
    }
    if (sessions.size === total) return { id, sessions: [...sessions.values()] };
  }
}

export async function personalHistory(call: Call, project: string, session: string) {
  const reply = record(await call('personal/history', { project, session }));
  return { title: optional(reply.title), messages: messages(reply.messages) };
}
