import { type Call, signIn } from './identity-client';
import { readerAt, within } from './identity-transport';

const kinds = ['member approval', 'member decline', 'device approval'] as const;
type Kind = typeof kinds[number];
export type Decide = <T>(kind: Kind, action: (call: Call) => Promise<T>) => Promise<T>;

type Decision = {
  reader: string;
  kind: Kind;
  status: 'pending' | 'done' | 'unknown';
  source?: object;
};

const KEY = 'vis.settings.people.decision';
const DECISION_MS = 30_000;

function restore(): Decision | null {
  try {
    const saved = sessionStorage.getItem(KEY);
    if (!saved) return null;
    const { reader, kind, status } = JSON.parse(saved) as Partial<Decision>;
    if (!reader || !kind || !kinds.includes(kind)) return null;
    // A reloaded document cannot know how far the gateway got. Never resend.
    return { reader, kind, status: status === 'done' ? 'done' : 'unknown' };
  } catch {
    return null;
  }
}

let decision = restore();
const listeners = new Set<() => void>();

export function subscribeDecision(listener: () => void) {
  listeners.add(listener);
  return () => { listeners.delete(listener); };
}

export function peopleDecision() {
  return decision?.reader === readerAt(location.origin) ? decision : null;
}

function publish(next: Decision | null) {
  decision = next;
  try {
    // Survive a full navigation without saving applicant details, keys or links.
    if (next) {
      const { reader, kind, status } = next;
      sessionStorage.setItem(KEY, JSON.stringify({ reader, kind, status }));
    } else sessionStorage.removeItem(KEY);
  } catch {
    // Same-document navigation still uses the in-memory result.
  }
  listeners.forEach(listener => listener());
}

export function dismissDecision(shown: Decision) {
  if (decision === shown && shown.status !== 'pending') publish(null);
}

export function createPeopleDecision(module: WebAssembly.Module, reader: string, source: object): Decide {
  return async (kind, action) => {
    function checkReader() {
      if (reader !== readerAt(location.origin)) throw new Error('The active reader changed');
    }
    checkReader();
    if (peopleDecision()?.status === 'pending') throw new Error('Another decision is pending');
    const pending = { reader, source, kind, status: 'pending' } as const;
    publish(pending);
    // Only this bounded decision outlives People. Reads still stop on unmount.
    const signal = AbortSignal.timeout(DECISION_MS);
    const work = async () => {
      const call = await signIn(module, signal);
      return action((...args) => {
        checkReader();
        return call(...args);
      });
    };
    function finish(status: 'done' | 'unknown') {
      if (decision === pending) publish({ ...pending, status });
    }
    try {
      const result = await within(work(), signal);
      finish(result === false ? 'unknown' : 'done');
      return result;
    } catch (error) {
      finish('unknown');
      throw error;
    }
  };
}
