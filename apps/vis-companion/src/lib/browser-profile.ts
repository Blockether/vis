import { flushSync } from 'react-dom';
import { randomUuid } from './uuid';

export function browserScope(base: string | undefined, sid: string, spaceIds?: readonly string[]) {
  // A connected sidebar may mount before the session arrives. Never show a
  // fallback profile or its history during that gap.
  if (base !== undefined && spaceIds === undefined) return null;
  const spaces = [...new Set(spaceIds)].sort();
  return JSON.stringify(spaces.length ? [base, spaces] : [base, spaces, sid]);
}

function bytes(uuid: string) {
  return uuid.replaceAll('-', '').match(/../g)!.map(pair => Number.parseInt(pair, 16));
}

function storedProfile(scope: string) {
  // Native storage sees only a random ID, independent of gateway and Space names.
  const key = 'vis.browserProfile.' + scope;
  const valid = /^[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$/;
  try {
    const saved = localStorage.getItem(key);
    if (saved && valid.test(saved)) return { id: bytes(saved), persistent: true };
  } catch { /* Storage may be disabled. */ }
  const id = randomUuid();
  try {
    localStorage.setItem(key, id);
    if (localStorage.getItem(key) === id) return { id: bytes(id), persistent: true };
  } catch { /* Keep the browser usable for this visit. */ }
  return { id: bytes(id), persistent: false };
}

export function browserProfile(scope: string) {
  let store: ReturnType<typeof storedProfile> | undefined;
  const storage = () => store ??= storedProfile(scope);
  const resets = new Set<() => void>();
  const work = new Set<Promise<unknown>>();
  const tabs = new Map<string, ReturnType<typeof createTab>>();
  let clearing: Promise<unknown> | undefined;

  let selection: string | undefined;
  function clear(key: string, remove: () => Promise<unknown>) {
    if (clearing) return selection === key ? clearing : Promise.reject(new Error('A different deletion is already in progress.'));
    selection = key;
    // Flush every reset first. DesktopPage's layout cleanup synchronously
    // queues the native close behind that tab's remaining work.
    flushSync(() => {
      for (const reset of [...resets]) reset();
    });
    const done = Promise.all(work).then(remove);
    clearing = done;
    const release = () => { clearing = undefined; };
    void done.then(release, release);
    return done;
  }

  // Each panel has its own queue. A profile clear is the only shared barrier.
  function createTab() {
    const panel = bytes(randomUuid());
    let pending = Promise.resolve();
    function enqueue(task: () => Promise<unknown>, failed: (error: unknown) => void, closing = false) {
      const ready = clearing ? Promise.all([pending, clearing]) : pending;
      const run = ready.then(task);
      pending = run.then(() => {}, failed);
      // A failed navigation is recoverable. A failed close must block deletion.
      const tracked = closing ? run : pending;
      work.add(tracked);
      const release = () => { work.delete(tracked); };
      void tracked.then(release, release);
    }
    return { panel, enqueue };
  }

  return {
    get id() { return storage().id; },
    get persistent() { return storage().persistent; },
    subscribe(reset: () => void) {
      resets.add(reset);
      return () => { resets.delete(reset); };
    },
    clear,
    tab(session: string) {
      let held = tabs.get(session);
      if (!held) {
        held = createTab();
        tabs.set(session, held);
      }
      return held;
    },
  };
}

// Keep command order across remounts and user-agent changes. Key both levels
// explicitly so a change of Space never carries over a previous tab.
const profiles = new Map<string, ReturnType<typeof browserProfile>>();

export function nativeTab(session: string, scope: string) {
  let profile = profiles.get(scope);
  if (!profile) {
    profile = browserProfile(scope);
    profiles.set(scope, profile);
  }
  return { tab: profile.tab(session), profile };
}
