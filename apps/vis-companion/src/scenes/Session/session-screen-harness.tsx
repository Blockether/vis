// Mounting the SESSION screen, so its tests can look at the screen.
//
// SessionScreen talks to a gateway, a subscription hub, Capacitor and a voice
// recorder, which is why its rules used to be asserted by matching strings in
// its own source. A source match passes for a control that never renders and
// fails for a rename that changed nothing, so the screen is mounted instead:
// the client is a plain object with the members the screen actually calls, and
// every answer is the empty/no-op one unless a test hands over a fact.
import { vi } from 'vitest';
import { render } from '@testing-library/react';
import type { Ref } from 'react';

import { SessionScreen, type SessionScreenHandle } from './SessionScreen';
import { attachmentCapabilities } from '@/lib/attachment-fixtures';
import { attached } from '@/lib/session-attached-fixture';
import { retryColdRead } from '@/lib/subscriptions';
import type { RunningTurn } from './live-turn';
import { stepRevisions, storyStep, type StoryStep } from '@/test-data/steps';
import { SessionTranscript } from '@/lib/session-transcript';
import { attachAction } from '@/lib/transcript-store';
import type { AttachTranscript, ReviewSnapshot, Session, Step, StepBlock, TurnProgressPayload, TurnSteps } from '@/lib/wire.generated';
import type { EventOf, SessionAttached, SseEvent, HeldTurn } from '@/lib/types';
import { sseEvent } from '@/test-events';
import type { TurnEndEvent } from '@/lib/session-stream';

/** The parts of the gateway client and hub this screen touches. */
type Fake = Record<string, unknown>;

/** A subscription hub that broadcasts every frame to every mounted listener. */
export function subscriptionHub() {
  const listeners = new Set<(event: SseEvent) => void>();
  return {
    subscribeSession: (_sid: string, listener: (event: SseEvent) => void) => {
      listeners.add(listener);
      return () => {
        listeners.delete(listener);
      };
    },
    emit: (event: SseEvent) => {
      const missed = event.type === 'session.attached' && !event.reset ? event.missed ?? [] : [];
      for (const frame of [...missed, event]) {
        for (const listener of [...listeners]) listener(frame);
      }
    },
  };
}

export function sessionFixture(overrides: Partial<Session> = {}): Session {
  return {
    id: 's1',
    title: 'A session',
    status: 'idle',
    space_ids: [],
    ...overrides,
  } as Session;
}

type StoredTurn = HeldTurn & { steps: Step[] };

/** A transcript row that holds all its steps. */
export function turnRow({ steps = [], ...fields }: Partial<StoredTurn> = {}): StoredTurn {
  return { turn_id: 't1', status: 'completed', content: [], revisions: stepRevisions(steps), ...fields, steps };
}

/** Step `position` of a turn with the ids of the contract; `running` unless told otherwise. */
export function turnStep(tid: string, position = 1, fields: StoryStep = {}): Step {
  return storyStep({ id: `${tid}:${position}`, position, status: 'running', ...fields });
}

/** `step.updated` of a whole step. */
export const stepUpdated = (turn_id: string, step: Step, extra: Partial<EventOf<'step.updated'>> = {}) =>
  sseEvent('step.updated', { session_id: 's1', turn_id, step, ...extra });

/** `step.text` on the held revision `base`. */
export const stepText = (
  tid: string, base: number, text: string,
  { position = 1, ...extra }: { position?: number } & Partial<EventOf<'step.text'>> = {},
) => sseEvent('step.text', { session_id: 's1', turn_id: tid, step_id: `${tid}:${position}`, base_revision: base,
  revision: base + 1, text, ...extra });

/** `block.updated` on the held revision `base`. */
export const blockUpdated = (
  tid: string, base: number, block: Partial<StepBlock> = {},
  { position = 1, ...extra }: { position?: number } & Partial<EventOf<'block.updated'>> = {},
) => sseEvent('block.updated', { session_id: 's1', turn_id: tid, step_id: `${tid}:${position}`, base_revision: base,
  revision: base + 1, block: { index: 0, id: `${tid}:${position}:${block.index ?? 0}`, status: 'running', ...block }, ...extra });

/** The terminal frame of a turn with the revision of every step. */
export const turnEnded = (
  tid: string, steps: readonly Step[] = [],
  { status = 'completed', ...extra }: Partial<Omit<TurnEndEvent, 'type' | 'status'>> & {
    status?: 'completed' | 'failed' | 'cancelled' | 'interrupted';
  } = {},
) => sseEvent(`turn.${status}`, { session_id: 's1', turn_id: tid, status, steps: stepRevisions(steps), ...extra });

/** `turn` of `session.attached` for a turn that runs with `steps`. */
export function attachedTurn(
  tid: string, steps: readonly Step[] = [], start: Partial<AttachTranscript['start']> = {},
  extra: Partial<AttachTranscript> = {},
): AttachTranscript {
  return { turn_id: tid, start: { turn_id: tid, request: 'Keep working', ...start }, steps: stepRevisions(steps),
    open_step: steps.find((step) => step.status === 'running'), ...extra };
}

export function renderSessionScreen({
  session = sessionFixture(),
  client: clientOverrides = {},
  subscriptions: hubOverrides = {},
  onOpenSession = () => {},
  talk,
  fresh,
  attachSteps = [],
  attachProgress,
  sessionRef,
}: {
  sessionRef?: Ref<SessionScreenHandle>;
  session?: Session;
  client?: Fake;
  subscriptions?: Fake;
  /** Where the screen sends the reader when it opens ANOTHER session. */
  onOpenSession?: (sid: string, fresh?: boolean) => void;
  /** The nonce of a Talk link (the Action Button). */
  talk?: string;
  /** The session was just made, as after New session. */
  fresh?: boolean;
  /** The steps of the running turn that `session.attached` reports. */
  attachSteps?: Step[];
  /** The last `turn.progress` payload of that snapshot. */
  attachProgress?: TurnProgressPayload;
} = {}) {
  const nothing = () => null;
  const known: Fake = {
    base: 'http://gateway.example.com',
    // The proxy below answers every other name with a function, which is true.
    isMember: false,
    // Everything the screen reads from its cache on the first render.
    cachedSession: () => session,
    cachedCapabilities: () => attachmentCapabilities,
    cachedQueuedTurns: () => [],
    cachedQueuePaused: () => null,
    cachedSentAttachments: () => [],
    // Everything it may ask the gateway for while the test looks at it.
    session: () => Promise.resolve(session),
    sessionReview: async (): Promise<ReviewSnapshot> => ({ revision: 'r', files: [], checkpoints: [] }),
    transcript: () => Promise.resolve([]),
    transcriptWindow: () => Promise.resolve([]),
    transcriptIfMoved: () => Promise.resolve(null),
    capabilities: () => Promise.resolve(attachmentCapabilities),
    voiceModel: () => Promise.resolve(null),
    queuedTurns: () => Promise.resolve({ turns: [], paused: null }),
    submitTurn: () => Promise.resolve(null),
    cancelTurn: () => Promise.resolve(null),
    cancelCurrentTurn: () => Promise.resolve(null),
    setSetting: () => Promise.resolve(null),
    createSession: () => Promise.resolve(session),
    noteSessionModel: () => {},
    rememberRunningTurn: () => {},
    rememberSentAttachments: () => {},
    forgetQueuedTurn: () => {},
    // Retaining an attachment hands back the RELEASE, synchronously.
    retainAttachment: () => () => {},
    attachmentUrl: () => Promise.resolve(null),
    // The model picker listens for quota reads; the release is synchronous.
    onProviderLimits: () => () => {},
    browser: () => ({
      connect: async () => 'preview',
      pending: async () => ({ calls: [] }),
      release: async () => {},
      reply: async () => {},
      publish: async () => 'preview',
    }),
    ...clientOverrides,
  };
  // The one holder of steps: the real store, as the client has it. Every transcript read goes
  // through it. A read of steps answers from the rows that the gateway gave, unless a test
  // hands over `readTurnSteps`.
  const stores = new Map<string, SessionTranscript>();
  const given = new Map<string, HeldTurn>();
  const cachedRows = (sid: string) =>
    ((known.cachedTranscript as ((sid: string) => unknown) | undefined)?.(sid) ?? []) as HeldTurn[];
  known.readTurnSteps ??= async (sid: string, tid: string, positions?: readonly number[]) => {
    const row = cachedRows(sid).find((turn) => turn.turn_id === tid) ?? given.get(tid);
    const wanted = positions && new Set(positions);
    const steps = (row?.steps ?? []).filter((step) => !wanted || wanted.has(step.position));
    return { turn_id: tid, revisions: row?.revisions ?? [], steps };
  };
  const storeOf = (sid: string): SessionTranscript => {
    let store = stores.get(sid);
    if (!store) {
      store = new SessionTranscript((...read) =>
        (known.readTurnSteps as (sid: string, ...read: unknown[]) => Promise<TurnSteps>)(sid, ...read));
      store.page(cachedRows(sid), store.state.seq);
      stores.set(sid, store);
    }
    return store;
  };
  known.sessionTranscript ??= storeOf;
  const held = (sid: string, rows: HeldTurn[], since: number) => {
    for (const row of rows) given.set(row.turn_id, row);
    storeOf(sid).page(rows, since);
    return storeOf(sid).withAllSteps(rows);
  };
  // With no read already in flight, a cold open's `openingTranscript` IS a newest-page
  // `transcript` read, so a test that stages `transcript` stages the open as well.
  known.openingTranscript ??= known.transcript;
  for (const name of ['transcript', 'openingTranscript', 'transcriptIfMoved', 'transcriptEarlier']) {
    const read = known[name] as ((...args: unknown[]) => Promise<HeldTurn[] | null>) | undefined;
    if (!read) continue;
    known[name] = async (sid: string, ...args: unknown[]) => {
      const since = storeOf(sid).state.seq;
      const rows = await read(sid, ...args);
      return rows && held(sid, rows, since);
    };
  }
  known.turnSteps ??= (sid: string, tid: string, signal?: AbortSignal, urgent?: boolean) => {
    const row = cachedRows(sid).find((turn) => turn.turn_id === tid) ?? given.get(tid);
    return storeOf(sid).complete(row ?? { turn_id: tid, revisions: [] }, signal, urgent);
  };
  known.heldTurnSteps ??= (sid: string, turn: HeldTurn) => storeOf(sid).heldSteps(turn);
  const call = (name: string, ...args: unknown[]) => (known[name] as ((...args: unknown[]) => unknown) | undefined)?.(...args);
  known.settingsItems ??= async (ids: string[], globals: string[], target: unknown, signal: AbortSignal) => Object.fromEntries(
    await Promise.all([
      ...ids.map(async (id) => [id, await call('setting', id, signal, target)]),
      ...globals.map(async (id) => [id, await call('setting', id, signal)]),
    ]),
  );
  const readOpen = async (sid: string, event: SessionAttached, signal: AbortSignal) => {
    const row = await call('session', sid, signal, true);
    const transcript = await call('transcriptIfMoved', sid, row, signal) ?? await call('cachedTranscript', sid) ?? await call('openingTranscript', sid, signal);
    return { session: row, transcript, attach: { epoch: event.epoch, cursor: event.seq },
      liveViews: await call('liveViews', sid, signal) ?? [], inputViews: await call('inputViews', sid, signal) ?? [],
      model: { model: await call('sessionModel', sid, signal), default: await call('defaultModel', signal, sid) },
    };
  };
  const opened = new WeakMap<SessionAttached, ReturnType<typeof readOpen>>();
  known.sessionOpen ??= (sid: string, event: SessionAttached, signal: AbortSignal) => {
    const pending = opened.get(event);
    if (pending) return pending;
    const read = retryColdRead(signal, () => readOpen(sid, event, signal)).then((result) => {
      if (!result) throw new Error('Could not read the session snapshot');
      return result;
    });
    opened.set(event, read);
    return read;
  };
  known.holdsTranscript ??= (sid: string) => {
    const turns = call('cachedTranscript', sid) as HeldTurn[] | null | undefined;
    return !!turns && (turns.length > 0 || !(call('cachedSession', sid) as Session | null)?.turn_count);
  };
  // The attach answers at once here, so nothing waits for the read beside it.
  known.openSession ??= () => new Promise(() => {});
  known.plugins ??= async () => ({ plugins: [] });
  known.noteSessionDefaultModel ??= (_sid: string, model: unknown) => model;
  // Anything else the screen or one of its children reaches for answers the way
  // an empty gateway does: a cache knows nothing, a request resolves to nothing.
  // Naming every member instead would make this harness a second, staler copy
  // of the client's surface.
  const client = new Proxy(known, {
    get(target, key: string) {
      if (key in target) return target[key];
      return key.startsWith('cached') ? nothing : () => Promise.resolve([]);
    },
    has: () => true,
  });
  const viewListeners = new Set<(event: SseEvent) => void>();
  const subscriptions: Fake = {
    recovery: () => undefined,
    tasks: () => undefined,
    subscribeSession: (sid: string, listener: (event: SseEvent) => void, initial = true) => {
      if (initial) listener(attached(sid));
      else viewListeners.add(listener);
      return () => { viewListeners.delete(listener); };
    },
    subscribeConnection: () => () => {},
    ...hubOverrides,
  };

  const subscribe = subscriptions.subscribeSession as (sid: string, listener: (event: SseEvent) => void) => () => void;
  const opening = (sid: string): SessionAttached => {
    const held = (known.cachedRunningTurn as ((sid: string) => { turn: RunningTurn } | null) | undefined)?.(sid)?.turn;
    const tid = session.current_turn_id ?? held?.id;
    const live = session.live ?? (held?.status === 'running' || session.status === 'running');
    if (!live || !tid) return attached(sid);
    return attached(sid, { turn: attachedTurn(tid, attachSteps, {
      request: session.running_request ?? held?.request ?? '',
      request_kind: session.running_request_kind ?? held?.requestKind,
      council: session.running_council ?? held?.council,
      position: session.running_position ?? held?.position,
      created_at: session.running_created_at ?? held?.createdAt,
      started_at: session.running_started_at ?? held?.startedAt,
    }, { progress: attachProgress }) });
  };
  subscriptions.subscribeOpenSession ??= (sid: string, listener: (event: SseEvent) => void) => {
    const snapshot = opening(sid);
    listener(snapshot);
    for (const viewListener of viewListeners) viewListener(snapshot);
    return hubOverrides.subscribeSession ? subscribe(sid, listener) : () => {};
  };
  subscriptions.refreshSession ??= (sid: string) => {
    if (hubOverrides.refreshSession) return;
    void (known.session as (sid: string) => Promise<Session>)(sid).then((row) => {
      openListener?.(row.live ? opening(sid) : attached(sid));
    });
  };
  let openListener: ((event: SseEvent) => void) | undefined;
  const subscribeOpen = subscriptions.subscribeOpenSession as typeof subscribe;
  subscriptions.subscribeOpenSession = (sid: string, listener: (event: SseEvent) => void) => {
    // As the hub does: the store has an event before the screen gets it.
    const deliver = (event: SseEvent) => {
      storeOf(sid).dispatch(event.type === 'session.attached'
        ? attachAction((event as SessionAttached).turn) : { type: 'event', event });
      listener(event);
    };
    openListener = deliver;
    const off = subscribeOpen(sid, deliver);
    return () => { if (openListener === deliver) openListener = undefined; off(); };
  };

  const screenFor = (sid: string) => (
    <SessionScreen
      ref={sessionRef}
      client={client as never}
      subscriptions={subscriptions as never}
      sid={sid}
      onBack={() => {}}
      onOpenSession={onOpenSession}
      talk={talk}
      fresh={fresh}
    />
  );
  const view = render(screenFor(session.id));
  return Object.assign(view, {
    rerenderSession: (sid: string) => view.rerender(screenFor(sid)),
  });
}

/**
 * Edits the message box as a browser does: its own text node changes and the caret moves,
 * with no write to `value`. `quiet` leaves out the input event, as a keyboard that has not
 * reported its last change yet.
 */
export function editNatively(
  composer: HTMLElement,
  text: string,
  { caret = text.length, inputType = 'insertText', quiet = false }: { caret?: number; inputType?: string; quiet?: boolean } = {},
): void {
  const only = composer.childNodes.length === 1 && composer.firstChild instanceof Text ? composer.firstChild : null;
  const node = only ?? composer.ownerDocument.createTextNode('');
  if (!only) composer.replaceChildren(node);
  node.data = text;
  composer.ownerDocument.getSelection()?.setBaseAndExtent(node, caret, node, caret);
  if (!quiet) composer.dispatchEvent(new InputEvent('input', { bubbles: true, inputType }));
}

/** Three finished turns. */
export function transcript() {
  return [1, 2, 3].map((position) => turnRow({
    turn_id: `t${position}`,
    request: `question ${position}`,
    status: 'completed',
    steps: [turnStep(`t${position}`, 1, { status: 'done', assistant_prose: `answer ${position}` })],
  }));
}

/** ResizeObserver reduced to firing every callback watching one element. */
export function installObserver(): (element: Element) => void {
  const watchers: { target: Element; run: () => void }[] = [];
  vi.stubGlobal(
    'ResizeObserver',
    class {
      private readonly callback: () => void;
      constructor(callback: () => void) {
        this.callback = callback;
      }
      observe(target: Element) {
        watchers.push({ target, run: () => this.callback() });
      }
      unobserve() {}
      disconnect() {}
      takeRecords() {
        return [];
      }
    },
  );
  return (element) => {
    for (const watcher of watchers) {
      if (watcher.target === element) watcher.run();
    }
  };
}
