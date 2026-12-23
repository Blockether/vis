// Mounting the SESSION screen, so its tests can look at the screen.
//
// SessionScreen talks to a gateway, a subscription hub, Capacitor and a voice
// recorder, which is why its rules used to be asserted by matching strings in
// its own source. A source match passes for a control that never renders and
// fails for a rename that changed nothing, so the screen is mounted instead:
// the client is a plain object with the members the screen actually calls, and
// every answer is the empty/no-op one unless a test hands over a fact.
import { render } from '@testing-library/react';
import type { Ref } from 'react';

import { SessionScreen, type SessionScreenHandle } from './SessionScreen';
import { attachmentCapabilities } from '../lib/attachment-fixtures';
import { attached } from '../lib/session-attached-fixture';
import { retryColdRead } from '../lib/subscriptions';
import type { RunningTurn } from '../lib/running-turn';
import type { Session, SessionAttached, SseEvent } from '../lib/types';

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
      const missed = event.type === 'session.attached' && event.reset === false ? (event as SessionAttached).missed ?? [] : [];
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
    ...overrides,
  } as Session;
}

export function renderSessionScreen({
  session = sessionFixture(),
  client: clientOverrides = {},
  subscriptions: hubOverrides = {},
  onOpenSession = () => {},
  talk,
  fresh,
  attachIteration,
  attachFrames = [],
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
  attachIteration?: number;
  attachFrames?: SseEvent[];
} = {}) {
  const nothing = () => null;
  const known: Fake = {
    base: 'http://gateway.example.com',
    // Everything the screen reads from its cache on the first render.
    cachedSession: () => session,
    cachedCapabilities: () => attachmentCapabilities,
    cachedQueuedTurns: () => [],
    cachedQueuePaused: () => null,
    cachedSentAttachments: () => [],
    // Everything it may ask the gateway for while the test looks at it.
    session: () => Promise.resolve(session),
    transcript: () => Promise.resolve([]),
    transcriptWindow: () => Promise.resolve([]),
    transcriptIfMoved: () => Promise.resolve(null),
    capabilities: () => Promise.resolve(attachmentCapabilities),
    voiceModel: () => Promise.resolve(null),
    queuedTurns: () => Promise.resolve({ turns: [], paused: null }),
    turnTrace: () => Promise.resolve(null),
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
    ...clientOverrides,
  };
  // With no read already in flight, a cold open's `openingTranscript` IS a newest-page
  // `transcript` read, so a test that stages `transcript` stages the open as well.
  known.openingTranscript ??= (...args: unknown[]) =>
    (known.transcript as (...read: unknown[]) => unknown)(...args);
  const call = (name: string, ...args: unknown[]) => (known[name] as ((...args: unknown[]) => unknown) | undefined)?.(...args);
  known.settingsItems ??= async (ids: string[], globals: string[], target: unknown, signal: AbortSignal) => Object.fromEntries(
    await Promise.all([
      ...ids.map(async (id) => [id, await call('setting', id, signal, target)]),
      ...globals.map(async (id) => [id, await call('setting', id, signal)]),
    ]),
  );
  const readOpen = async (sid: string, event: SessionAttached, signal: AbortSignal) => {
    const row = await call('session', sid, signal, true);
    const held = await call('transcriptIfMoved', sid, row, signal);
    const transcript = held ?? await call('cachedTranscript', sid) ?? await call('openingTranscript', sid, signal);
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
  known.noteSessionDefaultModel ??= (_sid: string, model: unknown) => model;
  known.turnForSettle ??= async () => null;
  known.rememberSettledTurn ??= () => null;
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
    const iteration = attachIteration ?? Math.max(0, ...(held?.iterations.map((step) => (step.position ?? 0) + 1) ?? []));
    const frames: SseEvent[] = [{ type: 'turn.started', session_id: sid, turn_id: tid,
      request: session.running_request ?? held?.request ?? '',
      request_kind: session.running_request_kind ?? held?.requestKind, council: session.running_council ?? held?.council,
      position: session.running_position ?? held?.position, created_at: session.running_created_at ?? held?.createdAt,
      started_at: session.running_started_at ?? held?.startedAt }];
    if (held?.answer) frames.push({ type: 'content.block.delta', field: 'markdown', text: held.answer,
      block_id: 'answer', turn_id: tid, iteration, offset: 0 });
    return attached(sid, { turn: { turn_id: tid, iteration, is_truncated: false, frames: frames.concat(attachFrames) } });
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
    openListener = listener;
    const off = subscribeOpen(sid, listener);
    return () => { if (openListener === listener) openListener = undefined; off(); };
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
