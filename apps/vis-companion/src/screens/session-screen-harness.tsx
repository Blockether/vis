// Mounting the SESSION screen, so its tests can look at the screen.
//
// SessionScreen talks to a gateway, a subscription hub, Capacitor and a voice
// recorder, which is why its rules used to be asserted by matching strings in
// its own source. A source match passes for a control that never renders and
// fails for a rename that changed nothing, so the screen is mounted instead:
// the client is a plain object with the members the screen actually calls, and
// every answer is the empty/no-op one unless a test hands over a fact.
import { render } from '@testing-library/react';

import { SessionScreen } from './SessionScreen';
import { attachmentCapabilities } from '../lib/attachment-fixtures';
import type { Session, SseEvent } from '../lib/types';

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
      for (const listener of [...listeners]) listener(event);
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
}: {
  session?: Session;
  client?: Fake;
  subscriptions?: Fake;
  /** Where the screen sends the reader when it opens ANOTHER session. */
  onOpenSession?: (sid: string, fresh?: boolean) => void;
  /** The nonce of a Talk link (the Action Button). */
  talk?: string;
  /** The session was just made, as after New session. */
  fresh?: boolean;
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
    warmTurnTraces: () => null,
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
    ...clientOverrides,
  };
  // With no read already in flight, a cold open's `openingTranscript` IS a newest-page
  // `transcript` read, so a test that stages `transcript` stages the open as well.
  known.openingTranscript ??= (...args: unknown[]) =>
    (known.transcript as (...read: unknown[]) => unknown)(...args);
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
  const subscriptions: Fake = {
    tasks: () => undefined,
    hasEndedTurn: () => false,
    resync: () => {},
    subscribeSession: () => () => {},
    subscribeConnection: () => () => {},
    ...hubOverrides,
  };

  const screenFor = (sid: string) => (
    <SessionScreen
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
