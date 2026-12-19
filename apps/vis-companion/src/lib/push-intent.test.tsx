// @vitest-environment jsdom
import { screen, waitFor } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { describe, expect, it, vi } from 'vitest';
import { renderApp } from '../app-harness';
import { registerWebServiceWorker } from './web-push';
import {
  pushIntentFrom,
  resolvePushIntent,
  RESUMABLE_PUSH_MS,
  type PushIntentState,
} from './push-intent';
import type { GatewayConn } from './types';

/** Every handler `App` has subscribed to OS notification taps with. */
const taps: ((tap: unknown) => void)[] = [];
vi.mock('./push', async (original) => ({
  ...((await original()) as object),
  isPushSupported: () => true,
  onPushTap: (handler: (tap: unknown) => void) => {
    taps.push(handler);
    return () => {
      taps.splice(taps.indexOf(handler), 1);
    };
  },
}));

const laptop: GatewayConn = { url: 'http://10.0.0.5:7890', id: 'gw-laptop' };
const desktop: GatewayConn = { url: 'http://10.0.0.6:7890', id: 'gw-desktop' };

const TAP = {
  sessionId: 'sess-42',
  gatewayId: 'gw-laptop',
  turnId: 'turn-7',
  status: 'completed',
  type: 'turn.end',
};

/** An alert whose sender installed no gateway id. */
const ANONYMOUS_TAP = { ...TAP, gatewayId: undefined };

function state(over: Partial<PushIntentState> = {}): PushIntentState {
  return { isRouteApplied: true, conns: [], active: null, now: 1_000, ...over };
}

/**
 * The handler that shipped before this module: read the active gateway AT TAP
 * TIME, return when there is none. Capacitor has already consumed the retained
 * tap by then, so returning loses it for good.
 */
function shippedHandler(tap: typeof TAP, s: PushIntentState): { url: string; sid: string } | null {
  const conn = s.active;
  if (!conn || !tap.sessionId) return null;
  return { url: conn.url, sid: tap.sessionId };
}

describe('pushIntentFrom', () => {
  it('carries the session the alert was about', () => {
    expect(pushIntentFrom(TAP, 1_000)).toEqual({
      sessionId: 'sess-42',
      gatewayId: 'gw-laptop',
      at: 1_000,
    });
    expect(pushIntentFrom(ANONYMOUS_TAP, 1_000)?.gatewayId).toBeNull();
  });

  it('ignores a notification that names no session', () => {
    expect(pushIntentFrom({ ...TAP, sessionId: undefined }, 1_000)).toBeNull();
    expect(pushIntentFrom({ ...TAP, sessionId: '   ' }, 1_000)).toBeNull();
  });
});

describe('resolvePushIntent', () => {
  it('opens the session on the gateway that SENT the alert, not the active one', () => {
    // Session ids are minted per gateway: `sess-42` on the desktop is a 404 at
    // best, and somebody else's session at worst.
    const intent = pushIntentFrom(TAP, 1_000);
    expect(resolvePushIntent(intent, state({ conns: [laptop, desktop], active: desktop }))).toEqual(
      {
        action: 'open',
        conn: laptop,
        sid: 'sess-42',
      },
    );
  });

  it('opens on the sending machine before any of them is made active', () => {
    const intent = pushIntentFrom(TAP, 1_000);
    expect(resolvePushIntent(intent, state({ conns: [laptop] }))).toEqual({
      action: 'open',
      conn: laptop,
      sid: 'sess-42',
    });
  });

  it('falls back to the active machine when the alert names no gateway', () => {
    const intent = pushIntentFrom(ANONYMOUS_TAP, 1_000);
    expect(resolvePushIntent(intent, state({ conns: [laptop, desktop], active: desktop }))).toEqual(
      {
        action: 'open',
        conn: desktop,
        sid: 'sess-42',
      },
    );
    expect(resolvePushIntent(intent, state({ conns: [laptop] }))).toEqual({
      action: 'open',
      conn: laptop,
      sid: 'sess-42',
    });
  });

  it('waits instead of dropping the tap that launched the app', () => {
    const intent = pushIntentFrom(TAP, 1_000);
    // Cold start: the retained tap is replayed into the mount-time listener,
    // before storage is read back and before the launch route is applied.
    expect(resolvePushIntent(intent, state({ isRouteApplied: false }))).toEqual({ action: 'wait' });
    // Route applied, machines still coming off the native bridge.
    expect(resolvePushIntent(intent, state())).toEqual({ action: 'wait' });
  });

  it('forgets a tap nothing could open before it went stale', () => {
    const intent = pushIntentFrom(TAP, 1_000);
    const late = 1_000 + RESUMABLE_PUSH_MS + 1;
    expect(
      resolvePushIntent(intent, state({ now: late, conns: [laptop], active: laptop })),
    ).toEqual({ action: 'drop' });
  });

  it('drops an alert from a machine this phone is not paired with', () => {
    // Every paired machine has reported its id and none of them is the sender,
    // so nothing here can serve that session.
    const intent = pushIntentFrom(TAP, 1_000);
    expect(resolvePushIntent(intent, state({ conns: [desktop], active: desktop }))).toEqual({
      action: 'drop',
    });
  });

  it('waits while a paired machine has not reported its id yet', () => {
    // Hydration, not a verdict: the id lands with the next /healthz.
    const unidentified: GatewayConn = { url: 'http://10.0.0.7:7890' };
    const intent = pushIntentFrom(TAP, 1_000);
    expect(resolvePushIntent(intent, state({ conns: [unidentified, desktop] }))).toEqual({
      action: 'wait',
    });
  });

  it('opens the session across a full cold start — the shipped handler never did', () => {
    // The states a launch-from-notification walks through, in order.
    const boot: PushIntentState[] = [
      state({ isRouteApplied: false }),
      state({ isRouteApplied: false, conns: [laptop] }),
      state({ conns: [laptop] }),
      state({ conns: [laptop], active: laptop }),
    ];

    const intent = pushIntentFrom(TAP, 1_000);
    const outcomes = boot.map((s) => resolvePushIntent(intent, s));
    // Parked until there is somewhere to land, then opened exactly once.
    expect(outcomes.map((o) => o.action)).toEqual(['wait', 'wait', 'open', 'open']);
    expect(outcomes[2]).toEqual({ action: 'open', conn: laptop, sid: 'sess-42' });

    // The regression this pins: the tap is delivered at boot[0], and the old
    // handler answered it there and only there.
    expect(shippedHandler(TAP, boot[0])).toBeNull();
  });
});

describe('App wiring', () => {
  it('subscribes to taps once, at mount, so the retained cold-start tap is caught', async () => {
    const view = renderApp({ machines: [{ label: 'laptop' }] });
    await screen.findByRole('button', { name: 'New project on laptop' });
    expect(taps).toHaveLength(1);
    // Re-subscribing when the shell's state changes would leave a window with no
    // listener attached — precisely when the launch tap is replayed.
    // Changing what the shell shows must not re-subscribe.
    await userEvent.click(screen.getByRole('button', { name: 'Search sessions' }));
    await screen.findByRole('button', { name: 'Close search' });
    await waitFor(() => expect(taps).toHaveLength(1));
    view.unmount();
    view.restore();
  });

  it('parks the tap and drains it onto the tapped session', async () => {
    const initialUrl = window.location.href;
    const view = renderApp({ machines: [{ label: 'laptop' }] });
    try {
      await screen.findByRole('button', { name: 'New project on laptop' });
      // The chrome is on screen: this is the list.
      expect(screen.getByRole('button', { name: 'Open preferences' })).toBeVisible();

      taps[0]?.({
        sessionId: 'sess-42',
        gatewayId: view.conns[0].id,
        turnId: 'turn-7',
        status: 'completed',
        type: 'turn.end',
      });

      // The one screen that takes the chrome away IS the session.
      await waitFor(() =>
        expect(screen.queryByRole('button', { name: 'Open preferences' })).toBeNull(),
      );
    } finally {
      view.unmount();
      view.restore();
      // Do not start the next app on the session opened by this notification.
      window.history.replaceState(null, '', initialUrl);
    }
  });
});

// Regression, issue #web-push: the web build used to depend on foreground SSE instead of background push delivery.
describe('web notification wiring', () => {
  it('installs the root worker at the root scope', async () => {
    const register = vi.fn(async () => ({}) as ServiceWorkerRegistration);
    vi.stubGlobal('navigator', {
      ...navigator,
      serviceWorker: { register },
    });
    await registerWebServiceWorker();
    expect(register).toHaveBeenCalledWith('/sw.js', { scope: '/' });
    vi.unstubAllGlobals();
  });

  it('installs it on app startup, so a background push has somewhere to land', async () => {
    const register = vi.fn(async () => ({}) as ServiceWorkerRegistration);
    vi.stubGlobal('navigator', {
      ...navigator,
      serviceWorker: { register },
    });
    const view = renderApp({ machines: [{ label: 'laptop' }] });
    await screen.findByRole('button', { name: 'New project on laptop' });
    await waitFor(() => expect(register).toHaveBeenCalledWith('/sw.js', { scope: '/' }));
    view.unmount();
    view.restore();
    vi.unstubAllGlobals();
  });
});
