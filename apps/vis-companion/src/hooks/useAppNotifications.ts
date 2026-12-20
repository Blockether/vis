import { useEffect, useMemo } from 'react';
import type { GatewayConn } from '../lib/types';
import { GatewayClient } from '../lib/gateway';
import { onWakeThrottled } from '../lib/wake';
import {
  acquirePushToken,
  cachedPushToken,
  deviceRegistration,
  ensureAndroidChannel,
  isPushSupported,
  maskToken,
  pushPermission,
  pushPlatform,
} from '../lib/push';
import { drainPushRevocations, syncFleetPush } from '../lib/notify';
import {
  drainWebPushRevocations,
  isWebNotificationsPlatform,
  registerWebServiceWorker,
  syncWebPushRegistrations,
} from '../lib/web-push';
import {
  isGrantFresh,
  registerForPush,
  registeredIds,
  relayUrlFor,
  unregisterFromPush,
} from '../lib/relay';

const PUSH_SWEEP_WAKE_MIN_GAP_MS = 60_000;

export function useAppNotifications(conns: GatewayConn[]) {
  // Native push is a PER-GATEWAY choice, so the sweep is per gateway: every
  // paired machine is brought in line with ITS OWN switch (that gateway's
  // settings ▸ Notifications), not just the one the app happens to have open.
  // Re-asserting both directions is what keeps the choice true over time — the
  // OS rotates this device's token, and a "stop" made while a machine was
  // unreachable has to land eventually. Registration only refreshes a permission
  // the user ALREADY granted — the app never prompts on launch, and the web
  // build no-ops.
  const pairedKey = conns.map((c) => `${c.url}\u0000${c.token ?? ''}`).join('\n');
  const notifyTargets = useMemo<GatewayConn[]>(
    () =>
      pairedKey
        .split('\n')
        .filter(Boolean)
        .map((row) => {
          const [url, token] = row.split('\u0000');
          return { url, token: token || undefined };
        }),
    [pairedKey],
  );
  useEffect(() => {
    if (!isPushSupported()) return;
    // The channel must exist before the first alert can land: Android posts
    // nothing without one, and Firebase's own fallback is the unnamed
    // "Miscellaneous" row at default importance.
    void ensureAndroidChannel();
    let cancelled = false;
    // Which name this device is filed under is the gateway's answer, not ours:
    // a machine with no signing key of its own is handed a relay grant instead
    // of a token (see lib/relay.ts).
    const revoke = (conn: GatewayConn, tok: string) =>
      unregisterFromPush(tok, new GatewayClient(conn).pushTarget());
    const sweep = async () => {
      const permission = await pushPermission();
      // An OS that silenced this app answers for the whole fleet at once, and
      // answers it without asking a single machine anything.
      const isBlocked = permission === 'denied';
      let token = cachedPushToken() ?? '';
      if (permission === 'granted') {
        try {
          token = await acquirePushToken();
        } catch {
          // An OS that withheld the token is not a reason to degrade the session
          // UI — and a machine this device was taken off is still named by the
          // relay grant it was registered under, which is stored on this device.
        }
      }
      if (cancelled) return;
      // What is OWED comes first: a machine that was forgotten is no longer in
      // the swept set, so this is the only thing left that can stop it pushing.
      await drainPushRevocations(token, revoke, () => cancelled);
      if (cancelled || notifyTargets.length === 0) return;
      const ids = await registeredIds(token);
      if (cancelled) return;
      await syncFleetPush(
        notifyTargets,
        {
          // The one request each machine is asked for. It is also what the
          // notifications row and its push banners are painted from, so opening
          // that machine's Settings on top of this sweep asks it nothing.
          read: (conn) => new GatewayClient(conn).devices(),
          register: async (conn) => {
            // The OS withheld the token this run: there is nothing to hand over,
            // and an empty id must never be posted. The next wake tries again.
            if (!token) throw new Error('This device has no push token yet.');
            await registerForPush(deviceRegistration(token), new GatewayClient(conn).pushTarget());
          },
          unregister: (conn) => unregisterFromPush(token, new GatewayClient(conn).pushTarget()),
          // A relay grant nearing its expiry is the one reason to write to a
          // machine that already agrees — and this device can tell on its own.
          isRenewalDue: async (_conn, push) => {
            const relayUrl = relayUrlFor(push, pushPlatform());
            return relayUrl ? !(await isGrantFresh(relayUrl, token)) : false;
          },
        },
        ids.map(maskToken),
        isBlocked,
        () => cancelled,
      );
    };
    void sweep();
    // A switch flipped while its machine was unreachable is stored but not yet
    // asserted, and waking is exactly when that machine tends to come back.
    const off = onWakeThrottled(PUSH_SWEEP_WAKE_MIN_GAP_MS, () => void sweep());
    return () => {
      cancelled = true;
      off();
    };
  }, [notifyTargets]);

  useEffect(() => {
    if (!isWebNotificationsPlatform()) return;
    void registerWebServiceWorker().catch(() => undefined);
  }, []);

  // Existing permission and subscriptions are enough to restore background delivery;
  // never prompt on launch. The service worker owns the notification, not this tab.
  useEffect(() => {
    if (!isWebNotificationsPlatform()) return;
    let cancelled = false;
    const sweep = async () => {
      // A browser that was taken off a gateway has to be taken off it THERE:
      // the subscription lives on the machine, and a forgotten machine is not
      // swept any more.
      await drainWebPushRevocations(() => cancelled);
      if (cancelled || notifyTargets.length === 0) return;
      await syncWebPushRegistrations(notifyTargets, () => cancelled);
    };
    void sweep();
    const off = onWakeThrottled(PUSH_SWEEP_WAKE_MIN_GAP_MS, () => void sweep());
    return () => {
      cancelled = true;
      off();
    };
  }, [notifyTargets]);

  return pairedKey;
}
