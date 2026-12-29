import { useCallback, useEffect, useEffectEvent, useMemo, useRef, useState } from 'react';
import type { GatewayConn } from '../lib/types';
import { type OpenTarget } from '../lib/open-session';
import { type Compat, compatFromHealth, shouldRereadCompat } from '../lib/compat';
import {
  clientFor,
  GatewayClient,
  normalizeBase,
  onGatewayIncompatible,
  onSettingChange,
  onSettingsChanged,
} from '../lib/gateway';
import {
  getPrimaryConnection,
  loadConnections,
  loadConnectionsSync,
  saveConnections,
  saveMachineOrder,
  setActiveUrl,
  setPrimaryUrl,
  switchConnectionUrl,
  updateConnection,
  removeConnection,
  upsertConnection,
} from '../lib/storage';
import {
  bestAddress,
  hostOf,
  isUpgrade,
  mergeAddresses,
  normalizeAddress,
  reachOf,
} from '../lib/endpoints';
import { desktopInvoke } from '../lib/desktop';
import { usePrivateLinks } from '../hooks/usePrivateLinks';
import {
  LOCAL_GATEWAY_URL,
  bootLocalEngine,
  clearLocalPairing,
  isLocalPaired,
  useLocalEngine,
} from '../lib/local-engine';
import { onWake, onWakeThrottled } from '../lib/wake';
import {
  forgetUnreachableAddresses,
  isProbeDue,
  noteReachable,
  noteUnreachable,
} from '../lib/reachability';
import { SessionSubscriptionHub } from '../lib/subscriptions';
import { connectWebLaunch, type WebLaunch } from '../lib/web-launch';
import { identityPatch } from '../lib/fleet';
import { listedGlobalApps, useGlobalApps } from '../lib/global-apps';
import { canOpenApp } from '../lib/app-view';
import type { LiveView } from '../lib/live-view';

// The splash is allowed to be a moment, never a state. Reading the stored
// gateways is a native bridge call, and an iOS bridge can go silent after the
// OS recycled the webview in the background (`lib/bridge.ts`), so the reveal is
// also on a timer: painting a connection-less shell beats painting nothing
// until the user force-quits.
const BOOT_REVEAL_MS = 3_000;

// Losing the gateway must cost a bounded amount of work. Every recovery sweep
// re-reads capabilities and pings each known address, and each failed ping
// reports "unreachable" again: unthrottled, that feeds itself. Measured on the
// simulator against a dead gateway it produced ~300 fetches per second, which
// pinned the WebKit process and left the session list stuck on its skeleton
// forever. Sweep on the leading edge, then at most once per window.
const RECOVERY_SWEEP_MIN_GAP_MS = 5_000;

// Wake CHORES: sweeps whose answer cannot change between two glances at the
// phone. Every resume used to re-enter both of them in full, so a minute of
// ordinary use re-asked every paired machine everything it had just answered —
// and the live streams reopened behind that traffic. A real loss of the gateway
// still goes through `recoveryNonce` above, which is not throttled here.
const RECOVERY_WAKE_MIN_GAP_MS = 30_000;
const BOOT_HEALTH_MAX_AGE_MS = 500;

async function recoverGatewayAddress(
  active: GatewayConn,
  knownAltsKey: string,
  signal: AbortSignal,
  publish: (connections: GatewayConn[]) => void,
) {
  const { url: activeUrl, token: activeToken, pinned: activePinned, label: activeLabel, id: activeId } = active;
  const creds = { url: activeUrl, token: activeToken };
  let advertised: string[] = [];
  let activeResponded = false;
  try {
    const client = new GatewayClient(creds);
    // A guest gets no list of addresses, only the sign that the gateway answers.
    if (client.isMember) await client.health(signal);
    else advertised = (await client.capabilities(signal, { force: true })).addresses ?? [];
    activeResponded = true;
  } catch {
    // An address can disappear while the device remains online (for example,
    // during Wi-Fi → mobile handoff). Probe the stored alternatives below.
  }
  if (signal.aborted) return;
  // What the gateway advertises is authoritative when it answers at all:
  // an address it no longer serves — a stale DHCP lease, a tailnet IP from
  // a machine that was re-imaged — has to disappear instead of lingering
  // forever as an unreachable row nobody can delete.
  const known = advertised.length
    ? mergeAddresses([activeUrl], advertised)
    : mergeAddresses([activeUrl], knownAltsKey.split(' '));
  if (known.join(' ') !== knownAltsKey) {
    const updated = await updateConnection(activeUrl, { alts: known });
    if (signal.aborted) return;
    publish(updated);
  }
  // A pinned address stays preferred while it works, but it must not turn a
  // temporary network change into a permanent dead connection.
  if (activePinned && activeResponded) return;
  // An address that has gone silent is not asked again on every wake: the
  // list holds LAN addresses from other networks and machines that were
  // re-imaged, and each of them costs a probe (`lib/reachability.ts`).
  // The desktop window runs ON the gateway's machine, so there loopback is
  // the best address there is: it needs no LAN interface, so no firewall can
  // refuse it and no Wi-Fi change can take it away. Everywhere else the
  // durability order stands, where loopback means the device itself.
  const preference = { sameMachine: Boolean(desktopInvoke()) };
  const candidates = (
    activeResponded ? known.filter((url) => isUpgrade(url, activeUrl, preference)) : known
  ).filter((url) => isProbeDue(url));
  if (!candidates.length) return;
  // An answer proves only that SOME gateway listens there, and `/healthz`
  // needs no token. So an address is taken only when the gateway answering
  // there reports the instance id this machine has: identity, not
  // reachability. Loopback needs that proof even when the id is not saved yet
  // (#277), and any other address needs it once the id is known (#397).
  const wantsLoopback =
    preference.sameMachine && candidates.some((url) => reachOf(url) === 'loopback');
  const selfId =
    activeId ?? (wantsLoopback ? await new GatewayClient(creds).identify(signal) : null);
  if (signal.aborted) return;
  const reachable = (
    await Promise.all(
      candidates.map(async (url) => {
        const client = new GatewayClient({ ...creds, url });
        const answered =
          reachOf(url) === 'loopback'
            ? Boolean(selfId) && (await client.identify(signal)) === selfId
            : (await client.ping(signal).catch(() => false)) &&
              (!selfId || (await client.identify(signal)) === selfId);
        // An aborted probe says nothing about the address: this effect
        // re-runs whenever the pairing changes.
        if (signal.aborted) return null;
        if (answered) noteReachable(url);
        else noteUnreachable(url);
        return answered ? url : null;
      }),
    )
  ).filter((url): url is string => url !== null);
  const chosen = bestAddress(reachable, preference);
  if (signal.aborted || !chosen) return;
  // The capabilities request failed but its follow-up ping won: the original
  // address recovered before failover completed, so simply restore the UI.
  if (chosen === activeUrl) return 'recovered';
  // A machine the user renamed keeps its name across an address switch; an
  // auto-derived host label follows the address it describes.
  const named = Boolean(activeLabel) && activeLabel !== hostOf(activeUrl);
  // THE PIN DOES NOT TRAVEL. It records the address a human picked BY NAME,
  // and this move is the app's own: carrying it would leave the row saying
  // `Pinned` about an address nobody chose, and would freeze the app there —
  // a pin outranks the durability order, so no better address is taken
  // afterwards either. A pin the app could not honour is released here.
  await switchConnectionUrl(activeUrl, chosen, {
    pinned: false,
    ...(named ? {} : { label: hostOf(chosen) }),
  });
  if (signal.aborted) return;
  return 'switched';
}

async function savePairing(conn: GatewayConn, makeActive: boolean) {
  const next = await upsertConnection(conn);
  if (next.length === 1) await Promise.all([setPrimaryUrl(conn.url), setActiveUrl(conn.url)]);
  const selected = makeActive ? conn : await getPrimaryConnection();
  return { next, selected };
}

export function useAppGateways(launch: WebLaunch | null) {
  const [active, setActive] = useState<GatewayConn | null>(null);
  const [primary, setPrimary] = useState<GatewayConn | null>(null);
  const [conns, setConns] = useMachineOrder(primary);
  // Why a `vis-agent web` launch did not connect this browser, shown on Machines.
  const [launchNotice, setLaunchNotice] = useState<string | null>(null);
  const [ready, setReady] = useState(false);
  const [offline, setOffline] = useState<string | null>(null);
  const refresh = useCallback(async () => {
    const [connections, primaryConnection] = await Promise.all([
      loadConnections(),
      getPrimaryConnection(),
    ]);
    setConns(connections);
    setPrimary(primaryConnection);
    setActive(primaryConnection);
  }, [setConns]);

  const selectMachineAddress = useCallback(
    async (conn: GatewayConn, url: string, pinned: boolean) => {
      // Settings binds the machine whose address was chosen.
      const wasActive = conn.url === active?.url;
      if (url !== conn.url) {
        const named = Boolean(conn.label) && conn.label !== hostOf(conn.url);
        await switchConnectionUrl(conn.url, url, named ? {} : { label: hostOf(url) });
      }
      const saved = await updateConnection(url, { pinned });
      const next = saved.find((c) => c.url === url) ?? { ...conn, url, pinned };
      if (wasActive) setActive(next);
      await refresh();
    },
    [active?.url, refresh],
  );

  // A Wi-Fi → mobile handoff keeps `navigator.onLine` true, so it does not emit
  // the browser's `online` event. A failed request therefore explicitly kicks
  // address recovery instead of waiting for the next wake event.
  const [recoveryNonce, setRecoveryNonce] = useState(0);
  const lastRecoverySweepAt = useRef(0);
  const handleUnreachable = useCallback((message: string | null) => {
    setOffline(message);
    // Deliberately NOT reset when the app reports "reachable" again: screens
    // report both edges, so resetting here let a failing screen alternate
    // null/message and sweep on every single failed request.
    if (!message) return;
    const now = Date.now();
    if (now - lastRecoverySweepAt.current < RECOVERY_SWEEP_MIN_GAP_MS) return;
    lastRecoverySweepAt.current = now;
    setRecoveryNonce((nonce) => nonce + 1);
  }, []);

  const addConnection = useCallback((conn: GatewayConn, makeActive = true) =>
    savePairing(conn, makeActive).then(({ next, selected }) => {
      if (next.length === 1) setPrimary(conn);
      setConns(next);
      setOffline(null);
      setActive(selected);
      setLaunchNotice(null);
    }), [setConns]);

  // The desktop app alone: start the gateway of Vis on this computer, then pair with
  // it. With other machines paired, pair only when the person asked for this one.
  // One time for each page load, so a machine that the person removes stays removed.
  const { isGatewayOpen, wantsPairing, gatewayId, gatewayToken } = useLocalEngine();
  const hasPairedLocal = useRef(false);
  const removeMachine = async (conn: GatewayConn) => {
    await removeConnection(conn.url);
    hasPairedLocal.current = true;
    if (active?.url === conn.url) setOffline(null);
    await refresh();
  };
  useEffect(() => {
    void bootLocalEngine();
  }, []);
  useEffect(() => {
    if (!isGatewayOpen) return;
    // The gateway refuses a saved pairing that has another token: give it the token
    // of this computer. The machine that the person uses does not change.
    const saved = conns.find((conn) => normalizeAddress(conn.url) === LOCAL_GATEWAY_URL);
    if (saved && gatewayToken && saved.token !== gatewayToken) {
      const repaired = { ...saved, token: gatewayToken };
      void updateConnection(saved.url, { token: gatewayToken }).then((next) => {
        setConns(next);
        setPrimary((held) => (held?.url === saved.url ? repaired : held));
        setActive((held) => (held?.url === saved.url ? repaired : held));
      });
      return;
    }
    if (!wantsPairing && (conns.length > 0 || hasPairedLocal.current)) return;
    hasPairedLocal.current = true;
    clearLocalPairing();
    if (isLocalPaired(conns, gatewayId)) return;
    void addConnection({
      url: LOCAL_GATEWAY_URL,
      label: hostOf(LOCAL_GATEWAY_URL),
      ...(gatewayId ? { id: gatewayId } : {}),
      ...(gatewayToken ? { token: gatewayToken } : {}),
    });
  }, [isGatewayOpen, wantsPairing, gatewayId, gatewayToken, conns, addConnection, setConns]);

  useEffect(() => {
    // Keep the splash bounded while the stored gateways are restored.
    let cancelled = false;
    let revealed = false;
    const reveal = () => {
      if (cancelled || revealed) return;
      revealed = true;
      setReady(true);
    };
    const timer = window.setTimeout(reveal, BOOT_REVEAL_MS);
    // A `vis-agent web` launch saves its gateway first, and the app opens on it.
    const boot = async () => {
      if (!launch) return refresh();
      try {
        const conn = await connectWebLaunch(window.location.origin, launch);
        await refresh();
        if (cancelled) return;
        setActive(conn);
        // The first route reads the address: a launch that names a session opens it.
        if (launch.open) window.history.replaceState(window.history.state, '', launch.open);
      } catch (error) {
        await refresh();
        if (cancelled) return;
        setLaunchNotice(error instanceof Error ? error.message : String(error));
        window.history.replaceState(window.history.state, '', '#/');
      }
    };
    void boot().finally(reveal);
    return () => {
      cancelled = true;
      window.clearTimeout(timer);
    };
  }, [refresh, launch]);

  return {
    active, setActive, conns, setConns, primary, setPrimary,
    offline, setOffline, ready, refresh, recoveryNonce, handleUnreachable,
    addConnection, removeMachine, selectMachineAddress, launchNotice, setLaunchNotice,
  };
}

export type AppGateways = ReturnType<typeof useAppGateways>;

export function useSessionGateway(active: GatewayConn | null, openTarget: OpenTarget | null) {
  const sessionConn = openTarget?.conn ?? active;
  // Transport identity is the URL/token pair — the only fields `GatewayClient`
  // reads — so renaming a connection's label never tears down the live stream.
  const connUrl = sessionConn?.url ?? '';
  const connToken = sessionConn?.token;
  const client = useMemo(
    () => (connUrl ? clientFor({ url: connUrl, token: connToken }) : null),
    [connUrl, connToken],
  );
  const subscriptions = useMemo(
    () => (client ? new SessionSubscriptionHub(client) : null),
    [client],
  );
  const visibleSid = openTarget?.sid;
  useEffect(() => {
    subscriptions?.setOpenSession(visibleSid);
  }, [subscriptions, visibleSid]);
  // Links to the private domains of the gateway open in the in-app browser.
  usePrivateLinks(client);
  // The apps of the gateway that belong to no session. Only an SDK program opens one.
  const globalApps = useGlobalApps(client, subscriptions);
  const listedApps = useMemo(() => listedGlobalApps(globalApps), [globalApps]);
  // The one global app open over the shell, picked from its header icon.
  const [globalAppId, setGlobalAppId] = useState<string | null>(null);
  const openGlobalApp = useCallback((view: LiveView) => {
    if (canOpenApp(view)) setGlobalAppId(view.id);
  }, []);
  const closeGlobalApp = useCallback(() => setGlobalAppId(null), []);

  const compat = useGatewayCompatibility(client);
  return {
    sessionConn, client, subscriptions, visibleSid, compat,
    globalApps, listedApps, globalAppId, openGlobalApp, closeGlobalApp,
  };
}

function useGatewayCompatibility(client: GatewayClient | null) {
  const [verdict, setVerdict] = useState<{ gateway: GatewayClient; compat: Compat | null }>();
  const [compatNonce, setCompatNonce] = useState(0);
  // The 426 listener is registered once, while its Effect Event always reads
  // whether a re-read is already on its way and the latest verdict. Keeping
  // that verdict in an Effect Event avoids mutating a ref during render.
  const compatRecheckPending = useRef(false);
  const compat = verdict?.gateway === client ? verdict.compat : null;
  const handleGatewayIncompatible = useEffectEvent(() => {
    if (!shouldRereadCompat(compatRecheckPending.current, compat)) return;
    compatRecheckPending.current = true;
    setCompatNonce((n) => n + 1);
  });

  // Version handshake, once per gateway. `/healthz` stays open even to a client
  // the gateway refuses to serve, so a protocol mismatch can explain itself
  // instead of surfacing as a stream of payloads neither side can read. An
  // unreachable gateway yields no verdict — that is a connection problem, and
  // the screens below already report it.
  useEffect(() => {
    if (!client) return;
    const ctrl = new AbortController();
    void client.health(ctrl.signal, compatNonce ? 0 : BOOT_HEALTH_MAX_AGE_MS).then((health) => {
      if (!ctrl.signal.aborted) setVerdict({ gateway: client, compat: compatFromHealth(health) });
    }).catch(() => {
      if (!ctrl.signal.aborted) setVerdict(undefined);
    }).finally(() => {
      compatRecheckPending.current = false;
    });
    return () => ctrl.abort();
  }, [client, compatNonce]);

  // The verdict above is read at CONNECT time, but a gateway can raise its
  // protocol floor under a running app — someone updates Vis on the machine and
  // bounces the daemon. The first 426 is the only notice we get, so it re-reads
  // the verdict; `/healthz` answers regardless of protocol (it is exempt from
  // the gate) precisely so this question stays answerable after the refusal.
  //
  // ONCE per episode, though. A refused gateway refuses EVERYTHING, so every
  // poller, prefetch and retry in flight reports the same 426 within the same
  // second — re-asking for each would answer one storm with another. The first
  // refusal is the whole story for a settled incompatible verdict.
  useEffect(() => onGatewayIncompatible(handleGatewayIncompatible), []);
  return compat;
}

export function useAddressRecovery({ active, recoveryNonce, refresh, setConns, setOffline }: AppGateways) {
  // ── Address preference ──────────────────────────────────────────
  // One gateway answers on several addresses at once (Tailscale, LAN, tunnel,
  // loopback) and they are NOT equal: pairing happens standing next to the
  // machine, where the LAN address replies first — and that address dies the
  // moment the phone leaves the house. So for the ACTIVE gateway the app
  //   1. refreshes the known address list FROM the gateway (`/v1/capabilities`
  //      advertises them), so an app paired on the LAN can still learn the
  //      tailnet address without re-scanning a QR, and
  //   2. moves itself onto a more durable address as soon as that one answers.
  // A hand-picked address is never changed while it works, and loopback is never
  // left behind — see `lib/endpoints.ts`. On the gateway's OWN machine the
  // desktop window moves the other way, ONTO loopback (#277).
  const activeUrl = active?.url ?? '';
  const activeToken = active?.token;
  const activePinned = active?.pinned ?? false;
  const activeLabel = active?.label;
  const activeId = active?.id;
  const knownAltsKey = (active?.alts ?? []).join(' ');
  useEffect(() => {
    if (!activeUrl) return;
    let ctrl = new AbortController();

    const run = () => {
      ctrl.abort();
      ctrl = new AbortController();
      const signal = ctrl.signal;
      return recoverGatewayAddress(
        { url: activeUrl, token: activeToken, pinned: activePinned, label: activeLabel, id: activeId },
        knownAltsKey,
        signal,
        setConns,
      ).then((outcome) => {
        if (!outcome || signal.aborted) return;
        setOffline(null);
        if (outcome === 'switched') return refresh();
      });
    };

    void run();
    // A resumed app is often on a different network than when it was suspended,
    // which is exactly when the durable address becomes reachable (or the LAN
    // one stops being).
    const off = onWakeThrottled(RECOVERY_WAKE_MIN_GAP_MS, () => void run());
    // A different network is the one signal that revives every silent address
    // at once, so it clears the backoff and sweeps immediately.
    const onNetworkChange = () => {
      forgetUnreachableAddresses();
      void run();
    };
    window.addEventListener('online', onNetworkChange);
    return () => {
      ctrl.abort();
      window.removeEventListener('online', onNetworkChange);
      off();
    };
  }, [
    activeUrl,
    activeToken,
    activePinned,
    activeLabel,
    activeId,
    knownAltsKey,
    recoveryNonce,
    setConns,
    setOffline,
    refresh,
  ]);
}

function useMachineOrder(primary: GatewayConn | null) {
  // localStorage mirrors the native connection store, so seed the first frame without
  // waiting for Capacitor Preferences to resolve asynchronously.
  const [conns, setConns] = useState<GatewayConn[]>(loadConnectionsSync);
  const syncedOrder = useRef<string | null>(null);
  // Primary owns the fleet order. Failures keep the last durable answer, and retries
  // never derive positions from health or response timing.
  useEffect(() => {
    const owner = conns.find((conn) => conn.url === primary?.url);
    if (!owner?.id) return;
    const primaryId = owner.id;
    const members = conns.flatMap((conn) => conn.id ? [conn.id] : []);
    const key = JSON.stringify([primaryId, owner.url, owner.token, [...members].sort()]);
    if (syncedOrder.current === key) return;
    const ctrl = new AbortController();
    let busy = false;
    const sync = () => {
      if (busy || ctrl.signal.aborted || syncedOrder.current === key) return;
      busy = true;
      return new GatewayClient(owner).machineOrder(members, ctrl.signal).then(async (ids) => {
        if (ctrl.signal.aborted) return;
        await saveMachineOrder(primaryId, ids);
        return loadConnections();
      }).then((next) => {
        if (!next || ctrl.signal.aborted) return;
        syncedOrder.current = key;
        if (next.some((conn, index) => conn.url !== conns[index]?.url)) setConns(next);
      }).catch(() => {
        // The cached server order remains usable offline. Retry on wake or reconnect.
      }).finally(() => {
        busy = false;
      });
    };
    // Pairing changes the membership. Wake and online only retry a failed sync.
    void sync();
    const retry = () => void sync();
    window.addEventListener('online', retry);
    const unwatch = onWake(retry);
    return () => {
      ctrl.abort();
      window.removeEventListener('online', retry);
      unwatch();
    };
  }, [conns, primary?.url]);

  return [conns, setConns] as const;
}

export function useFleetSync({ conns, refresh }: AppGateways, pairedKey: string) {
  // Each paired gateway reports its stable id and its machine name in `/healthz`.
  // The id lets a shareable link name its gateway without the gateway URL. The
  // name is what the machine list shows when no label was typed on this device.
  // Read both when the paired machines change, when the app wakes and when a
  // setting changes on one of them, and save only what differs.
  const [identityNonce, setIdentityNonce] = useState(0);
  const pairedBases = conns.map((c) => normalizeBase(c.url)).join('\n');
  useEffect(() => {
    const read = () => setIdentityNonce((n) => n + 1);
    const stops = pairedBases
      .split('\n')
      .filter(Boolean)
      .flatMap((base) => [onSettingChange(base, read), onSettingsChanged(base, read)]);
    stops.push(onWake(read));
    return () => stops.forEach((stop) => stop());
  }, [pairedBases]);
  useEffect(() => {
    let cancelled = false;
    const ctrl = new AbortController();
    void (async () => {
      const paired = await loadConnections();
      const patches = await Promise.all(
        paired.map(async (conn) =>
          // The compatibility handshake may have just answered for this address.
          identityPatch(conn, await new GatewayClient(conn).health(ctrl.signal, BOOT_HEALTH_MAX_AGE_MS).catch(() => null)),
        ),
      );
      if (cancelled || patches.every((patch) => !patch)) return;
      // Merge into the latest list so a pending health read cannot undo a removal.
      const current = await loadConnections();
      if (cancelled) return;
      const changes = new Map(paired.map((conn, index) => [conn.url, patches[index]]));
      await saveConnections(current.map((conn) => ({ ...conn, ...changes.get(conn.url) })));
      if (!cancelled) await refresh();
    })();
    return () => {
      cancelled = true;
      ctrl.abort();
    };
  }, [pairedKey, identityNonce, refresh]);
}
