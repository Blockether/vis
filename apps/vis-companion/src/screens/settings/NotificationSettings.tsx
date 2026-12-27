import { useAbortableLoad } from '../../lib/use-abortable-load';
import { SaveIndicator } from '@/components/ui/save-status';
import { useSaveStatus, type SaveStatus } from '@/components/ui/use-save-status';
import { SettingInfo } from '@/components/ui/setting-info';
import { Text } from '@/components/ui/text';
import { type ReactNode, useCallback, useEffect, useMemo, useState } from 'react';

import { GatewayClient, GatewayError } from '../../lib/gateway';
import type { GatewayConn } from '../../lib/types';
import type { CapabilityPush, Device } from '../../lib/wire.generated';
import {
  acquirePushToken,
  cachedPushToken,
  canOpenSystemNotificationSettings,
  deviceRegistration,
  isPushSupported,
  maskToken,
  openSystemNotificationSettings,
  pushPermission,
  pushPlatform,
  type PushPermission,
} from '../../lib/push';
import {
  ensureWebPushSubscription,
  getExistingWebPushSubscription,
  isWebNotificationsPlatform,
  isWebPushSupported,
  registerWebPushForGateway,
  requestWebPushPermission,
  unregisterWebPushForGateway,
  webPushApplicationServerKey,
  webPushPermission,
} from '../../lib/web-push';
import {
  desktopNotificationPermission,
  isDesktopNotificationsPlatform,
  requestDesktopNotificationPermission,
} from '../../lib/desktop-notify';
import { applyGatewayNotify, applyLocalGatewayNotify } from '../../lib/notify';
import {
  cachedNotifyVerdict,
  isHeldBy,
  notifyVerdict,
  rememberNotifyVerdict,
} from '../../lib/notify-verdict';
import {
  registerForPush,
  registeredIds,
  refusedRelayUrl,
  relayUrlFor,
  unregisterFromPush,
} from '../../lib/relay';
import { getGatewayNotify } from '../../lib/storage';
import { Alert } from '@/components/ui/alert';
import { Button } from '@/components/ui/button';
import { Switch } from '@/components/ui/switch';
import { SettingsPanel } from './SettingsLayout';

/**
 * Native push ON THIS GATEWAY: whether it can push at all, and whether THIS
 * device is registered.
 *
 * The token itself never round-trips through the UI — the gateway masks every
 * token it stores, and the app matches its own row by computing the same mask.
 */
export function NotificationsPanel({
  client,
  gateway,
  children,
}: {
  children?: ReactNode;
  client: GatewayClient;
  gateway: GatewayConn;
}) {
  if (isDesktopNotificationsPlatform()) return <DesktopNotificationsPanel gateway={gateway}>{children}</DesktopNotificationsPanel>;
  if (isWebNotificationsPlatform()) return <WebNotificationsPanel gateway={gateway}>{children}</WebNotificationsPanel>;
  return <NativeNotificationsPanel client={client} gateway={gateway}>{children}</NativeNotificationsPanel>;
}

function webPushWarnings(err: string | null, supported: boolean) {
  if (!err && supported) return null;
  return (
    <div className="space-y-(--layout-sm) px-(--layout-gutter) py-(--layout-section)">
      {err && <Alert variant="destructive">{err}</Alert>}

      {!supported && (
        <Alert variant="warning">This browser does not support background Web Push.</Alert>
      )}
    </div>
  );
}

function WebNotificationsPanel({ gateway, children }: { gateway: GatewayConn; children?: ReactNode }) {
  const [perm, setPerm] = useState<PushPermission>(webPushPermission);
  const [subscription, setSubscription] = useState<PushSubscription | null>(null);
  const [notify, setNotify] = useState(false);
  // Nothing may be reported until the browser has answered: "Not connected"
  // rendered before the first read is a verdict about a question not yet asked.
  const [loaded, setLoaded] = useState(false);
  const { status, setStatus } = useSaveStatus();
  const [requested, setRequested] = useState(false);
  const [err, setErr] = useState<string | null>(null);
  const supported = isWebPushSupported();

  useEffect(() => {
    let cancelled = false;
    void Promise.all([
      getGatewayNotify(gateway.url),
      getExistingWebPushSubscription(gateway.url),
    ]).then(([wanted, current]) => {
      if (cancelled) return;
      setNotify(wanted);
      setSubscription(current);
      setPerm(webPushPermission());
      setLoaded(true);
    });
    return () => {
      cancelled = true;
    };
  }, [gateway.url]);

  const enable = useCallback(async () => {
    setRequested(true);
    setStatus('saving');
    setErr(null);
    if (!supported) {
      setErr('This browser does not support background Web Push.');
      setStatus('error');
      return;
    }
    try {
      const permission = await requestWebPushPermission();
      setPerm(permission);
      if (permission !== 'granted') {
        setErr('Notifications are blocked in this browser. Allow them in browser settings first.');
        setStatus('error');
      } else {
        const target = new GatewayClient(gateway).pushTarget();
        const status = await target.status();
        const next = await ensureWebPushSubscription(
          gateway.url,
          webPushApplicationServerKey(status),
        );
        await registerWebPushForGateway(gateway, next);
        await applyLocalGatewayNotify(gateway.url, true);
        setSubscription(next);
        setNotify(true);
        setStatus('saved');
      }
    } catch (cause) {
      setErr(cause instanceof Error ? cause.message : String(cause));
      setStatus('error');
    }
  }, [setStatus, gateway, supported]);

  const disable = useCallback(async () => {
    setRequested(false);
    setStatus('saving');
    setErr(null);
    try {
      let current = subscription;
      if (current === null) current = await getExistingWebPushSubscription(gateway.url);
      if (current) await unregisterWebPushForGateway(gateway, current);
      await applyLocalGatewayNotify(gateway.url, false);
      setNotify(false);
      setStatus('saved');
    } catch (cause) {
      setErr(cause instanceof Error ? cause.message : String(cause));
      setStatus('error');
    }
  }, [setStatus, gateway, subscription]);

  const notifying = supported && notify && perm === 'granted' && subscription !== null;
  const machine = gateway.label ?? gatewayHost(gateway.url);
  const blocked = supported && perm === 'denied';
  // Same rule as the native panel: the verdict this browser settled on last time
  // is the honest first frame, so reopening Settings does not flash `Checking…`.
  const live = loaded ? notifying : null;
  const remembered = useMemo(() => cachedNotifyVerdict(gateway.url), [gateway.url]);
  useEffect(() => {
    if (live !== null) rememberNotifyVerdict(gateway.url, live);
  }, [live, gateway.url]);
  const shown = live ?? remembered;

  // NO ADDRESS IN THE BAND. It printed the machine beside its own title — the same one
  // the row three lines above is named after — and that was reported (paraphrased: drop
  // that address, it is not useful; notifications are just on or off). The panel's one
  // fact is whether alerts arrive on this device, and the switch is that fact.

  return (
    <SettingsPanel
      title="Notifications"
      titleVariant="label"
      titleStatus={<SaveIndicator label="Notifications" status={status} />}
      action={
        <NotifyConnectionSwitch
          blockedHint={blocked ? "Allow notifications in your browser settings to connect this device." : undefined}
          machine={machine}
          isOn={status === 'saving' ? requested : shown ?? false}
          status={status}
          isChecking={shown === null}
          disabled={!supported || blocked || shown === null}
          // The mark on the control is what the press must do, so a band painted
          // from the remembered verdict acts on THAT, not on a load still in flight.
          onClick={() => void (shown ? disable() : enable())}
        />
      }
    >
      {webPushWarnings(err, supported)}
      {children}
    </SettingsPanel>
  );
}

/**
 * Desktop alerts ON THIS GATEWAY. The Pake window cannot be reached by push, so this switch is
 * local: it tells the sessions list to raise a system alert when this machine answers or asks a
 * question, and it only means anything while the app is open.
 */
export function DesktopNotificationsPanel({ gateway, children }: { gateway: GatewayConn; children?: ReactNode }) {
  const [perm, setPerm] = useState<PushPermission>('prompt');
  const [notify, setNotify] = useState(false);
  // Nothing may be reported until the host has answered: "Not connected" rendered before the
  // first read is a verdict about a question not yet asked.
  const [loaded, setLoaded] = useState(false);
  const { status, setStatus } = useSaveStatus();
  const [requested, setRequested] = useState(false);
  const [err, setErr] = useState<string | null>(null);

  useEffect(() => {
    let cancelled = false;
    void Promise.all([
      getGatewayNotify(gateway.url),
      desktopNotificationPermission(),
    ]).then(([wanted, permission]) => {
      if (cancelled) return;
      setNotify(wanted);
      setPerm(permission);
      setLoaded(true);
    });
    return () => {
      cancelled = true;
    };
  }, [gateway.url]);

  const enable = useCallback(async () => {
    setRequested(true);
    setStatus('saving');
    setErr(null);
    try {
      const permission = await requestDesktopNotificationPermission();
      setPerm(permission);
      if (permission !== 'granted') {
        if (permission === 'unsupported') setErr('This window cannot raise system alerts.');
        else setErr('Allow notifications for Vis in System Settings on your Mac.');
        setStatus('error');
      } else {
        await applyLocalGatewayNotify(gateway.url, true);
        setNotify(true);
        setStatus('saved');
      }
    } catch (cause) {
      setErr(cause instanceof Error ? cause.message : String(cause));
      setStatus('error');
    }
  }, [setStatus, gateway.url]);

  const disable = useCallback(async () => {
    setRequested(false);
    setStatus('saving');
    setErr(null);
    try {
      await applyLocalGatewayNotify(gateway.url, false);
      setNotify(false);
      setStatus('saved');
    } catch (cause) {
      setErr(cause instanceof Error ? cause.message : String(cause));
      setStatus('error');
    }
  }, [setStatus, gateway.url]);

  const blocked = perm === 'denied';
  const notifying = notify && !blocked && perm !== 'unsupported';
  const machine = gateway.label ?? gatewayHost(gateway.url);
  // Same rule as the other panels: the verdict this window settled on last time is the honest
  // first frame, so reopening Settings does not flash `Checking…`.
  const live = loaded ? notifying : null;
  const remembered = useMemo(() => cachedNotifyVerdict(gateway.url), [gateway.url]);
  useEffect(() => {
    if (live !== null) rememberNotifyVerdict(gateway.url, live);
  }, [live, gateway.url]);
  const shown = live ?? remembered;
  const hasBanner = Boolean(err);

  return (
    <SettingsPanel
      title="Notifications"
      titleVariant="label"
      titleStatus={<SaveIndicator label="Notifications" status={status} />}
      action={
        <NotifyConnectionSwitch
          blockedHint={blocked ? "Allow notifications for Vis in System Settings on your Mac." : undefined}
          machine={machine}
          isOn={status === 'saving' ? requested : shown ?? false}
          status={status}
          isChecking={shown === null}
          disabled={blocked || shown === null}
          onClick={() => void (shown ? disable() : enable())}
        />
      }
    >
      {hasBanner && (
        <div className="space-y-(--layout-sm) px-(--layout-gutter) py-(--layout-section)">
          {err && <Alert variant="destructive">{err}</Alert>}
        </div>
      )}
      {children}
    </SettingsPanel>
  );
}

type NativeNotificationsPanelProps = {
  children?: ReactNode;
  client: GatewayClient;
  gateway: GatewayConn;
};

function pushAvailability(push: CapabilityPush | null) {
  // Push has two independent halves; this device only cares about its own. An
  // iOS-only gateway can sign for an iPhone and not for a Pixel, so the verdict
  // is per platform, never the summary flag.
  const provider = pushPlatform() === 'android' ? push?.fcm : push?.apns;
  // A machine holding no signing key is not silent: it reaches this device
  // through a relay, which needs nothing configured on either side — the app
  // was built naming one, and so was the gateway.
  const relayUrl = relayUrlFor(push ?? undefined, pushPlatform());
  // The one way that breaks is an operator who named an address we refuse. That
  // is a MISCONFIGURED machine, not a machine without credentials — and the
  // address is the only part its operator can fix.
  const refusedRelay = refusedRelayUrl(push ?? undefined, pushPlatform());
  const available =
    Boolean(relayUrl) || (provider ? provider.is_available : (push?.is_available ?? false));
  return { refusedRelay, available };
}

function useNativeNotifications({
  client,
  gateway,
  children,
}: NativeNotificationsPanelProps) {
  // Reopening Settings must not re-ask a question this device already has the
  // answer to: the last device list this machine gave is painted first and the
  // fetch below revalidates it underneath.
  const seed = useMemo(() => client.cachedDevices(), [client]);
  const [push, setPush] = useState<CapabilityPush | null>(seed?.push ?? null);
  const [devices, setDevices] = useState<Device[] | null>(seed?.devices ?? null);
  const [perm, setPerm] = useState<PushPermission>('unsupported');
  const [err, setErr] = useState<string | null>(null);
  const { status, setStatus } = useSaveStatus();
  const [requested, setRequested] = useState(false);
  // An OLDER gateway simply has no /v1/devices route. That is not an error the
  // user can act on — it is a missing capability upstream — so the whole panel
  // (and every button in it) disappears instead of offering calls that 404.
  // The refusal is remembered per machine, because a panel that paints itself
  // and then deletes itself takes everything below it up the screen with it.
  const [unsupported, setUnsupported] = useState(() => client.isDevicesUnsupported());
  // This device's own answer, remembered per gateway: a machine you disconnected
  // from stays silent across relaunches, and a machine you connected to stays
  // registered even while another gateway is the one you have open.
  // Nothing is claimed before that machine's own answer is read back; a machine
  // this device never connected to answers no.
  const [notify, setNotify] = useState(false);
  // Cached devices do not mean the local permission and preference have loaded.
  const [isLoaded, setIsLoaded] = useState(false);
  const load = useCallback(
    async (signal?: AbortSignal) => {
      try {
        const [state, permission, wanted] = await Promise.all([
          client.devices(signal),
          pushPermission(),
          getGatewayNotify(gateway.url),
        ]);
        if (signal) {
          if (signal.aborted) return;
        }
        setPush(state.push);
        setDevices(state.devices);
        setPerm(permission);
        setNotify(wanted);
        setIsLoaded(true);
        setErr(null);
        // A machine that was upgraded since the last visit answers now: take
        // the remembered refusal back off rather than staying hidden until the
        // app is relaunched.
        setUnsupported(false);
      } catch (e) {
        if (signal?.aborted) return;
        if (e instanceof GatewayError && (e.status === 404 || e.status === 501)) {
          setUnsupported(true);
          setDevices([]);
          setErr(null);
          return;
        }
        setDevices([]);
        setErr(e instanceof GatewayError ? e.message : String(e));
      }
    },
    [client, gateway.url],
  );

  useAbortableLoad(load);

  const token = cachedPushToken();
  // This device can appear in the list under either of its names: its push token,
  // or the relay grant a machine without a signing key was handed instead.
  const [masks, setMasks] = useState<string[]>([]);
  const [areMasksRead, setAreMasksRead] = useState(false);
  useEffect(() => {
    let stale = false;
    void (async () => {
      const ids = await registeredIds(token ?? '');
      if (stale) return;
      setMasks(ids.map(maskToken));
      setAreMasksRead(true);
    })();
    return () => {
      stale = true;
    };
  }, [token, devices]);
  const supported = isPushSupported();

  const enable = useCallback(async () => {
    setRequested(true);
    setStatus('saving');
    setErr(null);
    try {
      const fresh = await acquirePushToken();
      await applyGatewayNotify(gateway.url, true, () =>
        registerForPush(deviceRegistration(fresh), client.pushTarget()),
      );
      setNotify(true);
      await load();
      setStatus('saved');
    } catch (e) {
      // This device's answer may already be stored even though the machine refused
      // the call, so show what this device WILL do once it can reach it again.
      setNotify(await getGatewayNotify(gateway.url));
      setErr(e instanceof GatewayError ? e.message : (e as Error).message);
      setStatus('error');
    }
  }, [client, gateway.url, load, setStatus]);

  const disable = useCallback(async () => {
    // Never gated on holding the OS token: this machine may know this device by
    // the relay GRANT instead, and a token this run was not given is no reason
    // to drop the user's answer on the floor. `unregisterFromPush` names every
    // id the machine could have filed it under, and the answer is stored first
    // so an unreachable machine is still silenced by the next sweep.
    const current = cachedPushToken() ?? '';
    setRequested(false);
    setStatus('saving');
    setErr(null);
    try {
      await applyGatewayNotify(gateway.url, false, () =>
        unregisterFromPush(current, client.pushTarget()),
      );
      setNotify(false);
      await load();
      setStatus('saved');
    } catch (e) {
      setNotify(await getGatewayNotify(gateway.url));
      setErr(e instanceof GatewayError ? e.message : (e as Error).message);
      setStatus('error');
    }
  }, [client, gateway.url, load, setStatus]);

  const { refusedRelay, available } = pushAvailability(push);

  // The OS outranks everything else: a machine can hold this device's token and
  // still reach nobody, so a blocked permission is never reported as connected.
  const blocked = supported && perm === 'denied';
  // THE ROW NEVER FLASHES, AND OPENING IT COSTS NOTHING. Its verdict is
  // assembled from asynchronous answers, so its honest first frame used to be
  // `Checking…` on every open — an amber `Connect` that turned into a quiet
  // `Disconnect` a moment later, on a question whose answer had not changed
  // since the last time this dialog was opened. Reported as: the settings
  // screen flickers, and every paired machine is asked the same thing four or
  // five times over. So the launch/wake sweep settles this verdict for the
  // WHOLE fleet at one request each (`lib/notify.ts`), the row paints from
  // there, and the revalidating read below is answered by that same request
  // (`gateway.ts`).
  const isSettled = isLoaded && devices !== null && areMasksRead;
  const live = isSettled
    ? notifyVerdict({
        isHeld: isHeldBy(devices ?? [], masks),
        isWanted: notify,
        isBlocked: blocked,
      })
    : null;
  const remembered = useMemo(() => cachedNotifyVerdict(gateway.url), [gateway.url]);
  useEffect(() => {
    if (live !== null) rememberNotifyVerdict(gateway.url, live);
  }, [live, gateway.url]);
  const shown = live ?? remembered;

  const machine = gateway.label ?? gatewayHost(gateway.url);
  const checking = shown === null;
  const hasBanner = Boolean(err) || !supported || Boolean(push && !available);

  return {
    children, push, err, status, requested, unsupported, supported, enable, disable, refusedRelay,
    available, blocked, shown, machine, checking, hasBanner,
  };
}

type NativeNotificationsModel = ReturnType<typeof useNativeNotifications>;

function NotificationWarnings({ model }: { model: NativeNotificationsModel }) {
  const { push, err, supported, refusedRelay, available, hasBanner } = model;
  return (
    <>
      {hasBanner && (
        <div className="space-y-(--layout-sm) px-(--layout-gutter) py-(--layout-section)">
          {err && <Alert variant="destructive">{err}</Alert>}

          {push && !available && refusedRelay && (
            <Alert variant="warning">
              This machine relays notifications through {refusedRelay}, which is not https — this
              device will not hand a push grant to an address on the wire. Unset VIS_PUSH_RELAY_URL
              there and it goes back to the relay this app was built with; point it at an https
              address to keep your own.
            </Alert>
          )}

          {push && !available && !refusedRelay && (
            <Alert variant="warning">
              This machine cannot send notifications — it holds no push credentials and no relay.
            </Alert>
          )}

          {!supported && (
            <Alert variant="warning">
              Native alerts need the iOS or Android app. The web build can stay open instead.
            </Alert>
          )}
        </div>
      )}
    </>
  );
}

export function NativeNotificationsPanel(props: NativeNotificationsPanelProps) {
  const model = useNativeNotifications(props);
  const {
    children, status, requested, supported, enable, disable, available, blocked, shown, machine,
    checking, unsupported,
  } = model;
  // Gateway too old to know about push at all: render nothing.
  if (unsupported) return children ? <SettingsPanel title="Notifications">{children}</SettingsPanel> : null;

  // Same band rule as the web panel: no address, one switch.

  return (
    <SettingsPanel
      title="Notifications"
      titleVariant="label"
      titleStatus={<SaveIndicator label="Notifications" status={status} />}
      action={
        <NotifyConnectionSwitch
          blockedHint={blocked ? "Allow notifications for Vis in system settings to connect this device." : undefined}
          machine={machine}
          isOn={status === 'saving' ? requested : shown ?? false}
          status={status}
          isChecking={checking}
          disabled={!supported || !available || blocked || checking}
          // The mark on the control is what the press must do, so a band painted
          // from the remembered verdict acts on THAT, not on a load still in flight.
          onClick={() => void (shown ? disable() : enable())}
        />
      }
    >
      <NotificationWarnings model={model} />

      {blocked && canOpenSystemNotificationSettings() && (
        <div className="px-(--layout-gutter) pb-(--layout-md)">
          <Button
            variant="outline"
            size="panel"
            className="w-full"
            onClick={() => openSystemNotificationSettings()}
          >
            Open system Settings
          </Button>
        </div>
      )}
      {children}
    </SettingsPanel>
  );
}

function gatewayHost(url: string): string {
  try {
    return new URL(url).host;
  } catch {
    return url;
  }
}

/**
 * IS THIS DEVICE CONNECTED TO THIS MACHINE — the answer, and the verb that changes
 * it, in the one control at the end of the panel's own band.
 *
 * The notifications panel used to answer an OPERATOR's question instead: it
 * listed every push token the gateway holds, so one iPhone reinstalled three
 * times stood in it four times under four masked tokens, and the reader's own
 * question — am I connected? — survived only as the verb on a button. Reported
 * as: same device, four entries, and no way to just see whether alerts arrive.
 *
 * THE CONTROL IS THE VERB, AND NOTHING ELSE. It used to be `Switch`, whose entire
 * face is the state it is ALREADY in, standing under two lines that had just said
 * it: `Not connected`, then `<machine> will not alert this device.`, then a box
 * reading `OFF` — the same no three times over. Dropping the switch for a verb left
 * the two lines behind, and they were reported again: the panel is too big, I want
 * one Connect/Disconnect button there. `Switch` still belongs to a setting this
 * device owns outright (a feature toggle, an MCP server) where the press IS the new
 * state; this one is a round trip to a machine that can refuse, and a round trip is
 * a verb.
 *
 * THEN THE MARK BECAME THE SWITCH. Reported over the same panel (paraphrased: make
 * these buttons circles with icons and put them in the headers, the settings are too
 * big) the word became a bell in the band's trailing cell; reported again over that
 * bell (paraphrased: drop the address beside it — notifications are simply on or off,
 * so that should be a toggle too), the bell became the control every other on/off
 * setting in this dialog already wears. The round trip did not go away, it is spoken
 * by the same `isBusy` every gateway-backed toggle here uses: the knob pulses while
 * the machine is being asked. The sentence survives as the pointer's `title` —
 * `Connect notifications from <machine>` — and the machine's name rides the switch's
 * own accessible name, so the band no longer prints an address a reader already read
 * three rows above.
 */
function NotifyConnectionSwitch({
  blockedHint,
  machine,
  isOn,
  status,
  isChecking = false,
  disabled = false,
  onClick,
}: {
  blockedHint?: string;
  /** The paired machine this control speaks for; it names itself in the sentence. */
  machine: string;
  isOn: boolean;
  status: SaveStatus;
  /** Before the first answer lands, what this device is registered for is unknown. */
  isChecking?: boolean;
  disabled?: boolean;
  onClick: () => void;
}) {
  const isWaiting = status === 'saving' || isChecking;
  // The pointer gets the whole sentence, because a switch says WHICH WAY it will go
  // and not what that means; a screen reader gets the setting's name and its state
  // from the control itself.
  const action = isChecking
    ? `Asking ${machine} whether this device is registered`
    : isOn
      ? `Disconnect notifications from ${machine}`
      : `Connect notifications from ${machine}`;
  return (
    <span className="flex items-center gap-(--layout-gap)">
      {blockedHint && (
        <span className="flex items-center">
          <Text variant="setting-value">Blocked</Text>
          <SettingInfo label="Notifications" hint={blockedHint} />
        </span>
      )}
      <Switch
        label={`Notifications from ${machine}`}
        checked={isOn}
        isBusy={isWaiting}
        title={action}
        disabled={disabled || isWaiting}
        onCheckedChange={onClick}
      />
    </span>
  );
}
