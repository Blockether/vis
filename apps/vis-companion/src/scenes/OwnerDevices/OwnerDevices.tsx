import { useEffect, useRef, useState } from 'react';
import type { DeviceSurface } from '@/lib/browser-join';
import type { DeviceRequest, ownerDevices } from '@/lib/identity-devices';
import { isCodePage, type CodePage } from '@/lib/identity-link';
import { CodePages } from '@/scenes/InvitePerson/InvitePerson';
import { ChevronIcon } from '@/components/Icons';
import { Button } from '@/components/Button';

type Access = ReturnType<typeof ownerDevices>;
type Devices = Awaited<ReturnType<Access['list']>>;
type Offer = { surface: 'browser'; pages: CodePage[] } | { surface: 'native'; pairing: string };
type Adding =
  | { step: 'idle' | 'issuing' | 'expired' | 'failed' | 'invalid-native-host' }
  | { step: 'code'; offer: Offer }
  | { step: 'review' | 'approving'; shown: DeviceRequest; expected: DeviceSurface }
  | { step: 'added'; surface: DeviceSurface };

/** The gateway keeps a code for five minutes and the request of a device for one. */
const CODE_MS = 5 * 60_000;
const REQUEST_MS = 60_000;
const POLL_MS = 2_000;

function cliEndpoint(): string | null {
  const { username, password, protocol, hostname, port, host, origin } = new URL(location.href);
  if (username || password || port === '0') return null;
  if (protocol === 'http:') {
    const loopback = hostname === '[::1]' || /^127(?:\.\d{1,3}){3}$/.test(hostname);
    return loopback && port ? host : null;
  }
  if (protocol !== 'https:') return null;
  // URL has already normalized IP literals and converted DNS names to ASCII.
  if (hostname.startsWith('[')) return /^\[::ffff:[\da-f]+:[\da-f]+\]$/.test(hostname) ? null : origin;
  if (/^\d+(?:\.\d+){3}$/.test(hostname)) return origin;
  const labels = hostname.split('.');
  if (hostname.length > 253 || !/^[a-z]/.test(labels.at(-1) ?? '')) return null;
  return labels.every(label => /^[a-z0-9](?:[a-z0-9-]{0,61}[a-z0-9])?$/.test(label)) ? origin : null;
}

async function newCode(access: Access): Promise<CodePage[]> {
  const pages = await access.offer();
  if (!pages.some(page => page.link) || !pages.every(page => isCodePage(page, 'device'))) throw new Error('Invalid reply');
  return pages;
}

/** The devices of the owner. Only the browser with the key of the person adds or removes one. */
export function OwnerDevices({ access, onBack, decisionPending }: {
  access: Access; onBack: () => void; decisionPending?: boolean;
}) {
  const [inventory, setInventory] = useState<Devices | 'failed'>();
  const devices = inventory && inventory !== 'failed' ? inventory.devices : undefined;
  const [canDecide, setCanDecide] = useState(false);
  const [round, setRound] = useState(0);
  const [leaving, setLeaving] = useState<string | null>(null);
  const [busy, setBusy] = useState(false);
  const [unremoved, setUnremoved] = useState(false);
  useEffect(() => {
    let current = true;
    Promise.all([access.list(), access.canDecide()]).then(
      ([next, isAble]) => { if (current) { setInventory(next); setCanDecide(isAble); } },
      () => { if (current) setInventory('failed'); },
    );
    return () => { current = false; };
  }, [access, round]);

  async function remove(client: string) {
    setBusy(true);
    setUnremoved(false);
    await access.remove(client).catch(() => setUnremoved(true));
    setBusy(false);
    setLeaving(null);
    setRound(value => value + 1);
  }

  return <section aria-label="My devices" className="mx-auto flex min-w-0 max-w-2xl flex-col gap-(--layout-lg) [overflow-wrap:anywhere]">
    <Button nativeClick variant="link" className="self-start" disabled={busy || decisionPending} onClick={onBack}>
      <ChevronIcon back className="size-(--icon-row)" />
      Back to People
    </Button>
    <h2 className="type-navigation-title">My devices</h2>
    {!inventory && <output>Loading devices…</output>}
    {inventory === 'failed' && <output>Could not load devices. Go back and try again.</output>}
    {devices && <ul aria-label="Devices" className="flex flex-col gap-(--layout-gap)">
      {devices.map(({ client, isCurrent, surface }) => (
        <li key={client} className="flex flex-wrap items-center gap-(--layout-gap) border-t border-edge pt-(--layout-gap)">
          <span>{isCurrent ? 'This device' : surface === 'native' ? 'CLI device' : 'Device'} · <bdi>{client.slice(0, 8)}</bdi></span>
          {canDecide && !isCurrent && leaving !== client &&
            <Button nativeClick variant="outline" disabled={busy} aria-label={`Remove device ${client.slice(0, 8)}`}
              onClick={() => setLeaving(client)}>Remove</Button>}
          {leaving === client && <>
            <span>It loses access. This device cannot be added again with the same key.</span>
            <Button nativeClick disabled={busy} onClick={() => void remove(client)}>Remove device</Button>
            <Button nativeClick variant="cancel" disabled={busy} onClick={() => setLeaving(null)}>Cancel</Button>
          </>}
        </li>
      ))}
    </ul>}
    {unremoved && <output>Could not confirm the removal. Check the list.</output>}
    {devices && !canDecide &&
      <p>Add or remove devices in the browser where you claimed this gateway.</p>}
    {canDecide && <AddDevice access={access} canOfferNative={!!inventory && inventory !== 'failed' && inventory.canOfferNative}
      onAdded={() => setRound(value => value + 1)} />}
  </section>;
}

function AddDevice({ access, canOfferNative, onAdded }: { access: Access; canOfferNative: boolean; onAdded: () => void }) {
  const [state, show] = useState<Adding>({ step: 'idle' });
  const lease = useRef<AbortController | null>(null);
  useEffect(() => () => lease.current?.abort(), []);
  // A code and a request both end by themselves at the gateway.
  useEffect(() => {
    if (state.step !== 'code' && state.step !== 'review') return;
    const timer = setTimeout(() => show({ step: 'expired' }), state.step === 'code' ? CODE_MS : REQUEST_MS);
    return () => clearTimeout(timer);
  }, [state]);

  async function add(surface: DeviceSurface) {
    lease.current?.abort();
    const endpoint = cliEndpoint();
    if (surface === 'native' && !endpoint) {
      show({ step: 'invalid-native-host' });
      return;
    }
    const { signal } = lease.current = new AbortController();
    show({ step: 'issuing' });
    try {
      const offer: Offer = surface === 'native'
        ? { surface, pairing: `${endpoint} ${await access.offerNative()}` }
        : { surface, pages: await newCode(access) };
      if (signal.aborted) return;
      show({ step: 'code', offer });
      const ends = Date.now() + CODE_MS;
      while (Date.now() < ends) {
        await new Promise(resolve => { setTimeout(resolve, POLL_MS); });
        if (signal.aborted) return;
        const shown = await access.review(surface);
        if (signal.aborted) return;
        if (shown) {
          show({ step: 'review', shown, expected: surface });
          return;
        }
      }
    } catch {
      if (!signal.aborted) show({ step: 'failed' });
    }
  }

  async function approve(shown: DeviceRequest, expected: DeviceSurface) {
    show({ step: 'approving', shown, expected });
    try {
      await access.approve(shown, expected);
      show({ step: 'added', surface: expected });
    } catch {
      show({ step: 'failed' });
    }
    onAdded();
  }

  switch (state.step) {
    case 'issuing':
      return <output>Creating code…</output>;
    case 'code':
      if (state.offer.surface === 'native') return <section aria-label="Add CLI device" className="flex min-w-0 flex-col gap-(--layout-gap)">
        <p>Paste this line into your local Vis CLI. It works once, for five minutes. It gives no access before you approve.</p>
        <code aria-label="CLI pairing code">{state.offer.pairing}</code>
        <Button className="self-start" label="Copy CLI pairing code" copy={state.offer.pairing}>Copy CLI pairing code</Button>
        <output>Waiting for the CLI device…</output>
      </section>;
      return <section aria-label="Add device" className="flex flex-col gap-(--layout-gap)">
        <p>Scan this code with the new device. It works once, for five minutes. It gives no access before you approve.</p>
        <CodePages pages={state.offer.pages} name="Device" />
        <output>Waiting for the device…</output>
      </section>;
    case 'review':
    case 'approving': {
      const { shown, expected } = state;
      const native = expected === 'native';
      const isBusy = state.step === 'approving';
      return <section aria-label={native ? 'Add CLI device' : 'Add device'} className="flex flex-col gap-(--layout-gap)">
        <p>Does your {native ? 'CLI' : 'new device'} show this number? Approve within one minute. It gets all rights of the owner.</p>
        <output aria-label="Number" className="type-navigation-title">{shown.number}</output>
        <div className="flex flex-wrap gap-(--layout-gap)">
          <Button nativeClick disabled={isBusy} onClick={() => void approve(shown, expected)}>{native ? 'Approve CLI device' : 'Approve device'}</Button>
          <Button nativeClick variant="outline" disabled={isBusy} onClick={() => void add(expected)}>Different number, new code</Button>
        </div>
      </section>;
    }
    default:
      return <section aria-label="Add device" className="flex flex-col gap-(--layout-gap)">
        {state.step === 'added' && <output>{state.surface === 'native' ? 'CLI device added' : 'Device added'}</output>}
        {state.step === 'expired' && <output>The time is over. Make a new code.</output>}
        {state.step === 'invalid-native-host' && <output>To pair the CLI, open this gateway over HTTPS or use a numeric loopback address and port.</output>}
        {state.step === 'failed' && <output>Could not confirm the device. Check the list, then make a new code.</output>}
        <div className="flex flex-wrap gap-(--layout-gap)">
          <Button nativeClick onClick={() => void add('browser')}>Add my device</Button>
          {canOfferNative && <Button nativeClick variant="outline" onClick={() => void add('native')}>Add CLI device</Button>}
        </div>
      </section>;
  }
}
