import { useEffect, useRef, useState } from 'react';
import type { Device, DeviceRequest, ownerDevices } from '@/lib/identity-devices';
import { isCodePage, type CodePage } from '@/lib/identity-link';
import { CodePages } from '@/scenes/InvitePerson/InvitePerson';
import { ChevronIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';

type Access = ReturnType<typeof ownerDevices>;
type Adding =
  | { step: 'idle' | 'issuing' | 'expired' | 'failed' | 'added' }
  | { step: 'code'; pages: CodePage[] }
  | { step: 'review' | 'approving'; shown: DeviceRequest };

/** The gateway keeps a code for five minutes and the request of a device for one. */
const CODE_MS = 5 * 60_000;
const REQUEST_MS = 60_000;
const POLL_MS = 2_000;

async function newCode(access: Access): Promise<CodePage[]> {
  const pages = await access.offer();
  if (!pages.some(page => page.link) || !pages.every(page => isCodePage(page, 'device'))) throw new Error('Invalid reply');
  return pages;
}

/** The devices of the owner. Only the browser with the key of the person adds or removes one. */
export function OwnerDevices({ access, onBack, decisionPending }: {
  access: Access; onBack: () => void; decisionPending?: boolean;
}) {
  const [devices, setDevices] = useState<Device[] | 'failed'>();
  const [canDecide, setCanDecide] = useState(false);
  const [round, setRound] = useState(0);
  const [leaving, setLeaving] = useState<string | null>(null);
  const [busy, setBusy] = useState(false);
  const [unremoved, setUnremoved] = useState(false);
  useEffect(() => {
    let current = true;
    Promise.all([access.list(), access.canDecide()]).then(
      ([next, isAble]) => { if (current) { setDevices(next); setCanDecide(isAble); } },
      () => { if (current) setDevices('failed'); },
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
    {!devices && <output>Loading devices…</output>}
    {devices === 'failed' && <output>Could not load devices. Go back and try again.</output>}
    {Array.isArray(devices) && <ul aria-label="Devices" className="flex flex-col gap-(--layout-gap)">
      {devices.map(({ client, isCurrent }) => (
        <li key={client} className="flex flex-wrap items-center gap-(--layout-gap) border-t border-edge pt-(--layout-gap)">
          <span>{isCurrent ? 'This device' : 'Device'} · <bdi>{client.slice(0, 8)}</bdi></span>
          {canDecide && !isCurrent && leaving !== client &&
            <Button nativeClick variant="outline" disabled={busy} aria-label={`Remove device ${client.slice(0, 8)}`}
              onClick={() => setLeaving(client)}>Remove</Button>}
          {leaving === client && <>
            <span>It loses access. This browser cannot be added again with the same key.</span>
            <Button nativeClick disabled={busy} onClick={() => void remove(client)}>Remove device</Button>
            <Button nativeClick variant="cancel" disabled={busy} onClick={() => setLeaving(null)}>Cancel</Button>
          </>}
        </li>
      ))}
    </ul>}
    {unremoved && <output>Could not confirm the removal. Check the list.</output>}
    {Array.isArray(devices) && !canDecide &&
      <p>Add or remove devices in the browser where you claimed this gateway.</p>}
    {canDecide && <AddDevice access={access} onAdded={() => setRound(value => value + 1)} />}
  </section>;
}

function AddDevice({ access, onAdded }: { access: Access; onAdded: () => void }) {
  const [state, show] = useState<Adding>({ step: 'idle' });
  const lease = useRef<AbortController | null>(null);
  useEffect(() => () => lease.current?.abort(), []);
  // A code and a request both end by themselves at the gateway.
  useEffect(() => {
    if (state.step !== 'code' && state.step !== 'review') return;
    const timer = setTimeout(() => show({ step: 'expired' }), state.step === 'code' ? CODE_MS : REQUEST_MS);
    return () => clearTimeout(timer);
  }, [state]);

  async function add() {
    lease.current?.abort();
    const { signal } = lease.current = new AbortController();
    show({ step: 'issuing' });
    try {
      const pages = await newCode(access);
      if (signal.aborted) return;
      show({ step: 'code', pages });
      const ends = Date.now() + CODE_MS;
      while (Date.now() < ends) {
        await new Promise(resolve => { setTimeout(resolve, POLL_MS); });
        if (signal.aborted) return;
        const shown = await access.review();
        if (signal.aborted) return;
        if (shown) {
          show({ step: 'review', shown });
          return;
        }
      }
    } catch {
      if (!signal.aborted) show({ step: 'failed' });
    }
  }

  async function approve(shown: DeviceRequest) {
    show({ step: 'approving', shown });
    try {
      await access.approve(shown);
      show({ step: 'added' });
    } catch {
      show({ step: 'failed' });
    }
    onAdded();
  }

  switch (state.step) {
    case 'issuing':
      return <output>Creating code…</output>;
    case 'code':
      return <section aria-label="Add device" className="flex flex-col gap-(--layout-gap)">
        <p>Scan this code with the new device. It works once, for five minutes. It gives no access before you approve.</p>
        <CodePages pages={state.pages} name="Device" />
        <output>Waiting for the device…</output>
      </section>;
    case 'review':
    case 'approving': {
      const { shown } = state;
      const isBusy = state.step === 'approving';
      return <section aria-label="Add device" className="flex flex-col gap-(--layout-gap)">
        <p>Does your new device show this number? Approve within one minute. It gets all rights of the owner.</p>
        <output aria-label="Number" className="type-navigation-title">{shown.number}</output>
        <div className="flex flex-wrap gap-(--layout-gap)">
          <Button nativeClick disabled={isBusy} onClick={() => void approve(shown)}>Approve device</Button>
          <Button nativeClick variant="outline" disabled={isBusy} onClick={() => void add()}>Different number, new code</Button>
        </div>
      </section>;
    }
    default:
      return <section aria-label="Add device" className="flex flex-col gap-(--layout-gap)">
        {state.step === 'added' && <output>Device added</output>}
        {state.step === 'expired' && <output>The time is over. Make a new code.</output>}
        {state.step === 'failed' && <output>Could not confirm the device. Check the list, then make a new code.</output>}
        <Button nativeClick className="self-start" onClick={() => void add()}>Add my device</Button>
      </section>;
  }
}
