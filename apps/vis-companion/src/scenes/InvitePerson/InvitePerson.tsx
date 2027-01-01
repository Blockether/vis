import { ToggleGroup, ToggleGroupItem } from '@/components/ToggleGroup/ToggleGroup';
import { useEffect, useId, useRef, useState } from 'react';
import { reachOf } from '@/lib/endpoints';
import { IDENTITY_TTL_MS } from '@/lib/identity-client-clock';
import { isCodePage, type CodePage } from '@/lib/identity-link';
import { QrScanner } from '@/components/QrScanner/QrScanner';
import { CollapsibleContent, CollapsibleTrigger } from '@/components/Collapsible/Collapsible';
import { ChevronIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { Input } from '@/components/Input/Input';

type Offer = { remainingMs(): number; pages: CodePage[] };
type Review = { name: string | null; human: string; client: string; request: string; role: string; surface: string };

// The owner channel binds these actions to one machine, login and invitation.
type Owner = {
  machine: string;
  issue(): Promise<Offer>;
  scan(code: string): Promise<Review>;
  decide(request: string, allow: boolean): Promise<boolean>;
};

type State =
  | { step: 'ready' | 'issuing' | 'failed' | 'expired' | 'declined' }
  | { step: 'added'; member: Pick<Review, 'name' | 'human' | 'role' | 'surface'> }
  | { step: 'invite' | 'scan' | 'checking'; offer: Offer }
  | { step: 'review' | 'deciding'; offer: Offer; review: Review };

function valid({ human, client, request, role, surface, name }: Review) {
  return (name === null || (typeof name === 'string' && !!name.trim() && name.length <= 256 &&
    !/[\p{Cc}\p{Bidi_Control}\p{Zl}\p{Zp}]/u.test(name))) && role === 'Member' && surface === 'Browser' &&
    [human, client, request].every(id => typeof id === 'string' && /^[a-f0-9]{64}$/.test(id));
}

function LinkCode({ modules, name }: Pick<CodePage, 'modules'> & { name: string }) {
  const width = Math.sqrt(modules.length);
  const side = width + 8;
  const path = modules.map((dark, i) => dark
    ? 'M' + (i % width + 4) + ' ' + (Math.floor(i / width) + 4) + 'h1v1h-1z' : '').join('');
  return (
    <svg role="img" aria-label={`${name} QR code`} className="max-w-full" shapeRendering="crispEdges"
      viewBox={'0 0 ' + side + ' ' + side} width={side * 5} height={side * 5}>
      <rect width={side} height={side} fill="white" />
      <path d={path} fill="black" />
    </svg>
  );
}

type Props = { access: Owner; onBack?: () => void };

export function InvitePerson({ access, onBack }: Props) {
  const [scope, replace] = useState({ access, key: 0 });
  if (scope.access !== access) {
    replace({ access, key: scope.key + 1 });
    return null;
  }
  return <Invitation key={scope.key} access={access} onBack={onBack} />;
}

function Invitation({ access, onBack }: Props) {
  const [state, show] = useState<State>({ step: 'ready' });
  const flight = useRef(false);
  const shownOffer = 'offer' in state ? state.offer : undefined;
  useEffect(() => {
    if (!shownOffer) return;
    const timer = setTimeout(() => {
      show(previous => 'offer' in previous && previous.offer === shownOffer && previous.step !== 'deciding'
        ? { step: 'expired' } : previous);
    }, Math.max(0, Math.ceil(shownOffer.remainingMs())));
    return () => clearTimeout(timer);
  }, [shownOffer]);

  async function run(pending: State, action: () => Promise<State>) {
    if (flight.current) return;
    flight.current = true;
    show(pending);
    try {
      const result = await action();
      show(previous => previous === pending ? result : previous);
    } catch {
      show(previous => previous === pending ? { step: 'failed' } : previous);
    }
    flight.current = false;
  }

  function issue() {
    void run({ step: 'issuing' }, async () => {
      const offer = await access.issue();
      const left = offer.remainingMs();
      if (!(left > 0 && left <= IDENTITY_TTL_MS) ||
          !offer.pages.some(page => page.link) || !offer.pages.every(page => isCodePage(page, 'invite'))) return { step: 'failed' };
      return { step: 'invite', offer };
    });
  }

  function scan(offer: Offer, code: string) {
    void run({ step: 'checking', offer }, async () => {
      if (!/^vis:\/\/applicant#[a-f0-9]{64}$/.test(code) || !(offer.remainingMs() > 0)) return { step: 'failed' };
      const review = await access.scan(code);
      if (!valid(review) || !(offer.remainingMs() > 0)) return { step: 'failed' };
      return { step: 'review', offer, review };
    });
  }

  function decide(allow: boolean) {
    if (state.step !== 'review') return;
    const { offer, review } = state;
    void run({ step: 'deciding', offer, review }, async () => {
      if (!(offer.remainingMs() > 0)) return { step: 'expired' };
      const { name, human, role, surface, request } = review;
      if (await access.decide(request, allow) !== true) return { step: 'failed' };
      return allow ? { step: 'added', member: { name, human, role, surface } } : { step: 'declined' };
    });
  }

  // Leaving during a request would hide whether the person was added.
  const busy = state.step === 'issuing' || state.step === 'checking' || state.step === 'deciding';

  return <>
    {onBack && <Button nativeClick variant="link" className="self-start" disabled={busy} onClick={onBack}>
      <ChevronIcon back className="size-(--icon-row)" />
      Back to People
    </Button>}
    <section aria-label="People" className="flex min-w-0 flex-col gap-(--layout-gap) [overflow-wrap:anywhere]">
      <h2 className="emphasis-strong">People · <bdi>{access.machine}</bdi></h2>
      <InvitationStep state={state} show={show} issue={issue} scan={scan} decide={decide} />
    </section>
  </>;
}

function InvitationStep({ state, show, issue, scan, decide }: {
  state: State;
  show: (next: State) => void;
  issue: () => void;
  scan: (offer: Offer, code: string) => void;
  decide: (allow: boolean) => void;
}) {
  switch (state.step) {
    case 'ready':
      return <Button onClick={issue}>Invite person</Button>;
    case 'issuing':
      return <output>Creating invitation…</output>;
    case 'invite':
      return <>
        <p>Send the new member this link, or let them scan the code. It opens in their browser and works for one minute. Then scan or paste their return code.</p>
        <CodePages pages={state.offer.pages} name="Invitation" />
        <Button onClick={() => show({ step: 'scan', offer: state.offer })}>Scan return QR</Button>
        <ReturnCode onSubmit={code => scan(state.offer, code)} />
      </>;
    case 'scan':
      return <QrScanner onResult={code => scan(state.offer, code)}
        onCancel={() => show({ step: 'invite', offer: state.offer })} />;
    case 'checking':
      return <output>Checking request…</output>;
    case 'review':
    case 'deciding':
      return <JoinRequest review={state.review} busy={state.step === 'deciding'} decide={decide} />;
    case 'failed':
      return <p role="alert">Could not confirm the request. Check People before trying again.</p>;
    case 'expired':
      return <p role="alert">Invitation expired</p>;
    case 'added':
      return (
        <ul aria-label="Members">
          <li className="flex flex-col gap-(--layout-xs)">
            <bdi className="emphasis-label">{state.member.name ?? state.member.human}</bdi>
            <span>{state.member.role} · {state.member.surface}</span>
            <output className="type-control-caption text-muted">Member added</output>
          </li>
        </ul>
      );
    case 'declined':
      return <output>Request declined</output>;
  }
}

/** One address at a time, with its QR code and link. */
export function CodePages({ pages, name }: { pages: CodePage[]; name: 'Invitation' | 'Device' }) {
  const open = pages.filter(page => page.link);
  const closed = pages.filter(page => !page.link);
  const [chosen, choose] = useState(() => (open.find(page => reachOf(page.address) !== 'loopback') ?? open[0])?.address);
  const page = open.find(({ address }) => address === chosen);
  if (!page?.link) return null;
  const copyLabel = `Copy ${name.toLowerCase()} link`;
  return <>
    {open.length > 1 && <ToggleGroup type="single" variant="spaced" aria-label="Address" value={chosen}
      onValueChange={choose} className="gap-(--layout-gap)">
      {open.map(({ address }) => (
        <ToggleGroupItem key={address} value={address} className="max-w-full">
          <bdi className="break-all">{address}</bdi>
        </ToggleGroupItem>
      ))}
    </ToggleGroup>}
    <LinkCode modules={page.modules} name={name} />
    {reachOf(page.address) === 'loopback' && <p>This link works only on this computer.</p>}
    <Button key={page.link} copy={page.link} label={copyLabel}>{copyLabel}</Button>
    {closed.length > 0 && <div className="type-control-caption text-muted">
      <p>These addresses need HTTPS before someone can join:</p>
      <ul>{closed.map(({ address }) => <li key={address}><bdi>{address}</bdi></li>)}</ul>
    </div>}
  </>;
}

function ReturnCode({ onSubmit }: { onSubmit: (code: string) => void }) {
  const [code, setCode] = useState('');
  return (
    <form className="flex flex-wrap gap-(--layout-gap)" onSubmit={event => { event.preventDefault(); onSubmit(code.trim()); }}>
      <Input aria-label="Return code" placeholder="Paste return code" autoComplete="off" value={code}
        onChange={event => setCode(event.target.value)} />
      <Button type="submit" variant="outline" disabled={!code.trim()}>Check code</Button>
    </form>
  );
}

function JoinRequest({ review, busy, decide }: { review: Review; busy: boolean; decide: (allow: boolean) => void }) {
  const details = useId();
  const [expanded, setExpanded] = useState(false);
  return <>
    <p>Applicant name · <bdi>{review.name ?? 'Not provided'}</bdi></p>
    <p>Join request · {review.surface} · {review.role}</p>
    <div>
      <CollapsibleTrigger open={expanded} aria-controls={details} onOpenChange={setExpanded}>
        Technical details
      </CollapsibleTrigger>
      <CollapsibleContent id={details} open={expanded}>
        <dl className="[&>dt]:type-control-caption [&>dt]:text-dialog-hint">
          <dt>Person</dt><dd>{review.human}</dd>
          <dt>Device</dt><dd>{review.client}</dd>
          <dt>Request</dt><dd>{review.request}</dd>
        </dl>
      </CollapsibleContent>
    </div>
    <div className="flex flex-wrap gap-(--layout-gap)">
      <Button disabled={busy} onClick={() => decide(true)}>Approve</Button>
      <Button disabled={busy} variant="outline" onClick={() => decide(false)}>Decline</Button>
    </div>
  </>;
}
