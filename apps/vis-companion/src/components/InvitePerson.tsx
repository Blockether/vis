import { useEffect, useRef, useState } from 'react';
import { reachOf } from '../lib/endpoints';
import { isPersonInvitation } from '../lib/enrollment';
import { identityLink } from '../lib/identity-link';
import { CopyButton } from './CopyButton';
import { QrScanner } from './QrScanner';
import { ChevronIcon } from './icons';
import { Button } from './ui/button';
import { Input } from './ui/input';

// An address without HTTPS has no link: a browser would not make keys there.
type Page = { address: string; link: string | null; modules: boolean[] };
type Offer = { expiresAt: number; pages: Page[] };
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

function validPage({ address, link, modules }: Page) {
  if (link === null) return true;
  // The owner picks by address, so the link must open exactly that address.
  if (!link.startsWith(`${address}/#/identity?invite=`)) return false;
  if (!/^https:\/\/[^/?#]+$/.test(address) && reachOf(address) !== 'loopback') return false;
  const width = Math.sqrt(modules.length);
  return isPersonInvitation(identityLink(link) ?? '') && width >= 21 && width <= 177 && (width - 21) % 4 === 0 &&
    modules.every(bit => typeof bit === 'boolean');
}

function InvitationCode({ modules }: Pick<Page, 'modules'>) {
  const width = Math.sqrt(modules.length);
  const side = width + 8;
  const path = modules.map((dark, i) => dark
    ? 'M' + (i % width + 4) + ' ' + (Math.floor(i / width) + 4) + 'h1v1h-1z' : '').join('');
  return (
    <svg role="img" aria-label="Invitation QR code" className="max-w-full" shapeRendering="crispEdges"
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
  const expiresAt = 'offer' in state ? state.offer.expiresAt : undefined;
  useEffect(() => {
    if (expiresAt === undefined) return;
    const timer = setTimeout(() => {
      show(previous => 'offer' in previous && previous.step !== 'deciding' ? { step: 'expired' } : previous);
    }, Math.max(0, expiresAt - Date.now()));
    return () => clearTimeout(timer);
  }, [expiresAt]);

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
      const left = offer.expiresAt - Date.now();
      if (!Number.isSafeInteger(offer.expiresAt) || left <= 0 || left > 60000 ||
          !offer.pages.some(page => page.link) || !offer.pages.every(validPage)) return { step: 'failed' };
      return { step: 'invite', offer };
    });
  }

  function scan(offer: Offer, code: string) {
    void run({ step: 'checking', offer }, async () => {
      if (!/^vis:\/\/applicant#[a-f0-9]{64}$/.test(code) || Date.now() >= offer.expiresAt) return { step: 'failed' };
      const review = await access.scan(code);
      if (!valid(review) || Date.now() >= offer.expiresAt) return { step: 'failed' };
      return { step: 'review', offer, review };
    });
  }

  function decide(allow: boolean) {
    if (state.step !== 'review') return;
    const { offer, review } = state;
    void run({ step: 'deciding', offer, review }, async () => {
      if (Date.now() >= offer.expiresAt) return { step: 'expired' };
      const { name, human, role, surface, request } = review;
      if (await access.decide(request, allow) !== true) return { step: 'failed' };
      return allow ? { step: 'added', member: { name, human, role, surface } } : { step: 'declined' };
    });
  }

  // Leaving during a request would hide whether the person was added.
  const busy = state.step === 'issuing' || state.step === 'checking' || state.step === 'deciding';

  return <>
    {onBack && <Button nativeClick variant="link" className="self-start" disabled={busy} onClick={onBack}>
      <ChevronIcon back className="size-(--vis-icon-row)" />
      Back to machine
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
        <InvitationPages pages={state.offer.pages} />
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

function InvitationPages({ pages }: Pick<Offer, 'pages'>) {
  const open = pages.filter(page => page.link);
  const closed = pages.filter(page => !page.link);
  const [chosen, choose] = useState(() => (open.find(page => reachOf(page.address) !== 'loopback') ?? open[0])?.address);
  const page = open.find(({ address }) => address === chosen);
  if (!page?.link) return null;
  return <>
    {open.length > 1 && <div role="group" aria-label="Address" className="flex flex-wrap gap-(--layout-gap)">
      {open.map(({ address }) => (
        <Button key={address} variant={address === chosen ? undefined : 'outline'} aria-pressed={address === chosen}
          onClick={() => choose(address)}><bdi>{address}</bdi></Button>
      ))}
    </div>}
    <InvitationCode modules={page.modules} />
    {reachOf(page.address) === 'loopback' && <p>This link works only on this computer.</p>}
    <CopyButton key={page.address} text={page.link}>Copy invitation link</CopyButton>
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
  return <>
    <p>Applicant name · <bdi>{review.name ?? 'Not provided'}</bdi></p>
    <p>Join request · {review.surface} · {review.role}</p>
    <details>
      <summary>Technical details</summary>
      <dl>
        <dt>Person</dt><dd>{review.human}</dd>
        <dt>Device</dt><dd>{review.client}</dd>
        <dt>Request</dt><dd>{review.request}</dd>
      </dl>
    </details>
    <div className="flex flex-wrap gap-(--layout-gap)">
      <Button disabled={busy} onClick={() => decide(true)}>Approve</Button>
      <Button disabled={busy} variant="outline" onClick={() => decide(false)}>Decline</Button>
    </div>
  </>;
}
