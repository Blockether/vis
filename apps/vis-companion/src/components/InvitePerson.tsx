import { useEffect, useRef, useState } from 'react';
import { QrScanner } from './QrScanner';
import { ChevronIcon } from './icons';
import { Button } from './ui/button';

type Offer = { expiresAt: number; modules: boolean[] };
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

function InvitationCode({ modules }: Pick<Offer, 'modules'>) {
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
      const width = Math.sqrt(offer.modules.length);
      if (!Number.isSafeInteger(offer.expiresAt) || left <= 0 || left > 60000 ||
          !Array.isArray(offer.modules) || width < 21 || width > 177 || (width - 21) % 4 ||
          !offer.modules.every(bit => typeof bit === 'boolean')) return { step: 'failed' };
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
      <ChevronIcon back className="size-(--layout-icon)" />
      Back to machine
    </Button>}
    <section aria-label="People" className="flex min-w-0 flex-col gap-(--layout-gap) [overflow-wrap:anywhere]">
      <h2 className="emphasis-strong">People · <bdi>{access.machine}</bdi></h2>
      {state.step === 'ready' && <Button onClick={issue}>Invite person</Button>}
      {state.step === 'issuing' && <output>Creating invitation…</output>}
      {state.step === 'invite' && <>
        <p>Ask the new member to scan this code in Companion. Then scan their return code.</p>
        <InvitationCode modules={state.offer.modules} />
        <Button onClick={() => show({ step: 'scan', offer: state.offer })}>Scan return QR</Button>
      </>}
      {state.step === 'scan' && <QrScanner onResult={code => scan(state.offer, code)}
        onCancel={() => show({ step: 'invite', offer: state.offer })} />}
      {state.step === 'checking' && <output>Checking request…</output>}
      {'review' in state && <>
        <p>Applicant name · <bdi>{state.review.name ?? 'Not provided'}</bdi></p>
        <p>Join request · {state.review.surface} · {state.review.role}</p>
        <details>
          <summary>Technical details</summary>
          <dl>
            <dt>Person</dt><dd>{state.review.human}</dd>
            <dt>Device</dt><dd>{state.review.client}</dd>
            <dt>Request</dt><dd>{state.review.request}</dd>
          </dl>
        </details>
        <div className="flex flex-wrap gap-(--layout-gap)">
          <Button disabled={state.step === 'deciding'} onClick={() => decide(true)}>Approve</Button>
          <Button disabled={state.step === 'deciding'} variant="outline" onClick={() => decide(false)}>Decline</Button>
        </div>
      </>}
      {state.step === 'failed' && <p role="alert">Could not confirm the request. Check People before trying again.</p>}
      {state.step === 'expired' && <p role="alert">Invitation expired</p>}
      {state.step === 'added' && (
        <ul aria-label="Members">
          <li className="flex flex-col gap-(--layout-xs)">
            <bdi className="emphasis-label">{state.member.name ?? state.member.human}</bdi>
            <span>{state.member.role} · {state.member.surface}</span>
            <output className="type-control-caption text-muted">Member added</output>
          </li>
        </ul>
      )}
      {state.step === 'declined' && <output>Request declined</output>}
    </section>
  </>;
}
