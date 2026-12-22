import { useEffect, useRef, useState } from 'react';
import { Button } from './ui/button';
import { Checkbox } from './ui/checkbox';
import { Textarea } from './ui/textarea';

type SharedFile = { project: string; name: string; path: string };

type Check = { provider: string; expires_at: number };
type Review = { ticket: string; text: string; check?: Check };
type Grant = { ticket: string; check: Check };
type Invitation = 'pending' | 'joined' | 'declined';

function councilAction(recipient: string, invitation?: Invitation, review?: Review) {
  if (invitation === 'pending') return 'Check invitation';
  if (invitation !== 'joined') return `Invite ${recipient} to Council`;
  return review ? `Send to ${recipient}` : `Review for ${recipient}`;
}

export interface NoteAccess {
  council?: {
    recipient: string;
    invite: () => Promise<void>;
    status: () => Promise<Invitation>;
    review: (path: string) => Promise<Review>;
    cancel: (ticket: string) => Promise<void>;
    send: (ticket: string, allowCheck?: boolean) => Promise<void>;
    revokeCheck?: (ticket: string) => Promise<boolean>;
  };
  personal: string;
  save: (text: string) => Promise<string>;
  shared?: SharedFile;
  discover?: () => Promise<SharedFile | null>;
  preview: (project: string, path: string) => Promise<string>;
}

function available(check: Check) {
  return typeof check.provider === 'string' && !!check.provider.trim() && check.provider.length <= 128 &&
    !/[\p{Cc}\p{Bidi_Control}\p{Zl}\p{Zp}]/u.test(check.provider) &&
    Number.isSafeInteger(check.expires_at) && check.expires_at <= 8640000000000000 && check.expires_at > Date.now();
}

async function sendReview(council: NonNullable<NoteAccess['council']>, { ticket, check }: Review, allow: boolean) {
  if (allow && (!check || !available(check))) throw new Error('Expired');
  if (check === undefined) await council.send(ticket);
  else await council.send(ticket, allow);
  return allow && check && council.revokeCheck ? { ticket, check } : null;
}

function Scope({ check, recipient }: { check: Check; recipient: string }) {
  const expiry = new Date(check.expires_at);
  return (
    <p className="break-words">
      {recipient} can check this attachment once with <bdi>{check.provider}</bdi>.
      {' '}Expires <time dateTime={expiry.toISOString()}>{expiry.toLocaleString()}</time>.
    </p>
  );
}

function useExpiry(check?: Check) {
  const [expired, mark] = useState(() => !check || !available(check));
  useEffect(() => {
    if (!check || expired) return;
    let timer: ReturnType<typeof setTimeout>;
    function schedule(expiry: number) {
      const remaining = expiry - Date.now();
      if (remaining <= 0) mark(true);
      else timer = setTimeout(() => schedule(expiry), Math.min(remaining, 2147483647));
    }
    schedule(check.expires_at);
    return () => clearTimeout(timer);
  }, [check, expired]);
  return expired;
}

function Permission({ review, recipient, busy, allow, choose }: {
  review: Review; recipient: string; busy: boolean; allow: boolean; choose: (value: boolean) => void;
}) {
  const expired = useExpiry(review.check);
  if (!review.check) return null;
  if (expired) return allow ? <output>Report check expired. Review again.</output> : null;
  return <>
    <Checkbox disabled={busy} checked={allow} onCheckedChange={choose}>Allow one report check</Checkbox>
    <Scope check={review.check} recipient={recipient} />
  </>;
}

function Revoke({ grant, recipient, revoke }: {
  grant: Grant; recipient: string; revoke: (ticket: string) => Promise<boolean>;
}) {
  const expired = useExpiry(grant.check);
  const [state, set] = useState<'ready' | 'busy' | 'failed' | 'revoked'>('ready');
  const pending = useRef(false);
  async function run() {
    if (pending.current || !available(grant.check)) return;
    pending.current = true;
    set('busy');
    try {
      if (await revoke(grant.ticket) === true) set('revoked');
      else set('failed');
    } catch {
      set('failed');
    }
    pending.current = false;
  }
  if (state === 'revoked') return <output>Report check revoked</output>;
  if (expired) return null;
  return <>
    <Scope check={grant.check} recipient={recipient} />
    <Button variant="outline" disabled={state === 'busy'} onClick={() => void run()}>Revoke report check</Button>
    {state === 'failed' && <output>Could not confirm revocation</output>}
  </>;
}

function Grants({ grants, council }: { grants: Grant[]; council?: NoteAccess['council'] }) {
  const revoke = council?.revokeCheck;
  if (!council || !revoke) return null;
  return grants.map(grant => (
    <Revoke key={grant.ticket} grant={grant} recipient={council.recipient} revoke={revoke} />
  ));
}

// Replace the access object on login, project switch or policy change.
export function PersonalNotes({ access }: { access: NoteAccess }) {
  const [scope, setScope] = useState({ access, key: 0 });
  if (scope.access !== access) {
    setScope({ access, key: scope.key + 1 });
    return null;
  }
  return <Editor key={scope.key} access={access} />;
}

function Editor({ access }: { access: NoteAccess }) {
  const [text, edit] = useState('');
  const [saved, remember] = useState('');
  const [shared, share] = useState(access.shared);
  const [message, display] = useState('');
  const [busy, pending] = useState(false);
  const flight = useRef(false);

  const [allow, choose] = useState(false);
  const [grants, setGrants] = useState<Grant[]>([]);
  const [review, show] = useState<Review>();
  const [invitation, setInvitation] = useState<Invitation>();
  const { council } = access;

  async function publish(cancel = false) {
    if (!council || !saved || flight.current) return;
    flight.current = true;
    pending(true);
    display('');
    show(undefined);
    choose(false);
    const cancelling = cancel && review;
    try {
      if (invitation === 'pending') {
        const status = await council.status();
        if (status === 'declined') display('Invitation declined');
        if (status === 'pending') display('Invitation pending');
        setInvitation(status);
      } else if (invitation !== 'joined') {
        await council.invite();
        setInvitation('pending');
        display('Invitation sent');
      } else if (cancelling) {
        await council.cancel(cancelling.ticket);
      } else if (review) {
        const grant = await sendReview(council, review, allow);
        if (grant) setGrants(previous => [...previous, grant]);
        display(`Sent to ${council.recipient}`);
      } else {
        show(await council.review(saved));
      }
    } catch {
      display('Sharing unavailable');
    }
    flight.current = false;
    pending(false);
  }

  async function discover() {
    const file = await access.discover?.();
    share(file ?? undefined);
    if (!file) display('No shared projects');
  }

  async function run(read?: 'discover' | { project: string; path: string }) {
    if (flight.current) return;
    if (read === 'discover' && !access.discover) return;
    flight.current = true;
    pending(true);
    display('');
    show(undefined);
    try {
      if (read === 'discover') {
        await discover();
      } else if (read) {
        display(await access.preview(read.project, read.path));
      } else {
        const note = await access.save(text);
        remember(note);
        edit('');
        display('Note saved');
      }
    } catch {
      if (read && read !== 'discover' && read.project === access.personal) remember('');
      else if (read) share(undefined);
      display('Project unavailable');
    }
    flight.current = false;
    pending(false);
  }

  return (
    <section aria-label="Personal notes" className="flex flex-col gap-(--layout-gap)">
      <Textarea aria-label="Note" value={text} disabled={busy || !!review} onChange={event => edit(event.target.value)} />
      <Button disabled={busy || !text} onClick={() => void run()}>Save note</Button>
      {saved && (
        <Button disabled={busy || !!review} onClick={() => void run({ project: access.personal, path: saved })}>
          Open saved note
        </Button>
      )}
      {!shared && access.discover && (
        <Button disabled={busy || !!review} onClick={() => void run('discover')}>
          Check shared projects
        </Button>
      )}
      {shared && (
        <Button disabled={busy || !!review} onClick={() => void run(shared)}>
          {shared.name} / {shared.path}
        </Button>
      )}
      {saved && council && !text && (
        <>
          {review && (
            <>
              <pre className="whitespace-pre-wrap break-all">{review.text}</pre>
              <Permission review={review} recipient={council.recipient} busy={busy} allow={allow} choose={choose} />
              <Button nativeClick disabled={busy} onClick={() => void publish(true)}>Cancel</Button>
            </>
          )}
          <Button nativeClick disabled={busy} onClick={() => void publish()}>
            {councilAction(council.recipient, invitation, review)}
          </Button>
        </>
      )}
      <output className="whitespace-pre-wrap">{message}</output>
      <Grants grants={grants} council={council} />
    </section>
  );
}
