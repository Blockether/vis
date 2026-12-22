import { useRef, useState } from 'react';
import { Button } from './ui/button';
import { Textarea } from './ui/textarea';

type SharedFile = { project: string; name: string; path: string };

type Review = { ticket: string; text: string };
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
    send: (ticket: string) => Promise<void>;
  };
  personal: string;
  save: (text: string) => Promise<string>;
  shared?: SharedFile;
  discover?: () => Promise<SharedFile | null>;
  preview: (project: string, path: string) => Promise<string>;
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

  const [review, show] = useState<Review>();
  const [invitation, setInvitation] = useState<Invitation>();
  const { council } = access;

  async function publish(cancel = false) {
    if (!council || !saved || flight.current) return;
    flight.current = true;
    pending(true);
    display('');
    show(undefined);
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
        await council.send(review.ticket);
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
              <Button disabled={busy} onClick={() => void publish(true)}>Cancel</Button>
            </>
          )}
          <Button disabled={busy} onClick={() => void publish()}>
            {councilAction(council.recipient, invitation, review)}
          </Button>
        </>
      )}
      <output className="whitespace-pre-wrap">{message}</output>
    </section>
  );
}
