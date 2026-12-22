import { useEffect, useRef, useState } from 'react';
import { downloadArtifact } from '../lib/artifact-share';
import type { PendingAttachment } from '../lib/attachments';
import { sharedAttachment, type SharedAttachment } from '../lib/shared-attachment';
import { ConversationAttachment } from './ChatContent';
import { DownloadIcon } from './icons';
import { Button } from './ui/button';
import { Checkbox } from './ui/checkbox';
import { Input } from './ui/input';
import { Textarea } from './ui/textarea';

type Draft = { text: string; format: 'markdown' | 'text' };
type SharedFile = { project: string; name: string; paths: string[]; owner: string; selection: string };
const lostAccess = 'Shared project access lost';

function denied(error: unknown) {
  return error instanceof Error && 'status' in error && error.status === 403;
}

function safePath(path: string) {
  return typeof path === 'string' && !/[\\:\p{Cc}\p{Bidi_Control}\p{Zl}\p{Zp}]/u.test(path) &&
    new TextEncoder().encode(path).length <= 4096 &&
    path.split('/').every(part => !!part && part !== '.' && part !== '..' && !/^\.vis-note-/i.test(part));
}

function listing(file: SharedFile | null | undefined, personal: string | null) {
  if (!file || file.project === personal || !Array.isArray(file.paths)) return undefined;
  return { ...file, paths: [...new Set(file.paths.filter(safePath))] };
}

function SharedProject({ file, busy, open, canDownload }: {
  file: SharedFile;
  busy: boolean;
  open: (path: string, action: 'preview' | 'download') => void;
  canDownload: boolean;
}) {
  const [filter, setFilter] = useState('');
  const query = filter.trim().toLowerCase();
  const matches = file.paths.filter(path => path.toLowerCase().includes(query));
  return <div className="flex flex-col gap-(--layout-xs)">
    <p className="type-control-caption text-muted break-words">Owner · {file.owner} · Read only</p>
    {file.paths.length > 1 && (
      <Input aria-label="Filter shared files" placeholder="Filter shared files" autoComplete="off"
        value={filter} onChange={event => setFilter(event.target.value)} />
    )}
    {matches.map(path => (
      <div key={path} className="flex items-center gap-(--layout-gap)">
        <Button className="min-w-0 flex-1" disabled={busy} onClick={() => open(path, 'preview')}>{file.name} / {path}</Button>
        {canDownload && (
          <Button nativeClick size="icon" variant="ghost" disabled={busy} aria-label={`Download ${path}`}
            title={`Download ${path}`} onClick={() => open(path, 'download')}>
            <DownloadIcon />
          </Button>
        )}
      </div>
    ))}
    {!matches.length && <p>{query ? 'No matching files' : 'No shared files'}</p>}
  </div>;
}

function Notice({ message, dismiss }: { message: string; dismiss?: () => void }) {
  return <>
    <output className="whitespace-pre-wrap">{message}</output>
    {message === lostAccess && dismiss && <Button nativeClick onClick={dismiss}>Return to Personal</Button>}
  </>;
}

type Check = { provider: string; expires_at: number };
type Review = { ticket: string; attachment: SharedAttachment; check?: Check };
type Ready = Omit<Review, 'attachment'> & { attachment: PendingAttachment };
type Grant = { ticket: string; check: Check };
type Invitation = 'pending' | 'joined' | 'declined';

function councilAction(recipient: string, invitation?: Invitation, review?: Ready) {
  if (invitation === 'pending') return 'Check invitation';
  if (invitation !== 'joined') return `Invite ${recipient} to Council`;
  return review ? `Send to ${recipient}` : `Review for ${recipient}`;
}

export interface PersonalAttachmentAccess {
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
  save: (text: string, format: Draft['format']) => Promise<string>;
  shared?: SharedFile;
  discover?: () => Promise<SharedFile | null>;
  download?: (project: string, path: string, selection: string) => Promise<Blob>;
  preview: (project: string, path: string, selection?: string) => Promise<SharedAttachment>;
}

export type GuestAttachmentAccess = Pick<PersonalAttachmentAccess, 'discover' | 'preview' | 'download' | 'shared'> & {
  personal: null;
  save?: never;
  council?: never;
};

type Access = PersonalAttachmentAccess | GuestAttachmentAccess;
type Read = { project: string; path: string; selection?: string; action?: 'preview' | 'download' };

function readAttachment(access: Access, file: Read) {
  if (file.project === access.personal && file.selection === undefined) return access.preview(file.project, file.path);
  if (file.project === access.personal || typeof file.selection !== 'string' || !file.selection.trim()) {
    throw new Error('Invalid project selection');
  }
  if (file.action === 'download') {
    if (!access.download) throw new Error('Download unavailable');
    return access.download(file.project, file.path, file.selection);
  }
  return access.preview(file.project, file.path, file.selection);
}

function validated(raw: SharedAttachment) {
  const attachment = sharedAttachment(raw);
  if (!attachment) throw new Error('Invalid attachment');
  return attachment;
}

function prepare({ ticket, attachment, check }: Review): Ready {
  if (typeof ticket !== 'string' || !ticket.trim()) throw new Error('Missing ticket');
  return { ticket, attachment: validated(attachment), check };
}

function available(check: Check) {
  return typeof check.provider === 'string' && !!check.provider.trim() && check.provider.length <= 128 &&
    !/[\p{Cc}\p{Bidi_Control}\p{Zl}\p{Zp}]/u.test(check.provider) &&
    Number.isSafeInteger(check.expires_at) && check.expires_at <= 8640000000000000 && check.expires_at > Date.now();
}

async function sendReview(council: NonNullable<PersonalAttachmentAccess['council']>, { ticket, check }: Ready, allow: boolean) {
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
  review: Ready; recipient: string; busy: boolean; allow: boolean; choose: (value: boolean) => void;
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

function Grants({ grants, council }: { grants: Grant[]; council?: PersonalAttachmentAccess['council'] }) {
  const revoke = council?.revokeCheck;
  if (!council || !revoke) return null;
  return grants.map(grant => (
    <Revoke key={grant.ticket} grant={grant} recipient={council.recipient} revoke={revoke} />
  ));
}

const maxBytes = 2 * 1024 * 1024;

function validText(text: string) {
  return !!text && !text.includes('\0') && new TextEncoder().encode(text).length <= maxBytes;
}

async function readFile(file: File) {
  if (!/\.txt$/i.test(file.name) || !file.size || file.size > maxBytes) return null;
  const bytes = await new Promise<ArrayBuffer>((resolve, reject) => {
    const reader = new FileReader();
    reader.onload = () => resolve(reader.result as ArrayBuffer);
    reader.onerror = reader.onabort = () => reject(new Error('Read failed'));
    reader.readAsArrayBuffer(file);
  });
  const text = new TextDecoder('utf-8', { fatal: true }).decode(bytes);
  return validText(text) ? text : null;
}

function Picker({ busy, create, pending }: { busy: boolean; create: (draft: Draft) => void; pending: (busy: boolean) => void }) {
  const [open, toggle] = useState(false);
  const input = useRef<HTMLInputElement>(null);
  const [failed, setFailed] = useState(false);

  async function load(file: File) {
    if (busy) return;
    pending(true);
    const value = await readFile(file).catch(() => null);
    pending(false);
    if (value === null) setFailed(true);
    else create({ text: value, format: 'text' });
  }

  return <>
    <Button nativeClick aria-expanded={open} disabled={busy} onClick={() => toggle(!open)}>Attach</Button>
    {open && <div role="group" aria-label="Attachment type" className="flex flex-wrap gap-(--layout-gap)">
      <Button nativeClick disabled={busy} onClick={() => create({ text: '', format: 'markdown' })}>Markdown</Button>
      <Button nativeClick disabled={busy} onClick={() => {
        setFailed(false);
        input.current?.click();
      }}>Text file</Button>
      <input type="file" accept=".txt" aria-label="Choose text file" ref={input} hidden onChange={event => {
        const file = event.currentTarget.files?.[0];
        event.currentTarget.value = '';
        if (file) void load(file);
      }} />
      {failed && <p role="alert">Choose a nonempty UTF-8 .txt file up to 2 MiB without null characters.</p>}
    </div>}
  </>;
}

function Create({ busy, draft, edit, save, pending }: {
  busy: boolean; pending: (busy: boolean) => void; draft?: Draft; edit: (draft?: Draft) => void; save: () => void;
}) {
  if (!draft) return <Picker busy={busy} pending={pending} create={edit} />;
  const { text, format } = draft;
  const valid = validText(text);
  const markdown = format === 'markdown';
  return <>
    <Textarea aria-label={markdown ? 'Markdown' : 'Text'} value={text} disabled={busy} onChange={event => edit({ format, text: event.target.value })} />
    {text && !valid && <p role="alert">Use up to 2 MiB of text without null characters.</p>}
    <Button nativeClick disabled={busy || !valid} onClick={save}>
      {markdown ? 'Save Markdown attachment' : 'Save text attachment'}
    </Button>
    <Button nativeClick variant="outline" disabled={busy} onClick={() => edit()}>Cancel</Button>
  </>;
}

// Replace the access object on login, project switch or policy change.
export function PersonalAttachments({ access }: { access: Access }) {
  const [scope, setScope] = useState({ access, key: 0 });
  if (scope.access !== access) {
    setScope({ access, key: scope.key + 1 });
    return null;
  }
  return <Editor key={scope.key} access={access} />;
}

function saveDraft(access: Access, draft: Draft) {
  if (access.personal === null) throw new Error('Save unavailable');
  return access.save(draft.text, draft.format);
}

function PersonalDraft({ access, busy, review, draft, edit, run, saved, pending }: {
  pending: (busy: boolean) => void; access: Access; busy: boolean; review?: Ready; draft?: Draft;
  edit: (draft?: Draft) => void; run: (read?: Read) => Promise<void>; saved: string;
}) {
  const project = access.personal;
  if (project === null) return null;
  return <>
    <Create key={review ? 'review' : 'create'} pending={pending} busy={busy || !!review} draft={draft} edit={edit} save={() => void run()} />
    {saved && (
      <Button disabled={busy || !!review} onClick={() => void run({ project, path: saved })}>
        Open saved attachment
      </Button>
    )}
  </>;
}

function Editor({ access }: { access: Access }) {
  const guest = access.personal === null;
  const personal = useRef<HTMLElement>(null);
  const [draft, edit] = useState<Draft>();
  const [saved, remember] = useState('');
  const [shared, share] = useState(() => listing(access.shared, access.personal));
  const [preview, present] = useState<PendingAttachment>();
  const [message, display] = useState('');
  const [busy, pending] = useState(false);
  const flight = useRef(false);

  const [allow, choose] = useState(false);
  const [grants, setGrants] = useState<Grant[]>([]);
  const [review, show] = useState<Ready>();
  const [invitation, setInvitation] = useState<Invitation>();
  const { council } = access;

  async function publish(cancel = false) {
    if (!council || !saved || flight.current) return;
    flight.current = true;
    pending(true);
    display('');
    present(undefined);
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
        show(prepare(await council.review(saved)));
      }
    } catch {
      display('Sharing unavailable');
    }
    flight.current = false;
    pending(false);
  }

  async function discover() {
    const file = listing(await access.discover?.(), access.personal);
    share(file);
    if (!file) display('No shared projects');
  }

  async function readFile(file: Read) {
    const data = await readAttachment(access, file);
    // Login changes remount Editor. Never save a previous account's response.
    if (file.action === 'download') {
      if (!(data instanceof Blob)) throw new Error('Invalid download');
      if (personal.current?.isConnected) downloadArtifact(data, file.path.slice(file.path.lastIndexOf('/') + 1));
    } else {
      if (data instanceof Blob) throw new Error('Invalid preview');
      present(validated(data));
    }
  }

  async function run(read?: 'discover' | Read) {
    if (flight.current) return;
    if (read === 'discover' && !access.discover) return;
    if (!read && (!draft || !validText(draft.text))) return;
    flight.current = true;
    pending(true);
    display('');
    present(undefined);
    show(undefined);
    try {
      if (read === 'discover') {
        await discover();
      } else if (read) {
        await readFile(read);
      } else if (draft) {
        remember(await saveDraft(access, draft));
        edit(undefined);
        display('Attachment saved');
      }
    } catch (error) {
      display('Project unavailable');
      if (read && read !== 'discover') {
        if (read.project === access.personal) remember('');
        else {
          share(undefined);
          if (denied(error)) display(lostAccess);
        }
      }
    }
    flight.current = false;
    pending(false);
  }

  return (
    <section ref={personal} aria-label={guest ? 'Shared attachments' : 'Personal attachments'} className="flex flex-col gap-(--layout-gap)">
      <PersonalDraft pending={pending} access={access} busy={busy} review={review} draft={draft} edit={edit} run={run} saved={saved} />
      {!shared && access.discover && (
        <Button disabled={busy || !!review} onClick={() => void run('discover')}>
          Check shared projects
        </Button>
      )}
      {shared && (
        <SharedProject file={shared} busy={busy || !!review} canDownload={!!access.download} open={(path, action) =>
          void run({ project: shared.project, path, selection: shared.selection, action })} />
      )}
      {preview && <ConversationAttachment attachment={preview} />}
      {saved && council && !draft && (
        <>
          {review && (
            <>
              <ConversationAttachment attachment={review.attachment} />
              <Permission review={review} recipient={council.recipient} busy={busy} allow={allow} choose={choose} />
              <Button nativeClick disabled={busy} onClick={() => void publish(true)}>Cancel</Button>
            </>
          )}
          <Button nativeClick disabled={busy} onClick={() => void publish()}>
            {councilAction(council.recipient, invitation, review)}
          </Button>
        </>
      )}
      <Notice message={message} dismiss={guest ? undefined : () => {
        display('');
        personal.current?.querySelector<HTMLElement>('textarea, button')?.focus();
      }} />
      <Grants grants={grants} council={council} />
    </section>
  );
}
