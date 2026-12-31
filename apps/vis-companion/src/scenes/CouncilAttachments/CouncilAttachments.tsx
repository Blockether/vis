import { Item } from '@/components/Item/Item';
import { useRef, useState } from 'react';
import type { PendingAttachment } from '@/lib/attachments';
import { Refused } from '@/lib/identity-client';
import { isTextAttachment, sharedAttachment, type SharedAttachment } from '@/lib/shared-attachment';
import { randomUuid } from '@/lib/uuid';
import { ConversationAttachment } from '@/scenes/ChatContent/ChatContent';
import { RecentSpaces, SpaceShortcut, type SpaceEntry } from '@/components/RecentSpaces/RecentSpaces';
import { MessageIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { Checkbox } from '@/components/Checkbox/Checkbox';
import type { AttachmentOrigin } from '@/lib/wire.generated';

type Options = { ticket: string; sessions: { id: string; name: string }[] };
type Invitation = Options & { space: string; from: string };
type Management = Options & { linked: string[] };
type Access = {
  /** The person who sent the invitation. Known before the check. */
  from?: string;
  /** A link joined before this page opened. */
  joined?: Management & { id: string; space: string } | null;
  check: () => Promise<Invitation | null>;
  decide: (ticket: string, sessions: string[] | null) => Promise<string | null>;
  manage?: (space: string) => Promise<Management>;
  replace?: (ticket: string, sessions: string[]) => Promise<boolean>;
  visit: (space: string, session: string) => Promise<boolean>;
  open: () => Promise<{ attachment: SharedAttachment; sessions: string[]; author: string; delivery: string; openId: string }>;
  /** Add the copy to the session's draft and open that session. Never calls a model. */
  attach?: (session: string, file: PendingAttachment) => Promise<'added' | 'present' | 'full'>;
};

function validOptions({ ticket, sessions }: Options) {
  return typeof ticket === 'string' && !!ticket.trim() && Array.isArray(sessions) &&
    sessions.every(({ id, name }) => id.trim() && name.trim()) &&
    new Set(sessions.map(({ id }) => id)).size === sessions.length;
}

function choices({ sessions }: Options) {
  return sessions.map(({ id, name }) => ({
    value: id,
    label: sessions.some(other => other.id !== id && other.name === name) ? `${name} (${id})` : name,
  }));
}

type Session = { value: string; label: string };

export function CouncilAttachments({ access }: { access: Access }) {
  const [scope, replace] = useState({ access, key: 0 });
  if (scope.access !== access) {
    replace({ access, key: scope.key + 1 });
    return null;
  }
  return <Reader key={scope.key} access={access} />;
}

type State =
  | { step: 'check'; message?: string }
  | { step: 'decide'; invitation: Invitation; selected: string[] }
  | { step: 'joined'; sessions: Session[]; space: SpaceEntry };

function shared(id: string, name: string): SpaceEntry {
  return { id, name, kind: 'Shared', unread: false, activeAt: 0 };
}

function start({ joined }: Access): State {
  if (!joined) return { step: 'check' };
  try {
    return { step: 'joined', sessions: linkedSessions(joined), space: shared(joined.id, joined.space) };
  } catch {
    return { step: 'check', message: 'Could not check invitations' };
  }
}

function Reader({ access }: { access: Access }) {
  const [state, setState] = useState<State>(() => start(access));
  const [busy, setBusy] = useState(false);
  const started = useRef(false);

  const selectedIds = new Set(state.step === 'decide' ? state.selected : []);
  async function next(accept?: boolean): Promise<State> {
    if (state.step === 'check') {
      const invitation = await access.check();
      if (!invitation) return { step: 'check', message: 'No pending invitations' };
      if (!invitation.space.trim() || !invitation.from.trim() || !validOptions(invitation)) {
        return { step: 'check', message: 'Could not check invitations' };
      }
      return { step: 'decide', invitation, selected: [] };
    }
    if (state.step === 'decide' && accept !== undefined) {
      if (!accept) {
        await access.decide(state.invitation.ticket, null);
        return { step: 'check', message: 'Invitation declined' };
      }
      const sessions = choices(state.invitation).filter(option => selectedIds.has(option.value));
      if (!sessions.length || sessions.length !== state.selected.length) return state;
      const id = await access.decide(state.invitation.ticket, sessions.map(session => session.value));
      if (!id?.trim()) throw new Error('Missing space');
      return { step: 'joined', sessions, space: shared(id, state.invitation.space) };
    }
    return state;
  }

  async function run(accept?: boolean) {
    if (started.current) return;
    started.current = true;
    setBusy(true);
    const checking = state.step === 'check';
    try {
      setState(await next(accept));
    } catch (error) {
      let message = checking ? 'Could not check invitations' : 'Could not confirm your choice';
      if (checking && error instanceof Refused) {
        message = `This invitation is no longer active. Ask ${access.from ?? 'the sender'} to invite you again.`;
      }
      setState({ step: 'check', message });
    }
    started.current = false;
    setBusy(false);
  }

  return (
    <section aria-label="Council" aria-busy={busy} className="flex flex-col gap-(--layout-gap)">
      {state.step === 'check' && <>
        {state.message && <output>{state.message}</output>}
        <Button disabled={busy} onClick={() => void run()}>Check invitations</Button>
      </>}
      {state.step === 'decide' && <>
        <p className="break-words"><bdi>{state.invitation.from}</bdi> invited you to <bdi>{state.invitation.space}</bdi>.</p>
        <p>Joining connects only the sessions you choose. Your prior history stays private.</p>
        {state.invitation.sessions.length === 0 && <p>You have no session to connect. Create one in a project on this gateway, then refresh.</p>}
        {choices(state.invitation).map(({ label, value }) => (
          <Item key={value} leading={
            <Checkbox
              disabled={busy}
              checked={selectedIds.has(value)}
              onCheckedChange={checked => setState({
                ...state,
                selected: checked ? [...state.selected, value] : state.selected.filter(id => id !== value),
              })}
            />
          }>
            <bdi>{label}</bdi>
          </Item>
        ))}
        <div className="flex flex-wrap gap-(--layout-gap)">
          <Button disabled={busy || !state.selected.length || state.selected.length > 100} onClick={() => void run(true)}>Join Council</Button>
          <Button disabled={busy} onClick={() => void run(false)}>Decline</Button>
        </div>
      </>}
      {state.step === 'joined' && <SpaceView sessions={state.sessions} space={state.space} access={access} />}
    </section>
  );
}

function linkedSessions(options: Management) {
  if (!validOptions(options) || !Array.isArray(options.linked)) throw new Error('Invalid sessions');
  const ids = new Set(options.linked);
  if (ids.size !== options.linked.length) throw new Error('Duplicate links');
  const available = new Map(choices(options).map(session => [session.value, session]));
  return options.linked.map(id => {
    const session = available.get(id);
    if (!session) throw new Error('Invalid link');
    return session;
  });
}

async function saveLinks(editor: Management, replace: Access['replace']) {
  const links = linkedSessions(editor);
  const accepted = await replace?.(editor.ticket, links.map(link => link.value));
  if (accepted !== true) throw new Error('Rejected');
  return links;
}

function SpaceView({ sessions: initial, space, access }: { sessions: Session[]; space: SpaceEntry; access: Access }) {
  const [sessions, setSessions] = useState(initial);
  const [editor, edit] = useState<Management | null>();
  const [view, show] = useState<'list' | 'thread' | 'closed'>('list');
  const [busy, setBusy] = useState(false);
  const started = useRef(false);

  async function manage() {
    if (started.current || !access.manage) return;
    started.current = true;
    setBusy(true);
    try {
      if (editor) {
        setSessions(await saveLinks(editor, access.replace));
        edit(undefined);
      } else {
        const options = await access.manage(space.id);
        show('list');
        setSessions(linkedSessions(options));
        edit(options);
      }
    } catch {
      setSessions([]);
      edit(null);
    }
    started.current = false;
    setBusy(false);
  }

  async function visit(id: string, session: Session) {
    if (started.current || id !== space.id) return;
    started.current = true;
    setBusy(true);
    let allowed: boolean;
    try {
      allowed = await access.visit(id, session.value);
    } catch {
      allowed = false;
    }
    show(allowed === true ? 'thread' : 'closed');
    started.current = false;
    setBusy(false);
  }

  const active = new Set(editor?.linked);
  if (editor) return <>
    <p>Choose which sessions to link to <bdi>{space.name}</bdi>.</p>
    {choices(editor).map(({ label, value }) => (
      <Item key={value} leading={
        <Checkbox
          disabled={busy}
          checked={active.has(value)}
          onCheckedChange={checked => edit({
            ...editor,
            linked: checked ? [...editor.linked, value] : editor.linked.filter(id => id !== value),
          })}
        />
      }>
        <bdi>{label}</bdi>
      </Item>
    ))}
    <Button disabled={busy || !access.replace || active.size > 100} onClick={() => void manage()}>Save sessions</Button>
    <Button variant="cancel" disabled={busy} onClick={() => edit(undefined)}>Cancel</Button>
  </>;
  if (view === 'closed') return <>
    <output>Space unavailable</output>
    {access.manage && <Button disabled={busy} onClick={() => void manage()}>Manage sessions</Button>}
  </>;
  return <>
    <div hidden={view !== 'list'} aria-busy={busy} inert={busy}>
      {access.manage && <Button disabled={busy} onClick={() => void manage()}>Manage sessions</Button>}
      {editor === null && <output>Sessions unavailable</output>}
      {editor !== null && sessions.length === 0 && <output>No sessions linked</output>}
      <RecentSpaces spaces={sessions.length ? [space] : []} onOpen={id => void visit(id, sessions[0])} />
      {sessions.map(session => (
        <div key={session.value} role="group" aria-label={session.label}>
          <bdi>{session.label}</bdi>
          <SpaceShortcut space={space} onOpen={id => void visit(id, session)} />
        </div>
      ))}
    </div>
    {view === 'thread' && (
      <SharedFile sessions={sessions} space={space} access={access} back={() => show('list')} />
    )}
  </>;
}

type OpenedAttachment = { attachment: PendingAttachment; version: number; targets: Session[]; origin: AttachmentOrigin };

function preview(sessions: Session[], { attachment, sessions: eligible, author, delivery, openId }: Awaited<ReturnType<Access['open']>>): OpenedAttachment | null {
  const pending = sharedAttachment(attachment);
  if (!pending || !Array.isArray(eligible) || typeof delivery !== 'string' || !delivery.trim() ||
      typeof openId !== 'string' || !openId.trim() || typeof author !== 'string' || !author.trim()) return null;
  const ids = new Set(eligible);
  const targets = sessions.filter(session => ids.has(session.value));
  if (targets.length !== eligible.length || ids.size !== eligible.length) return null;
  const text = isTextAttachment(attachment);
  return { attachment: pending, version: attachment.version, targets: text ? targets : [],
    origin: { author, delivery, version: attachment.version } };
}

function SharedFile({ sessions, space, access, back }: {
  sessions: Session[]; space: SpaceEntry; access: Access; back: () => void;
}) {
  const [opened, setOpened] = useState<OpenedAttachment | null>();
  const [notice, setNotice] = useState<string>();
  const [busy, setBusy] = useState(false);
  const started = useRef(false);

  async function open() {
    if (started.current) return;
    started.current = true;
    setBusy(true);
    let result: OpenedAttachment | null;
    try {
      result = preview(sessions, await access.open());
    } catch {
      result = null;
    }
    setOpened(result);
    setBusy(false);
    started.current = false;
  }

  async function attach(session: Session) {
    if (started.current || !opened || !access.attach) return;
    started.current = true;
    setBusy(true);
    setNotice(undefined);
    // Each session gets its own copy, so one draft cannot change another.
    const copy = { ...opened.attachment, id: randomUuid(), origin: opened.origin };
    // Keep the cause of a failure private. The file was not added.
    const outcome = await access.attach(session.value, copy).catch(() => 'failed' as const);
    setNotice({
      added: `Attached to ${session.label}`,
      present: `Already attached to ${session.label}`,
      full: `No room for another file in ${session.label}`,
      failed: 'Could not attach the file. Try again.',
    }[outcome]);
    setBusy(false);
    started.current = false;
  }

  return <>
    <Button variant="link" onClick={back}>Back to sessions</Button>
    <bdi>{space.name}</bdi>
    {opened === null && <output>Attachment unavailable</output>}
    {opened === undefined && <Button disabled={busy} onClick={() => void open()}>Open shared attachment</Button>}
    {opened && <SharedPreview opened={opened} canAttach={!!access.attach} />}
    {opened && access.attach && isTextAttachment(opened.attachment) && <Destinations sessions={opened.targets} busy={busy} choose={session => void attach(session)} />}
    {notice && <output>{notice}</output>}
  </>;
}

function SharedPreview({ opened, canAttach }: { opened: OpenedAttachment; canAttach: boolean }) {
  return <>
    <span>Version {opened.version}</span>
    <ConversationAttachment attachment={opened.attachment} />
    {canAttach && !isTextAttachment(opened.attachment) && (
      <p>Preview only. This format cannot be attached.</p>
    )}
  </>;
}

function Destinations({ sessions, busy, choose }: {
  sessions: Session[]; busy: boolean; choose: (session: Session) => void;
}) {
  if (!sessions.length) return <p>You have no session to connect. Create one in a project on this gateway, then refresh.</p>;
  return <div className="border-t border-edge pt-(--layout-md)">
    <h3 className="type-navigation-title">Your linked sessions</h3>
    <ul aria-label="Your linked sessions" aria-busy={busy}>
      {sessions.map(session => (
        <li key={session.value}>
          <Button variant="plain" className="flex min-h-11 w-full items-center gap-(--layout-gap) text-left mouse:min-h-8 mouse:hover:bg-hover"
            disabled={busy} onClick={() => choose(session)}>
            <MessageIcon className="size-(--icon-row) shrink-0" />
            <bdi className="truncate">Attach to {session.label}</bdi>
          </Button>
        </li>
      ))}
    </ul>
  </div>;
}
