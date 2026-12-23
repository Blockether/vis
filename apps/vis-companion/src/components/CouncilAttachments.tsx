import { useRef, useState } from 'react';
import type { PendingAttachment } from '../lib/attachments';
import { isTextAttachment, sharedAttachment, type SharedAttachment } from '../lib/shared-attachment';
import { CheckResult, type ResultGrant } from './CheckResult';
import { ConversationAttachment } from './ChatContent';
import { LinkedSessionComposer } from '../screens/session/LinkedSessionComposer';
import { PrivateTranscript, type History } from './PrivateTranscript';
import { RecentSpaces, SpaceShortcut, type SpaceEntry } from './RecentSpaces';
import { MessageIcon } from './icons';
import { Button } from './ui/button';
import { Checkbox } from './ui/checkbox';

type Options = { ticket: string; sessions: { id: string; name: string }[] };
type Invitation = Options & { space: string; from: string };
type Management = Options & { linked: string[] };
type Access = {
  check: () => Promise<Invitation | null>;
  decide: (ticket: string, sessions: string[] | null) => Promise<string | null>;
  manage?: (space: string) => Promise<Management>;
  replace?: (ticket: string, sessions: string[]) => Promise<boolean>;
  visit: (space: string, session: string) => Promise<boolean>;
  open: () => Promise<{ attachment: SharedAttachment; sessions: string[]; delivery: string; openId: string; check?: ResultGrant }>;
  history?: (session: string) => Promise<History> | undefined;
  ask?: (session: string, question: string, delivery: string, openId: string) => Promise<string>;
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
const maxQuestion = 2000;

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

function Reader({ access }: { access: Access }) {
  const [state, setState] = useState<State>({ step: 'check' });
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
      return { step: 'joined', sessions, space: { id, name: state.invitation.space, kind: 'Shared', unread: false, activeAt: 0 } };
    }
    return state;
  }

  async function run(accept?: boolean) {
    if (started.current) return;
    started.current = true;
    setBusy(true);
    const failure = state.step === 'check' ? 'Could not check invitations' : 'Could not confirm your choice';
    try {
      setState(await next(accept));
    } catch {
      setState({ step: 'check', message: failure });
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
        <p className="break-words"><bdi>{state.invitation.from}</bdi> invited you to the <bdi>{state.invitation.space}</bdi> space in Council.</p>
        <p>Joining connects only the sessions you choose. Your prior history stays private.</p>
        {state.invitation.sessions.length === 0 && <p>No eligible sessions available.</p>}
        {choices(state.invitation).map(({ label, value }) => (
          <Checkbox
            key={value}
            disabled={busy}
            checked={selectedIds.has(value)}
            onCheckedChange={checked => setState({
              ...state,
              selected: checked ? [...state.selected, value] : state.selected.filter(id => id !== value),
            })}
          >
            <bdi>{label}</bdi>
          </Checkbox>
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
  const [saved, save] = useState<Saved>();
  const [busy, setBusy] = useState(false);
  const started = useRef(false);

  function applyLinks(links: Session[]) {
    setSessions(links);
    const ids = new Set(links.map(link => link.value));
    save(previous => previous && {
      delivery: previous.delivery, version: previous.version,
      entries: new Map([...previous.entries].filter(([id]) => ids.has(id))),
    });
  }

  async function manage() {
    if (started.current || !access.manage) return;
    started.current = true;
    setBusy(true);
    try {
      if (editor) {
        applyLinks(await saveLinks(editor, access.replace));
        edit(undefined);
      } else {
        const options = await access.manage(space.id);
        show('list');
        applyLinks(linkedSessions(options));
        edit(options);
      }
    } catch {
      save(undefined);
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
    let allowed = false;
    try {
      allowed = await access.visit(id, session.value);
    } catch {
      allowed = false;
    }
    if (allowed !== true) save(undefined);
    show(allowed === true ? 'thread' : 'closed');
    started.current = false;
    setBusy(false);
  }

  const active = new Set(editor?.linked);
  if (editor) return <>
    <p>Choose which sessions to link to <bdi>{space.name}</bdi>.</p>
    {choices(editor).map(({ label, value }) => (
      <Checkbox
        key={value}
        disabled={busy}
        checked={active.has(value)}
        onCheckedChange={checked => edit({
          ...editor,
          linked: checked ? [...editor.linked, value] : editor.linked.filter(id => id !== value),
        })}
      >
        <bdi>{label}</bdi>
      </Checkbox>
    ))}
    <Button disabled={busy || !access.replace || active.size > 100} onClick={() => void manage()}>Save sessions</Button>
    <Button disabled={busy} onClick={() => edit(undefined)}>Cancel</Button>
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
      <SharedFile sessions={sessions} space={space} access={access} saved={saved} clear={() => save(undefined)} back={entries => {
        save(entries);
        show('list');
      }} />
    )}
  </>;
}

type Entry = { draft: string } | { question: string; reply: string };
type Saved = { delivery: string; version: number; entries: Map<string, Entry> };
type OpenedAttachment = { attachment: PendingAttachment; version: number; targets: Session[]; delivery: string; openId: string; check?: ResultGrant };

function preview(sessions: Session[], { attachment, sessions: eligible, delivery, openId, check }: Awaited<ReturnType<Access['open']>>): OpenedAttachment | null {
  const pending = sharedAttachment(attachment);
  if (!pending || !Array.isArray(eligible) || typeof delivery !== 'string' || !delivery.trim() ||
      typeof openId !== 'string' || !openId.trim()) return null;
  const ids = new Set(eligible);
  const targets = sessions.filter(session => ids.has(session.value));
  if (targets.length !== eligible.length || ids.size !== eligible.length) return null;
  const text = isTextAttachment(attachment);
  return { attachment: pending, version: attachment.version, targets: text ? targets : [], delivery, openId, check: text ? check : undefined };
}

function SharedFile({ sessions, space, access, saved, clear, back }: {
  sessions: Session[]; space: SpaceEntry; access: Access; saved?: Saved; clear: () => void; back: (saved?: Saved) => void;
}) {
  const [opened, setOpened] = useState<OpenedAttachment | null>();
  const [destination, select] = useState<{ session: Session; history?: History }>();
  const [unavailable, setUnavailable] = useState(false);
  const [entries, setEntries] = useState(new Map<string, Entry>());
  // One read allows one Send per session. Removing the draft does not give it back.
  const [spent, setSpent] = useState(new Set<string>());
  const [busy, setBusy] = useState(false);
  const started = useRef(false);

  async function open() {
    if (started.current) return;
    started.current = true;
    setBusy(true);
    clear();
    let result: OpenedAttachment | null;
    try {
      result = preview(sessions, await access.open());
    } catch {
      result = null;
    }
    if (result && saved?.delivery === result.delivery && saved.version === result.version) {
      const targets = new Set(result.targets.map(target => target.value));
      setEntries(new Map([...saved.entries].filter(([id]) => targets.has(id))));
    }
    setOpened(result);
    setBusy(false);
  }

  function update(id: string, entry?: Entry) {
    setEntries(previous => {
      const next = new Map(previous);
      if (entry) next.set(id, entry);
      else next.delete(id);
      return next;
    });
  }

  function choose(session: Session) {
    if (busy) return;
    setUnavailable(false);
    const enter = (history?: History) => {
      if (!entries.has(session.value)) update(session.value, { draft: '' });
      select({ session, history });
      setBusy(false);
    };
    const pending = access.history?.(session.value);
    if (!pending) return enter();
    setBusy(true);
    void pending.then(enter, () => {
      update(session.value);
      setUnavailable(true);
      setBusy(false);
    });
  }

  function leave() {
    if (opened) back({ delivery: opened.delivery, version: opened.version, entries });
    else back(opened === undefined && !busy ? saved : undefined);
  }

  return <>
    <Button variant="link" onClick={leave}>Back to sessions</Button>
    <bdi>{space.name}</bdi>
    {opened === null && <output>Attachment unavailable</output>}
    {opened === undefined && <Button disabled={busy} onClick={() => void open()}>Open shared attachment</Button>}
    {opened && <SharedPreview opened={opened} canAsk={!!access.ask} />}
    {opened && access.ask && !destination && isTextAttachment(opened.attachment) &&
      <Destinations sessions={opened.targets} entries={entries} busy={busy} choose={choose} />}
    {unavailable && <output>Session unavailable</output>}
    {opened && access.ask && destination && (
      <section aria-label={destination.session.label} className="flex min-w-0 flex-col gap-(--layout-gap)">
        <h2 className="type-navigation-title wrap-anywhere"><bdi>{destination.session.label}</bdi></h2>
        {destination.history && <PrivateTranscript messages={destination.history.messages} />}
        <Attachment session={destination.session} opened={opened} ask={access.ask} spent={spent.has(destination.session.value)}
          spend={() => setSpent(previous => new Set(previous).add(destination.session.value))} entry={entries.get(destination.session.value)}
          update={entry => update(destination.session.value, entry)} back={() => select(undefined)} />
      </section>
    )}
  </>;
}

function Attachment({ session, opened, ask, spent, spend, entry, update, back }: {
  session: Session; opened: OpenedAttachment; ask: NonNullable<Access['ask']>; entry: Entry | undefined;
  spent: boolean; spend: () => void;
  update: (entry?: Entry) => void; back: () => void;
}) {
  const draft = entry && 'draft' in entry ? entry.draft : '';
  const failed = spent && !!entry && 'draft' in entry;
  const canSend = !spent && draft.length <= maxQuestion && !!draft.trim();
  const [busy, setBusy] = useState(false);
  const started = useRef(false);

  async function send() {
    if (!canSend || started.current) return;
    started.current = true;
    setBusy(true);
    spend();
    update();
    let answer = '';
    try {
      answer = await ask(session.value, draft, opened.delivery, opened.openId);
    } catch {
      answer = '';
    }
    update(answer.trim() ? { question: draft, reply: answer } : { draft });
    setBusy(false);
  }

  return <>
    <Button variant="link" disabled={busy} onClick={back}>Back to attachment</Button>
    {failed && !busy && <>
      <output>Agent unavailable</output>
      <p>Open the shared attachment again to send a message.</p>
    </>}
    {entry && 'reply' in entry && <div aria-label="Agent reply">
      <PrivateTranscript messages={[{ turn_id: 'current', question: entry.question, answer: entry.reply }]} />
    </div>}
    {(busy || (entry && 'draft' in entry)) && <>
      <p>Sending shares this attachment and your message with the model in <bdi>{session.label}</bdi>.</p>
      <LinkedSessionComposer attachment={opened.attachment} draft={draft} busy={busy} blocked={failed}
        remove={() => { update(); back(); }} update={text => update({ draft: text })} send={() => void send()} />
    </>}
  </>;
}

function SharedPreview({ opened, canAsk }: { opened: OpenedAttachment; canAsk: boolean }) {
  return <>
    <span>Version {opened.version}</span>
    <ConversationAttachment attachment={opened.attachment} />
    {canAsk && !isTextAttachment(opened.attachment) && (
      <p>Preview only. This format cannot be sent to the agent.</p>
    )}
    {opened.check && <CheckResult grant={opened.check} filename={opened.attachment.filename} />}
  </>;
}

function Destinations({ sessions, entries, busy, choose }: {
  sessions: Session[];
  entries: Map<string, Entry>;
  busy: boolean;
  choose: (session: Session) => void;
}) {
  if (!sessions.length) return <p>No eligible sessions available.</p>;
  return <div className="border-t border-edge pt-(--layout-md)">
    <h3 className="type-navigation-title">Your linked sessions</h3>
    <ul aria-label="Your linked sessions" aria-busy={busy}>
      {sessions.map(session => {
        const entry = entries.get(session.value);
        const action = !entry ? 'Attach to' : 'reply' in entry ? 'View reply in' : 'Resume';
        return <li key={session.value}>
          <Button variant="plain" className="flex min-h-11 w-full items-center gap-(--layout-gap) text-left mouse:min-h-8 mouse:hover:bg-hover"
            disabled={busy} onClick={() => choose(session)}>
            <MessageIcon className="size-4 shrink-0" />
            <bdi className="truncate">{action} {session.label}</bdi>
          </Button>
        </li>;
      })}
    </ul>
  </div>;
}
