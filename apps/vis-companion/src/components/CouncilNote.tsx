import { useRef, useState } from 'react';
import { RecentSpaces, SpaceShortcut, type SpaceEntry } from './RecentSpaces';
import { Button } from './ui/button';
import { Checkbox } from './ui/checkbox';
import { Textarea } from './ui/textarea';

type Invitation = { space: string; from: string; ticket: string; sessions: { id: string; name: string }[] };
type Access = {
  check: () => Promise<Invitation | null>;
  decide: (ticket: string, sessions: string[] | null) => Promise<string | null>;
  visit: (space: string, session: string) => Promise<boolean>;
  open: () => Promise<{ text: string; sessions: string[] }>;
  ask?: (session: string, question: string) => Promise<string>;
};

function choices({ sessions }: Invitation) {
  return sessions.map(({ id, name }) => ({
    value: id,
    label: sessions.some(other => other.id !== id && other.name === name) ? `${name} (${id})` : name,
  }));
}

type Session = { value: string; label: string };
const maxQuestion = 2000;

export function CouncilNote({ access }: { access: Access }) {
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
      const { sessions } = invitation;
      if (!invitation.space.trim() || !invitation.from.trim() || !invitation.ticket || !Array.isArray(sessions) ||
          sessions.some(({ id, name }) => !id.trim() || !name.trim()) ||
          new Set(sessions.map(({ id }) => id)).size !== sessions.length) {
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
        {state.invitation.sessions.length === 0 && <p>No Personal sessions available.</p>}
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
          <Button disabled={busy || !state.selected.length} onClick={() => void run(true)}>Join Council</Button>
          <Button disabled={busy} onClick={() => void run(false)}>Decline</Button>
        </div>
      </>}
      {state.step === 'joined' && <SpaceView sessions={state.sessions} space={state.space} access={access} />}
    </section>
  );
}

function SpaceView({ sessions, space, access }: { sessions: Session[]; space: SpaceEntry; access: Access }) {
  const [view, show] = useState<'list' | 'thread' | 'closed'>('list');
  const [busy, setBusy] = useState(false);
  const started = useRef(false);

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
    show(allowed === true ? 'thread' : 'closed');
    started.current = false;
    setBusy(false);
  }

  if (view === 'closed') return <output>Space unavailable</output>;
  return <>
    <div hidden={view !== 'list'} aria-busy={busy} inert={busy}>
      <RecentSpaces spaces={[space]} onOpen={id => void visit(id, sessions[0])} />
      {sessions.map(session => (
        <div key={session.value} role="group" aria-label={session.label}>
          <bdi>{session.label}</bdi>
          <SpaceShortcut space={space} onOpen={id => void visit(id, session)} />
        </div>
      ))}
    </div>
    {view === 'thread' && <>
      <Button variant="link" onClick={() => show('list')}>Back to sessions</Button>
      <bdi>{space.name}</bdi>
      <SharedNote sessions={sessions} access={access} />
    </>}
  </>;
}

function preview(sessions: Session[], { text, sessions: eligible }: Awaited<ReturnType<Access['open']>>) {
  if (typeof text !== 'string' || !Array.isArray(eligible)) return null;
  const ids = new Set(eligible);
  const targets = sessions.filter(session => ids.has(session.value));
  if (targets.length !== eligible.length || ids.size !== eligible.length) return null;
  return { text, targets };
}

function SharedNote({ sessions, access }: { sessions: Session[]; access: Access }) {
  const [note, setNote] = useState<{ text: string; targets: Session[] } | null>();
  const [destination, select] = useState<Session>();
  const [busy, setBusy] = useState(false);
  const started = useRef(false);
  async function open() {
    if (started.current) return;
    started.current = true;
    setBusy(true);
    try {
      setNote(preview(sessions, await access.open()));
    } catch {
      setNote(null);
    }
    setBusy(false);
  }
  if (note === null) return <output>Note unavailable</output>;
  if (note === undefined) return <Button disabled={busy} onClick={() => void open()}>Open shared note</Button>;
  return <>
    <output className="whitespace-pre-wrap break-all">{note.text}</output>
    {access.ask && !destination && note.targets.map(session => (
      <Button key={session.value} onClick={() => select(session)}>Attach to {session.label}</Button>
    ))}
    {access.ask && destination && (
      <Attachment session={destination} ask={access.ask} remove={() => select(undefined)} />
    )}
  </>;
}

function Attachment({ session, ask, remove }: {
  session: Session; ask: NonNullable<Access['ask']>; remove: () => void;
}) {
  const [draft, setDraft] = useState('');
  const canSend = draft.length <= maxQuestion && !!draft.trim();
  const [reply, setReply] = useState<string>();
  const [busy, setBusy] = useState(false);
  const started = useRef(false);

  async function send() {
    if (!canSend || started.current) return;
    started.current = true;
    setBusy(true);
    let answer = '';
    try {
      answer = await ask(session.value, draft);
    } catch {
      answer = '';
    }
    setReply(answer.trim() ? answer : 'Agent unavailable');
    setBusy(false);
  }

  if (reply !== undefined) return <output aria-label="Agent reply" className="whitespace-pre-wrap break-all">{reply}</output>;
  return <>
    <p>Sending shares this note and your message with the model in <bdi>{session.label}</bdi>.</p>
    <Button disabled={busy} onClick={remove}>Remove attachment</Button>
    <Textarea aria-label="Message to agent" disabled={busy} maxLength={maxQuestion}
      value={draft} onChange={event => setDraft(event.target.value)} />
    <Button disabled={busy || !canSend} onClick={() => void send()}>Send to agent</Button>
  </>;
}
