import { Activity, useEffect, useRef, useState } from 'react';

import { sessionTitle } from '../lib/draft-messages';
import type { Call } from '../lib/identity-client';
import { openSessions } from '../lib/identity-attach';
import { SharedSpaceChat } from './SharedSpaceChat';
import { memberCouncil, type LinkState } from '../lib/identity-council';
import {
  createPersonalSession, personal, personalHistory, projectHistory, projects, projectSessions, workspaceRole,
} from '../lib/identity-people';
import { CouncilFiles } from './CouncilFiles';
import { MessageIcon } from './icons';
import { PrivateTranscript } from './PrivateTranscript';
import { ProjectFiles } from './ProjectFiles';
import { Button } from './ui/button';
import { Textarea } from './ui/textarea';

type Row = Awaited<ReturnType<typeof projectSessions>>[number];
type Messages = Awaited<ReturnType<typeof projectHistory>>;
type Group = { id: string; name: string; personal: boolean; files: boolean; sessions: Row[] };
type Review = Awaited<ReturnType<ReturnType<typeof memberCouncil>['review']>>;

async function sharedGroups(call: Call): Promise<Group[]> {
  const shared = await projects(call);
  return Promise.all(shared.projects.map(async ({ id, name, files }) => (
    { id, name, files, personal: false, sessions: await projectSessions(call, id) }
  )));
}

async function load(call: Call, guest: boolean) {
  if (guest) return { groups: await sharedGroups(call), failed: false };
  const [own, shared] = await Promise.all([personal(call), sharedGroups(call).catch(() => null)]);
  const mine: Group = { id: own.id, name: 'Personal', personal: true, files: false, sessions: own.sessions };
  return { groups: [mine, ...shared ?? []], failed: shared === null };
}

function Council({ call, session }: { call: Call; session: string }) {
  const [state, setState] = useState<LinkState>();
  const [draft, setDraft] = useState('');
  const [review, setReview] = useState<Review>();
  const [busy, setBusy] = useState(false);
  const [notice, setNotice] = useState('');
  const [sent, setSent] = useState(0);

  useEffect(() => {
    let live = true;
    memberCouncil(call, session).status().then(
      next => { if (live) setState(next); },
      () => { if (live) setNotice('Council unavailable'); },
    );
    return () => { live = false; };
  }, [call, session]);

  function run(work: Promise<void>, failed: string) {
    setBusy(true);
    setNotice('');
    void work.catch(() => setNotice(failed)).then(() => setBusy(false));
  }
  const council = memberCouncil(call, session);
  const invite = () => run(council.invite().then(setState), 'Could not invite the owner. Try again.');
  const refresh = () => run(council.status().then(setState), 'Council unavailable');
  const check = () => run(council.review(draft).then(setReview), 'Could not prepare the file. Try again.');

  function cancel({ ticket }: Review) {
    setReview(undefined);
    run(council.cancel(ticket), 'The review was already closed.');
  }

  function send({ ticket }: Review) {
    // The gateway accepts one ticket once, so a failed Send needs a new review.
    setReview(undefined);
    run(council.send(ticket).then(() => {
      setDraft('');
      setNotice('Sent to the owner');
      setSent(value => value + 1);
    }), 'Could not confirm the send. Review the file again.');
  }

  return <section aria-label="Council" className="grid gap-(--layout-gap) border-t border-edge pt-(--layout-md)">
    <h3 className="type-navigation-title">Council</h3>
    {(state === 'none' || state === 'declined' || state === 'expired') && <>
      {state === 'declined' && <p>The owner declined the invitation.</p>}
      {state === 'expired' && <p>The invitation expired before the owner answered.</p>}
      <p>The owner sees your name and this invitation, not this session.</p>
      <Button disabled={busy} onClick={invite}>Invite the owner</Button>
    </>}
    {state === 'pending' && <>
      <p>Waiting for the owner to answer.</p>
      <Button disabled={busy} onClick={refresh}>Check again</Button>
    </>}
    {state === 'joined' && !review && <>
      <Textarea aria-label="File for the owner" placeholder="Write Markdown" value={draft} disabled={busy}
        onChange={event => setDraft(event.target.value)} />
      <Button disabled={busy || !draft.trim()} onClick={check}>Review</Button>
    </>}
    {state === 'joined' && review && <>
      <p>The owner will get exactly this file:</p>
      <h4><bdi>{review.name}</bdi></h4>
      <pre aria-label="File preview" className="overflow-x-auto whitespace-pre-wrap">{review.text}</pre>
      <div className="flex gap-(--layout-gap)">
        <Button disabled={busy} onClick={() => send(review)}>Send to the owner</Button>
        <Button variant="cancel" disabled={busy} onClick={() => cancel(review)}>Cancel</Button>
      </div>
    </>}
    {notice && <output>{notice}</output>}
    {state === 'joined' && <CouncilFiles key={sent} call={call} session={session} />}
  </section>;
}

function Transcript({ call, group, session }: { call: Call; group: Group; session: string }) {
  const [messages, setMessages] = useState<Messages | null>();
  useEffect(() => {
    let live = true;
    const read = group.personal
      ? personalHistory(call, group.id, session).then(history => history.messages)
      : projectHistory(call, group.id, session);
    read.then(
      rows => { if (live) setMessages(rows); },
      () => { if (live) setMessages(null); },
    );
    return () => { live = false; };
  }, [call, group, session]);
  if (messages === undefined) return <output>Loading session…</output>;
  // A withdrawn share must not leave the text on screen after a new read.
  if (!messages) return <output>Session unavailable</output>;
  return messages.length ? <PrivateTranscript messages={messages} /> : <p>No messages yet</p>;
}

/** The workspace of a member: their Personal sessions and projects shared read-only. */
export function MemberHome({ call, guest = false }: { call: Call; guest?: boolean }) {
  const created = useRef<{ project: string; session: string } | undefined>(undefined);
  const personalGroup = useRef<HTMLElement>(null);
  const [access, setAccess] = useState<'checking' | 'failed' | 'ready'>('checking');
  const [groups, setGroups] = useState<Group[] | null>();
  // Without a session, the files of the project are open.
  const [open, setOpen] = useState<{ project: string; session?: string }>();
  const [chat, setChat] = useState(false);
  const [round, setRound] = useState(0);
  const [busy, setBusy] = useState(false);
  const [notice, setNotice] = useState('');

  useEffect(() => {
    let live = true;
    async function refreshWorkspace() {
      const restricted = round === 0 ? guest : (await workspaceRole(call)) === 'guest';
      if (!live) return null;
      if (restricted) setGroups(current => current?.filter(group => !group.personal));
      return load(call, restricted);
    }
    void refreshWorkspace().catch(() => null).then(next => {
      if (!live) return;
      if (created.current) {
        const pending = created.current;
        created.current = undefined;
        setOpen(next?.groups.some(row => row.personal && row.id === pending.project) ? pending : undefined);
      }
      setGroups(next?.groups ?? null);
      setAccess(next?.failed ? 'failed' : 'ready');
    });
    return () => { live = false; };
  }, [call, guest, round]);

  function create(project: string) {
    setBusy(true);
    setNotice('');
    void createPersonalSession(call, project).then(
      session => {
        created.current = { project, session };
        reload();
      },
      () => setNotice('Could not create a session. Try again.'),
    ).then(() => setBusy(false));
  }

  function reload() {
    // Clear shared data immediately without unmounting a private draft.
    setGroups(current => current?.filter(group => group.personal));
    setAccess('checking');
    setNotice('');
    setRound(value => value + 1);
  }
  function returnToPersonal() {
    setOpen(undefined);
    personalGroup.current?.focus();
  }
  const refresh = <Button variant="link" onClick={reload}>Refresh</Button>;
  const openOwn = () => {
    setNotice('');
    openSessions().catch(() => setNotice('Could not open sessions. Try again.'));
  };
  if (groups === undefined) return <output>Loading workspace…</output>;
  if (!groups) return <><output>Workspace unavailable</output>{refresh}</>;
  const hasPersonal = groups.some(row => row.personal);
  const group = groups.find(({ id }) => id === open?.project);
  const session = group?.sessions.find(({ id }) => id === open?.session);
  return <>
    {chat && <SharedSpaceChat onBack={() => setChat(false)} />}
    <Activity mode={chat ? 'hidden' : 'visible'}>
    <div className="grid gap-(--layout-md) md:grid-cols-[minmax(0,18rem)_minmax(0,1fr)]">
    <nav aria-label="Sessions" className="grid content-start gap-(--layout-md)">
      {refresh}
      {access === 'failed' && <output>Shared projects unavailable. Refresh to try again.</output>}
      {hasPersonal && access !== 'checking' && <>
        <Button nativeClick variant="outline" onClick={openOwn}>Open sessions</Button>
        <Button variant="outline" onClick={() => setChat(true)}>Shared Space chat</Button>
      </>}
      {access !== 'checking' && groups.map(({ id, name, personal: own, files, sessions }) => (
        <section key={id} aria-label={name} ref={own ? personalGroup : undefined} tabIndex={own ? -1 : undefined}>
          <h2 className="type-navigation-title"><bdi>{name}</bdi></h2>
          {!own && <p>Read-only · Shared by the gateway owner</p>}
          {files && <Button aria-label={`Files in ${name}`} aria-pressed={open?.project === id && !open.session}
            onClick={() => setOpen({ project: id })}>Files</Button>}
          {own && <Button disabled={busy} onClick={() => create(id)}>New session</Button>}
          {!sessions.length && <p>No sessions</p>}
          <ul>
            {sessions.map(row => (
              <li key={row.id}>
                <Button variant="plain" aria-pressed={open?.project === id && open.session === row.id}
                  className="flex min-h-11 w-full items-center gap-(--layout-gap) text-left mouse:min-h-8 mouse:hover:bg-hover"
                  onClick={() => setOpen({ project: id, session: row.id })}>
                  <MessageIcon className="size-(--vis-icon-row) shrink-0" />
                  <bdi className="truncate">{sessionTitle(row.title)}</bdi>
                </Button>
              </li>
            ))}
          </ul>
        </section>
      ))}
      {notice && <output>{notice}</output>}
    </nav>
    {group?.files && open && !open.session
      ? <ProjectFiles key={`${group.id}/${round}`} call={call} project={group.id} />
      : group && session
      ? <Activity mode={access === 'checking' ? 'hidden' : 'visible'}><section aria-label="Session" className="grid min-w-0 content-start gap-(--layout-md)">
        <h2 className="type-navigation-title"><bdi>{sessionTitle(session.title)}</bdi></h2>
        {access !== 'checking' && <Transcript key={`${group.id}/${session.id}/${round}`} call={call} group={group} session={session.id} />}
        {group.personal && <Council key={session.id} call={call} session={session.id} />}
      </section></Activity>
      : access === 'checking' ? <output>Checking access…</output>
      : access === 'failed' ? null
      : open && !open.session && !group?.personal
      ? <div role="status">
        <p>{group ? 'You no longer have access to these files.' : 'You no longer have access to this project.'}</p>
        {hasPersonal && <Button variant="link" onClick={returnToPersonal}>Return to Personal</Button>}
      </div>
      : <p>{open ? 'Session unavailable' : groups.length ? 'Choose a session' : 'No shared projects'}</p>}
    </div>
    </Activity>
  </>;
}
