import { useRef, useState, useSyncExternalStore } from 'react';
import { sessionTitle } from '../lib/draft-messages';
import type { HostFolders } from '../lib/owner-projects';
import { ProjectFolderSheet } from './ProjectFolderSheet';
import { Button } from './ui/button';
import type { Workspace } from '../lib/personal-workspace';
import type { TranscriptTurn } from '../lib/types';
import { StoredTurnRow } from './TranscriptRows';
import { CouncilAttachments } from './CouncilAttachments';
import { ManagedProjects } from './ManagedProjects';
import { PersonalAttachments } from './PersonalAttachments';
import { ProjectSharing } from './ProjectSharing';
import { RemoveMember } from './RemoveMember';
import { HeaderTally, HeaderTitle, NewSessionButton, SectionHeader } from './SessionNavigator';

type Props = { workspace: Workspace; onChange?: (page: Workspace | null) => void };
type History = Awaited<ReturnType<NonNullable<Workspace['open']>>>;

export function PersonalWorkspace({ workspace, onChange }: Props) {
  const { signal } = workspace;
  const closed = useSyncExternalStore(notify => {
    signal.addEventListener('abort', notify);
    return () => signal.removeEventListener('abort', notify);
  }, () => signal.aborted);
  const [scope, setScope] = useState({ workspace, key: 0 });
  if (scope.workspace !== workspace) {
    setScope({ workspace, key: scope.key + 1 });
    return null;
  }
  if (closed) return <output>Session unavailable</output>;
  return <Project key={scope.key} workspace={workspace} onChange={onChange} />;
}

function messageRows(messages: History['messages']) {
  return messages.map(({ turn_id, question, answer }) => {
    const turn: TranscriptTurn = {
      turn_id,
      request: question,
      status: 'completed',
      // Private history supplies text only. Never resolve embedded Markdown images.
      content: answer === null ? [] : [{ id: turn_id, type: 'conversation', phase: 'answer', text: answer }],
    };
    return <li key={turn_id}><StoredTurnRow turn={turn} requestOnly={answer === null} settled whole /></li>;
  });
}

function Project({ workspace, onChange }: Props) {
  const [replacement, setPage] = useState<Workspace | null>();
  const page = replacement === undefined ? workspace : replacement;
  const [history, setHistory] = useState<History>();
  const [busy, setBusy] = useState(false);
  const flight = useRef(false);
  const root = useRef<HTMLDivElement>(null);
  if (!page) return <output>Session unavailable</output>;
  const { sessions, create, open, removal, management, personal, hostFolders } = page;
  function change(updated: Workspace | null) {
    setPage(updated);
    onChange?.(updated);
  }
  async function run<T>(request: () => Promise<T>, apply: (result: T) => void) {
    if (history || flight.current) return;
    flight.current = true;
    setBusy(true);
    let updated: T | null;
    try {
      updated = await request();
    } catch {
      updated = null;
    }
    flight.current = false;
    if (workspace.signal.aborted || !root.current?.isConnected) return;
    setBusy(false);
    if (updated === null) change(null);
    else apply(updated);
  }
  return <>
    {history && <section aria-label="Session history" className="flex flex-col gap-(--layout-gap)">
      <Button nativeClick variant="link" onClick={() => setHistory(undefined)}>Back to Personal</Button>
      <h2 className="type-navigation-title wrap-anywhere"><bdi>{sessionTitle(history.title)}</bdi></h2>
      {history.messages.length === 0 ? <p>No messages yet</p> : (
        <ol className="flex flex-col gap-(--layout-gap)">
          {messageRows(history.messages)}
        </ol>
      )}
    </section>}
    <div ref={root} hidden={!!history}>
      {page.id !== null && <SectionHeader>
        <HeaderTitle name="Personal" />
        <HeaderTally count={sessions.length} unit="session" />
        {create && <NewSessionButton machine="Personal" disabled={busy} onPress={() => void run(create, change)} />}
      </SectionHeader>}
      {page.id !== null && <ul aria-label="Personal sessions" className="face-app type-navigation-detail emphasis-label text-white">
        {sessions.map(({ id, title }) => {
          const label = sessionTitle(title);
          const row = 'flex min-h-11 w-full items-center px-(--layout-gutter) mouse:min-h-8';
          const name = <bdi className="truncate" title={label}>{label}</bdi>;
          return <li key={id}>
            {open ? <Button nativeClick variant="plain" className={`${row} mouse:hover:bg-hover active:bg-hover`}
              disabled={busy} onClick={() => void run(() => open(id), setHistory)}>{name}</Button>
              : <span className={row}>{name}</span>}
          </li>;
        })}
      </ul>}
      {removal && <RemoveMember access={removal} />}
      {hostFolders && <HostPicker load={hostFolders} />}
      {management && <>
        <ManagedProjects access={management.managed} />
        <ProjectSharing access={management.sharing} />
        <CouncilAttachments access={management.council} />
      </>}
      {personal && <PersonalAttachments access={personal} />}
    </div>
  </>;
}

function HostPicker({ load }: { load: () => Promise<HostFolders> }) {
  const [folders, setFolders] = useState<HostFolders>();
  const [message, setMessage] = useState('');
  const [busy, setBusy] = useState(false);
  const flight = useRef(false);

  async function run(operation: () => Promise<HostFolders | string>) {
    if (flight.current) return;
    flight.current = true;
    setBusy(true);
    setMessage('');
    setFolders(undefined);
    try {
      const result = await operation();
      if (typeof result === 'string') setMessage('Selected ' + result);
      else setFolders(result);
    } catch {
      setMessage('Host folders unavailable');
    }
    setBusy(false);
    flight.current = false;
  }

  return <>
    <Button nativeClick disabled={busy || !!folders} onClick={() => void run(load)}>Choose host folder</Button>
    {folders && <ProjectFolderSheet
      label="Host" mode="pick" at={null} startAt="/" knownRoots={new Set()} client={folders}
      onCancel={() => setFolders(undefined)} onChoose={path => run(() => folders.choose(path))}
    />}
    <output>{message}</output>
  </>;
}
