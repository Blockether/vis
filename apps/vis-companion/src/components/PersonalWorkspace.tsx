import { useRef, useState, useSyncExternalStore } from 'react';
import { sessionTitle } from '../lib/draft-messages';
import type { HostFolders } from '../lib/owner-projects';
import { ProjectFolderSheet } from './ProjectFolderSheet';
import { MessageIcon } from './icons';
import { Button } from './ui/button';
import type { Workspace } from '../lib/personal-workspace';
import { PrivateTranscript, type History } from './PrivateTranscript';
import { CouncilAttachments } from './CouncilAttachments';
import { ManagedProjects } from './ManagedProjects';
import { PersonalAttachments } from './PersonalAttachments';
import { ProjectSharing } from './ProjectSharing';
import { RemoveMember } from './RemoveMember';
import { HeaderTally, HeaderTitle, NewSessionButton, SectionHeader } from './SessionNavigator';

type Props = { workspace: Workspace; onChange?: (page: Workspace | null) => void };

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
        <PrivateTranscript messages={history.messages} />
      )}
    </section>}
    <div ref={root} hidden={!!history}>
      <div className="grid min-w-0 grid-cols-1 gap-(--layout-lg) sm:grid-cols-[minmax(0,min(40%,var(--layout-inspector)))_minmax(0,1fr)]">
        {page.id !== null && <nav aria-label="Sessions" className="min-w-0 border-edge-strong sm:border-r sm:pr-(--layout-gutter)">
          <SectionHeader>
            <HeaderTitle name="Personal" />
            <HeaderTally count={sessions.length} unit="session" />
            {create && <NewSessionButton machine="Personal" disabled={busy} onPress={() => void run(create, change)} />}
          </SectionHeader>
          <ul aria-label="Personal sessions" className="face-app type-navigation-detail emphasis-label text-white">
            {sessions.map(({ id, title }) => {
              const label = sessionTitle(title);
              const row = 'flex min-h-11 w-full items-center gap-(--layout-gap) px-(--layout-gutter) mouse:min-h-8';
              const name = <><MessageIcon className="size-4 shrink-0" /><bdi className="truncate" title={label}>{label}</bdi></>;
              return <li key={id}>
                {open ? <Button nativeClick variant="plain" className={`${row} mouse:hover:bg-hover active:bg-hover`}
                  disabled={busy} onClick={() => void run(() => open(id), setHistory)}>{name}</Button>
                  : <span className={row}>{name}</span>}
              </li>;
            })}
          </ul>
        </nav>}
        <div className="flex min-w-0 flex-col gap-(--layout-lg) [overflow-wrap:anywhere]">
          {management && <CouncilAttachments access={management.council} />}
          {personal && <PersonalAttachments access={personal} />}
          {removal && <RemoveMember access={removal} />}
          {hostFolders && <HostPicker load={hostFolders} />}
          {management && <>
            <ManagedProjects access={management.managed} />
            <ProjectSharing access={management.sharing} />
          </>}
        </div>
      </div>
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
