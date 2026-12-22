import { useRef, useState, useSyncExternalStore } from 'react';
import { sessionTitle } from '../lib/draft-messages';
import type { HostFolders } from '../lib/owner-projects';
import { ProjectFolderSheet } from './ProjectFolderSheet';
import { Button } from './ui/button';
import type { Workspace } from '../lib/personal-workspace';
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
  const [page, setPage] = useState<Workspace | null>(workspace);
  const flight = useRef(false);
  const root = useRef<HTMLDivElement>(null);
  if (!page) return <output>Session unavailable</output>;
  const { sessions, create, removal, management, personal, hostFolders } = page;
  async function add() {
    if (!create || flight.current) return;
    flight.current = true;
    const updated = await create().catch(() => null);
    flight.current = false;
    if (workspace.signal.aborted || !root.current?.isConnected) return;
    setPage(updated);
    onChange?.(updated);
  }
  return <div ref={root}>
    {page.id !== null && <SectionHeader>
      <HeaderTitle name="Personal" />
      <HeaderTally count={sessions.length} unit="session" />
      {create && <NewSessionButton machine="Personal" onPress={add} />}
    </SectionHeader>}
    {page.id !== null && <ul aria-label="Personal sessions" className="face-app type-navigation-detail emphasis-label text-white">
      {sessions.map(({ id, title }) => {
        const label = sessionTitle(title);
        return <li key={id} className="flex min-h-11 items-center px-(--layout-gutter) mouse:min-h-8">
          <bdi className="truncate" title={label}>{label}</bdi>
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
  </div>;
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
