import { useRef, useState, useSyncExternalStore } from 'react';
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
  const { sessions, create, removal, management, personal } = page;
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
    <SectionHeader>
      <HeaderTitle name="Personal" />
      <HeaderTally count={sessions.length} unit="session" />
      {create && <NewSessionButton machine="Personal" onPress={add} />}
    </SectionHeader>
    {removal && <RemoveMember access={removal} />}
    {management && <>
      <ManagedProjects access={management.managed} />
      <ProjectSharing access={management.sharing} />
      <CouncilAttachments access={management.council} />
    </>}
    {personal && <PersonalAttachments access={personal} />}
  </div>;
}
