import { useEffect, useRef, useState } from 'react';
import { DropdownMenuItem, DropdownMenuNote } from '@/components/ui/dropdown-menu';
import { NewGroupIcon, ProjectsIcon } from './icons';
import type { Session, SessionGroup } from '../lib/wire.generated';
import type { GatewayClient } from '../lib/gateway';
import { sessionSpaces } from '../lib/fleet';
import { groupSwatch } from '../lib/group-colors';
import { notifySpaceChange } from '../lib/space-changes';

type SpacesClient = Pick<GatewayClient, 'base' | 'listSessionGroups' | 'setSessionInGroup'>;

export type SessionSpaces = {
  client: SpacesClient;
  session: Session;
  update: (row: Session) => void;
  /** Brings a Space of this session into view. */
  show?: () => void;
};

/** The live Spaces of the machine as menu rows. A Space in `memberOf` says that it is added. */
export function SpaceList({ client, memberOf, disabled, onSelect }: {
  client: Pick<GatewayClient, 'listSessionGroups'>;
  memberOf: readonly string[];
  disabled?: boolean;
  onSelect: (space: SessionGroup, isMember: boolean) => void;
}) {
  const [spaces, setSpaces] = useState<SessionGroup[] | null>(null);
  const [failed, setFailed] = useState(false);
  useEffect(() => {
    const control = new AbortController();
    client.listSessionGroups(control.signal).then(
      (page) => { if (!control.signal.aborted) setSpaces(page.groups); },
      () => { if (!control.signal.aborted) setFailed(true); },
    );
    return () => control.abort();
  }, [client]);
  if (failed) return <DropdownMenuNote role="status">Could not read the Spaces. Try again.</DropdownMenuNote>;
  if (spaces === null) return <DropdownMenuNote role="status">Reading the Spaces…</DropdownMenuNote>;
  if (spaces.length === 0) return <DropdownMenuNote role="status">No Spaces yet. Create one in the session list.</DropdownMenuNote>;
  const added = new Set(memberOf);
  return spaces.map((space) => {
    const isMember = added.has(space.id);
    return (
      <DropdownMenuItem
        size="sm"
        key={space.id}
        role="menuitemcheckbox"
        aria-checked={isMember}
        title={space.name}
        meta={isMember ? 'Added' : undefined}
        disabled={disabled}
        icon={<span aria-hidden className={`size-2.5 shrink-0 ${groupSwatch(space.color)}`} />}
        onSelect={() => onSelect(space, isMember)}
      />
    );
  });
}

/** Every Space with its mark for one session. A press adds the session or takes it out. */
export function SpaceChoices({ client, session, update }: Omit<SessionSpaces, 'show'>) {
  const [busy, setBusy] = useState(false);
  const [message, setMessage] = useState('');
  const live = useRef(true);
  useEffect(() => {
    live.current = true;
    return () => { live.current = false; };
  }, []);
  const toggle = (space: SessionGroup, isMember: boolean) => {
    setBusy(true);
    setMessage('');
    void client.setSessionInGroup(session.id, space.id, !isMember).then((row) => {
      notifySpaceChange(client.base, row);
      if (live.current) update(row);
    }, () => {
      if (live.current) setMessage('That did not reach the machine. Try again.');
    }).finally(() => {
      if (live.current) setBusy(false);
    });
  };
  return (
    <>
      <SpaceList client={client} memberOf={sessionSpaces(session)} disabled={busy} onSelect={toggle} />
      {message && <DropdownMenuNote role="status">{message}</DropdownMenuNote>}
    </>
  );
}

export function SessionSpaceActions({ spaces, onClose }: { spaces: SessionSpaces; onClose: () => void }) {
  const [isOpen, setIsOpen] = useState(false);
  const isFiled = sessionSpaces(spaces.session).length > 0;
  return (
    <>
      <DropdownMenuItem size="sm" title="Spaces…" icon={<NewGroupIcon className="size-3.5" />}
        aria-expanded={isOpen} onSelect={() => setIsOpen(!isOpen)} />
      {isOpen && <SpaceChoices client={spaces.client} session={spaces.session} update={spaces.update} />}
      {isFiled && spaces.show && <DropdownMenuItem size="sm" title="Show in Spaces"
        icon={<ProjectsIcon className="size-3.5" />} onSelect={() => { onClose(); spaces.show?.(); }} />}
    </>
  );
}
