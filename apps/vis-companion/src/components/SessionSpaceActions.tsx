import { useEffect, useRef, useState } from 'react';
import { DropdownMenuItem, DropdownMenuNote } from '@/components/ui/dropdown-menu';
import { NewGroupIcon, ProjectsIcon } from './icons';
import type { Session, SessionGroup } from '../lib/types';
import type { GatewayClient } from '../lib/gateway';
import { groupSwatch } from '../lib/group-colors';
import { notifySpaceChange } from '../lib/space-changes';

export type SessionSpaces = {
  client: Pick<GatewayClient, 'base' | 'session' | 'listSessionGroups' | 'assignSessionGroup'>;
  session: Session;
  update: (row: Session) => void;
  /** Brings the Space of this session into view. */
  show?: () => void;
};

const changed = 'The session changed. Reopen the menu and try again.';

async function changeSpace(
  client: SessionSpaces['client'], session: Session, id: string | null | undefined, signal: AbortSignal,
) {
  if (!session.root || !session.project_id) return;
  if (id === undefined) {
    const page = await client.listSessionGroups(session.root, signal);
    if (page.project_id !== session.project_id) throw new Error(changed);
    return { groups: page.groups.filter(space => space.project_id === session.project_id &&
      space.archived_at == null && space.id !== session.group_id) };
  }
  const current = await client.session(session.id, signal);
  if (signal.aborted) return;
  if (current.id !== session.id || current.project_id !== session.project_id ||
    current.root !== session.root || current.group_id !== session.group_id || current.archived_at != null) {
    throw new Error(changed);
  }
  const row = await client.assignSessionGroup(session.id, id);
  if (signal.aborted) return;
  notifySpaceChange(client.base, session.root, row);
  return { row };
}

function useSpaceActions({ client, session, update }: SessionSpaces, close: () => void) {
  const [choices, setChoices] = useState<SessionGroup[] | null>(null);
  const [message, setMessage] = useState('');
  const [busy, setBusy] = useState(false);
  const request = useRef<AbortController | null>(null);
  useEffect(() => () => { request.current?.abort(); }, [client]);

  function run(id?: string | null) {
    if (request.current || !session.root || !session.project_id) return;
    const controller = new AbortController();
    const { signal } = controller;
    request.current = controller;
    setBusy(true);
    setMessage('');
    void changeSpace(client, session, id, signal).then(result => {
      if (signal.aborted || !result) return;
      if (result.groups) {
        setChoices(result.groups);
        if (!result.groups.length) setMessage('No other Spaces in this project.');
      } else {
        update(result.row);
        close();
      }
    }, (cause: unknown) => {
      if (!signal.aborted) setMessage(cause instanceof Error && cause.message === changed ? changed : 'Could not access Spaces. Try again.');
    }).finally(() => {
      request.current = null;
      if (!signal.aborted) setBusy(false);
    });
  }
  return { choices, setChoices, busy, message, run };
}

export function SessionSpaceActions({ spaces, onClose }: { spaces: SessionSpaces; onClose: () => void }) {
  const { choices, setChoices, busy, message, run } = useSpaceActions(spaces, onClose);
  const linked = Boolean(spaces.session.group_id);
  return (
    <>
      <DropdownMenuItem size="sm" title={linked ? 'Move to Space…' : 'Add to Space…'}
        icon={<NewGroupIcon className="size-3.5" />} disabled={busy} aria-expanded={Boolean(choices?.length)}
        onSelect={() => choices?.length ? setChoices(null) : void run()} />
      {choices?.map(space => (
        <DropdownMenuItem size="sm" key={space.id} title={space.name} disabled={busy}
          icon={<span aria-hidden className={`size-2.5 shrink-0 ${groupSwatch(space.color)}`} />}
          onSelect={() => void run(space.id)} />
      ))}
      {linked && spaces.show && <DropdownMenuItem size="sm" title="Show in Spaces"
        icon={<ProjectsIcon className="size-3.5" />} onSelect={() => { onClose(); spaces.show?.(); }} />}
      {linked && <DropdownMenuItem size="sm" title="Remove from Space" disabled={busy}
        icon={<ProjectsIcon className="size-3.5" />} onSelect={() => void run(null)} />}
      {message && <DropdownMenuNote role="status">{message}</DropdownMenuNote>}
    </>
  );
}
