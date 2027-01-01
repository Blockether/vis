import { ConversationSidebar } from '@/components/ConversationSidebar/ConversationSidebar';
import { ConversationTabs } from '@/components/ConversationTabs/ConversationTabs';
import { ResizablePanel } from '@/components/ResizablePanel/ResizablePanel';
import { useEffect, useLayoutEffect, useRef, useState } from 'react';
import { changeSessionSharing, permissionRight, type SharedSession, type SessionShareAction, type SpaceAudience } from '@/lib/identity-chat';
import type { SpacePermission, SpaceRight } from '@/lib/wire.generated';
import { PrivateSpaceSession } from '@/scenes/PrivateSpaceSession/PrivateSpaceSession';
import { AppIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { Select } from '@/components/Select/Select';

const rightLabels: Record<SpaceRight, string> = {
  send: 'Send', direct: 'Direct', read: 'Read', interrupt: 'Interrupt', approve: 'Approve',
};
const rights: readonly SpaceRight[] = ['send', 'direct', 'read', 'interrupt', 'approve'];
const rightOptions = rights.map(value => ({ value, label: rightLabels[value] }));

function PersonRights({ person, title, pending, permissions, initialRight = 'send', update }: {
  person: string;
  initialRight?: SpaceRight;
  title: string;
  pending: boolean;
  permissions: SpacePermission[];
  update: (action: 'invite' | 'cancel' | 'revoke', right: SpaceRight) => void;
}) {
  const [right, setRight] = useState(initialRight);
  const permission = permissions.find(entry => permissionRight(entry) === right);
  const label = rightLabels[right];
  const summary = permissions.map(entry => `${rightLabels[permissionRight(entry)]} ${entry.state}`).join(' · ');
  const verb = permission?.state === 'granted' ? `Revoke ${label}` : permission?.state === 'invited' ? `Cancel ${label} invite` : `Invite ${label}`;
  return <div className="flex flex-wrap items-center gap-(--layout-sm) pt-(--layout-sm)">
    <div className="min-w-0 grow basis-36">
      <bdi className="block truncate" title={person}>{person}</bdi>
      <p className="type-label-compact text-dialog-hint">{summary || 'No rights granted or invited'}</p>
    </div>
    <Select aria-label={`Right for ${person} to ${title}`} value={right} options={rightOptions} disabled={pending}
      onValueChange={value => { const selected = rights.find(choice => choice === value); if (selected) setRight(selected); }} />
    <Button variant={permission?.state === 'granted' ? 'danger' : permission ? 'cancel' : 'outline'} disabled={pending} aria-label={`${verb} for ${person} to ${title}`}
      onClick={() => update(permission?.state === 'granted' ? 'revoke' : permission?.state === 'invited' ? 'cancel' : 'invite', right)}>{verb}</Button>
  </div>;
}

type Row = { id: string; title?: string | null };
export type Shortcuts = { load: (signal: AbortSignal) => Promise<Row[]>; open: (id: string) => void };

type SpaceTab = 'people' | 'sessions';

export function SpaceShortcuts({ docked, tab, onTab, onClose, mention, source, space, members, paused, sessions, failed, catalogEpoch, onChange, onRefusal }: {
  docked: boolean;
  tab: SpaceTab;
  onTab: (tab: SpaceTab) => void;
  onClose: () => void;
  mention?: (id: string) => boolean;
  source?: Shortcuts;
  space: string;
  members: SpaceAudience;
  paused: boolean;
  sessions?: SharedSession[];
  failed: boolean;
  catalogEpoch: number;
  onChange: (signal: AbortSignal) => () => void;
  onRefusal: () => void;
}) {
  const [visited, setVisited] = useState(false);
  if (tab === 'sessions' && !visited) setVisited(true);
  const tabs = useRef<HTMLDivElement>(null);
  useLayoutEffect(() => {
    if (!paused) tabs.current?.querySelector<HTMLElement>('[role="tab"][aria-selected="true"]')?.focus();
  }, [paused, tab, docked]);
  return <ResizablePanel hidden={paused} docked={docked} panelKey="space" resizeLabel="Resize Space sidebar">
    <ConversationSidebar label="Space sidebar" overlay={!docked} onEscape={onClose}>
      <ConversationTabs ref={tabs} label="Space sidebar" selected={tab}
        choices={[
          { id: 'people', label: 'People', icon: <AppIcon name="users" /> },
          { id: 'sessions', label: 'Sessions', icon: <AppIcon name="chat" /> },
        ]}
        onSelect={id => { if (id === 'people' || id === 'sessions') onTab(id); }}
        actions={<Button variant="close" aria-label="Close right sidebar" onClick={onClose} />}>
        {tab === 'people' && !paused && <ul className="min-h-0 flex-1 overflow-y-auto overscroll-contain">
          {members.people.map(person => <li key={person.id} className="flex items-center gap-(--layout-sm) border-b border-edge px-(--layout-md) py-(--layout-sm)">
            <span className="min-w-0 flex-1 wrap-anywhere"><bdi>{person.name}</bdi>{person.mine && ' · You'}</span>
            {!person.mine && mention && <Button variant="outline" aria-label={`Mention ${person.name}`}
              onClick={() => mention(person.id)}>Mention</Button>}
          </li>)}
        </ul>}
        {visited && <SessionSharing key={JSON.stringify([space, members.audience, catalogEpoch])}
          paused={paused || tab !== 'sessions'} {...{ source, space, members, sessions, failed, onChange, onRefusal }} />}
      </ConversationTabs>
    </ConversationSidebar>
  </ResizablePanel>;
}

type PrivateAccess = { session: string; revision: string; owner: string; viewer: string; direct: boolean; read: boolean; interrupt: boolean };

function privateAccess(item: SharedSession, members: SpaceAudience): PrivateAccess | undefined {
  const owner = members.people.find(person => person.id === item.owner);
  if (!owner || owner.mine || item.mine || !item.attached) return;
  const me = members.people.find(person => person.mine)?.id;
  if (!me || !item.permissions.every(permission => permission.human === me)) return;
  const granted = (right: SpaceRight) => item.permissions.some(entry => permissionRight(entry) === right && entry.state === 'granted');
  const direct = granted('direct');
  const read = granted('read');
  if (direct || read) return { session: item.session, revision: item.revision, owner: owner.id, viewer: me, direct, read, interrupt: granted('interrupt') };
}

function sameAccess(a?: PrivateAccess, b?: PrivateAccess) {
  return a && b && a.session === b.session && a.revision === b.revision && a.owner === b.owner && a.viewer === b.viewer &&
    a.direct === b.direct && a.read === b.read && a.interrupt === b.interrupt;
}

function SessionSharing({ source, space, members, paused, sessions, failed, onChange, onRefusal }: {
  source?: Shortcuts;
  space: string;
  members: SpaceAudience;
  paused: boolean;
  sessions?: SharedSession[];
  failed: boolean;
  onChange: (signal: AbortSignal) => () => void;
  onRefusal: () => void;
}) {
  const [selection, select] = useState<PrivateAccess>();
  if (selection && sessions && !sessions.some(item => sameAccess(selection, privateAccess(item, members)))) select(undefined);
  const [pending, setPending] = useState(false);
  const [unconfirmed, setUnconfirmed] = useState<{ retry?: { session: string; owner: string; human: string; right: SpaceRight } }>();
  const [rows, setRows] = useState<Row[]>();
  const [shortcutsFailed, setShortcutsFailed] = useState(false);
  const request = useRef<AbortController | null>(null);
  useEffect(() => () => request.current?.abort(), []);
  useEffect(() => {
    if (!source) return;
    const abort = new AbortController();
    void source.load(abort.signal).then(result => {
      if (!abort.signal.aborted) setRows(result);
    }, () => { if (!abort.signal.aborted) setShortcutsFailed(true); });
    return () => abort.abort();
  }, [source]);

  async function change(item: SharedSession, action: SessionShareAction, right?: SpaceRight, human?: string) {
    if (request.current || !sessions?.includes(item)) return;
    const abort = new AbortController();
    request.current = abort;
    setPending(true);
    setUnconfirmed(undefined);
    const finish = onChange(abort.signal);
    try {
      await changeSessionSharing({ space, audience: members.audience, session: item.session,
        revision: item.revision, action, ...(right && right !== 'send' ? { right } : {}),
        ...(human ? { human } : {}) }, abort.signal);
    } catch {
      if (!abort.signal.aborted) {
        const retry = right && human ? { session: item.session, owner: item.owner, human, right } : undefined;
        setUnconfirmed({ retry });
      }
    }
    request.current = null;
    finish();
    if (!abort.signal.aborted) setPending(false);
  }

  const me = members.people.find(person => person.mine)?.id;
  const others = members.people.filter(person => !person.mine);
  function action(item: SharedSession, name: SessionShareAction, label: string, text: string, right?: SpaceRight) {
    return <Button variant={name === 'attach' || name === 'invite' || name === 'accept' ? 'outline' : 'cancel'}
      disabled={pending} aria-label={label} onClick={() => void change(item, name, right)}>{text}</Button>;
  }

  function panel(access: PrivateAccess, title: string, paused = false) {
    return <PrivateSpaceSession {...access} {...{ space, title, paused, onRefusal }} audience={members.audience} />;
  }

  // Keep the selected panel's state during a failed check, but no catalog row or
  // private content. An authoritative roster or a refusal still drops access.
  const listed = sessions ?? (selection ? [selection] : []);
  return <section hidden={paused} aria-label="Session sharing" className="min-h-0 flex-1 overflow-y-auto overscroll-contain px-(--layout-md) pt-(--layout-sm) [&_button[data-shaped]:focus-visible]:ring-inset">
    <h4 className="type-navigation-section">Share in this Space</h4>
    <p className="type-label-compact text-dialog-hint">Attach an existing session, then invite people to each right separately. Send allows room mentions. Direct allows private messages. Read shows session questions, final answers, and turn status, without tools or files. Interrupt can stop a running turn you can see. Approve actions are not available here yet.</p>
    {unconfirmed && <p role="alert">Could not confirm the change. Check the current access before trying again.</p>}
    {failed ? <p role="alert">Could not load session access.</p> : !sessions
      ? <p role="status">Checking session access…</p> : !sessions.length && <p>No sessions available to share here.</p>}
    {listed.map(item => {
      if (!('permissions' in item)) {
        return <div key={item.session} hidden>{null}{panel(item, '', true)}</div>;
      }
      const title = item.title || 'Untitled session';
      const owner = members.people.find(person => person.id === item.owner);
      if (!owner || item.mine !== owner.mine) return null;
      const own = item.permissions.filter(permission => permission.human === me);
      if (!item.mine && (!item.attached || !own.length || own.length !== item.permissions.length)) return null;
      const access = privateAccess(item, members);
      const privateOpen = Boolean(sameAccess(selection, access));
      return <div key={item.session} className="border-b border-edge py-(--layout-sm) last:border-0">
        <div className="flex flex-wrap items-center gap-(--layout-sm)">
          <div className="min-w-0 grow basis-1/2">
            <bdi className="block truncate" title={title}>{title}</bdi>
            <p className="type-label-compact text-dialog-hint"><bdi>{owner.mine ? 'You' : owner.name}</bdi> · {item.attached ? 'Attached' : 'Not attached'}</p>
          </div>
          {item.mine && (item.attached ? action(item, 'detach', `Detach ${title}`, 'Detach') : action(item, 'attach', `Attach ${title}`, 'Attach'))}
          {access && <Button variant="outline" aria-expanded={privateOpen} disabled={pending}
            aria-label={`${privateOpen ? 'Close' : 'Open'} private session ${title}`} onClick={() => {
              select(privateOpen ? undefined : access);
            }}>{privateOpen ? 'Close private session' : 'Open private session'}</Button>}
        </div>
        {access && privateOpen && panel(access, title, pending || paused)}
        {!item.mine && <ul aria-label={`Rights for ${title}`} className="pb-(--layout-sm)">
          {own.map(entry => {
            const right = permissionRight(entry);
            const label = rightLabels[right];
            return <li key={right} className="flex flex-wrap items-center gap-(--layout-sm) pt-(--layout-sm)">
              <p className="type-label-compact min-w-0 grow">{label} {entry.state}</p>
              {entry.state === 'invited' ? <>
                {action(item, 'accept', `Accept ${label} for ${title}`, `Accept ${label}`, right)}
                {action(item, 'decline', `Decline ${label} for ${title}`, 'Decline', right)}
              </> : action(item, 'leave', `Leave ${label} for ${title}`, 'Leave', right)}
            </li>;
          })}
        </ul>}
        {item.mine && item.attached && others.map(person => {
          const label = others.some(other => other.id !== person.id && other.name === person.name) ? `${person.name} · ${person.id}` : person.name;
          const retry = unconfirmed?.retry;
          const initialRight = retry && retry.session === item.session && retry.owner === item.owner && retry.human === person.id ? retry.right : undefined;
          return <PersonRights key={person.id} person={label} title={title} pending={pending} initialRight={initialRight}
            permissions={item.permissions.filter(entry => entry.human === person.id)}
            update={(name, right) => void change(item, name, right, person.id)} />;
        })}
      </div>;
    })}
    {!paused && source && <div className="border-t border-edge py-(--layout-sm)">
      <h4 className="type-navigation-section">Private shortcuts</h4>
      {shortcutsFailed ? <p role="alert">Could not load private shortcuts.</p> : !rows ? <p role="status">Loading shortcuts…</p> : !rows.length && <p>No shortcuts yet.</p>}
      {rows?.map(({ id, title }) => {
        const label = title || `Untitled · ${id.slice(0, 8)}`;
        return <div key={id} className="flex flex-wrap items-center gap-(--layout-sm)">
          <bdi className="min-w-0 grow truncate" title={label}>{label}</bdi>
          <Button variant="outline" aria-label={`Open ${label}`} onClick={() => source.open(id)}>Open</Button>
        </div>;
      })}
    </div>}
  </section>;
}
