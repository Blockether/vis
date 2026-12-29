import { createContext, useCallback, useContext, useEffect, useRef, useState, type ReactNode } from 'react';
import { ShareIcon } from '../../components/icons';
import { PrivateTranscript } from '../../components/PrivateTranscript';
import { LIST_MARK, SectionHeader } from '../../components/SessionNavigator';
import { Button } from '../../components/ui/button';
import { Dialog, DialogContent } from '../../components/ui/dialog';
import { sessionTitle } from '../../lib/draft-messages';
import type { GatewayClient } from '../../lib/gateway';
import { loadSigner } from '../../lib/identity-attach';
import { signIn, type Call } from '../../lib/identity-client';
import { projectHistory, projects, projectSessions, record } from '../../lib/identity-people';
import { isMemberAt, readerAt, within } from '../../lib/identity-transport';

const REFRESH_MS = 30_000;
const READ_MS = 15_000;

type Session = Awaited<ReturnType<typeof projectSessions>>[number];
type Messages = Awaited<ReturnType<typeof projectHistory>>;
type Group = { id: string; name: string; attribution: string; sessions: Session[] };
type Selection = { project: string; session: string; space?: string };
type Snapshot = { reader: string | null; groups: Group[]; revision: number; selected?: Selection };
type Catalogue = { base: string | undefined; groups: Group[]; select: (selection: Selection) => void };
const SharedProjectCatalogue = createContext<Catalogue | null>(null);
const EMPTY: Snapshot = { reader: null, groups: [], revision: 0 };

function selectedSession(group: Group | undefined, selection: Selection | undefined) {
  return group?.sessions.find(row => row.id === selection?.session
    && (selection.space === undefined || row.spaces?.includes(selection.space)));
}
type Connect = (signal: AbortSignal) => Promise<Call>;

async function readGroups(call: Call, onGrants: (ids: Set<string>) => void) {
  const grants = await projects(async (operation, body) => {
    const answer = await call(operation, body);
    // Only the owner catalogue includes shares, even when there are none.
    if ('shares' in record(answer)) throw new Error('Not a member project list');
    return answer;
  });
  onGrants(new Set(grants.projects.map(project => project.id)));
  const attribution = `Read-only · Shared by ${grants.owner ?? 'the gateway owner'}`;
  const available = await Promise.all(grants.projects.map(async ({ id, name }) => {
    try {
      return { id, name, attribution, sessions: await projectSessions(call, id) };
    } catch {
      return null;
    }
  }));
  return available.filter(group => group !== null);
}

function SharedHistory({ connect, revision, selection, title, attribution, close }: {
  connect: Connect; revision: number; selection: Selection; title: string; attribution: string; close: () => void;
}) {
  const [messages, setMessages] = useState<Messages | null>();
  const { project, session } = selection;
  useEffect(() => {
    const controller = new AbortController();
    const signal = AbortSignal.any([controller.signal, AbortSignal.timeout(READ_MS)]);
    void connect(signal).then(call => projectHistory(call, project, session)).then(
      rows => { if (!controller.signal.aborted) setMessages(rows); },
      () => { if (!controller.signal.aborted) setMessages(null); },
    );
    return () => controller.abort();
  }, [connect, project, revision, session]);

  return <Dialog onOpenChange={close}>
    <DialogContent title={title} subtitle={attribution} describeWithSubtitle manageFocus onClose={close}>
      <div className="p-(--layout-gutter)">
        {messages === undefined ? <output>Loading session…</output>
          : messages === null ? <output>Session unavailable</output>
          : messages.length ? <PrivateTranscript messages={messages} /> : <p>No messages yet</p>}
      </div>
    </DialogContent>
  </Dialog>;
}

/** One member catalogue and history dialog serve both sidebar sections. */
export function SharedProjectsProvider({ client, children }: { client?: GatewayClient; children: ReactNode }) {
  const base = client?.base;
  const reader = client?.isMember && isMemberAt(client.base) ? readerAt(client.base) : null;
  const signer = useRef<Promise<WebAssembly.Module> | null>(null);
  const [snapshot, setSnapshot] = useState(EMPTY);
  if (snapshot.reader !== reader) setSnapshot({ ...EMPTY, reader });
  const isCurrent = useCallback(() => base !== undefined && reader !== null
    && isMemberAt(base) && readerAt(base) === reader, [base, reader]);
  const connect: Connect = useCallback(async signal => {
    if (!isCurrent()) throw new Error('Membership changed');
    signer.current ??= loadSigner().catch((error: unknown) => { signer.current = null; throw error; });
    const call = await within(signIn(await within(signer.current, signal), signal), signal);
    return async (operation, body) => {
      if (!isCurrent()) throw new Error('Membership changed');
      const reply = await within(call(operation, body), signal);
      if (!isCurrent()) throw new Error('Membership changed');
      return reply;
    };
  }, [isCurrent]);

  useEffect(() => {
    if (!reader) return;
    let pending: AbortController | undefined;
    function publish(groups: Group[]) {
      setSnapshot(current => {
        if (current.reader !== reader) return current;
        const { selected } = current;
        const group = groups.find(group => group.id === selected?.project);
        return { reader, groups, revision: current.revision + 1,
          selected: selectedSession(group, selected) ? selected : undefined };
      });
    }
    function refresh() {
      if (!isCurrent() || navigator.onLine === false) {
        pending?.abort();
        publish([]);
        return;
      }
      if (document.visibilityState !== 'visible') return;
      pending?.abort();
      const controller = new AbortController();
      pending = controller;
      const signal = AbortSignal.any([controller.signal, AbortSignal.timeout(READ_MS)]);
      void connect(signal).then(call => readGroups(call, granted => {
        if (controller.signal.aborted) return;
        // Drop withdrawn names and open history before waiting on other projects.
        setSnapshot(current => current.reader !== reader ? current : ({
          ...current,
          groups: current.groups.filter(group => granted.has(group.id)),
          selected: current.selected && granted.has(current.selected.project) ? current.selected : undefined,
        }));
      })).then(
        groups => { if (!controller.signal.aborted) publish(groups); },
        () => { if (!controller.signal.aborted) publish([]); },
      );
    }
    refresh();
    window.addEventListener('focus', refresh);
    window.addEventListener('online', refresh);
    window.addEventListener('offline', refresh);
    window.addEventListener('storage', refresh);
    document.addEventListener('visibilitychange', refresh);
    const timer = window.setInterval(refresh, REFRESH_MS);
    return () => {
      pending?.abort();
      window.clearInterval(timer);
      window.removeEventListener('focus', refresh);
      window.removeEventListener('online', refresh);
      window.removeEventListener('offline', refresh);
      window.removeEventListener('storage', refresh);
      document.removeEventListener('visibilitychange', refresh);
    };
  }, [connect, isCurrent, reader]);

  const { groups, selected } = snapshot.reader === reader ? snapshot : EMPTY;
  const select = (selected?: Selection) => setSnapshot(current => current.reader === reader ? { ...current, selected } : current);
  const openGroup = groups.find(group => group.id === selected?.project);
  const openRow = selectedSession(openGroup, selected);
  return <SharedProjectCatalogue.Provider value={{ base, groups, select }}>
    {children}
    {selected && openGroup && openRow && <SharedHistory attribution={openGroup.attribution} key={JSON.stringify([selected.project, selected.session])}
      connect={connect} revision={snapshot.revision} selection={selected}
      title={sessionTitle(openRow.title)} close={() => select()} />}
  </SharedProjectCatalogue.Provider>;
}

function ReadOnlySession({ row, onOpen, inSpace = false }: { row: Session; onOpen: () => void; inSpace?: boolean }) {
  return <Button variant="plain" nativeClick type="button" aria-haspopup="dialog"
    className={inSpace
      ? 'session-row-height flex w-full min-w-0 justify-start px-(--layout-gutter) type-navigation-detail hover:bg-panel-2'
      : 'flex session-row-height w-full min-w-0 items-center pl-layout-rail-wide pr-(--layout-gutter) text-left hover:bg-hover focus-visible:bg-hover focus-visible:outline-none focus-visible:ring-(length:--vis-focus-width) focus-visible:ring-inset focus-visible:ring-accent-edge'}
    onClick={onOpen}>
    <bdi className={inSpace ? 'min-w-0 truncate' : 'min-w-0 truncate type-navigation-copy'} title={sessionTitle(row.title)}>{sessionTitle(row.title)}</bdi>
  </Button>;
}

export function SharedSpaceProjectSessions({ base, space, exclude }: { base: string; space: string; exclude: Set<string> }) {
  const catalogue = useContext(SharedProjectCatalogue);
  if (!catalogue || catalogue.base !== base) return null;
  const seen = new Set(exclude);
  return catalogue.groups.flatMap(group => group.sessions.flatMap(row => {
    if (!row.spaces?.includes(space) || seen.has(row.id)) return [];
    seen.add(row.id);
    return <ReadOnlySession key={row.id} row={row} inSpace
      onOpen={() => catalogue.select({ project: group.id, session: row.id, space })} />;
  }));
}

/** Private project shares of a member on the gateway that serves Companion. */
export function SharedProjects() {
  const catalogue = useContext(SharedProjectCatalogue);
  if (!catalogue?.groups.length) return null;
  return <div role="group" aria-label="Shared projects">
    {catalogue.groups.map(group => <section key={group.id}>
      <SectionHeader>
        <div className="flex min-w-0 items-center gap-(--layout-gap) pl-(--layout-gutter) pr-(--layout-gutter)">
          <span className={LIST_MARK} aria-hidden="true"><ShareIcon className="size-(--vis-icon-row)" /></span>
          <div className="min-w-0">
            <h3 className="truncate type-navigation-detail emphasis-heading" title={group.name}><bdi>{group.name}</bdi></h3>
            <p className="truncate type-caption text-dialog-hint" title={group.attribution}>{group.attribution}</p>
          </div>
        </div>
      </SectionHeader>
      {group.sessions.map(row => <ReadOnlySession key={row.id} row={row}
        onOpen={() => catalogue.select({ project: group.id, session: row.id })} />)}
    </section>)}
  </div>;
}
