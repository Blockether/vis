import { createContext, useCallback, useContext, useEffect, useId, useRef, useState, type ReactNode } from 'react';
import { ShareIcon } from '@/components/Icons/Icons';
import { LIST_MARK } from '@/lib/ui/navigator-style';
import { SectionHeader } from '@/components/SectionHeader/SectionHeader';
import { Button } from '@/components/Button/Button';
import { Dialog, DialogContent } from '@/components/Dialog/Dialog';
import { sessionTitle } from '@/lib/draft-messages';
import type { GatewayClient } from '@/lib/gateway';
import { loadSigner } from '@/lib/identity-attach';
import { Refused, signIn, type Call, type OnRefused } from '@/lib/identity-client';
import { projectHistory, projects, projectSessions, record } from '@/lib/identity-people';
import { isMemberAt, readerAt, within } from '@/lib/identity-transport';
import { splitScreen } from '@/lib/split-screen';

const PrivateTranscript = splitScreen(
  async () => (await import('@/scenes/PrivateTranscript/PrivateTranscript')).PrivateTranscript,
  <output>Loading session…</output>,
).Screen;

const REFRESH_MS = 30_000;
const READ_MS = 15_000;

type Session = Awaited<ReturnType<typeof projectSessions>>[number];
type Messages = Awaited<ReturnType<typeof projectHistory>>;
type Group = { id: string; name: string; attribution: string; sessions: Session[] };
type Selection = { project: string; session: string; space?: string };
type Snapshot = { reader: string | null; groups: Group[]; revision: number; selected?: Selection; validatingSelection?: boolean };
type Catalogue = { base: string | undefined; groups: Group[]; scope: string; select: (selection: Selection) => void };
const SharedProjectCatalogue = createContext<Catalogue | null>(null);
const EMPTY: Snapshot = { reader: null, groups: [], revision: 0 };

function selectedSession(group: Group | undefined, selection: Selection | undefined) {
  return group?.sessions.find(row => row.id === selection?.session
    && (selection.space === undefined || row.spaces?.includes(selection.space)));
}
type Connect = (signal: AbortSignal, onRefused?: OnRefused) => Promise<Call>;

function openerId(scope: string, { project, session, space }: Selection) {
  return `${scope}-${encodeURIComponent(JSON.stringify([project, session, space]))}`;
}

function readGrants(call: Call) {
  return projects(async (operation, body) => {
    const answer = await call(operation, body);
    // Only the owner catalogue includes shares, even when there are none.
    if ('shares' in record(answer)) throw new Error('Not a member project list');
    return answer;
  });
}

function HistoryMessages({ connect, selection }: { connect: Connect; selection: Selection }) {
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
  }, [connect, project, session]);

  return messages === undefined ? <output>Loading session…</output>
    : messages === null ? <output>Session unavailable</output>
    : messages.length ? <PrivateTranscript messages={messages} /> : <p>No messages yet</p>;
}

function SharedHistory({ connect, revision, selection, title, attribution, close }: {
  connect: Connect; revision: number; selection: Selection; title?: string; attribution?: string; close: () => void;
}) {
  return <Dialog onOpenChange={close}>
    <DialogContent title={title ?? 'Session history'} subtitle={attribution} describeWithSubtitle manageFocus onClose={close}>
      <div className="p-(--layout-gutter)">
        {title === undefined ? <output>Loading session…</output>
          : <HistoryMessages key={revision} connect={connect} selection={selection} />}
      </div>
    </DialogContent>
  </Dialog>;
}

/** One member catalogue and history dialog serve both sidebar sections. */
export function SharedProjectsProvider({ client, children }: { client?: GatewayClient; children: ReactNode }) {
  const scope = useId();
  const base = client?.base;
  const reader = client?.isMember && isMemberAt(client.base) ? readerAt(client.base) : null;
  const signer = useRef<Promise<WebAssembly.Module> | null>(null);
  const [snapshot, setSnapshot] = useState(EMPTY);
  if (snapshot.reader !== reader) setSnapshot({ ...EMPTY, reader });
  const isCurrent = useCallback(() => base !== undefined && reader !== null
    && isMemberAt(base) && readerAt(base) === reader, [base, reader]);
  const connect: Connect = useCallback(async (signal, onRefused) => {
    if (!isCurrent()) throw new Error('Membership changed');
    signer.current ??= loadSigner().catch((error: unknown) => { signer.current = null; throw error; });
    const call = await within(signIn(await within(signer.current, signal), signal, onRefused), signal);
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
    function reset(validateSelection = false) {
      setSnapshot(current => current.reader === reader ? {
        ...current, groups: [], selected: validateSelection ? current.selected : undefined,
        validatingSelection: validateSelection && current.selected !== undefined,
      } : current);
    }
    function publish(update: (groups: Group[]) => Group[], { granted, refreshed, checking }: {
      granted?: Set<string>; refreshed?: string; checking?: string;
    }) {
      setSnapshot(current => {
        if (current.reader !== reader) return current;
        const groups = update(current.groups);
        const { selected } = current;
        const group = groups.find(group => group.id === selected?.project);
        const validatingSelection = selected !== undefined && (current.validatingSelection || checking === selected.project)
          && refreshed !== selected.project && (granted?.has(selected.project) ?? true);
        return { reader, groups, revision: current.revision + (selected && refreshed === selected.project ? 1 : 0),
          selected: validatingSelection || selectedSession(group, selected) ? selected : undefined, validatingSelection };
      });
    }
    function refresh() {
      if (!isCurrent() || navigator.onLine === false) {
        pending?.abort();
        reset();
        return;
      }
      if (document.visibilityState !== 'visible') return;
      pending?.abort();
      const controller = new AbortController();
      pending = controller;
      const signal = AbortSignal.any([controller.signal, AbortSignal.timeout(READ_MS)]);
      void connect(signal, (operation, body) => {
        // Hide the refused data before waiting for the login probe.
        if (signal.aborted) return;
        if (operation === 'projects') reset(true);
        if (operation === 'projects/sessions' && 'project' in body && typeof body.project === 'string') {
          const project = body.project;
          publish(groups => groups.filter(group => group.id !== project), { checking: project });
        }
      }).then(async call => {
        const grants = await readGrants(call).catch(error => {
          const unreadable = error && typeof error === 'object' && 'name' in error && error.name === 'SyntaxError';
          if (signal.aborted || !(error instanceof Refused || unreadable)) throw error;
          // A grant can change after the HTTP 200 headers, leaving no body to parse.
          // Keep the dialog, not its data, while asking for fresh grants once.
          reset(true);
          return readGrants(call);
        });
        if (controller.signal.aborted) return;
        const granted = new Set(grants.projects.map(project => project.id));
        publish(groups => groups.filter(group => granted.has(group.id)), { granted });
        const attribution = `Read-only · Shared by ${grants.owner ?? 'the gateway owner'}`;
        for (const { id, name } of grants.projects) {
          function settle(group?: Group) {
            if (controller.signal.aborted) return;
            // Apply this project's latest access and links without waiting for its peers.
            publish(groups => {
              const byId = new Map(groups.map(row => [row.id, row]));
              if (group) byId.set(id, group);
              else byId.delete(id);
              return Array.from(granted, key => byId.get(key)).filter(row => row !== undefined);
            }, { refreshed: id });
          }
          void projectSessions(call, id).then(
            sessions => settle({ id, name, attribution, sessions }),
            () => settle(),
          );
        }
      }).catch(() => {
        if (!controller.signal.aborted) reset();
      });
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

  const { groups, selected, validatingSelection, revision } = snapshot.reader === reader ? snapshot : EMPTY;
  const select = (selected?: Selection) => setSnapshot(current => {
    if (current.reader !== reader) return current;
    const group = current.groups.find(group => group.id === selected?.project);
    if (selected && !selectedSession(group, selected)) return current;
    return { ...current, selected, validatingSelection: false };
  });
  const openGroup = groups.find(group => group.id === selected?.project);
  const openRow = selectedSession(openGroup, selected);
  function close() {
    select();
    // Revalidation may have replaced the row that the dialog originally focused from.
    if (selected) document.getElementById(openerId(scope, selected))?.focus({ preventScroll: true });
  }
  return <SharedProjectCatalogue.Provider value={{ base, groups, scope, select }}>
    {children}
    {selected && (openRow || validatingSelection) && <SharedHistory attribution={openRow && openGroup?.attribution}
      key={JSON.stringify([selected.project, selected.session])} connect={connect} revision={revision} selection={selected}
      title={openRow && sessionTitle(openRow.title)} close={close} />}
  </SharedProjectCatalogue.Provider>;
}

function ReadOnlySession({ row, catalogue, selection }: { row: Session; catalogue: Catalogue; selection: Selection }) {
  const inSpace = selection.space !== undefined;
  return <Button id={openerId(catalogue.scope, selection)} variant="plain" nativeClick type="button" aria-haspopup="dialog"
    className={inSpace
      ? 'session-row-height flex w-full min-w-0 justify-start px-(--layout-gutter) type-navigation-detail hover:bg-panel-2'
      : 'flex session-row-height w-full min-w-0 items-center pl-layout-rail-wide pr-(--layout-gutter) text-left hover:bg-hover focus-visible:bg-hover focus-visible:outline-none focus-visible:ring-(length:--focus-width) focus-visible:ring-inset focus-visible:ring-accent-edge'}
    onClick={() => catalogue.select(selection)}>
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
    return <ReadOnlySession key={row.id} row={row} catalogue={catalogue}
      selection={{ project: group.id, session: row.id, space }} />;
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
          <span className={LIST_MARK} aria-hidden="true"><ShareIcon className="size-(--icon-row)" /></span>
          <div className="min-w-0">
            <h3 className="truncate type-navigation-detail emphasis-heading" title={group.name}><bdi>{group.name}</bdi></h3>
            <p className="truncate type-caption text-dialog-hint" title={group.attribution}>{group.attribution}</p>
          </div>
        </div>
      </SectionHeader>
      {group.sessions.map(row => <ReadOnlySession key={row.id} row={row} catalogue={catalogue}
        selection={{ project: group.id, session: row.id }} />)}
    </section>)}
  </div>;
}
