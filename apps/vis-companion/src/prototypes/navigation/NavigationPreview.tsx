import { useState, type ReactNode } from 'react';

import {
  AppsIcon, AutomationsIcon, ChevronIcon, FastIcon, PencilIcon, PlusIcon, ProjectsIcon,
  SearchIcon, SendIcon, SettingsIcon, PinIcon, TimelineIcon,
} from '../../components/icons';
import { DialogContent, Dialog } from '@/components/ui/dialog';
import { Button } from '@/components/ui/button';
import { Input } from '@/components/ui/input';
import { SearchInput } from '@/components/ui/search-input';
import { Item } from '@/components/ui/item';
import { Toggle } from '@/components/ui/toggle';
import { automations, destinations, machines, projects, sessions, type Destination, type Machine, type Session } from './navigation-data';

const icons = {
  sessions: ProjectsIcon, board: AppsIcon, automations: AutomationsIcon, improve: PencilIcon,
  usage: TimelineIcon, settings: SettingsIcon, search: SearchIcon, commands: FastIcon,
};

export function PreviewShell({ children, phone }: { children: ReactNode; phone?: boolean }) {
  return (
    <div data-viewport-shell className={`relative isolate mx-auto flex min-h-0 min-w-0 overflow-hidden bg-page text-white ${phone ? 'h-[min(100dvh,844px)] w-full max-w-[390px]' : 'h-dvh w-full'}`}>
      {children}
    </div>
  );
}

export function DestinationIcon({ id, className }: { id: Destination; className?: string }) {
  const Icon = icons[id];
  return <Icon className={className ?? 'size-4'} />;
}

export function Badge({ id, overlay }: { id: Destination; overlay?: boolean }) {
  const { badge, badgeLabel } = destinations[id];
  if (!badge) return null;
  return (
    <span title={badgeLabel} className={`grid h-4 min-w-4 place-items-center bg-accent px-(--layout-hairline) face-app type-counter rhythm-icon text-accent-foreground ${overlay ? 'absolute -right-1 -top-0.5' : ''}`}>
      <span aria-hidden="true">{badge}</span><span className="sr-only">{badgeLabel}</span>
    </span>
  );
}

export function DestinationButton({ id, onClick, current, label }: {
  id: Destination; onClick: () => void; current?: boolean; label?: string;
}) {
  const name = label ?? destinations[id].label;
  const detail = destinations[id].badgeLabel;
  return (
    <Button size="icon" aria-label={name} title={detail ? `${name} · ${detail}` : name} aria-description={detail || undefined} aria-current={current ? 'page' : undefined} onClick={onClick} variant={current ? 'default' : 'outline'} className={current ? 'border-l border-accent' : ''}>
      <DestinationIcon id={id} />
      <Badge id={id} overlay />
    </Button>
  );
}

const statusClass = { live: 'bg-ok', unread: 'bg-accent', waiting: 'bg-warn', idle: 'bg-edge-strong' };

export function SessionRow({ session, current, onSelect }: { session: Session; current: boolean; onSelect: (session: Session) => void }) {
  return (
    <Item size="sm" selected={current} aria-current={current ? 'page' : undefined} onClick={() => onSelect(session)}>
      <span className={`size-1.5 shrink-0 ${statusClass[session.state]}`} role="img" aria-label={session.state} />
      <span className="min-w-0 flex-1 truncate type-navigation-detail">{session.title}</span>
      <span className="shrink-0 face-app type-navigation-caption text-footer-muted">{session.age}</span>
    </Item>
  );
}

export function SessionList({ active, onSelect }: { active: Session; onSelect: (session: Session) => void }) {
  const [filter, setFilter] = useState<Machine | 'all'>('all');
  const visible = sessions.filter((session) => filter === 'all' || session.machine === filter);
  return (
    <section aria-label="Session list" className="flex min-h-0 min-w-0 flex-1 flex-col overflow-hidden">
      <header className="border-b border-edge px-(--layout-md) pb-(--layout-md) pt-(--layout-sm)">
        <div className="mb-(--layout-sm) flex items-center justify-between">
          <h2 className="type-navigation-detail emphasis-strong">Sessions</h2>
          <Button size="icon" variant="outline" aria-label="New session" disabled><PlusIcon className="size-4" /></Button>
        </div>
        <div aria-label="Machine filter" role="group" className="flex gap-(--layout-compact) overflow-x-auto py-(--layout-xs)">
          <Toggle pressed={filter === 'all'} onClick={() => setFilter('all')}>All machines</Toggle>
          {machines.map((machine) => (
            <Toggle key={machine.id} title={machine.address} aria-description={machine.id === 'remote' ? machine.address : undefined} pressed={filter === machine.id} onClick={() => setFilter(machine.id)} className="max-w-34">
              <span className="truncate">{machine.name}</span>
            </Toggle>
          ))}
        </div>
      </header>
      <div className="min-h-0 flex-1 overflow-auto py-(--layout-sm)">
        {projects.map((project) => {
          const rows = visible.filter((session) => session.project === project.id);
          if (rows.length === 0) return null;
          return (
            <details key={project.id} open className="border-b border-edge pb-(--layout-xs)">
              <summary className="flex min-h-9 cursor-pointer list-none items-center gap-(--layout-gap) px-(--layout-md) type-navigation-detail emphasis-strong text-footer-strong hover:text-white">
                <ProjectsIcon className="size-4" />{project.name}
                <span className="ml-auto type-navigation-caption emphasis-regular text-footer-muted">{rows.length}</span>
              </summary>
              <div className="px-(--layout-md) pb-(--layout-xs) face-app type-navigation-caption text-footer-muted">{project.path}</div>
              {rows.map((session) => <SessionRow key={session.id} session={session} current={session.id === active.id} onSelect={onSelect} />)}
            </details>
          );
        })}
      </div>
    </section>
  );
}

export function SessionFooter() {
  return (
    <div className="flex flex-wrap justify-between gap-x-(--layout-gap) gap-y-(--layout-xs) border-t border-edge px-(--layout-md) py-(--layout-sm) face-app type-navigation-caption text-footer-muted">
      <span><kbd>C-x s s</kbd> / <kbd>C-x p</kbd></span><span>2,813 sessions · 2 machines</span>
    </div>
  );
}

export function MainPane({ view, session, leading }: { view: Destination; session: Session; leading?: ReactNode }) {
  const project = projects.find(({ id }) => id === session.project);
  const machine = machines.find(({ id }) => id === session.machine);
  return (
    <main className="flex min-w-0 flex-1 flex-col overflow-hidden bg-page">
      <header className="flex min-h-12 shrink-0 items-center gap-(--layout-gap) border-b border-edge bg-panel px-(--layout-md) sm:px-(--layout-lg)">
        {leading}
        <div className="min-w-0">
          <h1 className="truncate type-navigation-detail emphasis-strong">{view === 'sessions' ? session.title : destinations[view].label}</h1>
          <p className="truncate face-app type-navigation-caption text-footer-muted">{view === 'sessions' ? `${project?.name} / ${machine?.name}` : 'Vis'}</p>
        </div>
      </header>
      {view === 'sessions' ? <Transcript session={session} /> : (
        <div className="min-h-0 flex-1 overflow-auto p-(--layout-lg) sm:p-(--layout-action)">
          <div className="mx-auto max-w-4xl"><DestinationContent view={view} /></div>
        </div>
      )}
    </main>
  );
}

function Transcript({ session }: { session: Session }) {
  return (
    <>
      <div className="min-h-0 flex-1 overflow-auto px-(--layout-lg) py-(--layout-xxl) sm:px-(--layout-action) sm:py-(--layout-button)">
        <article className="mx-auto grid max-w-3xl gap-(--layout-xxl)">
          <div className="flex items-center gap-(--layout-md) face-app type-navigation-caption text-footer-muted">
            <span className="h-px flex-1 bg-edge" /> Today · 10:42 <span className="h-px flex-1 bg-edge" />
          </div>
          <section className="ml-auto grid max-w-lg gap-(--layout-gap) border border-edge bg-you-message p-(--layout-md) rhythm-reading text-you-message-foreground sm:p-(--layout-lg)">
            <h2 className="face-app type-navigation-caption emphasis-strong casing-heading spacing-label text-you-role">You</h2>
            <p>{session.request}</p>
          </section>
          <section className="grid gap-(--layout-md) rhythm-reading text-vis-message">
            <h2 className="face-app type-navigation-caption emphasis-strong casing-heading spacing-label text-vis-role">Vis</h2>
            <div className="flex items-center gap-(--layout-gap) border border-code-edge bg-code px-(--layout-md) py-(--layout-sm) face-app type-navigation-caption text-code-foreground">
              <ChevronIcon className="size-3" /> 3 steps completed
            </div>
            <p>{session.answer}</p>
            {session.id === 'nav' && <p>Machines stay a filter for sessions. Board and Automations open their own views without changing the selected session.</p>}
          </section>
        </article>
      </div>
      <div className="border-t border-edge bg-panel px-(--layout-md) py-(--layout-md) sm:px-(--layout-xl)">
        <div className="mx-auto flex max-w-3xl items-center gap-(--layout-gap)">
          <Input aria-label="Message preview" placeholder="Write a message…" className="min-w-0 flex-1" />
          <Button size="icon" variant="outline" aria-label="Send message" disabled><SendIcon className="size-4" /></Button>
        </div>
      </div>
    </>
  );
}

function DestinationContent({ view }: { view: Exclude<Destination, 'sessions'> }) {
  const [query, setQuery] = useState('');
  if (view === 'automations') return (
    <>
      <p className="mb-(--layout-lg) type-navigation-detail text-footer-muted">3 active automations across 2 machines.</p>
      <ul className="divide-y divide-edge border border-edge bg-panel">
        {automations.map(({ name, machine, schedule, status }) => (
          <li key={name} className="flex flex-wrap items-center justify-between gap-(--layout-gap) p-(--layout-md)">
            <div className="min-w-0"><p className="type-navigation-detail emphasis-strong">{name}</p><p className="type-navigation-caption text-footer-muted">{machine} · {schedule}</p></div>
            <span className="border border-edge px-(--layout-sm) py-(--layout-xs) face-app type-navigation-caption text-ok-ink">{status}</span>
          </li>
        ))}
      </ul>
    </>
  );
  if (view === 'board') return (
    <>
      <p className="mb-(--layout-lg) type-navigation-detail text-footer-muted">Vis Companion · Sprint 24</p>
      <div className="grid gap-(--layout-md) sm:grid-cols-3">
        <BoardColumn title="Ready" tasks={['Phone navigation', 'Extension quick start']} />
        <BoardColumn title="In progress" tasks={['Companion navigation', 'Sidebar peek']} />
        <BoardColumn title="Done" tasks={['React Compiler checks']} />
      </div>
    </>
  );
  if (view === 'settings') return <SettingsContent />;
  if (view === 'search') return (
    <div className="grid gap-(--layout-gap)">
      <SearchInput onClear={() => setQuery('')} aria-label="Search sessions" placeholder="Search sessions" value={query} onChange={(event) => setQuery(event.target.value)} />
      {sessions.filter(({ title }) => title.toLowerCase().includes(query.toLowerCase())).map(({ id, title }) => (
        <p key={id} className="border-b border-edge py-(--layout-sm) type-navigation-detail">{title}</p>
      ))}
    </div>
  );
  const copy = {
    improve: ['Review a suggestion', 'Keep the current session selected when a destination opens.'],
    usage: ['Usage this week', '24 sessions and 18 completed automation runs.'],
    commands: ['Global commands', 'C-x s s · Find a session'],
  }[view];
  return <section className="grid gap-(--layout-gap) border border-edge bg-panel p-(--layout-lg)"><h2 className="emphasis-strong">{copy[0]}</h2><p className="type-navigation-detail text-footer-muted">{copy[1]}</p></section>;
}

function BoardColumn({ title, tasks }: { title: string; tasks: readonly string[] }) {
  return (
    <section className="border border-edge bg-panel p-(--layout-md)">
      <h2 className="mb-(--layout-md) type-navigation-detail emphasis-strong">{title} <span className="type-navigation-caption emphasis-regular text-footer-muted">{tasks.length}</span></h2>
      <ul className="grid gap-(--layout-gap)">{tasks.map((task) => <li key={task} className="border border-edge bg-panel-2 p-(--layout-sm) type-navigation-detail">{task}</li>)}</ul>
    </section>
  );
}

function SettingsContent() {
  return (
    <dl className="divide-y divide-edge border border-edge bg-panel type-navigation-detail">
      <div className="flex justify-between gap-(--layout-gap) p-(--layout-md)"><dt>Appearance</dt><dd className="text-footer-muted">Follow system</dd></div>
      <div className="flex justify-between gap-(--layout-gap) p-(--layout-md)"><dt>Machines</dt><dd className="text-footer-muted">2 connected</dd></div>
      <div className="flex justify-between gap-(--layout-gap) p-(--layout-md)"><dt>Notifications</dt><dd className="text-footer-muted">On</dd></div>
    </dl>
  );
}

export function SettingsOverlay({ onClose }: { onClose: () => void }) {
  return (
    <Dialog onOpenChange={onClose} variant="fit">
      <DialogContent title="Settings" closeLabel="Close settings" onClose={onClose} manageFocus>
        <div className="p-(--layout-lg)"><SettingsContent /></div>
      </DialogContent>
    </Dialog>
  );
}

export function BackButton({ onClick }: { onClick: () => void }) {
  return <Button variant="ghost" onClick={onClick}><span className="flex items-center gap-(--layout-gap)"><ChevronIcon back className="size-3" />Back</span></Button>;
}

export function PinnedIcon() {
  return <PinIcon className="size-4" />;
}
