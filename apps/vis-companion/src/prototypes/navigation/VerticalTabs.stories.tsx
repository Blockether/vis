import type { Meta, StoryObj } from '@storybook/react-vite';
import { useState } from 'react';
import { expect, userEvent, within } from 'storybook/test';

import { ProjectsIcon, SidebarIcon } from '../../components/icons';
import { Button, IconButton } from '../../components/ui';
import { DestinationButton, MainPane, PinnedIcon, PreviewShell, SessionRow, SettingsOverlay } from './NavigationPreview';
import { projects, sessions, type Destination, type Session } from './navigation-data';

function VerticalLayout() {
  const [session, setSession] = useState<Session>(sessions[0]);
  const [view, setView] = useState<Destination>('sessions');
  const [open, setOpen] = useState(true);
  const [peek, setPeek] = useState(false);
  const [settings, setSettings] = useState(false);
  const visible = open || peek;

  function select(next: Session) {
    setSession(next);
    setView('sessions');
    setPeek(false);
  }

  function navigate(next: Destination) {
    setView(next);
    setPeek(false);
  }

  return (
    <PreviewShell>
      <div
        className={open ? 'relative w-72 shrink-0' : `absolute inset-y-0 left-0 z-10 ${peek ? 'w-72' : 'w-2'}`}
        onPointerEnter={(event) => { if (!open && event.pointerType === 'mouse') setPeek(true); }}
        onPointerLeave={() => setPeek(false)}
      >
        <aside inert={!visible} className={`absolute inset-y-0 left-0 flex w-72 flex-col border-r border-edge bg-panel transition-transform duration-150 motion-reduce:transition-none ${visible ? 'translate-x-0' : '-translate-x-full'} ${peek ? 'shadow-float' : ''}`}>
          <header className="flex min-h-12 items-center justify-between border-b border-edge px-3">
            <h2 className="text-ui font-bold">Workspace</h2>
            <IconButton label="Hide sidebar" onClick={() => { setOpen(false); setPeek(false); }}><SidebarIcon className="size-4" /></IconButton>
          </header>
          <div className="min-h-0 flex-1 space-y-3 overflow-y-auto py-3">
            <section aria-label="Pinned sessions">
              <h3 className="flex items-center gap-2 px-3 pb-1 text-meta font-bold text-footer-muted"><PinnedIcon />Pinned</h3>
              {sessions.filter(({ pinned }) => pinned).map((tab) => <SessionRow key={tab.id} session={tab} current={view === 'sessions' && tab.id === session.id} onSelect={select} />)}
            </section>
            <section aria-label="Project groups">
              <h3 className="px-3 pb-1 text-meta font-bold text-footer-muted">Groups</h3>
              {projects.map((project) => (
                <details key={project.id} open className="border-b border-edge pb-1">
                  <summary className="flex min-h-9 cursor-pointer list-none items-center gap-2 px-3 text-ui font-bold"><ProjectsIcon className="size-4" />{project.name}</summary>
                  {sessions.filter((tab) => !tab.pinned && tab.project === project.id).map((tab) => <SessionRow key={tab.id} session={tab} current={view === 'sessions' && tab.id === session.id} onSelect={select} />)}
                </details>
              ))}
            </section>
          </div>
          <nav aria-label="Workspace actions" className="flex min-h-12 items-center gap-3 border-t border-edge px-3">
            <DestinationButton id="search" current={view === 'search'} onClick={() => navigate('search')} />
            <DestinationButton id="automations" current={view === 'automations'} onClick={() => navigate('automations')} />
            <DestinationButton id="sessions" label="Home" current={view === 'sessions'} onClick={() => navigate('sessions')} />
            <DestinationButton id="settings" onClick={() => { setSettings(true); setPeek(false); }} />
          </nav>
        </aside>
      </div>
      <MainPane view={view} session={session} leading={!open && (
        <Button variant="quiet" onClick={() => { setOpen(true); setPeek(false); }}>Show sidebar</Button>
      )} />
      {settings && <SettingsOverlay onClose={() => setSettings(false)} />}
    </PreviewShell>
  );
}

const meta = {
  title: 'Prototypes/Navigation/Vertical tabs',
  component: VerticalLayout,
  globals: { viewport: { value: 'desktop', isRotated: false } },
} satisfies Meta<typeof VerticalLayout>;

export default meta;
type Story = StoryObj<typeof meta>;

export const Desktop: Story = {
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement);
    await userEvent.click(canvas.getByRole('button', { name: 'Hide sidebar' }));
    await expect(canvas.getByRole('button', { name: 'Show sidebar' })).toBeVisible();
    await userEvent.click(canvas.getByRole('button', { name: 'Show sidebar' }));
    await userEvent.click(canvas.getByRole('button', { name: 'Automations' }));
    await expect(canvas.getByRole('heading', { name: 'Automations' })).toBeVisible();
    await userEvent.click(canvas.getByRole('button', { name: 'Home' }));
  },
};
