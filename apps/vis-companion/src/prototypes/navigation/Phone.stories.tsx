import type { Meta, StoryObj } from '@storybook/react-vite';
import { useState } from 'react';
import { expect, screen, userEvent, waitFor, within } from 'storybook/test';

import { SidebarIcon } from '../../components/icons';
import { DialogFrame, IconButton, ListRow } from '../../components/ui';
import { Badge, DestinationIcon, MainPane, PreviewShell, SessionList } from './NavigationPreview';
import { destinations, sessions, type Session } from './navigation-data';

const phoneItems = ['sessions', 'board', 'automations', 'settings'] as const;
type PhoneItem = (typeof phoneItems)[number];

function PhoneLayout({ mode }: { mode: 'tabs' | 'drawer' }) {
  const [view, setView] = useState<PhoneItem>('sessions');
  const [session, setSession] = useState<Session>(sessions[0]);
  const [drawerOpen, setDrawerOpen] = useState(false);
  const [showList, setShowList] = useState(false);

  function selectSession(next: Session) {
    setSession(next);
    setView('sessions');
    setShowList(false);
    setDrawerOpen(false);
  }

  function navigate(id: PhoneItem) {
    setView(id);
    setShowList(id === 'sessions');
    setDrawerOpen(false);
  }

  return (
    <PreviewShell phone>
      <div inert={drawerOpen} className="flex min-w-0 flex-1 flex-col">
        {showList ? (
          <main className="flex min-h-0 min-w-0 flex-1 flex-col bg-panel">
            <SessionList active={session} onSelect={selectSession} />
          </main>
        ) : (
          <MainPane view={view} session={session} leading={mode === 'drawer' && (
            <IconButton label="Open navigation" aria-haspopup="dialog" onClick={() => setDrawerOpen(true)}><SidebarIcon className="size-4" /></IconButton>
          )} />
        )}
        {mode === 'tabs' && (
          <nav aria-label="Phone destinations" className="grid shrink-0 grid-cols-4 border-t border-edge bg-panel pb-[env(safe-area-inset-bottom)]">
            {phoneItems.map((id) => (
              <ListRow key={id} aria-label={destinations[id].label} aria-description={destinations[id].badgeLabel || undefined} aria-current={view === id ? 'page' : undefined} isSelected={view === id} onClick={() => navigate(id)} className="flex-col justify-center gap-1 px-1 sm:px-1">
                <span className="relative w-6"><DestinationIcon id={id} /><Badge id={id} overlay /></span>
                <span className="text-meta">{destinations[id].label}</span>
              </ListRow>
            ))}
          </nav>
        )}
      </div>
      {drawerOpen && (
        <div className="absolute inset-0 z-10 flex items-end bg-ink/60">
          <div className="flex max-h-[85%] min-h-0 w-full flex-col">
            <DialogFrame title="Workspace" onClose={() => setDrawerOpen(false)} manageFocus>
              <nav aria-label="Workspace destinations" className="divide-y divide-edge">
                {phoneItems.filter((id) => id !== 'sessions').map((id) => (
                  <ListRow key={id} aria-label={destinations[id].label} aria-description={destinations[id].badgeLabel || undefined} isSelected={view === id} onClick={() => navigate(id)}>
                    <DestinationIcon id={id} /><span className="flex-1 text-ui">{destinations[id].label}</span><Badge id={id} />
                  </ListRow>
                ))}
              </nav>
              <SessionList active={session} onSelect={selectSession} />
            </DialogFrame>
          </div>
        </div>
      )}
    </PreviewShell>
  );
}

const meta = {
  title: 'Prototypes/Navigation/Phone',
  component: PhoneLayout,
  argTypes: { mode: { control: false } },
  parameters: {
    viewport: { options: { navigationPhone: { name: 'Phone 390x844', styles: { width: '390px', height: '844px' } } } },
  },
  globals: { viewport: { value: 'navigationPhone', isRotated: false } },
} satisfies Meta<typeof PhoneLayout>;

export default meta;
type Story = StoryObj<typeof meta>;

export const PhoneTabs: Story = {
  args: { mode: 'tabs' },
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement);
    await userEvent.click(canvas.getByRole('button', { name: 'Board' }));
    await expect(canvas.getByRole('heading', { name: 'Board' })).toBeVisible();
    await userEvent.click(canvas.getByRole('button', { name: 'Sessions' }));
    await userEvent.click(canvas.getByRole('button', { name: /Companion navigation/ }));
  },
};

export const PhoneDrawer: Story = {
  args: { mode: 'drawer' },
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement);
    await userEvent.click(canvas.getByRole('button', { name: 'Open navigation' }));
    await waitFor(() => expect(screen.getByRole('dialog', { name: 'Workspace' })).toBeVisible());
    await userEvent.click(screen.getByRole('button', { name: 'Automations' }));
    await expect(canvas.getByRole('heading', { name: 'Automations' })).toBeVisible();
    await userEvent.click(canvas.getByRole('button', { name: 'Open navigation' }));
    await userEvent.click(screen.getByRole('button', { name: /Companion navigation/ }));
    await userEvent.click(canvas.getByRole('button', { name: 'Open navigation' }));
  },
};
