import type { Meta, StoryObj } from '@storybook/react-vite';
import { useState } from 'react';
import { expect, screen, userEvent, waitFor, within } from 'storybook/test';

import { BackButton, DestinationButton, MainPane, PreviewShell, SessionFooter, SessionList, SettingsOverlay } from './NavigationPreview';
import { sessions, type Destination, type Session } from './navigation-data';

const footerItems = ['settings', 'board', 'automations', 'usage'] as const;
type FooterItem = (typeof footerItems)[number];

function FooterLayout({ declared }: { declared: FooterItem[] }) {
  const [session, setSession] = useState<Session>(sessions[0]);
  const [view, setView] = useState<Destination>('sessions');
  const [settings, setSettings] = useState(false);
  const goHome = () => setView('sessions');
  return (
    <PreviewShell>
      <aside className="flex w-80 shrink-0 flex-col border-r border-edge bg-panel">
        <SessionList active={session} onSelect={(next) => { setSession(next); goHome(); }} />
        <SessionFooter />
        <nav aria-label="Workspace shortcuts" className="flex min-h-12 items-center gap-3 border-t border-edge px-3">
          {view === 'sessions' ? footerItems.filter((id) => declared.includes(id)).map((id) => (
            <DestinationButton key={id} id={id} onClick={() => id === 'settings' ? setSettings(true) : setView(id)} />
          )) : <BackButton onClick={goHome} />}
        </nav>
      </aside>
      <MainPane view={view} session={session} />
      {settings && <SettingsOverlay onClose={() => setSettings(false)} />}
    </PreviewShell>
  );
}

const meta = {
  title: 'Prototypes/Navigation/Footer row',
  component: FooterLayout,
  globals: { viewport: { value: 'desktop', isRotated: false } },
  args: { declared: [...footerItems] },
  argTypes: { declared: { options: footerItems, control: 'check' } },
} satisfies Meta<typeof FooterLayout>;

export default meta;
type Story = StoryObj<typeof meta>;

export const Desktop: Story = {
  play: async ({ args, canvasElement }) => {
    const canvas = within(canvasElement);
    if (args.declared.includes('settings')) {
      await userEvent.click(canvas.getByRole('button', { name: 'Settings' }));
      await waitFor(() => expect(screen.getByRole('dialog', { name: 'Settings' })).toBeVisible());
      await userEvent.click(screen.getByRole('button', { name: 'Close settings' }));
      await expect(canvas.getByRole('heading', { name: sessions[0].title })).toBeVisible();
    }
    if (args.declared.includes('board')) {
      await userEvent.click(canvas.getByRole('button', { name: 'Board' }));
      await expect(canvas.getByRole('heading', { name: 'Board' })).toBeVisible();
      await userEvent.click(canvas.getByRole('button', { name: 'Back' }));
      await expect(canvas.getByRole('heading', { name: sessions[0].title })).toBeVisible();
    }
  },
};
