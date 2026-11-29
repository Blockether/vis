import type { Meta, StoryObj } from '@storybook/react-vite';
import { useState } from 'react';
import { expect, userEvent, within } from 'storybook/test';

import { Button } from '../../components/ui';
import { DestinationButton, MainPane, PreviewShell, SessionFooter, SessionList, SettingsOverlay } from './NavigationPreview';
import { sessions, type Session } from './navigation-data';

function TitlebarLayout() {
  const [tabs, setTabs] = useState<Session[]>(sessions.slice(0, 3));
  const [session, setSession] = useState<Session>(sessions[0]);
  const [surface, setSurface] = useState<'home' | 'session' | 'automations'>('session');
  const [settings, setSettings] = useState(false);

  function openSession(next: Session) {
    if (!tabs.some((tab) => tab.id === next.id)) setTabs([...tabs, next]);
    setSession(next);
    setSurface('session');
  }

  return (
    <PreviewShell>
      <div className="flex min-w-0 flex-1 flex-col">
        <nav aria-label="Title bar" className="flex min-h-12 shrink-0 items-center gap-2 border-b border-edge bg-panel px-2">
          <DestinationButton id="sessions" label="Home" current={surface === 'home'} onClick={() => setSurface('home')} />
          <div role="group" aria-label="Open sessions" className="flex min-w-0 flex-1 items-end gap-1.5 self-stretch overflow-x-auto px-1">
            {tabs.map((tab) => {
              const active = surface === 'session' && session.id === tab.id;
              return (
                <Button key={tab.id} variant={active ? 'secondary' : 'quiet'} aria-current={active ? 'page' : undefined} onClick={() => openSession(tab)} className="min-h-9 shrink-0 border-b-0 aria-[current=page]:border-edge aria-[current=page]:bg-page">
                  {tab.title}
                </Button>
              );
            })}
          </div>
          <DestinationButton id="automations" current={surface === 'automations'} onClick={() => setSurface(surface === 'automations' ? 'session' : 'automations')} />
          <DestinationButton id="settings" onClick={() => setSettings(true)} />
        </nav>
        <div className="flex min-h-0 flex-1">
          {surface === 'home' && (
            <aside className="flex w-80 shrink-0 flex-col border-r border-edge bg-panel">
              <SessionList active={session} onSelect={openSession} />
              <SessionFooter />
            </aside>
          )}
          <MainPane view={surface === 'automations' ? 'automations' : 'sessions'} session={session} />
        </div>
      </div>
      {settings && <SettingsOverlay onClose={() => setSettings(false)} />}
    </PreviewShell>
  );
}

const meta = {
  title: 'Prototypes/Navigation/Titlebar tabs',
  component: TitlebarLayout,
  globals: { viewport: { value: 'desktop', isRotated: false } },
} satisfies Meta<typeof TitlebarLayout>;

export default meta;
type Story = StoryObj<typeof meta>;

export const Desktop: Story = {
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement);
    await userEvent.click(canvas.getByRole('button', { name: sessions[1].title }));
    await expect(canvas.getByRole('heading', { name: sessions[1].title })).toBeVisible();
    await userEvent.click(canvas.getByRole('button', { name: 'Automations' }));
    await expect(canvas.getByRole('heading', { name: 'Automations' })).toBeVisible();
    await userEvent.click(canvas.getByRole('button', { name: 'Automations' }));
    await expect(canvas.getByRole('heading', { name: sessions[1].title })).toBeVisible();
    await userEvent.click(canvas.getByRole('button', { name: sessions[0].title }));
  },
};
