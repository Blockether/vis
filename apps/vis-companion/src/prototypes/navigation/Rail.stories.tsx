import type { Meta, StoryObj } from '@storybook/react-vite';
import { useState } from 'react';
import { expect, userEvent, within } from 'storybook/test';

import { DestinationButton, MainPane, PreviewShell, SessionFooter, SessionList, SettingsOverlay } from './NavigationPreview';
import { destinations, sessions, type Destination, type Session } from './navigation-data';

const railItems = ['board', 'automations', 'improve'] as const;
type RailItem = (typeof railItems)[number];

function RailLayout({ declared }: { declared: RailItem[] }) {
  const [session, setSession] = useState<Session>(sessions[0]);
  const [view, setView] = useState<Destination>('sessions');
  const [settings, setSettings] = useState(false);
  const hasRail = declared.length > 0;
  return (
    <PreviewShell>
      {hasRail && (
        <nav aria-label="Destination rail" className="flex w-12 shrink-0 flex-col items-center justify-between gap-3 border-r border-edge bg-code py-3">
          <div className="flex flex-col gap-3">
            <DestinationButton id="sessions" current={view === 'sessions'} onClick={() => setView('sessions')} />
            {declared.map((id) => <DestinationButton key={id} id={id} current={view === id} onClick={() => setView(id)} />)}
          </div>
          <div className="flex flex-col items-center gap-3">
            <DestinationButton id="search" current={view === 'search'} onClick={() => setView('search')} />
            <DestinationButton id="commands" current={view === 'commands'} onClick={() => setView('commands')} />
            <DestinationButton id="settings" onClick={() => setSettings(true)} />
            <span role="img" aria-label="Both machines are connected" title="Both machines are connected" className="size-2 bg-ok" />
          </div>
        </nav>
      )}
      {(!hasRail || view === 'sessions') && (
        <aside className="flex w-80 shrink-0 flex-col border-r border-edge bg-panel">
          <SessionList active={session} onSelect={(next) => { setSession(next); setView('sessions'); }} />
          <SessionFooter />
        </aside>
      )}
      <MainPane view={hasRail ? view : 'sessions'} session={session} />
      {settings && <SettingsOverlay onClose={() => setSettings(false)} />}
    </PreviewShell>
  );
}

const meta = {
  title: 'Prototypes/Navigation/Rail',
  component: RailLayout,
  globals: { viewport: { value: 'desktop', isRotated: false } },
  args: { declared: [...railItems] },
  argTypes: { declared: { options: railItems, control: 'check' } },
} satisfies Meta<typeof RailLayout>;

export default meta;
type Story = StoryObj<typeof meta>;

export const Desktop: Story = {
  play: async ({ args, canvasElement }) => {
    const canvas = within(canvasElement);
    const id = args.declared.at(-1);
    if (!id) return;
    const { label } = destinations[id];
    await userEvent.click(canvas.getByRole('button', { name: label }));
    await expect(canvas.getByRole('heading', { name: label })).toBeVisible();
    await userEvent.click(canvas.getByRole('button', { name: 'Sessions' }));
  },
};

export const SessionsOnly: Story = {
  args: { declared: [] },
  argTypes: { declared: { control: false } },
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement);
    await expect(canvas.queryByRole('navigation', { name: 'Destination rail' })).not.toBeInTheDocument();
    await userEvent.click(canvas.getByRole('button', { name: /React Compiler checks/ }));
    await expect(canvas.getByRole('heading', { name: 'React Compiler checks' })).toBeVisible();
  },
};
