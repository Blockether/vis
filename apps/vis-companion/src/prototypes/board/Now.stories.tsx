import type { Meta, StoryObj } from '@storybook/react-vite';
import { useState } from 'react';
import { expect, within } from 'storybook/test';

import { AppSurface } from '../../components/AppAttachment';
import { StoryAppHost, type StoryApp } from '../../dev/story-apps';
import { SessionEventsContext } from '../../lib/session-events';
import { BOARD_APP } from './board-data';

/**
 * THE BOARD TODAY. The real picture of `packages/vis-board`, painted by the shipped
 * app surface. It is the start point of the redesign: each later step must be better
 * than this one at the same width.
 */
const app: StoryApp<null> = {
  id: 'board-now',
  title: BOARD_APP.title,
  initial: () => null,
  render: () => ({ nodes: BOARD_APP.nodes }),
  act: (state) => ({ state }),
};

function BoardNow({ width }: { width: number }) {
  const { nodes: _nodes, seq: _seq, id: _id, ...over } = BOARD_APP;
  const [host] = useState(() => new StoryAppHost(app, over));
  return (
    <SessionEventsContext.Provider value={host.hub}>
      <div className="grid h-dvh place-items-start bg-ink p-4">
        <div data-session-surface className="relative h-full border border-edge-strong" style={{ width }}>
          <AppSurface client={host.client} sid={host.sid} viewId={app.id} fallbackTitle={app.title} onClose={() => undefined} />
        </div>
      </div>
    </SessionEventsContext.Provider>
  );
}

const meta = {
  title: 'Prototypes/Board/0 Now',
  component: BoardNow,
  parameters: { layout: 'fullscreen' },
  args: { width: 1280 },
} satisfies Meta<typeof BoardNow>;

export default meta;
type Story = StoryObj<typeof meta>;

export const Wide: Story = {
  play: async ({ canvasElement }) => {
    await expect(await within(canvasElement).findByText('Filters take most of the board panel')).toBeVisible();
  },
};
export const Panel: Story = { args: { width: 576 } };
export const Phone: Story = { args: { width: 390 } };
