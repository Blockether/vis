import { useState } from 'react';
import type { Meta, StoryObj } from '@storybook/react-vite';

import { STORY_QUEUED_TURNS, STORY_QUEUE_CLIENT, STORY_QUEUE_PAUSED } from '../dev/story-data';
import { QueuedTurnsTray } from './QueuedTurnsTray';

const meta = {
  title: 'Session/Composer/Queue',
  component: QueuedTurnsTray,
  parameters: { layout: 'centered' },
  args: {
    client: STORY_QUEUE_CLIENT,
    sid: 'session-preview',
    queued: STORY_QUEUED_TURNS,
    paused: STORY_QUEUE_PAUSED,
    running: true,
    onEdit: () => Promise.resolve(),
    onMove: () => {},
    onError: () => {},
  },
  render: function QueuePreview(args) {
    const [queued, setQueued] = useState(args.queued);
    return (
      <div className="w-[min(24rem,calc(100vw-2rem))]">
        <QueuedTurnsTray
          {...args}
          queued={queued}
          onMove={(item, position) => {
            setQueued((current) => {
              const next = current.filter((row) => row.turnId !== item.turnId);
              next.splice(position - 1, 0, item);
              return next;
            });
          }}
        />
      </div>
    );
  },
} satisfies Meta<typeof QueuedTurnsTray>;

export default meta;
type Story = StoryObj<typeof meta>;

export const Paused: Story = {};
