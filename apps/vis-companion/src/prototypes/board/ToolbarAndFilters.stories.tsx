import type { Meta, StoryObj } from '@storybook/react-vite';
import { expect, userEvent, within } from 'storybook/test';

import { DialogFrame } from '../../components/ui';
import { NO_FILTERS } from './board-filters';
import { BoardPrototype } from './BoardPrototype';

/**
 * STEP 1: THE TOOLBAR AND THE FILTERS. The same data and the same board as
 * "0 Now", in an app frame of the same width. Only the shell changes.
 */
function Frame({ width, ...props }: { width: number } & Parameters<typeof BoardPrototype>[0]) {
  return (
    <div className="grid h-dvh place-items-start bg-ink p-4">
      <div className="h-full border border-edge-strong" style={{ width }}>
        <DialogFrame className="h-full" title="Board" subtitle="All projects" onClose={() => undefined}>
          <BoardPrototype {...props} />
        </DialogFrame>
      </div>
    </div>
  );
}

const meta = {
  title: 'Prototypes/Board/1 Toolbar and filters',
  component: Frame,
  parameters: { layout: 'fullscreen' },
  args: { width: 1280 },
} satisfies Meta<typeof Frame>;

export default meta;
type Story = StoryObj<typeof meta>;

const SOME = { ...NO_FILTERS, assignees: ['karol'], epic: 'board', flagged: true };

export const Wide: Story = {};
export const WideFiltered: Story = { args: { initial: SOME } };
export const Panel: Story = { args: { width: 576 } };
export const PanelFiltered: Story = { args: { width: 576, initial: SOME } };
export const Phone: Story = { args: { width: 390 } };
export const FiltersOpen: Story = { args: { initial: SOME, panel: 'filters' } };
export const NewIssue: Story = { args: { panel: 'create' } };

/** A chip removes its own filter, and the board shows the issues again. */
export const RemoveChip: Story = {
  args: { initial: { ...NO_FILTERS, epic: 'gateway' } },
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement);
    await expect(canvas.queryByText('Show active filters as chips')).toBeNull();
    await userEvent.click(await canvas.findByRole('button', { name: 'Remove Gateway replay' }));
    await expect(await canvas.findByText('Show active filters as chips')).toBeVisible();
  },
};
