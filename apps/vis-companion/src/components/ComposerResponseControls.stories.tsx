import type { Meta, StoryObj } from '@storybook/react-vite';
import { expect, fn, userEvent, within } from 'storybook/test';

import { STORY_RESPONSE_CONTROL_VALUES } from '../dev/story-data';
import { ComposerResponseControls } from './ComposerResponseControls';

const meta = {
  title: 'Session/Composer/Response controls',
  component: ComposerResponseControls,
  parameters: { layout: 'centered' },
  // Leave room above the standalone strip for its extended touch targets.
  decorators: [
    (Story) => (
      <div className="pt-2">
        <Story />
      </div>
    ),
  ],
  args: {
    controls: {
      model: { ...STORY_RESPONSE_CONTROL_VALUES.model, choose: fn() },
      reasoning: {
        ...STORY_RESPONSE_CONTROL_VALUES.reasoning,
        busy: false,
        choose: fn(),
      },
      verbosity: {
        ...STORY_RESPONSE_CONTROL_VALUES.verbosity,
        busy: false,
        cycle: fn(),
      },
      thinking: {
        ...STORY_RESPONSE_CONTROL_VALUES.thinking,
        busy: false,
        toggle: fn(),
      },
      speed: {
        ...STORY_RESPONSE_CONTROL_VALUES.speed,
        busy: false,
        cycle: fn(),
      },
    },
  },
} satisfies Meta<typeof ComposerResponseControls>;

export default meta;
type Story = StoryObj<typeof meta>;

export const AllOptions: Story = {
  play: async ({ canvasElement, args }) => {
    const canvas = within(canvasElement);
    const buttons = canvas.getAllByRole('button');
    // Desktop settings sit closer to the input; mobile keeps its 44px touch reach.
    const row = buttons[0].parentElement!;
    // The gap alone separates the chips; no rule stands between them.
    await expect(row.querySelectorAll(':scope > [aria-hidden="true"]').length).toBe(0);
    await userEvent.click(canvas.getByRole('button', { name: 'Change provider and model' }));
    await expect(args.controls.model.choose).toHaveBeenCalledOnce();
    await userEvent.click(canvas.getByRole('button', { name: /^Verbosity —/ }));
    await expect(args.controls.verbosity?.cycle).toHaveBeenCalledOnce();
    // The level list hangs in a portal, outside the story canvas.
    await userEvent.click(canvas.getByRole('button', { name: /^Reasoning —/ }));
    const levels = within(canvasElement.ownerDocument.body).getByRole('dialog', {
      name: 'Reasoning',
    });
    await userEvent.click(within(levels).getByRole('button', { name: 'low' }));
    const reasoning = args.controls.reasoning;
    await expect(
      reasoning && 'choose' in reasoning ? reasoning.choose : undefined,
    ).toHaveBeenCalledWith('low');
  },
};
