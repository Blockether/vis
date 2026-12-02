import type { Meta, StoryObj } from '@storybook/react-vite';
import { expect, fn, userEvent, within } from 'storybook/test';

import { STORY_FLEET_CLIENT, STORY_ROUTER_CLIENT, STORY_SESSION } from '../dev/story-data';
import { ProviderRouterDialog } from './RouterScreen';

/**
 * THE MODEL PICKER AS THE SHIPPED DIALOG, not a header drawn beside a sample list.
 * Its gateway boundary is the deterministic client in `story-data`; everything from
 * the modal glass through the title band, scrolling body and provider rows is production.
 */
const meta = {
  title: 'App/Model picker',
  component: ProviderRouterDialog,
  parameters: { layout: 'fullscreen' },
  args: {
    client: STORY_ROUTER_CLIENT,
    sid: STORY_SESSION.id,
    onClose: fn(),
    onPicked: fn(),
    onManageProviders: fn(),
  },
} satisfies Meta<typeof ProviderRouterDialog>;

export default meta;

type Story = StoryObj<typeof meta>;

/** The body meets the title band on one edge, with compact chrome above the fleet. */
export const Default: Story = {
  play: async ({ args, canvasElement }) => {
    const page = within(canvasElement.ownerDocument.body);
    await expect(await page.findByRole('dialog', { name: 'Model' })).toBeVisible();
    await expect(page.getByText('Anthropic')).toBeVisible();
    await expect(page.getByRole('button', { name: 'Refresh models' })).toBeVisible();
    const settings = page.getByRole('button', { name: 'Open provider settings' });
    await expect(settings).toBeVisible();
    await userEvent.click(settings);
    await expect(args.onManageProviders).toHaveBeenCalledOnce();
  },
};

/** A busy machine: ranked accounts with quota, a long list, a degraded and a signed-out account. */
export const Fleet: Story = {
  args: { client: STORY_FLEET_CLIENT },
  play: async ({ canvasElement }) => {
    const page = within(canvasElement.ownerDocument.body);
    await expect(await page.findByText('OpenAI Codex')).toBeVisible();
    await expect(page.queryByText('GitHub Copilot')).toBeNull();
  },
};

/** One open account: its quota meters, then every model in one column. */
export const OpenProvider: Story = {
  args: { client: STORY_FLEET_CLIENT },
  play: async ({ canvasElement }) => {
    const page = within(canvasElement.ownerDocument.body);
    await userEvent.click(await page.findByRole('button', { name: /^OpenAI Codex/ }));
    await expect(await page.findByRole('meter', { name: '5h left' })).toBeVisible();
    await expect(page.getByRole('button', { name: /gpt-6\.2-sol-mini/ })).toBeVisible();
  },
};

/** A search crosses every provider and lists the models that match. */
export const Search: Story = {
  args: { client: STORY_FLEET_CLIENT },
  play: async ({ canvasElement }) => {
    const page = within(canvasElement.ownerDocument.body);
    await userEvent.type(await page.findByRole('searchbox', { name: 'Search models' }), 'opus');
    const list = await page.findByRole('list', { name: 'Matching models' });
    await expect(within(list).getAllByRole('button')).toHaveLength(4);
  },
};

/** The long model list of one account wraps each name instead of cutting it. */
export const LongList: Story = {
  args: { client: STORY_FLEET_CLIENT },
  play: async ({ canvasElement }) => {
    const page = within(canvasElement.ownerDocument.body);
    await userEvent.click(await page.findByRole('button', { name: /^Alibaba Token Plan/ }));
    await expect(
      await page.findByRole('button', { name: /qwen-long-context-1m-preview-2027-01/ }),
    ).toBeVisible();
  },
};
