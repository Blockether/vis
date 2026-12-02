import type { Meta, StoryObj } from '@storybook/react-vite';
import { STORY_DEVICE_AUTH, STORY_FLEET_PROVIDERS, storyProviderAuth } from '../dev/story-data';
import { ProviderRows } from './ProviderAuth';

/**
 * THE ACCOUNTS, AS A FLEET OF MACHINE-SIZED SLABS.
 *
 * A provider is signed in or it is not, it holds a rank, and it can be dropped —
 * the same row a machine gets, slid the same way. Only the collapsed paint is
 * drawn here, which is the whole first impression: opening one asks the gateway
 * for a fresh verdict, and a gallery has no gateway.
 */
const meta = {
  title: 'Settings/Providers/Accounts',
  component: ProviderRows,
  parameters: { layout: 'padded' },
} satisfies Meta<typeof ProviderRows>;

export default meta;

type Story = StoryObj<typeof meta>;

export const DeviceAuthorization: Story = {
  args: { auth: STORY_DEVICE_AUTH },
};

/** The same fleet the model picker shows, so the two screens can be compared. */
export const Fleet: Story = {
  args: { auth: storyProviderAuth(STORY_FLEET_PROVIDERS) },
};
