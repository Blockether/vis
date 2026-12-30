import type { TurnStatus } from '../lib/wire.generated';

export const spaceTurnStatusLabel: Record<TurnStatus, string> = {
  queued: 'Queued', streaming: 'Running', completed: 'Completed', failed: 'Failed',
  cancelled: 'Cancelled', interrupted: 'Interrupted', suspended: 'Suspended', sent: 'Sent',
};
