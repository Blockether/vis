// @vitest-environment jsdom
import { cleanup, render, screen } from '@testing-library/react';
import { afterEach, expect, it } from 'vitest';

import type { GatewayClient } from '../lib/gateway';
import { QueueEditDialog } from './QueueEditDialog';

afterEach(cleanup);

// User report: the icons of the queued message editor sat closer than those of the composer.
it('spaces its icons like the composer', () => {
  render(
    <QueueEditDialog
      client={{ editQueuedTurn: async () => ({}) } as unknown as GatewayClient}
      edit={{ sid: 's', token: 't', item: { turnId: 'q', request: 'Later', preview: 'Later', attachments: [] } }}
      limits={null}
      onSaved={() => {}}
      onClose={() => {}}
    />,
  );
  const footer = screen.getByRole('button', { name: 'Attach files' }).closest('footer');
  expect(footer).toHaveClass('icon-row', 'py-(--layout-sm)');
  expect(footer).not.toHaveClass('gap-(--layout-gap)');
  // The close mark stands one gutter from the corner, as the icons below it do.
  expect(screen.getByRole('button', { name: 'Cancel' }).parentElement)
    .toHaveClass('right-(--layout-gutter)', 'top-(--layout-gutter)');
});
