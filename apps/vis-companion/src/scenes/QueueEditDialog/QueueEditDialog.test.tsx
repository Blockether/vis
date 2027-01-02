// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it } from 'vitest';

import { GatewayClient } from '@/lib/gateway';
import { mockGateway } from '@/test-gateway';
import { QueueEditDialog } from './QueueEditDialog';

afterEach(cleanup);

it('removes only the chosen queued attachment and only from its cross', async () => {
  const attachments = ['report.pdf', 'notes.txt'].map(filename => ({ filename, mediaType: 'text/plain', sizeLabel: '' }));
  mockGateway({ turnAttachments: { attachments: attachments.map(file => ({
    filename: file.filename, media_type: file.mediaType, base64: 'SGVsbG8=',
  })) } });
  render(<QueueEditDialog client={new GatewayClient({ url: 'http://gateway.example.com' })}
    edit={{ sid: 's', token: 't', item: { turnId: 'q', request: 'Later', preview: 'Later', attachments } }}
    limits={null} onSaved={() => {}} onClose={() => {}} />);
  const label = await screen.findByText('notes.txt');
  fireEvent.click(label);
  const remove = screen.getByRole('button', { name: 'Remove notes.txt' });
  expect(label.closest('[data-slot="chip"]')).toContainElement(remove);
  fireEvent.click(remove);
  expect(label).not.toBeInTheDocument();
  expect(screen.getByText('report.pdf')).toBeVisible();
});

// User report: the icons of the queued message editor sat closer than those of the composer.
it('spaces its icons like the composer', () => {
  render(
    <QueueEditDialog
      client={new GatewayClient({ url: 'http://gateway.example.com' })}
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
