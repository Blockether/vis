// @vitest-environment jsdom
// The app surface waits outside the start chunk. The first tap can come before it is
// here, and later taps must open the app at once.
import { fireEvent, render, screen, waitFor } from '@testing-library/react';
import { useState } from 'react';
import { expect, it, vi } from 'vitest';

import type { GatewayClient } from '../lib/gateway';
import { liveViewFromWire, type LiveView } from '../lib/live-view';
import { GlobalApps } from './GlobalApps';

const app = liveViewFromWire({
  id: 'app-1', title: 'Counter', placement: 'attachment', seq: 1, scope: 'global',
  nodes: [{ id: 'inc', type: 'button', label: 'Add one' }],
}) as LiveView;
const client = { base: '', globalApp: vi.fn(async () => app) } as unknown as GatewayClient;

function Shell() {
  const [openId, setOpenId] = useState<string | null>(null);
  return (
    <>
      <button type="button" onClick={() => setOpenId('app-1')}>Open Counter</button>
      <GlobalApps client={client} hub={null} apps={[app]} openId={openId} onClose={() => setOpenId(null)} />
    </>
  );
}

it('paints no empty frame before the surface is here, then opens the app with the focus', async () => {
  const view = render(<Shell />);
  const opener = screen.getByRole('button', { name: 'Open Counter' });
  opener.focus();
  fireEvent.click(opener);

  expect(view.container.children).toHaveLength(1);
  expect(screen.queryByRole('dialog')).toBeNull();
  expect(opener).toHaveFocus();

  const dialog = await screen.findByRole('dialog', { name: 'Counter' });
  expect(await screen.findByRole('button', { name: 'Add one' })).toBeVisible();
  expect(dialog).toContainElement(document.activeElement as HTMLElement);

  fireEvent.click(screen.getByRole('button', { name: 'Close Counter' }));
  await waitFor(() => expect(screen.queryByRole('dialog')).toBeNull());
  expect(opener).toHaveFocus();

  // The surface is here now: the tap itself mounts the app.
  fireEvent.click(opener);
  expect(screen.getByRole('dialog', { name: 'Counter' })).toBeVisible();
});
