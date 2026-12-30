// @vitest-environment jsdom
import { act, screen, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { expect, it, vi } from 'vitest';

import { renderSessionScreen, sessionFixture } from './session-screen-harness';

// Keep the dialog body chunk in flight until after Escape.
vi.mock('@/scenes/Settings/ScopedSettingsDialog', () => new Promise<never>(() => {}));

it('closes cold session settings on Escape without stopping the running turn', async () => {
  const user = userEvent.setup();
  const cancelTurn = vi.fn(async () => ({ accepted: true }));
  renderSessionScreen({
    session: sessionFixture({ live: true, status: 'running', current_turn_id: 'turn-1' }),
    client: { cancelTurn },
  });
  await screen.findByRole('button', { name: 'Stop response' });
  await user.click(screen.getByRole('button', { name: /^Session actions/ }));
  await user.click(within(screen.getByRole('dialog', { name: 'Session actions' }))
    .getByRole('button', { name: 'Settings' }));
  const loading = screen.queryByRole('dialog', { name: 'Session settings' });
  const focused = document.activeElement;

  await act(async () => { await user.keyboard('{Escape}'); });

  expect(cancelTurn).not.toHaveBeenCalled();
  expect(loading).not.toBeNull();
  expect(loading).toContainElement(focused as HTMLElement);
  expect(screen.queryByRole('dialog', { name: 'Session settings' })).not.toBeInTheDocument();
  expect(screen.getByRole('button', { name: 'Stop response' })).toBeInTheDocument();
});
