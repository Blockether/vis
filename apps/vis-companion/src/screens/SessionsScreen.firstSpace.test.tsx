// @vitest-environment jsdom
import { screen, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { expect, it } from 'vitest';
import { renderSessionsScreen } from './sessions-screen-harness';

// Regression, user report: on a gateway without projects, New Space saved the Space,
// but the list never showed it.
it('shows the first Space of a machine without projects', async () => {
  const user = userEvent.setup();
  renderSessionsScreen({ machines: [{ label: 'mac', sessions: [], spaces: [], projects: [] }] });
  await user.click(await screen.findByRole('button', { name: 'Actions for Spaces' }));
  await user.click(within(screen.getByRole('dialog', { name: 'Spaces' })).getByText('New Space'));
  await user.type(screen.getByLabelText('Space name'), 'MySpace');
  await user.click(screen.getByRole('button', { name: 'Create' }));
  // The next poll, 5 s later, also brings the Space. It must not take that long.
  expect(await screen.findByRole('button', { name: 'Space MySpace' }, { timeout: 2000 })).toBeVisible();
  // A session needs a project, so the empty list says what to do first.
  await user.click(screen.getByRole('button', { name: 'New session in MySpace' }));
  expect(await screen.findByText('No projects yet. Add a project first.')).toBeVisible();
});
