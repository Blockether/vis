// @vitest-environment jsdom
import { fireEvent, screen, within } from '@testing-library/react';
import { expect, it } from 'vitest';
import { renderApp, sessionArrived } from './app-harness';
import { listSession } from '@/scenes/Sessions/sessions-screen-harness';

it('opens Browser settings above a session and returns to the same tab', async () => {
  const session = listSession({ id: 'one', title: 'Preview', root: '/Users/dev/alpha' });
  const view = renderApp({ machines: [{ sessions: [session] }] });
  try {
    fireEvent.click(await screen.findByText('Preview'));
    await sessionArrived();
    fireEvent.click(await screen.findByRole('button', { name: 'Right sidebar' }));
    fireEvent.click(await screen.findByRole('button', { name: 'Group actions' }));
    fireEvent.click(screen.getByRole('menuitem', { name: 'Browser' }));
    const tab = await screen.findByRole('tab', { name: 'Browser' });
    expect(screen.queryByRole('button', { name: 'Page tools' })).toBeNull();
    fireEvent.click(await screen.findByRole('button', { name: 'Browser options' }));
    fireEvent.click(screen.getByRole('menuitem', { name: 'Browser settings' }));
    const settings = within(await screen.findByRole('dialog', { name: 'Settings' }));
    expect(settings.getByRole('main', { name: 'Browser' })).toBeVisible();
    expect(settings.queryByRole('switch', { name: /Agent control/ })).toBeNull();
    fireEvent.click(settings.getByRole('button', { name: 'Close Settings' }));
    expect(await screen.findByRole('tab', { name: 'Browser' })).toBe(tab);
    expect(tab).toHaveAttribute('aria-selected', 'true');
    fireEvent.click(screen.getByRole('button', { name: 'Browser options' }));
    expect(screen.getByRole('menuitem', { name: 'Copy URL' })).toBeVisible();
    expect(screen.queryByRole('menuitem', { name: 'Allow agent control' })).toBeNull();
  } finally {
    view.unmount();
    view.restore();
  }
});
