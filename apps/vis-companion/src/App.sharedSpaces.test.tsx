// @vitest-environment jsdom
import { fireEvent, screen, waitFor, within } from '@testing-library/react';
import { expect, it, vi } from 'vitest';
import { reply } from './test-gateway';
import { renderApp } from './app-harness';
import { PIN, READER, ROLE } from './lib/identity-transport';

// Production shell. Please keep this regression: a full-height phone list
// pushed the Space composer below the window when the sidebar collapsed.
it.each([
  ['member', false], ['owner', false], ['member', true], ['owner', true],
] as const)('opens a shared chat as a main pane for a signed-in %s (desk: %s)', async (role, desk) => {
  const media = window.matchMedia;
  const viewport = vi.spyOn(window, 'matchMedia').mockImplementation(query => ({
    ...media(query), matches: desk && query.includes('pointer: fine'),
  }));
  localStorage.setItem(PIN, 'a'.repeat(64));
  localStorage.setItem(READER, 'b'.repeat(64));
  localStorage.setItem(ROLE, role);
  vi.stubGlobal('BroadcastChannel', class {
    onmessage?: (event: { data: unknown }) => void;
    postMessage(data: object) {
      const bearer = `Vis-Identity ${'ab'.repeat(32)}.${'ef'.repeat(64)}`;
      if ('dead' in data) queueMicrotask(() => this.onmessage?.({ data: { bearer, since: Date.now(), generation: 0 } }));
    }
  });
  // Production navigation and transcript. Please keep this outage regression.
  let outage = false;
  const view = renderApp({ machines: [{ url: location.origin, requireFirstToken: true, routes: {
    identitySigner: new Response(new Uint8Array([0, 97, 115, 109, 1, 0, 0, 0])),
    identityChat: ({ params }) => outage ? reply(503) : params.action === 'list'
      ? { spaces: [{ id: 'shared-one', name: 'Design', publish: true, pins: [{id: 'my-own', title: 'Pinned review'}], owner: 'Alice',
        people: [{ id: 'alice', name: 'Alice', mine: role === 'owner' }, { id: 'bob', name: 'Bob', mine: role === 'member' }] }] }
      : { messages: [], more: false, audience: 'team', people: [{ id: 'me', name: 'Me', mine: true }] },
  } }] });
  try {
    const list = await screen.findByRole('region', { name: 'Spaces' });
    const band = await within(list).findByRole('button', { name: 'Space Design' });
    expect(screen.queryByRole('navigation', { name: 'Shared Spaces' })).toBeNull();
    expect(within(list).getByText('Shared by Alice')).toBeVisible();
    expect(within(list).getByText('Bob')).toBeVisible();
    expect(within(list).getByRole('button', { name: 'Pinned review' })).toBeVisible();
    fireEvent.click(band);
    expect(within(list).queryByText('Shared by Alice')).toBeNull();
    fireEvent.click(band);
    fireEvent.click(within(list).getByRole('button', { name: 'Chat in Design' }));
    const chat = await screen.findByRole('region', { name: 'Chat in Design' });
    expect(chat.closest('[role="dialog"]')).toBeNull();
    expect(await within(chat).findByText('No messages in this chat.')).toBeVisible();
    const composer = within(chat).getByRole('textbox', { name: 'Message' });
    expect(chat).toHaveAttribute('data-conversation');
    expect(chat).not.toHaveAttribute('data-session-surface');
    const header = within(chat.querySelector('header')!);
    expect(header.getAllByRole('button')).toEqual([header.getByRole('button', { name: 'Right sidebar' })]);
    expect(header.queryByRole('button', { name: 'Refresh chat' })).toBeNull();
    expect(composer.closest('[data-composer-card]')).toContainElement(within(chat).getByRole('button', { name: 'Send message' }));
    const pane = composer.closest('main > div');
    if (desk) {
      expect(pane).toHaveClass('flex-1');
      expect(pane).not.toHaveClass('absolute');
    } else {
      expect(pane).toHaveClass('absolute', 'inset-0', 'bg-ink');
    }
    outage = true;
    fireEvent(window, new Event('online'));
    expect(await within(chat).findByText('Could not refresh chat.')).toBeVisible();
    expect(location.hash).toBe('#/space/shared-one');
    expect(view.requests.some(call => call.params.sid === 'shared-one')).toBe(false);
    if (desk) return;
    fireEvent.click(screen.getByRole('button', { name: 'Back to sessions' }));
    await waitFor(() => expect(chat).not.toBeInTheDocument());
  } finally {
    view.unmount();
    view.restore();
    viewport.mockRestore();
    vi.unstubAllGlobals();
    localStorage.clear();
  }
});
