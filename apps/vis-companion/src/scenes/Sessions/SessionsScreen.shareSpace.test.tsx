// @vitest-environment jsdom
import { fireEvent, screen, within } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { PIN, ROLE } from '@/lib/identity-transport';
import { reply } from '@/test-gateway';
import { spaceRow } from '@/test-wire';
import { renderSessionsScreen } from './sessions-screen-harness';

const local = 'local-space-1';
const bob = { id: 'bb'.repeat(32), name: 'Bob', shared: false, admission: 'ab'.repeat(32) };
const eve = { id: 'ee'.repeat(32), name: 'Eve', shared: true, admission: 'ae'.repeat(32) };
const bearer = `Vis-Identity ${'ab'.repeat(32)}.${'ef'.repeat(64)}`;
let restore = () => {};
afterEach(() => { restore(); vi.unstubAllGlobals(); localStorage.clear(); });

function mountSpace(owner: boolean, failFirstShare = false) {
  if (owner) {
    localStorage.setItem(PIN, 'cd'.repeat(32));
    localStorage.setItem(ROLE, 'owner');
    vi.stubGlobal('BroadcastChannel', class {
      onmessage?: (event: { data: unknown }) => void;
      postMessage(data: object) {
        if ('dead' in data) queueMicrotask(() => this.onmessage?.({ data: { bearer, since: Date.now(), generation: 0 } }));
      }
    });
  }
  let shared = false;
  const view = renderSessionsScreen({ at: [{ url: location.origin, label: 'mac', token: '' }], machines: [{
    sessions: [], projects: [], spaces: [spaceRow({ id: local, name: 'Notes' })], routes: {
      identitySigner: new Response(new Uint8Array([0, 97, 115, 109, 1, 0, 0, 0])),
      identityChat: ({ body, headers, params }) => {
        expect(headers.get('authorization')).toBe(bearer);
        if (params.action === 'access') {
          expect(body).toEqual({ local });
          return { name: 'Notes', people: [{ ...bob, shared }, eve] };
        }
        expect(['share', 'unshare']).toContain(params.action);
        expect(body).toEqual({ local, person: bob.id, admission: bob.admission });
        shared = params.action === 'share';
        if (failFirstShare && shared) {
          failFirstShare = false;
          return reply(503);
        }
        return { ok: true };
      },
    },
  }] });
  restore = view.restore;
  return () => view.requests.filter(call => call.route === 'identityChat').map(call => call.params.action);
}

it('shares only chat with a chosen person, reloads access, and revokes just that person', async () => {
  const actions = mountSpace(true);
  fireEvent.click(await screen.findByRole('button', { name: 'Actions for Notes' }));
  fireEvent.click(screen.getByText('Share Space'));
  const dialog = within(screen.getByRole('dialog', { name: 'Share Space' }));
  fireEvent.click(await dialog.findByRole('button', { name: 'Share with Bob' }));
  expect(dialog.getByRole('heading', { name: 'Share Notes with Bob?' })).toHaveFocus();
  expect(dialog.getByText(/Sessions stay private/)).toBeVisible();
  expect(actions()).toEqual(['access']);
  fireEvent.click(dialog.getByRole('button', { name: 'Confirm share' }));
  expect(await dialog.findByRole('button', { name: 'Revoke access for Eve' })).toBeVisible();
  fireEvent.click(await dialog.findByRole('button', { name: 'Revoke access for Bob' }));
  expect(dialog.getByRole('heading', { name: 'Revoke Bob’s access to Notes?' })).toBeVisible();
  expect(actions()).toEqual(['access', 'share', 'access']);
  fireEvent.click(dialog.getByRole('button', { name: 'Confirm revoke' }));
  expect(await dialog.findByRole('button', { name: 'Share with Bob' })).toBeVisible();
  expect(dialog.getByRole('button', { name: 'Revoke access for Eve' })).toBeVisible();
  expect(actions()).toEqual(['access', 'share', 'access', 'unshare', 'access']);
});

it('reloads access without retrying when the share reply is uncertain', async () => {
  const actions = mountSpace(true, true);
  fireEvent.click(await screen.findByRole('button', { name: 'Actions for Notes' }));
  fireEvent.click(screen.getByText('Share Space'));
  const dialog = within(screen.getByRole('dialog', { name: 'Share Space' }));
  fireEvent.click(await dialog.findByRole('button', { name: 'Share with Bob' }));
  fireEvent.click(dialog.getByRole('button', { name: 'Confirm share' }));
  expect(await dialog.findByRole('alert')).toHaveTextContent('Could not confirm the change');
  expect(await dialog.findByRole('button', { name: 'Revoke access for Bob' })).toBeVisible();
  expect(actions()).toEqual(['access', 'share', 'access']);
});

it('does not offer sharing to an unsigned browser', async () => {
  const actions = mountSpace(false);
  fireEvent.click(await screen.findByRole('button', { name: 'Actions for Notes' }));
  expect(screen.queryByText('Share Space')).not.toBeInTheDocument();
  expect(actions()).toEqual([]);
});
