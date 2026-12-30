// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { renderApp } from './app-harness';
import { PIN, READER, ROLE } from './lib/identity-transport';
import { mockGateway, reply } from './test-gateway';
import { SettingsDialog } from '@/scenes/Settings/SettingsScreen';

afterEach(() => {
  cleanup();
  localStorage.clear();
  history.replaceState(null, '', '#/');
  vi.unstubAllGlobals();
});

const markOwner = () => {
  localStorage.setItem(PIN, 'a'.repeat(64));
  localStorage.setItem(READER, 'b'.repeat(32));
  localStorage.setItem(ROLE, 'owner');
};

it('shows member People without leaving Companion or requesting owner controls', async () => {
  markOwner();
  localStorage.setItem(ROLE, 'member');
  const bearer = ownerLogin();
  let shared = true;
  let collaborator = 'Alice';
  const gateway = mockGateway({
    identitySigner: () => new Response(new Uint8Array([0, 97, 115, 109, 1, 0, 0, 0])),
    identitySession: { human: Array(32).fill(205), role: 'Member' },
    identityProjects: { projects: [{ id: 'notes', name: 'Team notes', files: true }] },
    identityProjectSessions: { sessions: [{ id: 'shared-one', title: 'Planning' }] },
    identityPersonal: { id: 'mine', total: 1, sessions: [{ id: 'own', title: 'Private work' }] },
    identityChat: ({ params, headers }) => {
      expect(headers.get('authorization')).toBe(bearer);
      if (params.action === 'list') return { spaces: shared ? [{ id: 'design', name: 'Design', publish: true }] : [] };
      if (params.action === 'history') return {
        messages: [], more: false, audience: 'team', people: [
          { id: collaborator, name: collaborator, mine: false }, { id: 'bob', name: 'Bob', mine: true },
        ],
      };
      return reply(403);
    },
  });
  render(<SettingsDialog gateways={[{ url: location.origin }]} onAddMachine={async () => {}} />);
  expect(screen.queryByRole('button', { name: 'Shared projects and Council' })).toBeNull();
  fireEvent.click(screen.getByRole('button', { name: 'People' }));
  const panel = screen.getByRole('main', { name: 'People' });
  expect(await within(panel).findByRole('region', { name: 'My profile' })).toHaveTextContent('Member');
  expect(within(panel).getByRole('region', { name: 'My devices' })).toHaveTextContent('This browser');
  const projects = await within(panel).findByRole('region', { name: 'Shared projects' });
  expect(await within(projects).findByRole('button', { name: 'Planning' })).toBeVisible();
  expect(within(projects).getByRole('button', { name: 'Files in Team notes' })).toBeVisible();
  const spaces = within(panel).getByRole('region', { name: 'Shared Spaces' });
  expect(await within(spaces).findByRole('link', { name: 'Design' })).toHaveAttribute('href', '#/space/design');
  expect(gateway.to('identityChat').map(({ params }) => params.action)).toEqual(['list']);
  fireEvent.click(within(spaces).getByRole('button', { name: 'Collaborators in Design' }));
  expect(await within(spaces).findByText('Alice')).toBeVisible();
  expect(within(spaces).queryByText('Bob')).toBeNull();
  expect(gateway.to('identityChat').at(-1)).toMatchObject({
    params: { action: 'history' }, body: { space: 'design', after: Number.MAX_SAFE_INTEGER },
  });
  fireEvent.click(await within(panel).findByRole('button', { name: 'Private work' }));
  expect.soft(within(panel).queryByRole('heading', { name: 'Council' })).toBeNull();
  collaborator = 'Carol';
  fireEvent(window, new Event('online'));
  expect(await within(spaces).findByText('Carol')).toBeVisible();
  expect(within(spaces).queryByText('Alice')).toBeNull();
  shared = false;
  fireEvent(window, new Event('online'));
  await within(spaces).findByText('No Shared Spaces.');
  expect(within(spaces).queryByText('Alice')).toBeNull();
  expect(within(panel).queryByRole('button', { name: 'Invite person' })).toBeNull();
  expect(gateway.to('identityPeople')).toEqual([]);
  expect(location.hash).not.toBe('#/identity');
});

it('puts People under Settings and does not open the enrollment page', async () => {
  markOwner();
  mockGateway({ identitySigner: reply(503) });
  render(<SettingsDialog gateways={[{ url: location.origin }]} onAddMachine={async () => {}} />);
  const settings = await screen.findByRole('dialog', { name: 'Settings' });
  fireEvent.click(within(settings).getByRole('button', { name: 'People' }));
  const panel = within(settings).getByRole('main', { name: 'People' });
  expect(await within(panel).findByRole('button', { name: 'Try again' })).toBeVisible();
  expect(within(panel).queryByRole('button', { name: 'Invite person' })).toBeNull();
  expect(location.hash).not.toBe('#/identity');
});

// Production settings navigation. Please keep an already mounted dialog covered.
it('switches an open settings dialog to the People route', async () => {
  markOwner();
  mockGateway({ identitySigner: reply(503) });
  const dialog = () => <SettingsDialog gateways={[{ url: location.origin }]} onAddMachine={async () => {}} />;
  const view = render(dialog());
  fireEvent.click(screen.getByRole('button', { name: 'Application' }));
  history.replaceState(null, '', '#/settings/people');
  view.rerender(dialog());
  expect(await screen.findByRole('main', { name: 'People' })).toBeVisible();
});

function ownerLogin() {
  const bearer = `Vis-Identity ${'ab'.repeat(32)}.${'ef'.repeat(64)}`;
  // Another signed-in tab supplies its current login; the gateway still verifies the role.
  vi.stubGlobal('BroadcastChannel', class {
    onmessage?: (event: { data: unknown }) => void;
    postMessage(data: object) {
      if ('dead' in data) queueMicrotask(() => this.onmessage?.({ data: { bearer, since: Date.now(), generation: 0 } }));
    }
  });
  return bearer;
}

it('requires live owner access before listing people and enabling management', async () => {
  markOwner();
  const bearer = ownerLogin();
  let isOwner = false;
  mockGateway({
    identitySigner: () => new Response(new Uint8Array([0, 97, 115, 109, 1, 0, 0, 0])),
    identityPeople: ({ origin, headers }) => {
      expect(origin).toBe(location.origin);
      expect(headers.get('authorization')).toBe(bearer);
      return isOwner ? { people: [{ human: 'd'.repeat(64), role: 'Member', name: 'Bob' }] } : reply(403);
    },
    identitySession: { role: 'Member' },
    identityProjects: { projects: [], shares: [] },
    identityCouncil: { links: [] },
  });
  render(<SettingsDialog gateways={[{ url: location.origin }]} onAddMachine={async () => {}} />);
  fireEvent.change(screen.getByRole('searchbox', { name: 'Search settings' }), { target: { value: 'invite person' } });
  fireEvent.click(screen.getByRole('button', { name: 'People' }));
  const retry = await screen.findByRole('button', { name: 'Try again' });
  expect(screen.queryByRole('region', { name: 'Bob' })).toBeNull();
  expect(screen.queryByRole('button', { name: 'My devices' })).toBeNull();
  isOwner = true;
  fireEvent.click(retry);
  expect(await screen.findByRole('region', { name: 'Bob' })).toBeVisible();
  expect(screen.getByRole('button', { name: 'My devices' })).toBeVisible();
  expect(screen.getByRole('button', { name: 'Invite person' })).toBeVisible();
});

it.each(['close', 'switch section'] as const)('reports an approval after %s and reopening People', async (away) => {
  markOwner();
  ownerLogin();
  let finish!: (response: object) => void;
  const decision = new Promise<object>(resolve => { finish = resolve; });
  const request = 'd'.repeat(64);
  const address = 'https://vis.example.com';
  const invite = 'vis://invite/person/' + '1'.repeat(64) + '#' + '2'.repeat(64);
  const gateway = mockGateway({
    identitySigner: () => new Response(new Uint8Array([0, 97, 115, 109, 1, 0, 0, 0])),
    identityPeople: { people: [] },
    identityProjects: { projects: [], shares: [] },
    identityCouncil: { links: [] },
    identityInvite: () => {
      const now = Date.now();
      return Response.json({ expires_at: now + 60_000, pages: [{
        address, link: `${address}/#/identity?invite=${encodeURIComponent(invite)}`, modules: Array(441).fill(true),
      }] }, { headers: { 'x-vis-gateway-time-ms': String(now) } });
    },
    identityInviteScan: {
      human: 'f'.repeat(64), client: 'e'.repeat(64), request, name: 'Bob', role: 'Member', surface: 'Browser',
    },
    identityInviteDecide: () => decision,
  });
  const open = () => render(<SettingsDialog gateways={[{ url: location.origin }]} onAddMachine={async () => {}}
    onClose={() => view.unmount()} />);
  let view = open();
  const peopleTab = () => within(screen.getByRole('navigation', { name: 'Settings sections' })).getByRole('button', { name: 'People' });
  fireEvent.click(peopleTab());
  fireEvent.click(await screen.findByRole('button', { name: 'Invite person' }));
  fireEvent.click(await screen.findByRole('button', { name: 'Invite person' }));
  fireEvent.change(await screen.findByRole('textbox', { name: 'Return code' }), {
    target: { value: 'vis://applicant#' + '3'.repeat(64) },
  });
  fireEvent.click(screen.getByRole('button', { name: 'Check code' }));
  fireEvent.click(await screen.findByRole('button', { name: 'Approve' }));
  await waitFor(() => expect(gateway.to('identityInviteDecide')).toHaveLength(1));
  const [{ init, body }] = gateway.to('identityInviteDecide');
  expect(body).toEqual({ request, allow: true });
  if (away === 'close') {
    fireEvent.keyDown(window, { key: 'Escape' });
    expect(screen.queryByRole('dialog')).toBeNull();
    view = open();
  } else {
    fireEvent.click(within(screen.getByRole('navigation', { name: 'Settings sections' })).getByRole('button', { name: 'Application' }));
    expect(screen.queryByRole('main', { name: 'People' })).toBeNull();
  }
  expect(init.signal?.aborted).toBe(false);
  fireEvent.click(peopleTab());
  expect(await screen.findByText('Member approval in progress…')).toBeVisible();
  await act(async () => finish(away === 'close' ? { decided: true } : reply(503)));
  const result = away === 'close' ? 'Member added' : 'Could not confirm the member approval. Check People before trying again.';
  expect(await screen.findByText(result)).toBeVisible();
  expect(gateway.to('identityInviteDecide')).toHaveLength(1);
  fireEvent.click(screen.getByRole('button', { name: 'Dismiss' }));
  expect(screen.queryByText(result)).toBeNull();
});

it.each(['other gateway', 'unpinned'])('hides the People tab for %s', (reason) => {
  markOwner();
  if (reason === 'unpinned') localStorage.removeItem(PIN);
  const url = reason === 'other gateway' ? 'https://other.example' : location.origin;
  const gateway = mockGateway();
  render(<SettingsDialog gateways={[{ url, token: 'test' }]} onAddMachine={async () => {}} />);
  expect(screen.queryByRole('button', { name: 'People' })).toBeNull();
  expect(screen.queryByRole('button', { name: 'Shared projects and Council' })).toBeNull();
  expect(gateway.to('identitySigner')).toEqual([]);
});

it.each(['owner', 'member'])('opens normal Settings at People for a pinned %s', async role => {
  markOwner();
  localStorage.setItem(ROLE, role);
  history.replaceState(null, '', '#/settings/people');
  const view = renderApp({ machines: [{ url: location.origin, routes: { identitySigner: reply(503) } }] });
  try {
    const settings = await screen.findByRole('dialog', { name: 'Settings' });
    expect(within(settings).getByRole('main', { name: 'People' })).toBeVisible();
    fireEvent.keyDown(window, { key: 'Escape' });
    expect(screen.queryByRole('dialog', { name: 'Settings' })).toBeNull();
    expect(location.hash).toBe('#/');
  } finally {
    view.unmount();
    view.restore();
  }
});
