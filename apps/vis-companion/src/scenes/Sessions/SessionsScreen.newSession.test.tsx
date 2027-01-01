// @vitest-environment jsdom
import { screen, waitFor, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, describe, expect, it, vi } from 'vitest';

import { GatewayClient, GatewayError } from '@/lib/gateway';
import type { ProjectOverview } from '@/lib/wire.generated';
import { listSession, renderSessionsScreen } from './sessions-screen-harness';
import { ROUTES, type GatewayCall } from '@/test-gateway';
import { credential, signedTab } from '@/test-identity';
import { projectTally } from '@/test-wire';

let restore = () => {};
afterEach(() => restore());

const isCreate = ({ route, query }: GatewayCall) => route === 'createSession' && query.include === 'model';
const isWrite = ({ init }: GatewayCall) => (init?.method ?? 'GET') !== 'GET';

const named = (pattern: RegExp) =>
  screen.queryAllByRole('button').filter((button) => {
    const name = button.getAttribute('aria-label') ?? button.textContent ?? '';
    return pattern.test(name);
  });

const alpha = () => [
  {
    label: 'alpha',
    sessions: [listSession({ id: 'a1', title: 'First' })],
  },
];

const startSession = async (project = 'project') => {
  await userEvent.click(await screen.findByRole('button', { name: `New session in ${project}` }));
};

// Regression, user report (new sessions belong to a project, not a machine): the create
// action must use the project's canonical root, never a home-shortened display path.
// Regression, user report: a drag or select-all painted the sidebar with selection bands.
it('keeps the list out of the page selection, but not its fields', async () => {
  const view = renderSessionsScreen({ machines: alpha() });
  restore = view.restore;
  await screen.findByText('First');
  expect(screen.getByRole('region', { name: 'Sessions' })).toHaveClass('select-none', '[&_input]:select-text');
});

it('reads folders under the current token when an open picker loses access', async () => {
  const root = '/Users/dev';
  let granted = false;
  const view = renderSessionsScreen({ machines: [{ ...alpha()[0], routes: {
    browse: ({ init }) => granted || new Headers(init?.headers).get('Authorization') === 'Bearer t'
      ? { path: root, home: root, parent: '/Users', entries: [
        { name: 'private', path: `${root}/private`, entry_count: 1, is_repo: false },
      ] }
      : new Response(JSON.stringify({ error: { type: 'host/folders-closed', message: 'Closed' } }), { status: 403 }),
  } }] });
  restore = view.restore;
  await screen.findByText('First');
  await userEvent.click(screen.getByRole('button', { name: 'New project on alpha' }));
  await screen.findByRole('button', { name: /^private/ });
  view.setConns([{ ...view.conns[0], token: 'new-token' }]);
  expect(screen.queryByRole('button', { name: /^private/ })).toBeNull();
  expect(await screen.findByRole('alert')).toHaveTextContent('Ask the host operator to grant access');
  expect(screen.getByRole('button', { name: 'Use project' })).toBeDisabled();
  granted = true;
  await userEvent.click(screen.getByRole('button', { name: 'Try again' }));
  expect(await screen.findByRole('button', { name: /^private/ })).toBeVisible();
  expect(view.requests.filter(({ route }) => route === 'browse').map(({ init }) => [
    new Headers(init?.headers).get('Authorization'), init?.cache,
  ])).toEqual([['Bearer t', 'no-store'], ['Bearer new-token', 'no-store'], ['Bearer new-token', 'no-store']]);
});

it('starts sessions in the saved project by id as a signed-in owner', async () => {
  const conn = { url: location.origin, label: 'alpha' };
  localStorage.setItem('vis.identity.gateway', 'owner-test');
  localStorage.setItem('vis.identity.role', 'owner');
  const view = renderSessionsScreen({ at: [conn], machines: [{ ...alpha()[0], routes: signedTab(), projects: [
    projectTally({ root: '/Users/dev/project', project_id: 'p1', name: '' }),
  ] }] });
  restore = view.restore;
  try {
    await screen.findByText('First');
    await userEvent.click(screen.getByRole('button', { name: 'New session' }));
    await startSession();
    const writes = view.requests.filter(isCreate);
    expect(writes).toHaveLength(2);
    for (const { body, headers } of writes) {
      expect(headers.get('authorization')).toBe(credential);
      expect(body).toHaveProperty('project_id', 'p1');
      expect(body).not.toHaveProperty('root');
    }
  } finally {
    vi.unstubAllGlobals();
    localStorage.removeItem('vis.identity.gateway');
    localStorage.removeItem('vis.identity.role');
  }
});

describe('where "New session" lives', () => {
  // Reported (paraphrased: on a phone, starting a session through the ⋮ menu is awful):
  // the list opens with a New session row, and each project carries its own plus.
  it('starts a session from the top row and from the project plus, with no menu', async () => {
    const opened: string[] = [];
    const view = renderSessionsScreen({ machines: alpha(), onOpen: (_conn, sid) => opened.push(sid) });
    restore = view.restore;
    await screen.findByText('First');
    await userEvent.click(screen.getByRole('button', { name: 'New session' }));
    await waitFor(() => expect(opened).toHaveLength(1));
    await userEvent.click(await screen.findByRole('button', { name: 'New session in project' }));
    await waitFor(() => expect(opened).toHaveLength(2));
    expect(opened.every((sid) => sid.startsWith('created-'))).toBe(true);
  });

  // Regression, user report (paraphrased: creating a new session from the app took
  // several seconds): the screen used to await its own full fleet re-read — one
  // request per 100-row window, serially, per machine — before opening the session
  // it had just created, so the wait the user paid for was a list they were leaving.
  it('opens the created session without waiting for the list to reload', async () => {
    const opened: string[] = [];
    const view = renderSessionsScreen({
      machines: alpha(),
      onOpen: (_conn, sid) => opened.push(sid),
    });
    restore = view.restore;
    await screen.findByText('First');

    // The post-create fleet re-read never lands while this test watches.
    view.holdList();
    view.requests.length = 0;
    await startSession();

    await waitFor(() => expect(opened).toHaveLength(1));
    expect(opened[0]).toMatch(/^created-/);
    // ...and it was opened as a FRESH session, with the list read still in flight.
    view.releaseList();
  });

  // Regression, user report (paraphrased: why must I tap a banner to see the session
  // I just created — it should simply be on the list): the row this device had just
  // minted was counted as a promotion from elsewhere and parked behind the
  // "1 newer session" pill.
  it('puts the session it just created on the list without a tap', async () => {
    const opened: string[] = [];
    const view = renderSessionsScreen({
      machines: alpha(),
      onOpen: (_conn, sid) => opened.push(sid),
    });
    restore = view.restore;
    await screen.findByText('First');

    view.holdList();
    await startSession();
    await waitFor(() => expect(opened).toHaveLength(1));

    // The gateway now carries the created session, fresher than everything held.
    view.setRows(0, [
      listSession({
        id: opened[0]!,
        title: 'Just made',
        modified_at: Date.parse('2024-05-01T11:00:00Z'),
      }),
      listSession({ id: 'a1', title: 'First' }),
    ]);
    view.releaseList();

    await screen.findByText('Just made');
    expect(named(/newer session/)).toHaveLength(0);
  });

  it('creates a projectless session from the No project plus', async () => {
    const opened: string[] = [];
    const view = renderSessionsScreen({
      machines: [{ label: 'alpha', sessions: [listSession({ root: undefined })] }],
      onOpen: (_conn, sid) => opened.push(sid),
    });
    restore = view.restore;

    await startSession('No project');

    expect(view.requests.find(isCreate)?.body).toEqual({
      channel: 'web',
      idempotency_key: expect.stringMatching(/^companion:/),
    });
    await waitFor(() => expect(opened).toEqual([expect.stringMatching(/^created-/)]));
  });

  it('sends the canonical session root, never the home-shortened display path', async () => {
    const view = renderSessionsScreen({ machines: alpha() });
    restore = view.restore;
    await screen.findByText('First');
    // The header names the project only. The canonical root never shows on the screen,
    // not even as a hover title, but the create request still carries it.
    expect(screen.queryByText(/~\/project|\/Users\/dev\/project/)).toBeNull();
    expect(screen.queryByTitle('/Users/dev/project')).toBeNull();
    expect(screen.getByRole('button', { name: 'Collapse project' })).toBeVisible();

    view.requests.length = 0;
    await startSession();

    // ...and SENDS the real one.
    const create = view.requests.find(
      isCreate,
    );
    expect(create?.body).toEqual({
      channel: 'web',
      root: '/Users/dev/project',
      idempotency_key: expect.stringMatching(/^companion:/),
    });
  });

  // Regression, issue #384: a retry after a create that never answered made a second
  // session. The retry now sends the same key, so the gateway answers the first session.
  it('retries a failed create with the same key and uses a new key after success', async () => {
    const opened: string[] = [];
    const view = renderSessionsScreen({
      machines: [{ ...alpha()[0], failCreates: 1 }],
      onOpen: (_conn, sid) => opened.push(sid),
    });
    restore = view.restore;
    await screen.findByText('First');

    const createKeys = () =>
      view.requests
        .filter(isCreate)
        .map((request) => (request.body as { idempotency_key: string }).idempotency_key);

    view.requests.length = 0;
    await startSession();
    await waitFor(() => expect(createKeys()).toHaveLength(1));
    expect(opened).toHaveLength(0);

    await startSession();
    await waitFor(() => expect(opened).toHaveLength(1));
    await startSession();
    await waitFor(() => expect(opened).toHaveLength(2));

    const [failed, retried, next] = createKeys();
    expect(retried).toBe(failed);
    expect(next).not.toBe(retried);
  });

  // Regression, user report (paraphrased: the first connection failed, I removed the
  // gateway and added it again, it connects, but the red banner stays): a failed create
  // left its error on the list after its machine was removed.
  it('drops a failed create message when its machine is removed', async () => {
    const view = renderSessionsScreen({ machines: [{ ...alpha()[0], failCreates: 1 }] });
    restore = view.restore;
    await screen.findByText('First');

    await startSession();
    await screen.findByText(/Failed to fetch/);

    view.setConns([]);
    view.setConns(view.conns);
    await screen.findByText('First');
    expect(screen.queryByText(/Failed to fetch/)).toBeNull();
  });

  // Regression, user report, Vis session 2692dc5c-b2fd-4502-b7fa-5fe440a16c1d (paraphrased:
  // with two projects added, a new session took its prompt to the first project).
  it('starts the session in the project it was asked on, not the first one', async () => {
    const added = (root: string, id: string) => projectTally({ root, project_id: id, name: '' });
    const view = renderSessionsScreen({
      machines: [
        {
          label: 'alpha',
          sessions: [],
          projects: [added('/Users/dev/wallet', 'p-wallet'), added('/Users/dev/notes', 'p-notes')],
        },
      ],
    });
    restore = view.restore;
    await screen.findByLabelText('notes sessions');

    view.requests.length = 0;
    await startSession('notes');

    await waitFor(() =>
      expect(
        view.requests.find(isCreate)
          ?.body,
      ).toEqual({
        channel: 'web',
        root: '/Users/dev/notes',
        idempotency_key: expect.stringMatching(/^companion:/),
      }),
    );
  });

  it.each(['denied', 'reply lost after save'])('keeps the original session on %s', async (failure) => {
    const root = '/Users/dev/Work notes';
    const opened: string[] = [];
    const view = renderSessionsScreen({
      machines: [{
        ...alpha()[0],
        routes: {
          browse: {
            path: '/Users/dev',
            parent: '/Users',
            home: '/Users/dev',
            is_truncated: false,
            entries: [{ name: 'Work notes', path: root, is_repo: false, entry_count: 2 }],
          },
        },
      }],
      onOpen: (_conn, sid) => opened.push(sid),
    });
    restore = view.restore;
    const ensure = GatewayClient.prototype.ensureProject;
    const attempt = vi.spyOn(GatewayClient.prototype, 'ensureProject').mockImplementationOnce(
      async function (this: GatewayClient, path) {
        if (failure === 'denied') throw new GatewayError(403, failure);
        await ensure.call(this, path);
        throw new Error(failure);
      },
    );
    try {
      await screen.findByText('First');
      await userEvent.click(screen.getByRole('button', { name: 'New project on alpha' }));
      await userEvent.type(screen.getByLabelText('Filter folders or type a path'), root);
      await screen.findByRole('button', { name: /Use project.*Work notes/ });
      const choose = () => userEvent.click(screen.getByRole('button', { name: /^Use project/ }));
      await choose();
      expect(await screen.findByText(failure)).toBeVisible();
      expect(attempt.mock.calls).toEqual([[root]]);
      if (failure === 'denied') {
        await userEvent.keyboard('{Escape}');
        expect(screen.queryByLabelText('Work notes sessions')).toBeNull();
      } else {
        await choose();
        expect(await screen.findByLabelText('Work notes sessions')).toBeVisible();
        expect(attempt.mock.calls).toEqual([[root], [root]]);
      }
      expect(screen.queryByRole('dialog')).toBeNull();
      expect(opened).toEqual([]);
      const writes = view.requests.filter(isWrite);
      expect(writes).toHaveLength(failure === 'denied' ? 0 : 2);
      for (const write of writes) {
        expect(write).toMatchObject({ route: 'ensureProject', body: { root } });
      }
      await userEvent.click(within(screen.getByLabelText('project sessions')).getByText('First'));
      expect(opened).toEqual(['a1']);
    } finally {
      attempt.mockRestore();
    }
  });

  it('recovers a saved external project on relaunch without replaying the write', async () => {
    const root = '/Volumes/Work disk/Notes';
    const machines = alpha();
    const first = renderSessionsScreen({ machines });
    restore = first.restore;
    await screen.findByText('First');
    first.unmount();

    // The gateway committed the folder, but the list closed before it could refresh.
    const [conn] = first.conns;
    const client = new GatewayClient(conn);
    const saved = await client.ensureProject(root);
    expect(client.cachedProjectsOverview()?.projects.map((p) => p.root)).toEqual(['/Users/dev/project']);
    const response = await fetch(new URL(ROUTES.projectsOverview.replace('GET ', ''), conn.url));
    const { projects }: ProjectOverview = await response.json();
    expect(projects).toContainEqual(expect.objectContaining({ root, project_id: saved.id }));
    first.restore();

    const opened: string[] = [];
    const again = renderSessionsScreen({
      at: first.conns,
      machines: [{ ...machines[0], projects, holdsList: true }],
      onOpen: (_conn, sid) => opened.push(sid),
    });
    restore = again.restore;
    expect(screen.queryByLabelText('Notes sessions')).toBeNull();
    again.releasePages();
    const notes = await screen.findByLabelText('Notes sessions');
    expect(screen.getByRole('button', { name: 'New project on alpha' })).toBeVisible();
    expect(screen.queryByRole('dialog')).toBeNull();
    expect(again.requests.filter(isWrite)).toEqual([]);
    expect(opened).toEqual([]);
    await userEvent.click(within(screen.getByLabelText('project sessions')).getByText('First'));
    expect(opened).toEqual(['a1']);
    await userEvent.click(within(notes).getByRole('button', { name: 'New session in Notes' }));
    expect(again.requests.filter(isWrite)).toMatchObject([
      { route: 'createSession', query: { include: 'model' }, body: { root } },
    ]);
  });

  // Regression, user report: `Use project` said it added a project but created and opened
  // a session instead. A project may be empty; the gateway's idempotent ensure route owns it.
  it('adds the chosen folder as a project without inventing a session', async () => {
    const opened: string[] = [];
    const view = renderSessionsScreen({
      machines: [
        {
          label: 'alpha',
          sessions: [listSession({ id: 'a1', title: 'First' })],
          routes: {
            browse: {
              path: '/Users/dev',
              parent: '/Users',
              home: '/Users/dev',
              is_truncated: false,
              entries: [],
            },
          },
        },
      ],
      onOpen: (_conn, sid) => opened.push(sid),
    });
    restore = view.restore;
    await screen.findByText('First');

    await userEvent.click(screen.getByRole('button', { name: 'New project on alpha' }));
    await screen.findByText('No folders in here.');
    view.requests.length = 0;
    await userEvent.click(screen.getByRole('button', { name: /^Use project/ }));

    await waitFor(() =>
      expect(
        view.requests.find(
          ({ route }) => route === 'ensureProject',
        )?.body,
      ).toEqual({ root: '/Users/dev' }),
    );
    expect(
      view.requests.some(({ route }) => route === 'createSession'),
    ).toBe(false);
    expect(opened).toEqual([]);
  });

  // Regression, user report, Vis session 78b0c0b5-f5ba-453f-97ee-af0a85f72d25:
  // the empty state pointed at an overflow menu that did not exist, then adding the first
  // project left that dead end over its header and made New session unreachable.
  it('guides the first project into a usable session action', async () => {
    const view = renderSessionsScreen({
      machines: [
        {
          label: 'alpha',
          sessions: [],
          routes: {
            browse: {
              path: '/Users/dev',
              parent: '/Users',
              home: '/Users/dev',
              is_truncated: false,
              entries: [],
            },
          },
        },
      ],
    });
    restore = view.restore;

    expect(await screen.findByText('No projects yet')).toBeInTheDocument();
    expect(screen.queryByText(/Open the .* menu/)).toBeNull();

    await userEvent.click(screen.getByRole('button', { name: 'New project on alpha' }));
    await screen.findByText('No folders in here.');
    await userEvent.click(screen.getByRole('button', { name: /^Use project/ }));

    const project = await screen.findByLabelText('dev sessions');
    expect(within(project).getByRole('button', { name: 'New session in dev' })).toBeEnabled();
  });
});

// Regression, user report ("there is no much difference visually between the machine and
// the project"): the list carried TWO header bands one hairline apart. A machine is not a
// header any more — it is a tag and the spine down everything it owns — and the project
// header stays the only header BAND in the list.
describe('machine, project and session are three different shapes', () => {
  // Regression, user report ("offline stuff should just not be accessible"): a machine
  // that was not answering was still a tab that scoped the whole screen to it.
  it('refuses to scope a fleet to a machine that is not answering', async () => {
    const view = renderSessionsScreen({
      machines: [
        { label: 'alpha', sessions: [listSession({ id: 'a1', title: 'First' })] },
        { label: 'beta', down: true },
      ],
    });
    restore = view.restore;
    await screen.findByText('First');
    const strip = within(screen.getByLabelText('Machines'));

    await userEvent.click(await strip.findByRole('button', { name: /^Reconnect to beta/ }));
    // Pressing it retries beta but never displaces the active answering machine.
    await waitFor(() =>
      expect(strip.getByRole('button', { name: /^alpha/ }).getAttribute('aria-pressed')).toBe(
        'true',
      ),
    );
    expect(screen.getByText('First')).toBeVisible();
  });
});

// Regression, user report (paraphrased: the machine tab must be rendered on the left
// whether we have one machine or more): the strip appeared only above two machines, so a
// solo user's list said nowhere which computer it was on, and pairing a second machine
// rearranged the screen. Pairing itself still lives in Preferences, not on this strip.
describe('the machine strip', () => {
  it('stands for a fleet of one too: one tab, already pressed, and no All', async () => {
    const view = renderSessionsScreen({ machines: alpha() });
    restore = view.restore;
    await screen.findByText('First');

    const strip = within(screen.getByLabelText('Machines'));
    const tabs = strip.getAllByRole('button');
    // "Every machine" and "this machine" would be the same list under two names.
    expect(tabs.map((tab) => tab.firstChild?.textContent)).toEqual(['alpha']);
    expect(tabs[0]!.getAttribute('aria-pressed')).toBe('true');
  });
});

it('names the unavailable folder and offers a way to change it', async () => {
  restore = renderSessionsScreen({
    machines: [{
      ...alpha()[0]!,
      projects: [projectTally({
        root: '/Users/dev/project', project_id: 'p1', name: 'project',
        session_count: 1, live_count: 0, awaiting_count: 0, last_activity_ms: 0,
      })],
    }],
  }).restore;
  const create = vi.spyOn(GatewayClient.prototype, 'createSession').mockRejectedValueOnce(
    new GatewayError(400, 'root must be an existing directory', {
      error: { type: 'not-a-directory', message: 'root must be an existing directory' },
    }),
  );
  try {
    await startSession();
    expect(await screen.findByText(/Folder unavailable/)).toHaveTextContent('/Users/dev/project');
    await userEvent.click(screen.getByRole('button', { name: 'Change folder' }));
    expect(await screen.findByLabelText('Change folder on alpha')).toBeVisible();
  } finally {
    create.mockRestore();
  }
});
