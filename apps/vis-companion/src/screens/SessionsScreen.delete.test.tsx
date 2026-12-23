// @vitest-environment jsdom
import { act, fireEvent, screen, waitFor, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, describe, expect, it, vi } from 'vitest';

import { listSession, renderSessionsScreen } from './sessions-screen-harness';
import { projectTally } from '../test-wire';

let restore = () => {};
afterEach(() => restore());

const machines = () => [
  {
    label: 'alpha',
    sessions: [
      listSession({ id: 'a1', title: 'First' }),
      listSession({ id: 'a2', title: 'Second' }),
    ],
  },
];

// Deleting ONE session is a row-level answer to a row-level question, so it is
// asked IN the row: two full-width answers standing the row's own height. Renaming
// still needs a field; project deletion asks inside the project's own menu.
describe('deleting one session confirms inside its own row', () => {
  it('deletes on yes and asks the gateway for exactly that session', async () => {
    const view = renderSessionsScreen({ machines: machines() });
    restore = view.restore;
    await screen.findByText('First');
    view.requests.length = 0;

    fireEvent.click(
      screen
        .getByRole('group', { name: 'First actions' })
        .querySelector("button[aria-label='Delete']")!,
    );
    fireEvent.click(await screen.findByText('Yes, delete'));

    await waitFor(() =>
      expect(
        view.requests.some(
          (request) => request.method === 'DELETE' && request.path === '/v1/sessions/a1',
        ),
      ).toBe(true),
    );
    await waitFor(() => expect(screen.queryByText('First')).toBeNull());
    expect(screen.getByText('Second')).toBeVisible();
  });

  it('no keeps the session: the row comes back and nothing is sent', async () => {
    const view = renderSessionsScreen({ machines: machines() });
    restore = view.restore;
    await screen.findByText('First');
    view.requests.length = 0;

    fireEvent.click(
      screen
        .getByRole('group', { name: 'First actions' })
        .querySelector("button[aria-label='Delete']")!,
    );
    fireEvent.click(await screen.findByText('No, keep'));

    await waitFor(() => expect(screen.queryByRole('group', { name: 'Delete First?' })).toBeNull());
    expect(screen.getByText('First')).toBeVisible();
    expect(view.requests.some((request) => request.method === 'DELETE')).toBe(false);
  });
});

// Regression, user report (paraphrased: a project needs the same right-click and
// three-dot menu as every other row): the project band holds exactly one menu, its own.
// It holds no row actions and no swipe track, and creation stays in the Sessions set.
describe('a project band holds only its own menu', () => {
  // Regression, user report: a completed project deletion left its "Deleting..."
  // rectangle in place. A same-root group can survive the saved project's removal
  // (for example, sessions not assigned to that project); success must settle the UI.
  it('restores a refused project without reopening the menu', async () => {
    const view = renderSessionsScreen({
      machines: [{
        label: 'alpha',
        sessions: [listSession({ id: 'a1', title: 'First', project_id: 'p-busy' })],
        projects: [projectTally({
          project_id: 'p-busy', root: '/Users/dev/project', name: 'project',
          session_count: 1, live_count: 1, awaiting_count: 0, last_activity_ms: 0,
        })],
      }],
    });
    restore = view.restore;
    await screen.findByText('First');
    const gateway = globalThis.fetch;
    globalThis.fetch = async (input, init) => init?.method === 'DELETE'
      ? new Response(JSON.stringify({ error: { type: 'session-busy' } }), { status: 409 })
      : gateway(input, init);

    fireEvent.click(screen.getByRole('button', { name: 'Actions for project' }));
    fireEvent.click(await screen.findByRole('button', { name: 'Delete project' }));
    fireEvent.click(within(await screen.findByRole('dialog', { name: 'project' })).getByRole('button', { name: 'Delete' }));
    expect(screen.queryByText('First')).toBeNull();
    expect(await screen.findByText(/Could not delete project/)).toBeVisible();
    expect(await screen.findByText('First')).toBeVisible();
    expect(screen.queryByRole('dialog', { name: 'project' })).toBeNull();
  });

  it('clears the completed confirmation when the root group stays mounted', async () => {
    const view = renderSessionsScreen({
      machines: [
        {
          label: 'alpha',
          sessions: [listSession({ id: 'a1', title: 'Unassigned session' })],
          projects: [
            projectTally({
              project_id: 'p-project',
              root: '/Users/dev/project',
              name: 'project',
              session_count: 0,
              live_count: 0,
              awaiting_count: 0,
              last_activity_ms: 0,
            }),
          ],
          routes: { '/v1/projects/p-project': { deleted_session_ids: [] } },
        },
      ],
    });
    restore = view.restore;
    await screen.findByText('Unassigned session');
    view.requests.length = 0;
    let complete!: () => void;
    const response = new Promise<void>((resolve) => {
      complete = resolve;
    });
    const gateway = globalThis.fetch;
    globalThis.fetch = async (input, init) => {
      if (init?.method === 'DELETE') await response;
      return gateway(input, init);
    };

    fireEvent.click(screen.getByRole('button', { name: 'Actions for project' }));
    const menu = await screen.findByRole('dialog', { name: 'project' });
    fireEvent.click(within(menu).getByRole('button', { name: 'Delete project' }));
    fireEvent.click(within(menu).getByRole('button', { name: 'Delete' }));
    expect(screen.queryByRole('dialog', { name: 'project' })).toBeNull();
    expect(screen.queryByText('Deleting...')).toBeNull();
    await act(async () => complete());

    await waitFor(() => expect(screen.queryByRole('dialog', { name: 'project' })).toBeNull());
    expect(screen.queryByText('Deleting...')).toBeNull();
    expect(screen.getByText('Unassigned session')).toBeInTheDocument();
    expect(
      view.requests.filter((request) => request.method === 'DELETE').map((request) => request.path),
    ).toEqual(['/v1/projects/p-project?is_recursive=true']);
  });
});

// The project's own menu asks before it deletes, in the same sheet: no second dialog,
// and nothing reaches the machine until the reader confirms.
describe('deleting a project asks inside its own menu', () => {
  it('keeps one sheet, offers a way back, and deletes only on the second answer', async () => {
    const view = renderSessionsScreen({
      machines: [
        {
          label: 'alpha',
          sessions: [listSession({ id: 'a1', title: 'First' })],
        },
      ],
    });
    restore = view.restore;
    await screen.findByText('First');
    fireEvent.click(screen.getByRole('button', { name: 'Actions for project' }));
    const sheet = await screen.findByRole('dialog', { name: 'project' });
    view.requests.length = 0;
    const remove = within(sheet).getByRole('button', { name: 'Delete project' });
    expect(remove).not.toHaveClass('enabled:hover:bg-err-surface');
    expect(remove).toHaveClass('enabled:hover:text-err');
    expect(remove.querySelector('svg')?.parentElement).toHaveClass('text-inherit');
    expect(within(remove).getByText('Delete project')).toHaveClass('text-inherit');
    fireEvent.click(remove);

    const confirm = within(sheet).getByRole('button', { name: 'Delete' });
    expect(confirm).not.toHaveClass('enabled:hover:bg-err-surface');
    expect(confirm).toHaveClass('enabled:hover:text-err');
    expect(confirm.parentElement).toHaveClass('py-(--layout-sm)');
    expect(screen.getAllByRole('dialog')).toEqual([sheet]);
    expect(view.requests.some((request) => request.method === 'DELETE')).toBe(false);

    fireEvent.click(screen.getByRole('button', { name: 'Keep the project' }));
    fireEvent.click(await screen.findByRole('button', { name: 'Delete project' }));
    fireEvent.click(within(sheet).getByRole('button', { name: 'Delete' }));

    await waitFor(() =>
      expect(
        view.requests.some(
          (request) => request.method === 'DELETE' && request.path === '/v1/sessions/a1',
        ),
      ).toBe(true),
    );
    await waitFor(() => expect(screen.queryByRole('dialog', { name: 'project' })).toBeNull());
  });
});

// Regression, user report: a project deleted from the desktop came back on every
// refresh. Its folder still held archived sessions, the overview counted them, and
// the purge walk read only the unarchived list, so it deleted nothing.
describe('deleting a folder-only project', () => {
  it('deletes its archived sessions too', async () => {
    const view = renderSessionsScreen({
      machines: [
        {
          label: 'alpha',
          sessions: [
            listSession({ id: 'a1', title: 'First' }),
            listSession({ id: 'a2', title: 'Put away', archived_at: 1 }),
          ],
        },
      ],
    });
    restore = view.restore;
    await screen.findByText('First');
    fireEvent.click(screen.getByRole('button', { name: 'Actions for project' }));
    const sheet = await screen.findByRole('dialog', { name: 'project' });
    view.requests.length = 0;
    fireEvent.click(within(sheet).getByRole('button', { name: 'Delete project' }));
    fireEvent.click(within(sheet).getByRole('button', { name: 'Delete' }));

    await waitFor(() =>
      expect(
        view.requests
          .filter((request) => request.method === 'DELETE')
          .map((request) => request.path)
          .sort(),
      ).toEqual(['/v1/sessions/a1', '/v1/sessions/a2']),
    );
  });
});

// Regression, issue #2216: deleting ONE session re-read the WHOLE fleet's session
// list — every paired machine, every window of it — although the app already knew
// exactly which row had gone. On a few-hundred-session store that was ~315 KB
// re-downloaded, on every machine, to remove one row the app had just removed.
describe('deleting a session does not re-download the fleet', () => {
  const fleet = () => [
    {
      label: 'alpha',
      sessions: [
        listSession({ id: 'a1', title: 'First' }),
        listSession({ id: 'a2', title: 'Second' }),
      ],
    },
    { label: 'beta', sessions: [listSession({ id: 'b1', title: 'Elsewhere' })] },
  ];

  const listReads = (view: { requests: { method: string; path: string }[] }) =>
    view.requests.filter(
      (request) =>
        request.method === 'GET' &&
        request.path.startsWith('/v1/sessions?') &&
        // A project's page is a read of ITS own (`GatewayClient.listProjectPage`).
        !request.path.includes('root='),
    );

  it('drops the active row locally and re-lists nothing', async () => {
    const view = renderSessionsScreen({ machines: fleet() });
    restore = view.restore;
    await screen.findByText('First');
    expect(screen.queryByText('Elsewhere')).toBeNull();
    view.requests.length = 0;

    fireEvent.click(
      screen
        .getByRole('group', { name: 'First actions' })
        .querySelector("button[aria-label='Delete']")!,
    );
    fireEvent.click(await screen.findByText('Yes, delete'));

    // No full fleet read is needed to remove the row.
    await waitFor(() => expect(screen.queryByText('First')).toBeNull());
    expect(screen.getByText('Second')).toBeVisible();
    expect(screen.queryByText('Elsewhere')).toBeNull();
    expect(listReads(view)).toEqual([]);
  });

  it("renames from the gateway's own answer, re-listing nothing", async () => {
    const view = renderSessionsScreen({
      machines: [
        {
          label: 'alpha',
          sessions: [listSession({ id: 'a1', title: 'First' })],
          routes: { '/v1/sessions/a1': listSession({ id: 'a1', title: 'Renamed' }) },
        },
        { label: 'beta', sessions: [listSession({ id: 'b1', title: 'Elsewhere' })] },
      ],
    });
    restore = view.restore;
    await screen.findByText('First');
    expect(screen.queryByText('Elsewhere')).toBeNull();
    view.requests.length = 0;

    fireEvent.click(
      screen
        .getByRole('group', { name: 'First actions' })
        .querySelector("button[aria-label='Rename']")!,
    );
    const field = await screen.findByRole('textbox', { name: 'Rename First' });
    expect(screen.queryByRole('dialog')).toBeNull();
    fireEvent.change(field, { target: { value: 'Renamed' } });
    fireEvent.keyDown(field, { key: 'Enter' });

    await waitFor(() => expect(screen.getByText('Renamed')).toBeVisible());
    expect(
      view.requests
        .filter((request) => request.method === 'PATCH')
        .map((request) => [request.path, request.body]),
    ).toEqual([['/v1/sessions/a1', { title: 'Renamed' }]]);
    expect(screen.queryByText('Elsewhere')).toBeNull();
    expect(listReads(view)).toEqual([]);
  });
});

// User request: Shift-select several sessions, then the regular delete deletes all of them.
describe('deleting a Shift-selected batch of sessions', () => {
  const batch = () => [
    {
      label: 'alpha',
      sessions: [
        listSession({ id: 'b1', title: 'One' }),
        listSession({ id: 'b2', title: 'Two' }),
        listSession({ id: 'b3', title: 'Three' }),
      ],
    },
  ];
  const surface = (sid: string) =>
    document.querySelector(`[data-session-id="${sid}"]`) as HTMLElement;
  const deletes = (view: ReturnType<typeof renderSessionsScreen>) =>
    view.requests
      .filter((request) => request.method === 'DELETE')
      .map((request) => request.path)
      .sort();

  async function selectAll() {
    const matchMedia = window.matchMedia;
    vi.spyOn(window, 'matchMedia').mockImplementation((query) => ({
      ...matchMedia(query),
      matches: query === '(pointer: fine)',
    }));
    const view = renderSessionsScreen({ machines: batch() });
    restore = () => {
      view.restore();
      vi.restoreAllMocks();
    };
    await screen.findByText('One');
    fireEvent.click(surface('b1'));
    fireEvent.click(surface('b3'), { shiftKey: true });
    for (const sid of ['b1', 'b2', 'b3']) {
      expect(surface(sid)).toHaveAttribute('aria-pressed', 'true');
    }
    view.requests.length = 0;
    return view;
  }

  it('hides the entire batch immediately and restores only a refused session', async () => {
    await selectAll();
    const gateway = globalThis.fetch;
    let finish!: () => void;
    const pending = new Promise<void>((resolve) => { finish = resolve; });
    globalThis.fetch = async (input, init) => {
      if (init?.method === 'DELETE') {
        await pending;
        if (String(input).includes('/sessions/b2')) {
          return new Response(JSON.stringify({ error: { type: 'session-busy' } }), { status: 409 });
        }
      }
      return gateway(input, init);
    };
    fireEvent.keyDown(window, { key: 'Delete' });
    fireEvent.click(await screen.findByText('Yes, delete'));
    expect(screen.queryByText('Deleting...')).toBeNull();
    for (const id of ['b1', 'b2', 'b3']) expect(surface(id)).toBeNull();
    await act(async () => finish());
    expect(await screen.findByText('Two')).toBeVisible();
    expect(await screen.findByText(/1 of 3 sessions could not be deleted/)).toBeVisible();
    expect(surface('b1')).toBeNull();
    expect(surface('b3')).toBeNull();
  });

  it('the Delete key asks once and deletes every selected session', async () => {
    const view = await selectAll();
    fireEvent.keyDown(window, { key: 'Delete' });
    await screen.findByRole('group', { name: 'Delete 3 selected sessions?' });
    expect(deletes(view)).toEqual([]);
    fireEvent.click(await screen.findByText('Yes, delete'));
    await waitFor(() =>
      expect(deletes(view)).toEqual(['/v1/sessions/b1', '/v1/sessions/b2', '/v1/sessions/b3']),
    );
    expect(await screen.findByText('Deleted 3 sessions.')).toBeVisible();
    await waitFor(() => expect(screen.queryByText('Two')).toBeNull());
    expect(screen.queryByText('One')).toBeNull();
    expect(screen.queryByText('Three')).toBeNull();
  });

  it("the section menu's Delete deletes the whole selection", async () => {
    const view = await selectAll();
    // A selection hides the row verbs; its section menu acts on every selected row.
    fireEvent.click(screen.getByRole('button', { name: 'Actions for sessions in /Users/dev/project' }));
    fireEvent.click(within(await screen.findByRole('dialog')).getByRole('button', { name: 'Delete' }));
    fireEvent.click(await screen.findByText('Yes, delete'));
    await waitFor(() =>
      expect(deletes(view)).toEqual(['/v1/sessions/b1', '/v1/sessions/b2', '/v1/sessions/b3']),
    );
  });

  it('a key typed into a field never deletes the selection', async () => {
    const view = await selectAll();
    const field = document.createElement('input');
    document.body.append(field);
    fireEvent.keyDown(field, { key: 'Backspace' });
    field.remove();
    expect(screen.queryByRole('group', { name: 'Delete 3 selected sessions?' })).toBeNull();
    expect(deletes(view)).toEqual([]);
  });
});

// User request: Shift-select several sessions, then the regular Archive archives all of them.
describe('archiving a Shift-selected batch of sessions', () => {
  it("the section menu's Archive archives the whole selection", async () => {
    const matchMedia = window.matchMedia;
    vi.spyOn(window, 'matchMedia').mockImplementation((query) => ({
      ...matchMedia(query),
      matches: query === '(pointer: fine)',
    }));
    const view = renderSessionsScreen({
      machines: [
        {
          label: 'alpha',
          sessions: [
            listSession({ id: 'c1', title: 'One' }),
            listSession({ id: 'c2', title: 'Two' }),
            listSession({ id: 'c3', title: 'Three' }),
            listSession({ id: 'c4', title: 'Four' }),
          ],
        },
      ],
    });
    restore = () => {
      view.restore();
      vi.restoreAllMocks();
    };
    await screen.findByText('One');
    const surface = (sid: string) =>
      document.querySelector(`[data-session-id="${sid}"]`) as HTMLElement;
    fireEvent.click(surface('c1'));
    fireEvent.click(surface('c3'), { shiftKey: true });
    view.requests.length = 0;

    await userEvent.click(screen.getByRole('button', { name: 'Actions for sessions in /Users/dev/project' }));
    await userEvent.click(within(await screen.findByRole('dialog')).getByRole('button', { name: 'Archive' }));

    await waitFor(() =>
      expect(
        view.requests
          .filter((request) => request.method === 'PATCH')
          .map((request) => [request.path, request.body])
          .sort(),
      ).toEqual([
        ['/v1/sessions/c1', { archived: true }],
        ['/v1/sessions/c2', { archived: true }],
        ['/v1/sessions/c3', { archived: true }],
      ]),
    );
    await waitFor(() => expect(screen.queryByText('Two')).toBeNull());
    expect(screen.queryByText('One')).toBeNull();
    expect(screen.queryByText('Three')).toBeNull();
    expect(screen.getByText('Four')).toBeVisible();
  });
});

// User request: select many projects at once, as with sessions, and delete them together.
describe('deleting a selected batch of projects', () => {
  it('the Delete key asks once on the first project and deletes only the selected ones', async () => {
    const matchMedia = window.matchMedia;
    vi.spyOn(window, 'matchMedia').mockImplementation((query) => ({
      ...matchMedia(query),
      matches: query === '(pointer: fine)',
    }));
    const at = (minute: number) => new Date(Date.UTC(2024, 4, 1, 10, minute)).toISOString();
    const view = renderSessionsScreen({
      machines: [
        {
          label: 'alpha',
          sessions: [
            listSession({ id: 'o1', title: 'In one', modified_at: Date.parse(at(3)), root: '/Users/dev/one' }),
            listSession({ id: 't1', title: 'In two', modified_at: Date.parse(at(2)), root: '/Users/dev/two' }),
            listSession({ id: 'h1', title: 'In three', modified_at: Date.parse(at(1)), root: '/Users/dev/three' }),
          ],
        },
      ],
    });
    restore = () => {
      view.restore();
      vi.restoreAllMocks();
    };
    await screen.findByText('In one');
    const header = (name: string) => screen.getByRole('button', { name: new RegExp(`^(Expand|Collapse) ${name}$`) });
    fireEvent.click(header('two'), { ctrlKey: true });
    fireEvent.click(header('one'), { ctrlKey: true });
    expect(screen.getByRole('region', { name: 'one sessions, selected' })).toBeInTheDocument();
    expect(screen.getByRole('region', { name: 'two sessions, selected' })).toBeInTheDocument();
    expect(screen.getByRole('region', { name: 'three sessions' })).toBeInTheDocument();
    view.requests.length = 0;

    fireEvent.keyDown(window, { key: 'Delete' });
    const sheet = await screen.findByRole('dialog', { name: 'one' });
    expect(view.requests.some((request) => request.method === 'DELETE')).toBe(false);
    fireEvent.click(within(sheet).getByRole('button', { name: 'Delete' }));
    expect(screen.queryByRole('dialog', { name: 'one' })).toBeNull();
    expect(screen.queryByRole('region', { name: /^one sessions/ })).toBeNull();
    expect(screen.queryByRole('region', { name: /^two sessions/ })).toBeNull();

    await waitFor(() =>
      expect(
        view.requests
          .filter((request) => request.method === 'DELETE')
          .map((request) => request.path)
          .sort(),
      ).toEqual(['/v1/sessions/o1', '/v1/sessions/t1']),
    );
    await waitFor(() => expect(screen.queryByRole('region', { name: /^two sessions/ })).toBeNull());
    expect(screen.queryByRole('region', { name: /^one sessions/ })).toBeNull();
    expect(screen.getByRole('region', { name: 'three sessions' })).toBeInTheDocument();
  });
});
