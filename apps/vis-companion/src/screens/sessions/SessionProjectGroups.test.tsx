// @vitest-environment jsdom
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { act, fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';

import { MENU_WIDTH } from '@/components/ui/menu-sizes';
import { STORY_FLEET_CONNS, STORY_NEWER_PROJECT } from '../../dev/story-data';
import { GatewayError, type GatewayClient } from '../../lib/gateway';
import {
  DROP_TARGET_ATTRIBUTE,
  beginLift,
  carryOver,
  dropTargetAt,
  releaseLift,
} from '../../lib/session-drag';
import type { ArchiveView, BandWindow, Session, SessionGroup, SettingsTarget } from '../../lib/types';
import { SHELF_ROWS } from './agent-nesting';
import { ProjectGroup, type ProjectActions, type ProjectCreation } from './SessionProjectGroups';

const conn = STORY_FLEET_CONNS[0];
const ROOT = STORY_NEWER_PROJECT.root;
const WALLET = 'group-wallet';

const WALLET_GROUP: SessionGroup = {
  id: WALLET,
  project_id: STORY_NEWER_PROJECT.projectId,
  name: 'Wallet work',
  color: 'blue',
  session_count: 2,
};

/** The steps over a project's ARCHIVED bands move this many at a time. Live bands have none. */
const ARCHIVED_GROUPS_PAGE = 15;
/** The window the archive stands on when it opens: its first page. The live wall has none. */
const ARCHIVED_BANDS: BandWindow = { limit: ARCHIVED_GROUPS_PAGE, offset: 0 };
/** When the bands of `shelves` were put away: the archive view answers them archived. */
const PUT_AWAY = 1730000000;

/**
 * What `GET /v1/session-groups` answers: ONE PAGE of the wall, and the WHOLE wall's own
 * tallies beside it — how many bands the project has, and how many sessions are filed
 * across all of them.
 */
function wall(
  groups: SessionGroup[],
  total = groups.length,
  offset = 0,
  limit: number | null = null,
) {
  return {
    project_id: STORY_NEWER_PROJECT.projectId,
    groups,
    total,
    session_total: groups.reduce((sum, group) => sum + group.session_count, 0),
    limit,
    offset,
    has_more: offset + groups.length < total,
  };
}

/** 24 bands, deeper than one page of the archive, and no session filed under any of them. */
const WIDE_WALL: SessionGroup[] = Array.from({ length: 24 }, (_, index) => ({
  ...WALLET_GROUP,
  id: `group-${String(index).padStart(2, '0')}`,
  name: `Band ${String(index).padStart(2, '0')}`,
  session_count: 0,
}));

/**
 * A machine holding that wall, live and archived alike, cut to whatever window a read asks
 * for, over rows that name none of its bands: the ARCHIVED WALL is the list these tests page.
 */
function shelves() {
  const loose = {
    rows: STORY_NEWER_PROJECT.rows,
    total: STORY_NEWER_PROJECT.rows.length,
    awaiting: [],
    grouped: [],
    nextCursor: '',
  };
  return machine({
    heldProjectPage: () => loose,
    listProjectPage: vi.fn(async () => loose),
    listSessionGroups: vi.fn(
      async (_root: string, _signal?: AbortSignal, view?: ArchiveView, bands?: BandWindow) => {
        const offset = bands?.offset ?? 0;
        const limit = bands?.limit ?? WIDE_WALL.length;
        const shown =
          view === 'only' ? WIDE_WALL.map((group) => ({ ...group, archived_at: PUT_AWAY })) : WIDE_WALL;
        return wall(shown.slice(offset, offset + limit), WIDE_WALL.length, offset, bands?.limit ?? null);
      },
    ),
  });
}

/** Two of this project's sessions are filed under one group; the rest are not. */
const ROWS: Session[] = STORY_NEWER_PROJECT.rows.map((row, index) =>
  index < 2
    ? { ...row, group_id: WALLET }
    : row,
);
const LOOSE = ROWS[2];

type Machine = Record<string, unknown>;

function machine(overrides: Machine = {}) {
  const page = { rows: ROWS, total: ROWS.length, awaiting: [], grouped: [], nextCursor: '' };
  return {
    base: 'https://story.example.com',
    heldProjectPage: () => page,
    heldSessionGroups: () => null,
    headSessionGroups: () => null,
    listProjectPage: vi.fn(async () => page),
    isSessionDeleted: () => false,
    listSessionGroups: vi.fn(async () => wall([WALLET_GROUP])),
    createSessionGroup: vi.fn(async (_root: string, name: string) => ({
      ...WALLET_GROUP,
      id: 'group-new',
      name,
      session_count: 0,
    })),
    updateSessionGroup: vi.fn(async () => WALLET_GROUP),
    deleteSessionGroup: vi.fn(async () => ({ detached: [ROWS[0].id, ROWS[1].id], deleted: [] })),
    assignSessionGroup: vi.fn(async (sid: string, gid: string | null) => ({
      ...(ROWS.find((row) => row.id === sid) ?? ROWS[0]),
      group_id: gid,
    })),
    ...overrides,
  };
}

function mount(
  client: Machine = machine(),
  creation?: ProjectCreation,
  needle = '',
  rows: Session[] = ROWS,
  actions?: ProjectActions,
  archive?: (session: Session) => Promise<Session>,
) {
  const started: ProjectCreation = creation ?? { state: null, start: vi.fn(async () => {}), importSnapshot: vi.fn() };
  const open = vi.fn();
  const requestDelete = vi.fn();
  // The rows this MACHINE is holding — its own window of the fleet. A poll that lands
  // hands the project a new one (`hold`), which is how a row arrives carrying an answer
  // it did not have a moment ago.
  const project = (held: Session[]) => (
    <ProjectGroup
      group={{
        root: ROOT,
        label: STORY_NEWER_PROJECT.name,
        projectId: STORY_NEWER_PROJECT.projectId,
        tally: { count: held.length, live: 0, awaiting: 0, unread: 0 },
        sessions: held,
      }}
      machine={{ conn, sessions: held }}
      context={{
        getClient: () => client as unknown as GatewayClient,
        drafts: {},
        previewId: null,
        preview: null,
        needle,
        openRow: null,
        actions: {
          commands: {
            open,
            rename: vi.fn(async () => {}),
            requestDelete,
            archive,
            toggleStar: vi.fn(),
          },
          deletion: {
            target: null,
            isBusy: false,
            error: null,
            confirm: vi.fn(),
            cancel: vi.fn(),
          },
        },
      }}
      reading={{
        pageSize: 10,
        isVisible: true,
      }}
      creation={started}
      projectActions={actions}
      initiallyOpen
    />
  );
  const view = render(project(rows));
  return {
    client,
    container: view.container,
    unmount: view.unmount,
    creation: started,
    open,
    requestDelete,
    user: userEvent.setup(),
    /** The next poll landed: this machine now holds these rows. */
    hold: (held: Session[]) => view.rerender(project(held)),
  };
}

/** The band and the rows filed under it, as one block inside the project's list. A band
 * starts folded, so this opens it as the reader does. */
async function band(name: string): Promise<HTMLElement> {
  const names = [`Expand ${name}`, `Collapse ${name}`];
  const disclosure = await screen.findByRole('button', { name: (label) => names.includes(label) });
  if (disclosure.getAttribute('aria-label') === names[0]) fireEvent.click(disclosure);
  return disclosure.closest('div')!.parentElement as HTMLElement;
}

const sheet = (label: string) => screen.getByRole('dialog', { name: label });

/** One row's action drawer, where its verbs stand: the wrapper a reader drags. */
function strip(scope: HTMLElement, sid: string): HTMLElement {
  const slab = scope.querySelector(`[data-session-id="${sid}"]`) as HTMLElement;
  return slab.closest('[draggable="true"]') as HTMLElement;
}

const surface = (sid: string) => document.querySelector(`[data-session-id="${sid}"]`) as HTMLElement;

function finePointer() {
  const matchMedia = window.matchMedia;
  vi.spyOn(window, 'matchMedia').mockImplementation((query) => ({
    ...matchMedia(query),
    matches: query === '(pointer: fine)',
  }));
}

/**
 * A press as WebKit delivers it: Safari, the iOS app and the macOS app. A pressed
 * button never takes focus, so whatever holds focus loses it to NOTHING between the
 * press and the click, and the app renders before the click lands.
 */
function pressInWebKit(target: HTMLElement) {
  fireEvent.pointerDown(target);
  fireEvent.mouseDown(target);
  act(() => (document.activeElement as HTMLElement | null)?.blur());
  fireEvent.pointerUp(target);
  fireEvent.mouseUp(target);
  fireEvent.click(target);
}

function dragCarrier() {
  const values = new Map<string, string>();
  return {
    setData: vi.fn((type: string, value: string) => values.set(type, value)),
    getData: vi.fn((type: string) => values.get(type) ?? ''),
    setDragImage: vi.fn(),
    effectAllowed: '',
    dropEffect: '',
  };
}

/** A one-row drag as a browser carries it: the id under `text/plain` alone. */
function carrying(id: string) {
  const carrier = dragCarrier();
  carrier.setData('text/plain', id);
  return carrier;
}

describe('ProjectGroup groups', () => {
  // A fold is REMEMBERED (`lib/project-fold`), so one test's shut band must not
  // arrive shut in the next one.
  beforeEach(() => window.localStorage.clear());
  afterEach(() => {
    vi.restoreAllMocks();
    vi.unstubAllGlobals();
  });

  it('shows each existing Private Space once on repeat and concurrent opens without provisioning', async () => {
    const empty = { ...WALLET_GROUP, id: 'group-empty', name: 'Notes', session_count: 0 };
    const client = machine({ listSessionGroups: vi.fn(async () => wall([WALLET_GROUP, empty])) });
    const fetch = vi.fn().mockRejectedValue(new Error('Offline'));
    vi.stubGlobal('fetch', fetch);
    const check = async () => {
      const view = mount(client);
      const project = within(view.container);
      const spaces = await project.findByRole('group', { name: 'Private Spaces' });
      for (const space of [WALLET_GROUP, empty]) {
        expect(within(spaces).getByRole('button', { name: `Expand ${space.name}` })).toBeVisible();
      }
      return view;
    };
    for (let launch = 0; launch < 2; launch++) (await check()).unmount();
    const views = await Promise.all([check(), check()]);
    views.forEach((view) => view.unmount());
    expect(fetch).not.toHaveBeenCalled();
    expect(client.createSessionGroup).not.toHaveBeenCalled();
    expect(client.updateSessionGroup).not.toHaveBeenCalled();
    expect(client.deleteSessionGroup).not.toHaveBeenCalled();
    expect(client.assignSessionGroup).not.toHaveBeenCalled();
  });

  // Reported in this Vis session: opening a project also opened its groups, so the
  // filed rows filled the screen. A group starts folded, and the reader opens it.
  it('opens a project with its groups folded', async () => {
    mount();
    expect(await screen.findByRole('button', { name: 'Expand Wallet work' })).toBeVisible();
    expect(await screen.findByText(LOOSE.title!)).toBeVisible();
    expect(screen.queryByText(ROWS[0].title!)).toBeNull();

    fireEvent.click(screen.getByRole('button', { name: 'Expand Wallet work' }));
    expect(await screen.findByText(ROWS[0].title!)).toBeVisible();
  });

  it('updates the group sticky offset and keeps its observer until the Space list unmounts', async () => {
    const height = vi.spyOn(HTMLElement.prototype, 'offsetHeight', 'get').mockReturnValue(44);
    const observed = new Map<Element, { resize: () => void; disconnect: ReturnType<typeof vi.fn> }>();
    vi.stubGlobal('ResizeObserver', class {
      private resize: () => void;
      constructor(resize: () => void) { this.resize = resize; }
      observe = (element: Element) => observed.set(element, { resize: this.resize, disconnect: this.disconnect });
      disconnect = vi.fn();
    });
    try {
      const { user, unmount } = mount();
      await band('Wallet work');
      // The Groups header paints only over the archive or a paged wall.
      await user.click(screen.getByRole('button', { name: `Actions for ${STORY_NEWER_PROJECT.name}` }));
      await user.click(within(sheet(STORY_NEWER_PROJECT.name)).getByText('Show archived Private Spaces'));
      const header = (await screen.findByText('Private Spaces')).parentElement!;
      const set = header.parentElement!;
      const observer = observed.get(header)!;
      expect(set.style.getPropertyValue('--groups-header-height')).toBe('44px');
      height.mockReturnValue(72);
      observer.resize();
      expect(set.style.getPropertyValue('--groups-header-height')).toBe('72px');
      await user.click(screen.getByRole('button', { name: `Collapse ${STORY_NEWER_PROJECT.name}` }));
      expect(observer.disconnect).not.toHaveBeenCalled();
      unmount();
      expect(observer.disconnect).toHaveBeenCalledOnce();
      expect(set.style.getPropertyValue('--groups-header-height')).toBe('');
    } finally {
      height.mockRestore();
      vi.unstubAllGlobals();
    }
  });

  // Regression, user report (paraphrased: a renamed session in a group kept its old name for a
  // while). The screen echoes a rename only into the machine's own window, and a filed row is
  // rarely in it, so the shelf painted the stale page copy until the next read.
  it('paints a renamed filed row with its new name before the next read', async () => {
    finePointer();
    const page = {
      rows: [ROWS[2], ROWS[3]],
      total: 2,
      awaiting: [],
      grouped: [ROWS[0], ROWS[1]],
      nextCursor: '',
    };
    const listProjectPage = vi.fn(async () => page);
    const { user } = mount(
      machine({ heldProjectPage: () => page, listProjectPage }),
      undefined,
      '',
      [ROWS[2], ROWS[3]],
    );
    const wallet = await band('Wallet work');
    const filed = ROWS[0];
    const reads = listProjectPage.mock.calls.length;
    const actions = within(wallet).getByRole('group', { name: `${filed.title} actions` });
    await user.click(within(actions).getByRole('button', { name: 'Rename' }));
    const field = within(wallet).getByRole('textbox', { name: `Rename ${filed.title}` });
    await user.clear(field);
    await user.type(field, 'Wallet release notes{Enter}');

    await waitFor(() => expect(within(wallet).queryByRole('textbox')).toBeNull());
    const row = wallet.querySelector(`[data-session-id="${filed.id}"]`) as HTMLElement;
    expect(within(row).getByText('Wallet release notes')).toBeVisible();
    expect(within(row).queryByText(filed.title as string)).toBeNull();
    expect(listProjectPage.mock.calls.length).toBe(reads);
  });

  // The two sets name their rows without repeating counts from the project header.
  // Filing a session moves it into its group, not into the loose Sessions set.
  it('keeps filed sessions out of the uncaptioned ungrouped rows', async () => {
    const page = {
      rows: [ROWS[2], ROWS[3]],
      total: 2,
      awaiting: [],
      grouped: [ROWS[0], ROWS[1]],
      nextCursor: '',
    };
    mount(machine({ heldProjectPage: () => page, listProjectPage: vi.fn(async () => page) }));
    const wallet = await band('Wallet work');
    const list = screen.getByRole('region', { name: `${STORY_NEWER_PROJECT.name} sessions` });

    // A live wall on one page needs no Groups header: the coloured bands name themselves.
    expect(within(list).queryByText('Private Spaces')).toBeNull();
    // The loose rows wear no caption, and no header counts sessions.
    expect(within(list).queryByText('Sessions')).toBeNull();
    const ungrouped = within(list).getByRole('group', { name: 'Sessions outside Private Spaces' });
    const sessionPaper = list.querySelector('[data-project-rows]') as HTMLElement;
    expect(sessionPaper).not.toHaveClass('pb-(--layout-sm)');
    expect(sessionPaper).not.toContainElement(wallet.querySelector(`[data-session-id="${ROWS[0].id}"]`));
    expect(sessionPaper).toContainElement(list.querySelector(`[data-session-id="${LOOSE.id}"]`));
    const projectHeader = within(list).getByText(STORY_NEWER_PROJECT.name).closest('header')!;
    expect(within(projectHeader).queryByText(/sessions?$/)).toBeNull();

    // The ungrouped rows hold neither filed row.
    const loose = [...ungrouped.querySelectorAll('[data-session-id]')].map((row) => row.getAttribute('data-session-id'));
    expect([...new Set(loose)]).toEqual([ROWS[2].id, ROWS[3].id]);
  });

  // A group takes a session out of the list, never out of the search: under a query the
  // project paints ONE set, and every hit is in it.
  it('answers a query with one set that still holds the filed sessions', async () => {
    mount(machine(), undefined, 'session');

    expect(await screen.findByRole('group', { name: 'Sessions outside Private Spaces' })).toBeInTheDocument();
    expect(screen.queryByRole('button', { name: 'Collapse Wallet work' })).toBeNull();
    expect(screen.queryByText('Private Spaces')).toBeNull();
    expect(
      [...document.querySelectorAll('[data-session-id]')].map((row) =>
        row.getAttribute('data-session-id'),
      ),
    ).toEqual(ROWS.map((row) => row.id));
  });

  // BLO-167, user report (paraphrased: "groups should be outside the paging, and there is
  // no way to tell a session is in one"): a band was cut from the page under it, so a
  // filed session deeper in the project was missing from its own group.
  it('paints a filed session the page does not hold, out of the shelves beside it', async () => {
    const offPage: Session = {
      ...ROWS[3],
      id: 'off-page-session',
      title: 'Filed forty pages down',
      group_id: WALLET,
    };
    const page = {
      rows: [ROWS[2], ROWS[3]],
      total: 2,
      awaiting: [],
      grouped: [ROWS[0], ROWS[1], offPage],
      nextCursor: '',
    };
    mount(machine({ heldProjectPage: () => page, listProjectPage: vi.fn(async () => page) }));
    const wallet = await band('Wallet work');
    expect(
      [...wallet.querySelectorAll('[data-session-id]')].map((row) =>
        row.getAttribute('data-session-id'),
      ),
    ).toEqual([ROWS[0].id, ROWS[1].id, offPage.id]);
    // The pager below walks the LOOSE sessions only; the shelf is not part of that walk.
    const list = screen.getByRole('region', { name: `${STORY_NEWER_PROJECT.name} sessions` });
    expect(
      [...list.querySelectorAll('[data-session-id]')].map((row) =>
        row.getAttribute('data-session-id'),
      ),
    ).toEqual([ROWS[2].id, ROWS[3].id]);
  });

  // Regression, user report: a session filed in a group never reported a new answer.
  // Read marks used to be a per-device watermark seeded from the FLEET WINDOW — the
  // newest twenty rows across every machine — while a group shelf is answered COMPLETE
  // however deep its sessions sit (`?grouped=aside`). A filed row below that window
  // therefore carried no watermark at all and read as already seen. The gateway owns
  // the mark now, so a shelved row arrives carrying its own answer.
  it('raises NEW on a filed session the fleet window never held', async () => {
    const shelved: Session = {
      ...ROWS[0],
      id: 'filed-below-the-window',
      title: 'Filed forty pages down',
      group_id: WALLET,
      answer_count: 3,
    };
    const page = {
      rows: [LOOSE],
      total: 1,
      awaiting: [],
      grouped: [shelved],
      nextCursor: '',
    };
    // This machine holds the loose row alone; the filed one sits below its window.
    const { hold } = mount(
      machine({ heldProjectPage: () => page, listProjectPage: vi.fn(async () => page) }),
      undefined,
      '',
      [LOOSE],
    );
    await band('Wallet work');

    // The answer lands, and the row rides up into the window carrying the gateway's
    // own unread mark.
    await act(async () => {
      hold([LOOSE, { ...shelved, answer_count: 4, is_unread: true, unread_answers: 1 }]);
    });

    expect(await screen.findByText('NEW')).toBeInTheDocument();
  });

  it('disables only the in-flight group creation', async () => {
    const { user } = mount(machine(), {
      state: { at: `https://story.example.com\u0000${ROOT}\u0000${WALLET}`, label: 'Creating...' },
      start: vi.fn(async () => {}),
      importSnapshot: vi.fn(),
    });
    await user.click(await screen.findByRole('button', { name: 'Actions for Wallet work' }));
    expect(within(sheet(`Private Spaces in ${ROOT}`)).getByText('New session').closest('button')).toBeDisabled();
    await user.click(document.body);
    expect(screen.getByRole('button', { name: `New session in ${STORY_NEWER_PROJECT.name}` })).toBeEnabled();
  });

  it('imports a session into the group of its menu, and into the project from the sessions menu', async () => {
    const importSnapshot = vi.fn();
    const { user } = mount(machine(), { state: null, start: vi.fn(async () => {}), importSnapshot });
    await user.click(await screen.findByRole('button', { name: 'Actions for Wallet work' }));
    await user.click(within(sheet(`Private Spaces in ${ROOT}`)).getByRole('button', { name: /^Import snapshot/ }));
    expect(importSnapshot).toHaveBeenLastCalledWith(conn, ROOT, WALLET);
    await user.click(screen.getByRole('button', { name: `Actions for ${STORY_NEWER_PROJECT.name}` }));
    await user.click(within(sheet(STORY_NEWER_PROJECT.name)).getByRole('button', { name: /^Import snapshot/ }));
    expect(importSnapshot).toHaveBeenLastCalledWith(conn, ROOT);
  });

  it('opens project and group settings from cog-marked actions near the menu bottom', async () => {
    const read = vi.fn(async (_signal: AbortSignal | undefined, owner: SettingsTarget) => ({
      revision: 'project-settings-fixture',
      scope: owner.scope,
      target_id: owner.target_id,
      groups: [],
    }));
    const { user } = mount(
      machine({
        cachedSettings: () => null,
        settings: read,
        cachedMcpServers: () => [],
        mcpServers: vi.fn(async () => []),
      }),
    );
    // Settings belong to the project, so they stand in the project's own menu only.
    await user.click(await screen.findByRole('button', { name: `Actions for ${STORY_NEWER_PROJECT.name}` }));
    await user.click(within(sheet(STORY_NEWER_PROJECT.name)).getByText('Manage project'));
    const project = within(sheet(STORY_NEWER_PROJECT.name)).getByRole('button', { name: 'Settings' });
    expect(project.querySelector('svg.lucide-settings')).toBeInTheDocument();
    await user.click(project);
    expect(await screen.findByRole('dialog', { name: 'Project settings' })).toBeInTheDocument();
    await waitFor(() =>
      expect(read).toHaveBeenCalledWith(expect.any(AbortSignal), { scope: 'project', target_id: ROOT }),
    );
    await user.click(screen.getByRole('button', { name: 'Close Project settings' }));
    await user.click(screen.getByRole('button', { name: 'Actions for Wallet work' }));
    const group = within(sheet(`Private Spaces in ${ROOT}`)).getByRole('button', { name: 'Settings' });
    expect(group.querySelector('svg.lucide-settings')).toBeInTheDocument();
    const groupMenu = sheet(`Private Spaces in ${ROOT}`);
    expect(within(groupMenu).getAllByRole('button').slice(-2)).toEqual([
      group,
      within(groupMenu).getByRole('button', { name: 'Delete Space' }),
    ]);
    await user.click(group);
    expect(await screen.findByRole('dialog', { name: 'Private Space settings' })).toBeInTheDocument();
    await waitFor(() =>
      expect(read).toHaveBeenCalledWith(expect.any(AbortSignal), { scope: 'group', target_id: WALLET }),
    );
  });

  it('keeps quiet project rows clear until hover', async () => {
    mount();
    await band('Wallet work');
    const row = surface(LOOSE.id);
    expect(row.querySelector('[data-session-status-dot]')).toBeNull();
    expect(row.querySelector('[data-session-favorite-slot]')).toBeNull();
    expect(row.querySelector('[data-session-age]')).toHaveClass('mouse:hidden', 'mouse:group-hover/session:block');
  });

  // Regression: renaming replaced the project's folder with an empty slot.
  it.each([true, false])('keeps the project folder while renaming with expanded=%s', async (expanded) => {
    const name = STORY_NEWER_PROJECT.name;
    const actions = { rename: vi.fn(async () => {}), move: vi.fn(), remove: vi.fn(async () => {}) };
    const { user } = mount(machine(), undefined, '', ROWS, actions);
    const dots = await screen.findByRole('button', { name: `Actions for ${name}` });
    if (!expanded) await user.click(screen.getByRole('button', { name: `Collapse ${name}` }));
    const header = dots.closest('header')!;
    const selector = expanded ? 'svg.lucide-folder-open' : 'svg.lucide-folder';
    const folder = header.querySelector(selector)!;
    expect(folder).toBeVisible();
    expect(header.querySelector('svg.lucide-square-pen')).toBeVisible();
    const mark = folder.outerHTML;

    await user.click(dots);
    await user.click(within(sheet(name)).getByText('Manage project'));
    await user.click(within(sheet(name)).getByText('Rename project'));
    const field = screen.getByRole('textbox', { name: `Rename ${name}` });
    const editingFolder = header.querySelector(selector);
    expect(editingFolder).toBeVisible();
    expect(editingFolder?.outerHTML).toBe(mark);
    expect(field).toHaveFocus();

    await user.keyboard('{Escape}');
    expect(screen.getByRole('button', { name: `${expanded ? 'Collapse' : 'Expand'} ${name}` }))
      .toHaveAttribute('aria-expanded', String(expanded));
    expect(actions.rename).not.toHaveBeenCalled();
  });

  // Regression, verifier report: Escape closed the row menu and the header menu, but not
  // the menu of a project, of its groups or of its sessions.
  it('keeps desktop actions keyboard accessible and opens them by right-click', async () => {
    finePointer();
    const { user } = mount();
    await band('Wallet work');
    const row = document.querySelector<HTMLElement>('[data-session-id]')!;
    const trigger = within(row.closest('[data-session-row]')!).getByRole('button', { name: /^Actions for / });
    for (const button of [
      trigger,
      screen.getByRole('button', { name: 'Actions for Wallet work' }),
      screen.getByRole('button', { name: `Actions for ${STORY_NEWER_PROJECT.name}` }),
    ]) {
      expect(button).toHaveClass('mouse:not-focus-visible:sr-only');
    }
    fireEvent.contextMenu(row, { clientX: 80, clientY: 100 });
    expect(screen.getByRole('dialog')).toBeVisible();
    await user.keyboard('{Escape}');
    trigger.focus();
    await user.keyboard('{Enter}');
    expect(screen.getByRole('dialog')).toBeVisible();
  });

  it.each([
    { dots: `Actions for ${STORY_NEWER_PROJECT.name}`, label: STORY_NEWER_PROJECT.name },
    { dots: 'Actions for Wallet work', label: `Private Spaces in ${ROOT}` },
  ])('closes the menu of "$dots" with Escape', async ({ dots, label }) => {
    const { user } = mount();
    await band('Wallet work');
    await user.click(screen.getByRole('button', { name: dots }));
    expect(sheet(label)).toBeInTheDocument();
    await user.keyboard('{Escape}');
    expect(screen.queryByRole('dialog', { name: label })).toBeNull();
  });

  // Regression: the wider folder panel reused the menu's position and crossed the right edge.
  it.each([
    { width: 390, source: 'button', left: 12 },
    { width: 390, source: 'context', left: 12 },
    { width: 1440, source: 'button', left: 1040 },
    { width: 1440, source: 'context', left: 1040 },
  ])('fits Change folder at width=$width from $source', async ({ width, source, left }) => {
    vi.stubGlobal('innerWidth', width);
    vi.stubGlobal('innerHeight', 900);
    finePointer();
    const name = STORY_NEWER_PROJECT.name;
    const actions = { rename: vi.fn(async () => {}), move: vi.fn(), remove: vi.fn(async () => {}) };
    const { user } = mount(machine(), undefined, '', ROWS, actions);
    const dots = await screen.findByRole('button', { name: `Actions for ${name}` });
    vi.spyOn(dots, 'getBoundingClientRect').mockReturnValue(new DOMRect(width - 48, 200, 32, 32));
    if (source === 'button') {
      await user.click(dots);
    } else {
      fireEvent.contextMenu(dots.closest('header')!, { clientX: width - 16, clientY: 232 });
    }
    const menu = sheet(name);
    const top = menu.style.getPropertyValue('--menu-top');
    await user.click(within(menu).getByText('Manage project'));
    await user.click(within(menu).getByText('Change folder'));

    expect(actions.move).toHaveBeenCalledWith(
      conn,
      expect.objectContaining({ root: ROOT }),
      expect.objectContaining({ left, top: Number.parseFloat(top) }),
    );
  });

  // The project header names the project and holds its own verbs. The same menu opens
  // from its ⋯ and from a pointer's secondary click, like every other band in the list.
  it('opens the project menu from its header and runs its verbs', async () => {
    finePointer();
    const name = STORY_NEWER_PROJECT.name;
    const actions = { rename: vi.fn(async () => {}), move: vi.fn(), remove: vi.fn(async () => {}) };
    const { user } = mount(machine(), undefined, '', ROWS, actions);
    const dots = await screen.findByRole('button', { name: `Actions for ${name}` });
    await band('Wallet work');

    expect(fireEvent.contextMenu(dots.closest('header')!, { clientX: 40, clientY: 40 })).toBe(false);
    await within(sheet(name)).findByText('Show archived sessions');
    expect(within(sheet(name)).getAllByRole('button').map((button) => button.textContent)).toEqual([
      'Manage project',
      'Select sessions',
      'Import snapshot',
      'Show archived sessions',
      'Show archived Private Spaces',
      'Delete project',
    ]);
    expect(sheet(name).style.getPropertyValue('--menu-width')).toBe('216px');
    expect(within(sheet(name)).getAllByRole('separator')).toHaveLength(3);
    await user.click(within(sheet(name)).getByText('Manage project'));
    const backInset = 'pl-[calc(var(--layout-menu-inset)-var(--layout-menu-gap))]';
    expect(within(sheet(name)).getByRole('button', { name: 'Back' })).toHaveClass(backInset);
    expect(within(sheet(name)).getByRole('button', { name: 'Rename project' })).not.toHaveClass(backInset);
    // A group is not a folder: the two verbs must not share the project's folder mark.
    const icon = (title: string) => within(sheet(name)).getByText(title).closest('button')!.querySelector('svg');
    expect(icon('Change folder')).toHaveClass('lucide-folder');
    expect(icon('New Private Space')).toHaveClass('lucide-layout-list');
    await user.click(within(sheet(name)).getByText('Change folder'));
    expect(actions.move).toHaveBeenCalledWith(conn, expect.objectContaining({ root: ROOT }), expect.anything());

    await user.click(dots);
    await user.click(within(sheet(name)).getByText('Manage project'));
    await user.click(within(sheet(name)).getByText('Rename project'));
    const field = screen.getByRole('textbox', { name: `Rename ${name}` });
    await user.clear(field);
    await user.type(field, 'Wallet app{Enter}');
    expect(actions.rename).toHaveBeenCalledWith(conn, expect.objectContaining({ root: ROOT }), 'Wallet app');

    await user.click(dots);
    await user.click(within(sheet(name)).getByText('Delete project'));
    expect(actions.remove).not.toHaveBeenCalled();
    await user.click(within(sheet(name)).getByRole('button', { name: 'Delete' }));
    await waitFor(() => expect(actions.remove).toHaveBeenCalledWith(conn, expect.objectContaining({ root: ROOT })));
    await waitFor(() => expect(screen.queryByRole('dialog', { name })).toBeNull());
  });

  // User report: a project without groups painted an empty Groups row only to hold
  // "New Private Space". The project's own menu holds it instead.
  it('hides the Groups set in a project without groups and creates one from the project menu', async () => {
    const empty = { rows: [], total: 0, awaiting: [], grouped: [], nextCursor: '' };
    const { client, user } = mount(
      machine({
        heldProjectPage: () => empty,
        listProjectPage: vi.fn(async () => empty),
        listSessionGroups: vi.fn(async () => wall([])),
      }),
      undefined,
      '',
      [],
    );
    const name = STORY_NEWER_PROJECT.name;
    expect(await screen.findByRole('group', { name: 'Sessions outside Private Spaces' })).toBeInTheDocument();
    expect(screen.queryByText('Private Spaces')).toBeNull();
    expect(screen.queryByRole('button', { name: `Actions for Private Spaces in ${ROOT}` })).toBeNull();
    await user.click(screen.getByRole('button', { name: `Collapse ${name}` }));
    await user.click(screen.getByRole('button', { name: `Expand ${name}` }));
    expect(screen.getByRole('group', { name: 'Sessions outside Private Spaces' })).toBeInTheDocument();
    expect(screen.queryByText('Private Spaces')).toBeNull();

    await user.click(screen.getByRole('button', { name: `Actions for ${name}` }));
    await user.click(within(sheet(name)).getByText('Manage project'));
    await user.click(within(sheet(name)).getByText('New Private Space'));
    await user.type(screen.getByLabelText('Private Space name'), 'Receipts');
    await user.click(screen.getByRole('button', { name: 'Create' }));
    await waitFor(() => expect(client.createSessionGroup).toHaveBeenCalledWith(ROOT, 'Receipts'));
  });

  it('folds one group without folding the project', async () => {
    const { user } = mount();
    const wallet = await band('Wallet work');
    await user.click(within(wallet).getByRole('button', { name: 'Collapse Wallet work' }));
    expect(wallet.querySelector(`[data-session-id="${ROWS[0].id}"]`)).toBeNull();
    expect(within(wallet).getByRole('button', { name: 'Expand Wallet work' }).parentElement)
      .not.toHaveClass('border-b');
    // The project stays open: only the band it was folded in lost its rows.
    const list = screen.getByRole('region', { name: `${STORY_NEWER_PROJECT.name} sessions` });
    expect(list.querySelectorAll(`[data-session-id="${LOOSE.id}"]`)).toHaveLength(1);
  });

  it('returns from the palette without changing the Space colour', async () => {
    const updateSessionGroup = vi.fn();
    const { user } = mount(machine({ updateSessionGroup }));
    await band('Wallet work');
    await user.click(screen.getByRole('button', { name: 'Actions for Wallet work' }));
    await user.click(screen.getByText('Choose colour'));
    await user.click(screen.getByRole('button', { name: 'Back' }));
    expect(screen.getByText('Choose colour')).toBeVisible();
    expect(updateSessionGroup).not.toHaveBeenCalled();
  });

  it('creates a group from the project menu', async () => {
    const { client, user } = mount();
    await band('Wallet work');
    await user.click(screen.getByRole('button', { name: `Actions for ${STORY_NEWER_PROJECT.name}` }));
    await user.click(within(sheet(STORY_NEWER_PROJECT.name)).getByText('Manage project'));
    await user.click(within(sheet(STORY_NEWER_PROJECT.name)).getByText('New Private Space'));
    await user.click(screen.getByRole('button', { name: 'Back' }));
    await user.click(within(sheet(STORY_NEWER_PROJECT.name)).getByText('New Private Space'));
    await user.type(screen.getByLabelText('Private Space name'), 'Receipts');
    await user.click(screen.getByRole('button', { name: 'Create' }));
    await waitFor(() => expect(client.createSessionGroup).toHaveBeenCalledWith(ROOT, 'Receipts'));
  });

  // Regression, user report: renaming a group opened a second question over the list
  // instead of letting its band be edited like a session title.
  it('renames the group in its band without a second dialog', async () => {
    let current = WALLET_GROUP;
    const client = machine({
      listSessionGroups: vi.fn(async () => wall([current])),
      updateSessionGroup: vi.fn(async (_id: string, change: { name: string }) => {
        current = { ...current, ...change };
        return current;
      }),
    });
    const { user } = mount(client);
    const wallet = await band('Wallet work');
    await user.click(screen.getByRole('button', { name: 'Actions for Wallet work' }));
    await user.click(within(sheet(`Private Spaces in ${ROOT}`)).getByText('Rename Space'));

    expect(screen.queryByRole('dialog', { name: `Private Spaces in ${ROOT}` })).toBeNull();
    const field = within(wallet).getByRole('textbox', { name: 'Rename Wallet work' });
    expect(field).toHaveValue('Wallet work');
    expect(field).toHaveFocus();
    expect(within(wallet).getByRole('button', { name: 'Collapse Wallet work' })).toBeVisible();
    await user.clear(field);
    await user.type(field, '  Payments  {Enter}');
    await waitFor(() =>
      expect(client.updateSessionGroup).toHaveBeenCalledWith(WALLET, { name: 'Payments' }),
    );
    expect(await screen.findByRole('button', { name: 'Collapse Payments' })).toBeVisible();
  });

  it('saves an inline group rename when the field loses focus', async () => {
    let current = WALLET_GROUP;
    const client = machine({
      listSessionGroups: vi.fn(async () => wall([current])),
      updateSessionGroup: vi.fn(async (_id: string, change: { name: string }) => {
        current = { ...current, ...change };
        return current;
      }),
    });
    const { user } = mount(client);
    await band('Wallet work');
    await user.click(screen.getByRole('button', { name: 'Actions for Wallet work' }));
    await user.click(within(sheet(`Private Spaces in ${ROOT}`)).getByText('Rename Space'));
    const field = screen.getByRole('textbox', { name: 'Rename Wallet work' });
    await user.clear(field);
    await user.type(field, 'Invoices');
    await user.tab();
    await waitFor(() =>
      expect(client.updateSessionGroup).toHaveBeenCalledWith(WALLET, { name: 'Invoices' }),
    );
    expect(await screen.findByRole('button', { name: 'Collapse Invoices' })).toBeVisible();
  });

  it('cancels an inline group rename and keeps refused names editable', async () => {
    let finish!: () => void;
    const pending = new Promise<void>((resolve) => { finish = resolve; });
    const client = machine({
      updateSessionGroup: vi.fn(async () => {
        await pending;
        throw new GatewayError(409, 'group-exists');
      }),
    });
    const { user } = mount(client);
    await band('Wallet work');
    const start = async () => {
      await user.click(screen.getByRole('button', { name: 'Actions for Wallet work' }));
      await user.click(within(sheet(`Private Spaces in ${ROOT}`)).getByText('Rename Space'));
      return screen.getByRole('textbox', { name: 'Rename Wallet work' });
    };
    let field = await start();
    await user.clear(field);
    await user.type(field, 'Keep me{Escape}');
    expect(screen.queryByRole('textbox', { name: 'Rename Wallet work' })).toBeNull();
    expect(client.updateSessionGroup).not.toHaveBeenCalled();

    field = await start();
    await user.clear(field);
    await user.type(field, '  {Enter}');
    expect(client.updateSessionGroup).not.toHaveBeenCalled();
    expect(screen.getByRole('textbox', { name: 'Rename Wallet work' })).toHaveFocus();
    await user.clear(field);
    await user.type(field, 'Existing{Enter}');
    expect(screen.queryByRole('textbox')).toBeNull();
    expect(screen.getByText('Existing')).toBeVisible();
    await act(async () => finish());
    expect(await screen.findByRole('status')).toHaveTextContent(
      'This project already has a Space with that name.',
    );
    expect(field).toHaveValue('Existing');
  });

  describe('group header context menu', () => {
    it.each(['header', 'name', 'fold', 'actions'])(
      'opens the same group actions at the cursor from the %s',
      async (part) => {
        finePointer();
        const { creation, user } = mount();
        await band('Wallet work');
        const fold = screen.getByRole('button', { name: 'Collapse Wallet work' });
        const actions = screen.getByRole('button', { name: 'Actions for Wallet work' });
        await user.click(actions);
        const verbs = within(sheet(`Private Spaces in ${ROOT}`)).getAllByRole('button').map((button) => button.textContent);
        await user.click(sheet(`Private Spaces in ${ROOT}`).parentElement!);
        expect(screen.queryByRole('dialog')).toBeNull();

        const target = part === 'header' ? fold.parentElement!
          : part === 'name' ? within(fold).getByText('Wallet work')
          : part === 'actions' ? actions : fold;
        expect(fireEvent.contextMenu(target, { clientX: 40, clientY: 40 })).toBe(false);
        const menu = sheet(`Private Spaces in ${ROOT}`);
        expect(within(menu).getAllByRole('button').map((button) => button.textContent)).toEqual(verbs);
        expect(menu.style.getPropertyValue('--menu-left')).toBe('40px');
        expect(menu.style.getPropertyValue('--menu-top')).toBe('46px');
        expect(fold).toHaveAttribute('aria-expanded', 'true');
        await user.click(within(menu).getByText('New session'));
        await waitFor(() => expect(creation.start).toHaveBeenCalledWith(conn, ROOT, WALLET));
      },
    );

    it('keeps a collapsed group folded and fits Control-click actions inside the viewport', async () => {
      finePointer();
      const { user } = mount();
      await band('Wallet work');
      await user.click(screen.getByRole('button', { name: 'Collapse Wallet work' }));
      const fold = screen.getByRole('button', { name: 'Expand Wallet work' });
      expect(fireEvent.contextMenu(fold, {
        ctrlKey: true, clientX: window.innerWidth - 20, clientY: window.innerHeight - 20,
      })).toBe(false);
      const menu = sheet(`Private Spaces in ${ROOT}`);
      expect(menu.style.getPropertyValue('--menu-left')).toBe(`${window.innerWidth - 20 - MENU_WIDTH}px`);
      expect(menu.style.getPropertyValue('--menu-bottom')).toBe('26px');
      expect(fold).toHaveAttribute('aria-expanded', 'false');
      await user.click(menu.parentElement!);
      expect(screen.queryByRole('dialog')).toBeNull();
      expect(fold).toHaveAttribute('aria-expanded', 'false');
    });

    it('leaves touch long-press to the platform', async () => {
      mount();
      await band('Wallet work');
      const fold = screen.getByRole('button', { name: 'Collapse Wallet work' });
      expect(fireEvent.contextMenu(fold, { clientX: 40, clientY: 40 })).toBe(true);
      expect(screen.queryByRole('dialog')).toBeNull();
      expect(fold).toHaveAttribute('aria-expanded', 'true');
    });

    it('keeps the native editing menu while renaming a group', async () => {
      finePointer();
      const { client, user } = mount();
      await band('Wallet work');
      await user.click(screen.getByRole('button', { name: 'Actions for Wallet work' }));
      await user.click(within(sheet(`Private Spaces in ${ROOT}`)).getByText('Rename Space'));
      const field = screen.getByRole('textbox', { name: 'Rename Wallet work' });
      expect(fireEvent.contextMenu(field, { clientX: 40, clientY: 40 })).toBe(true);
      expect(screen.queryByRole('dialog')).toBeNull();
      expect(field).toHaveFocus();
      expect(client.updateSessionGroup).not.toHaveBeenCalled();
    });
  });
  it('asks what becomes of the sessions before it deletes a group', async () => {
    const { client, user } = mount();
    await band('Wallet work');
    await user.click(screen.getByRole('button', { name: 'Actions for Wallet work' }));
    await user.click(within(sheet(`Private Spaces in ${ROOT}`)).getByText('Delete Space'));
    // BOTH answers are offered, each behind its own mark and nothing else: no band
    // repeating the name the reader just pressed, and no sentence under either title.
    // Nothing has reached the machine yet.
    expect(
      within(sheet(`Private Spaces in ${ROOT}`)).queryByText(`Delete ${WALLET_GROUP.name}`),
    ).toBeNull();
    const keep = screen.getByText('Keep its sessions').closest('button') as HTMLElement;
    expect(client.deleteSessionGroup).not.toHaveBeenCalled();
    await user.click(keep);
    await waitFor(() =>
      expect(client.deleteSessionGroup).toHaveBeenCalledWith(WALLET, 'detach'),
    );
  });

  it('deletes the sessions with the group when that is the answer', async () => {
    const { client, user } = mount(
      machine({
        deleteSessionGroup: vi.fn(async () => ({
          detached: [],
          deleted: [ROWS[0].id, ROWS[1].id],
        })),
      }),
    );
    await band('Wallet work');
    await user.click(screen.getByRole('button', { name: 'Actions for Wallet work' }));
    await user.click(within(sheet(`Private Spaces in ${ROOT}`)).getByText('Delete Space'));
    await user.click(screen.getByText('Delete its sessions too'));
    await waitFor(() =>
      expect(client.deleteSessionGroup).toHaveBeenCalledWith(WALLET, 'with-sessions'),
    );
  });
  // Regression #361: a group with no sessions, archived or not, has nothing to ask about.
  it('deletes an empty group without asking about its sessions', async () => {
    const { client, user } = mount(
      machine({
        listSessionGroups: vi.fn(async () =>
          wall([
            WALLET_GROUP,
            { ...WALLET_GROUP, id: 'group-notes', name: 'Notes', session_count: 0 },
          ]),
        ),
      }),
    );
    await band('Notes');
    await user.click(screen.getByRole('button', { name: 'Actions for Notes' }));
    await user.click(within(sheet(`Private Spaces in ${ROOT}`)).getByText('Delete Space'));
    await waitFor(() =>
      expect(client.deleteSessionGroup).toHaveBeenCalledWith('group-notes', 'detach'),
    );
    expect(screen.queryByText('Delete its sessions too')).toBeNull();
  });

  // ONE GROUP, AND THIS ROW IS FILED UNDER IT: `Move...` opened a sheet whose only
  // choice was the band the row already sits in. Reported from the app with a screenshot
  // of the row's menu — the strip now names the one filing left and runs it in that press.
  it("names the row's verb Remove from Space when its group is the project's only one", async () => {
    const { client, user } = mount();
    const wallet = await band('Wallet work');
    const filed = ROWS[0];
    const row = strip(wallet, filed.id);
    expect(within(row).queryByText('Move...')).toBeNull();
    await user.click(within(row).getByText('Remove from Space'));
    await waitFor(() => expect(client.assignSessionGroup).toHaveBeenCalledWith(filed.id, null));
    // Nothing to choose means nothing to ask: no sheet opens over the list.
    expect(screen.queryByRole('dialog', { name: `Private Spaces in ${ROOT}` })).toBeNull();
    await waitFor(() =>
      expect(wallet.querySelectorAll(`[data-session-id="${filed.id}"]`)).toHaveLength(0),
    );
  });

  it('hides only the archive preview after confirmation and restores it on failure', async () => {
    let refuse!: (error: Error) => void;
    const pending = new Promise<never>((_, reject) => { refuse = reject; });
    const archiveSessions = vi.fn()
      .mockResolvedValueOnce({ archived: [LOOSE.id], working: [ROWS[3].id] })
      .mockReturnValueOnce(pending);
    const { user } = mount(machine({ archiveSessions }), undefined, '', ROWS, undefined, async (row) => row);
    await band('Wallet work');
    await user.click(screen.getByRole('button', { name: `Actions for ${STORY_NEWER_PROJECT.name}` }));
    await user.click(screen.getByRole('button', { name: 'Archive all' }));
    const confirm = await screen.findByRole('button', { name: 'Archive 1 session' });
    expect(surface(LOOSE.id)).not.toBeNull();
    await user.click(confirm);
    expect(surface(LOOSE.id)).toBeNull();
    expect(surface(ROWS[3].id)).not.toBeNull();
    await act(async () => refuse(new Error('offline')));
    expect(surface(LOOSE.id)).not.toBeNull();
    expect(screen.getByText('That did not reach the machine. Try again.')).toBeVisible();
  });

  it('returns from a move to the same session menu', async () => {
    finePointer();
    const { user, client } = mount();
    await band('Wallet work');
    await user.click(screen.getByRole('button', { name: `Actions for ${LOOSE.title}` }));
    await user.click(within(sheet(`${LOOSE.title} actions`)).getByText('Move'));
    await user.click(within(sheet(`Move ${LOOSE.title} to Space`)).getByText('Back'));
    expect(within(sheet(`${LOOSE.title} actions`)).getByText('Move')).toBeVisible();
    expect(client.assignSessionGroup).not.toHaveBeenCalled();
  });

  it('keeps popup move choices visible and retryable after a failed filing', async () => {
    const assignSessionGroup = vi.fn()
      .mockRejectedValueOnce(new Error('Offline'))
      .mockImplementation(async (sid: string, gid: string) => ({ ...LOOSE, id: sid, group_id: gid }));
    const { user } = mount(machine({ assignSessionGroup }));
    await band('Wallet work');
    const list = screen.getByRole('region', { name: `${STORY_NEWER_PROJECT.name} sessions` });
    await user.click(within(strip(list, LOOSE.id)).getByText('Move...'));
    const choices = sheet(`Move ${LOOSE.title} to Space`);
    await user.click(within(choices).getByRole('button', { name: 'Wallet work' }));
    expect(await within(choices).findByRole('status')).toHaveTextContent('Try again.');
    expect(screen.queryByRole('dialog', { name: `Private Spaces in ${ROOT}` })).toBeNull();
    await user.click(within(choices).getByRole('button', { name: 'Wallet work' }));
    await waitFor(() => expect(assignSessionGroup).toHaveBeenCalledTimes(2));
    await waitFor(() =>
      expect(screen.queryByRole('dialog', { name: `Move ${LOOSE.title} to Space` })).toBeNull(),
    );
  });

  // More than one destination remains a choice in the anchored popup.
  it('keeps Move... on a filed row while another group could take it', async () => {
    const { user } = mount(
      machine({
        listSessionGroups: vi.fn(async () =>
          wall([
            WALLET_GROUP,
            { ...WALLET_GROUP, id: 'group-notes', name: 'Notes', session_count: 0 },
          ]),
        ),
      }),
    );
    const wallet = await band('Wallet work');
    const row = strip(wallet, ROWS[0].id);
    expect(within(row).queryByText('Remove from Space')).toBeNull();
    await user.click(within(row).getByText('Move...'));
    const choices = sheet(`Move ${ROWS[0].title} to Space`);
    expect(within(choices).getByRole('button', { name: 'Notes' })).toBeInTheDocument();
    expect(within(choices).getByRole('button', { name: 'Remove from Space' })).toBeInTheDocument();
    expect(screen.queryByRole('dialog', { name: `Private Spaces in ${ROOT}` })).toBeNull();
    await user.keyboard('{Escape}');
    expect(screen.queryByRole('dialog', { name: `Move ${ROWS[0].title} to Space` })).toBeNull();
    await user.click(within(row).getByText('Move...'));
    await user.click(screen.getByRole('button', { name: 'Collapse Wallet work' }));
    expect(screen.queryByRole('dialog', { name: `Move ${ROWS[0].title} to Space` })).toBeNull();
  });

  // Regression, user report: choosing another group for a filed session in the app did
  // nothing. The press blurred the focused choice to nothing, which closed the popup
  // before its click could file the session.
  it('moves a filed session to another group under a WebKit press', async () => {
    const { client, user } = mount(
      machine({
        listSessionGroups: vi.fn(async () =>
          wall([
            WALLET_GROUP,
            { ...WALLET_GROUP, id: 'group-notes', name: 'Notes', session_count: 0 },
          ]),
        ),
      }),
    );
    const wallet = await band('Wallet work');
    const moving = ROWS[0];
    await user.click(within(strip(wallet, moving.id)).getByText('Move...'));
    const notes = within(sheet(`Move ${moving.title} to Space`)).getByRole('button', { name: 'Notes' });
    expect(notes).toHaveFocus();
    pressInWebKit(notes);
    await waitFor(() => expect(client.assignSessionGroup).toHaveBeenCalledWith(moving.id, 'group-notes'));
    await waitFor(() =>
      expect(wallet.querySelectorAll(`[data-session-id="${moving.id}"]`)).toHaveLength(0),
    );
    const filed = await band('Notes');
    expect(filed.querySelectorAll(`[data-session-id="${moving.id}"]`)).toHaveLength(1);
    expect(screen.queryByRole('dialog', { name: `Move ${moving.title} to Space` })).toBeNull();
    // The paper around the popup still puts it away under the same press.
    await user.click(within(strip(filed, moving.id)).getByText('Move...'));
    pressInWebKit(sheet(`Move ${moving.title} to Space`).parentElement!);
    expect(screen.queryByRole('dialog', { name: `Move ${moving.title} to Space` })).toBeNull();
    expect(client.assignSessionGroup).toHaveBeenCalledTimes(1);
  });

  it.each([
    ['running', true, 'turn-in-progress'],
    ['idle', false, null],
    ['suspended', false, null],
  ] as const)('moves a session in the %s state without changing execution', async (status, live, turn) => {
    const source: Session = { ...LOOSE, status, live, current_turn_id: turn };
    const rows = ROWS.map((row) => (row.id === source.id ? source : row));
    const page = { rows, total: rows.length, awaiting: [], grouped: [], nextCursor: '' };
    const assignSessionGroup = vi.fn(async (sid: string, gid: string | null) => ({
      ...source,
      id: sid,
      group_id: gid,
    }));
    const client = machine({
      heldProjectPage: () => page,
      listProjectPage: vi.fn(async () => page),
      assignSessionGroup,
    });
    const { user, open } = mount(client, undefined, '', rows);
    const wallet = await band('Wallet work');
    const list = screen.getByRole('region', { name: `${STORY_NEWER_PROJECT.name} sessions` });
    await user.click(within(strip(list, source.id)).getByText('Move...'));
    await user.click(
      within(sheet(`Move ${source.title} to Space`)).getByRole('button', { name: 'Wallet work' }),
    );
    await waitFor(() => expect(assignSessionGroup).toHaveBeenCalledExactlyOnceWith(source.id, WALLET));
    await waitFor(() =>
      expect(wallet.querySelectorAll(`[data-session-id="${source.id}"]`)).toHaveLength(1),
    );
    const moved = await assignSessionGroup.mock.results[0].value;
    expect(moved).toMatchObject({ status, live, current_turn_id: turn, group_id: WALLET });
    expect(open).not.toHaveBeenCalled();
  });

  describe('section select mode', () => {
    const groupActions = 'Actions for Wallet work';
    const sessionsActions = `Actions for sessions in ${ROOT}`;
    const checkbox = (row: Session) => screen.getByRole('checkbox', { name: `Select ${row.title}` });
    const selectAll = (name = 'Wallet work') => screen.getByRole('checkbox', { name: `Select all in ${name}` });
    const openActions = async (label: string) => {
      fireEvent.click(await screen.findByRole('button', { name: label }));
      return within(await screen.findByRole('dialog'));
    };
    const enter = async (label = groupActions) => {
      const menu = await openActions(label);
      fireEvent.click(menu.getByRole('button', { name: 'Select sessions' }));
    };

    it('lets touch pick only the group rows, without a details button', async () => {
      const { open } = mount();
      await enter();
      expect(await screen.findByText('0 selected')).toBeVisible();
      expect(screen.getAllByRole('checkbox')).toHaveLength(3);
      const row = surface(ROWS[0].id).closest('[data-session-row]')!;
      expect(row.querySelector('[data-swipe-track]')).toBeNull();
      expect(within(row as HTMLElement).queryByRole('button', { name: /actions/i })).toBeNull();
      expect(surface(LOOSE.id).closest('[data-swipe-track]')).not.toBeNull();

      expect(screen.queryByRole('button', { name: `Show details for ${ROWS[0].title}` })).toBeNull();
      expect(checkbox(ROWS[0])).not.toBeChecked();
      fireEvent.click(surface(ROWS[0].id));
      expect(checkbox(ROWS[0])).toBeChecked();
      expect(row).toHaveClass('bg-accent/15');
      expect(selectAll()).toHaveAttribute('aria-checked', 'mixed');
      expect(open).not.toHaveBeenCalled();
      fireEvent.click(surface(LOOSE.id));
      expect(open).toHaveBeenCalledExactlyOnceWith(conn, LOOSE.id);
      fireEvent.click(checkbox(ROWS[0]));
      expect(screen.queryByRole('checkbox')).toBeNull();
    });

    it('selects all, clears either a full or partial selection, and exits', async () => {
      mount();
      await enter();
      const header = selectAll();
      expect(header).not.toBeChecked();
      // Select all stands after the menu, in the column of the row checkboxes.
      expect(header.compareDocumentPosition(screen.getByRole('button', { name: groupActions })))
        .toBe(Node.DOCUMENT_POSITION_PRECEDING);
      fireEvent.click(header);
      expect(header).toBeChecked();
      for (const row of ROWS.slice(0, 2)) expect(checkbox(row)).toBeChecked();
      expect(screen.getByText('2 selected')).toBeVisible();
      fireEvent.click(header);
      expect(screen.queryByRole('checkbox')).toBeNull();

      await enter();
      fireEvent.click(checkbox(ROWS[1]));
      expect(selectAll()).toBePartiallyChecked();
      fireEvent.click(selectAll());
      expect(screen.queryByRole('checkbox')).toBeNull();
    });

    it('disables empty bulk actions and exits on Escape or fold', async () => {
      mount();
      await enter();
      const menu = await openActions(groupActions);
      for (const name of ['Move to Space…', 'Remove from Space', 'Archive', 'Delete']) {
        expect(menu.getByRole('button', { name })).toBeDisabled();
      }
      fireEvent.keyDown(window, { key: 'Escape' });
      expect(screen.queryByRole('dialog')).toBeNull();
      expect(screen.queryByRole('checkbox')).toBeNull();

      await enter();
      fireEvent.keyDown(window, { key: 'Escape' });
      expect(screen.queryByRole('checkbox')).toBeNull();
      await enter();
      fireEvent.click(checkbox(ROWS[0]));
      fireEvent.click(screen.getByRole('button', { name: 'Collapse Wallet work' }));
      await band('Wallet work');
      expect(screen.queryByRole('checkbox')).toBeNull();
    });

    it('switches modes to the Sessions set and moves only its selected rows', async () => {
      const { client } = mount();
      await enter();
      fireEvent.click(checkbox(ROWS[0]));
      await enter(`Actions for ${STORY_NEWER_PROJECT.name}`);
      expect(screen.queryByRole('checkbox', { name: `Select ${ROWS[0].title}` })).toBeNull();
      expect(selectAll('Sessions')).not.toBeChecked();
      fireEvent.click(selectAll('Sessions'));
      const menu = await openActions(sessionsActions);
      expect(menu.queryByRole('button', { name: 'Remove from Space' })).toBeNull();
      fireEvent.click(menu.getByRole('button', { name: 'Move to Space…' }));
      const back = menu.getByRole('button', { name: 'Back' });
      expect(back.querySelector('svg')).toBeTruthy();
      expect(back.nextElementSibling?.tagName).toBe('HR');
      fireEvent.click(back);
      fireEvent.click(menu.getByRole('button', { name: 'Move to Space…' }));
      fireEvent.click(menu.getByRole('button', { name: 'Wallet work' }));
      await waitFor(() => expect(client.assignSessionGroup).toHaveBeenCalledTimes(ROWS.length - 2));
      for (const row of ROWS.slice(2)) expect(client.assignSessionGroup).toHaveBeenCalledWith(row.id, WALLET);
      expect(screen.queryByRole('checkbox')).toBeNull();
    });

    it('ungroups the selected rows', async () => {
      const { client } = mount();
      await enter();
      fireEvent.click(selectAll());
      const menu = await openActions(groupActions);
      fireEvent.click(menu.getByRole('button', { name: 'Remove from Space' }));
      await waitFor(() => expect(client.assignSessionGroup).toHaveBeenCalledTimes(2));
      for (const row of ROWS.slice(0, 2)) expect(client.assignSessionGroup).toHaveBeenCalledWith(row.id, null);
      expect(screen.queryByRole('checkbox')).toBeNull();
    });

    it('hides a session before the archive reply and restores it on refusal', async () => {
      let refuse!: (error: Error) => void;
      const pending = new Promise<Session>((_, reject) => { refuse = reject; });
      mount(undefined, undefined, '', ROWS, undefined, () => pending);
      await enter();
      fireEvent.click(checkbox(ROWS[0]));
      const menu = await openActions(groupActions);
      fireEvent.click(menu.getByRole('button', { name: 'Archive' }));
      expect(surface(ROWS[0].id)).toBeNull();
      await act(async () => refuse(new Error('offline')));
      expect(surface(ROWS[0].id)).not.toBeNull();
      expect(screen.getByText(/1 of 1 sessions could not be archived/)).toBeTruthy();
    });

    it('archives the selected rows', async () => {
      const archive = vi.fn(async (row: Session) => ({ ...row, archived_at: PUT_AWAY }));
      mount(undefined, undefined, '', ROWS, undefined, archive);
      await enter();
      fireEvent.click(checkbox(ROWS[0]));
      const menu = await openActions(groupActions);
      fireEvent.click(menu.getByRole('button', { name: 'Archive' }));
      expect(archive).toHaveBeenCalledExactlyOnceWith(ROWS[0], conn, true);
      expect(screen.queryByRole('checkbox')).toBeNull();
      await waitFor(() => expect(surface(ROWS[0].id)).toBeNull());
    });

    it('requests one batch delete confirmation and exits', async () => {
      const { requestDelete } = mount();
      await enter();
      fireEvent.click(selectAll());
      const menu = await openActions(groupActions);
      fireEvent.click(menu.getByRole('button', { name: 'Delete' }));
      expect(requestDelete).toHaveBeenCalledExactlyOnceWith(ROWS[0], conn,
        [ROWS[0].id, ROWS[1].id], { [ROWS[0].id]: 0, [ROWS[1].id]: 0 });
      expect(screen.queryByRole('checkbox')).toBeNull();
    });
  });

  it('starts select mode in the row\'s own section on Shift-click', async () => {
    finePointer();
    const { open } = mount();
    await band('Wallet work');
    const pressed = () => ROWS.map((row) => surface(row.id).getAttribute('aria-pressed'));
    fireEvent.click(surface(ROWS[2].id));
    expect(open).toHaveBeenCalledTimes(1);
    fireEvent.click(surface(ROWS[3].id), { shiftKey: true });
    expect(open).toHaveBeenCalledTimes(1);
    expect(pressed()).toEqual(['false', 'false', 'true', 'true']);
    expect(screen.getByText('2 selected')).toBeVisible();
    expect(screen.getByRole('checkbox', { name: `Select ${ROWS[2].title}` })).toBeChecked();
    expect(screen.queryByRole('checkbox', { name: `Select ${ROWS[0].title}` })).toBeNull();
    // A range never leaves its section: Shift in another group starts there.
    fireEvent.click(surface(ROWS[0].id), { shiftKey: true });
    expect(pressed()).toEqual(['true', 'false', 'false', 'false']);
    expect(open).toHaveBeenCalledTimes(1);
    fireEvent.keyDown(window, { key: 'Escape' });
    expect(pressed()).toEqual(['false', 'false', 'false', 'false']);
    expect(screen.queryByRole('checkbox')).toBeNull();
  });

  it('drags the whole selection from any selected row', async () => {
    finePointer();
    const { open } = mount();
    await band('Wallet work');
    fireEvent.click(surface(ROWS[2].id));
    fireEvent.click(surface(ROWS[3].id), { shiftKey: true });
    const carrier = dragCarrier();
    fireEvent.dragStart(strip(document.body, ROWS[2].id), { dataTransfer: carrier });
    expect(carrier.getData('application/vnd.vis.sessions+json')).toBe(JSON.stringify([ROWS[2].id, ROWS[3].id]));
    expect(open).toHaveBeenCalledTimes(1);
  });

  it('keeps a touch-style Shift-click as a normal open, not a multi-selection', async () => {
    const { open } = mount();
    await band('Wallet work');
    fireEvent.click(surface(ROWS[0].id));
    fireEvent.click(surface(ROWS[2].id), { shiftKey: true });
    expect(open).toHaveBeenCalledTimes(2);
    expect(surface(ROWS[2].id)).not.toHaveAttribute('aria-pressed', 'true');
  });

  it('toggles individual rows with Command on Apple, then shifts from the last toggled row', async () => {
    finePointer();
    vi.spyOn(window.navigator, 'platform', 'get').mockReturnValue('MacIntel');
    const { open } = mount();
    await band('Wallet work');
    const pressed = () => ROWS.map((row) => surface(row.id).getAttribute('aria-pressed'));
    fireEvent.click(surface(ROWS[3].id), { metaKey: true });
    expect(pressed()).toEqual(['false', 'false', 'false', 'true']);
    expect(screen.getByText('1 selected')).toBeVisible();
    fireEvent.click(surface(ROWS[2].id), { metaKey: true });
    fireEvent.click(surface(ROWS[3].id), { metaKey: true });
    expect(pressed()).toEqual(['false', 'false', 'true', 'false']);
    // The last toggled row anchors the range.
    fireEvent.click(surface(ROWS[2].id), { shiftKey: true });
    expect(pressed()).toEqual(['false', 'false', 'true', 'true']);
    fireEvent.click(surface(ROWS[0].id), { metaKey: true });
    expect(pressed()).toEqual(['true', 'false', 'false', 'false']);
    expect(open).not.toHaveBeenCalled();
    fireEvent.keyDown(window, { key: 'Escape' });
    expect(pressed()).toEqual(['false', 'false', 'false', 'false']);
  });

  it('keeps Mac Control-click for the row context menu without opening or changing selection', async () => {
    finePointer();
    vi.spyOn(window.navigator, 'platform', 'get').mockReturnValue('MacIntel');
    const { open } = mount();
    await band('Wallet work');
    fireEvent.click(surface(ROWS[0].id), { metaKey: true });
    fireEvent.click(surface(ROWS[2].id), { ctrlKey: true });
    expect(open).not.toHaveBeenCalled();
    expect(surface(ROWS[0].id)).toHaveAttribute('aria-pressed', 'true');
    expect(surface(ROWS[2].id)).toHaveAttribute('aria-pressed', 'false');
    fireEvent.contextMenu(surface(ROWS[2].id), { ctrlKey: true, clientX: 50, clientY: 50 });
    expect(await screen.findByRole('dialog', { name: `${ROWS[2].title} actions` })).toBeInTheDocument();
  });

  it.each(['Win32', 'Linux x86_64'])(
    'toggles with Control on %s and drags the toggled set, but not Command',
    async (platform) => {
      finePointer();
      vi.spyOn(window.navigator, 'platform', 'get').mockReturnValue(platform);
      const { client, open } = mount();
      const wallet = await band('Wallet work');
      fireEvent.click(surface(ROWS[3].id), { ctrlKey: true });
      fireEvent.click(surface(ROWS[2].id), { ctrlKey: true });
      const carrier = dragCarrier();
      fireEvent.dragStart(strip(document.body, ROWS[3].id), { dataTransfer: carrier });
      expect(carrier.getData('application/vnd.vis.sessions+json')).toBe(
        JSON.stringify([ROWS[2].id, ROWS[3].id]),
      );
      const picture = carrier.setDragImage.mock.calls[0][0] as HTMLElement;
      expect(picture).toHaveTextContent('2 sessions');
      fireEvent.drop(wallet, { dataTransfer: carrier });
      await waitFor(() => expect(client.assignSessionGroup).toHaveBeenCalledTimes(2));
      expect(client.assignSessionGroup).toHaveBeenNthCalledWith(1, ROWS[2].id, WALLET);
      expect(client.assignSessionGroup).toHaveBeenNthCalledWith(2, ROWS[3].id, WALLET);
      expect(open).not.toHaveBeenCalled();
      fireEvent.keyDown(window, { key: 'Escape' });
      fireEvent.click(surface(ROWS[1].id), { metaKey: true });
      expect(open).toHaveBeenCalledTimes(1);
      for (const row of ROWS) expect(surface(row.id)).toHaveAttribute('aria-pressed', 'false');
    },
  );

  it('drops a Control selection when the visible archived Groups page changes', async () => {
    finePointer();
    vi.spyOn(window.navigator, 'platform', 'get').mockReturnValue('Win32');
    const { user } = mount(shelves(), undefined, '', STORY_NEWER_PROJECT.rows);
    await band('Band 00');
    await user.click(screen.getByRole('button', { name: `Actions for ${STORY_NEWER_PROJECT.name}` }));
    await user.click(within(sheet(STORY_NEWER_PROJECT.name)).getByText('Show archived Private Spaces'));
    const groups = (await screen.findByText('Private Spaces')).parentElement as HTMLElement;
    const steps = await within(groups).findByRole('navigation', {
      name: `Pages of ${STORY_NEWER_PROJECT.name} Private Spaces`,
    });
    fireEvent.click(surface(ROWS[0].id), { ctrlKey: true });
    fireEvent.click(surface(ROWS[2].id), { ctrlKey: true });
    expect(surface(ROWS[0].id)).toHaveAttribute('aria-pressed', 'true');
    await user.click(within(steps).getByRole('button', { name: 'Next page' }));
    await waitFor(() => expect(within(steps).getByText('Page 2 of 2')).toBeInTheDocument());
    expect(surface(ROWS[0].id)).toHaveAttribute('aria-pressed', 'false');
    expect(surface(ROWS[2].id)).toHaveAttribute('aria-pressed', 'false');
    fireEvent.click(surface(ROWS[3].id), { ctrlKey: true });
    expect(surface(ROWS[3].id)).toHaveAttribute('aria-pressed', 'true');
    const carrier = dragCarrier();
    fireEvent.dragStart(strip(document.body, ROWS[3].id), { dataTransfer: carrier });
    expect(carrier.getData('application/vnd.vis.sessions+json')).toBe('');
  });

  it('opens a row instead of selecting on a touch-only device even with a modifier', async () => {
    vi.spyOn(window.navigator, 'platform', 'get').mockReturnValue('MacIntel');
    const { open } = mount();
    await band('Wallet work');
    fireEvent.click(surface(ROWS[0].id), { metaKey: true });
    fireEvent.click(surface(ROWS[1].id), { ctrlKey: true });
    expect(open).toHaveBeenCalledTimes(2);
    for (const row of ROWS) expect(surface(row.id)).toHaveAttribute('aria-pressed', 'false');
  });

  it('drops a group selection when the group folds', async () => {
    finePointer();
    const { user } = mount();
    const wallet = await band('Wallet work');
    fireEvent.click(surface(ROWS[0].id));
    fireEvent.click(surface(ROWS[1].id), { shiftKey: true });
    expect(surface(ROWS[1].id)).toHaveAttribute('aria-pressed', 'true');
    await user.click(within(wallet).getByRole('button', { name: 'Collapse Wallet work' }));
    expect(surface(ROWS[0].id)).toBeNull();
    await user.click(within(wallet).getByRole('button', { name: 'Expand Wallet work' }));
    expect(surface(ROWS[0].id)).toHaveAttribute('aria-pressed', 'false');
    expect(surface(ROWS[1].id)).toHaveAttribute('aria-pressed', 'false');
    expect(screen.queryByRole('checkbox')).toBeNull();
  });

  it('keeps a loose selection while clicking an unrelated group header', async () => {
    finePointer();
    const { user, open } = mount();
    const wallet = await band('Wallet work');
    fireEvent.click(surface(ROWS[2].id));
    fireEvent.click(surface(ROWS[3].id), { shiftKey: true });
    await user.click(within(wallet).getByRole('button', { name: 'Collapse Wallet work' }));
    expect(surface(ROWS[2].id)).toHaveAttribute('aria-pressed', 'true');
    expect(surface(ROWS[3].id)).toHaveAttribute('aria-pressed', 'true');
    await user.click(within(wallet).getByRole('button', { name: 'Expand Wallet work' }));
    expect(surface(ROWS[3].id)).toHaveAttribute('aria-pressed', 'true');
    expect(open).toHaveBeenCalledTimes(1);
  });

  it('drags a selected range into a group and keeps it selected there', async () => {
    finePointer();
    const { client } = mount();
    const wallet = await band('Wallet work');
    fireEvent.click(surface(ROWS[2].id));
    fireEvent.click(surface(ROWS[3].id), { shiftKey: true });
    const carrier = dragCarrier();
    fireEvent.dragStart(strip(document.body, ROWS[3].id), { dataTransfer: carrier });
    expect(carrier.setData).toHaveBeenCalledWith(
      'application/vnd.vis.sessions+json', JSON.stringify([ROWS[2].id, ROWS[3].id]),
    );
    expect(carrier.getData('text/plain')).toBe(ROWS[3].id);
    const picture = carrier.setDragImage.mock.calls[0][0] as HTMLElement;
    expect(picture).toHaveTextContent('2 sessions');
    fireEvent.drop(wallet, { dataTransfer: carrier });
    await waitFor(() => expect(client.assignSessionGroup).toHaveBeenCalledTimes(2));
    expect(client.assignSessionGroup).toHaveBeenNthCalledWith(1, ROWS[2].id, WALLET);
    expect(client.assignSessionGroup).toHaveBeenNthCalledWith(2, ROWS[3].id, WALLET);
    await waitFor(() => expect(wallet.querySelectorAll('[data-session-row]')).toHaveLength(4));
    expect(ROWS.map((row) => surface(row.id).getAttribute('aria-pressed'))).toEqual(['false', 'false', 'true', 'true']);
    expect(screen.getByText('2 selected')).toBeVisible();
  });

  it('ungroups a selected batch but drags an unselected row alone', async () => {
    finePointer();
    const { client } = mount();
    await band('Wallet work');
    fireEvent.click(surface(ROWS[0].id));
    fireEvent.click(surface(ROWS[1].id), { shiftKey: true });
    const single = dragCarrier();
    fireEvent.dragStart(strip(document.body, ROWS[2].id), { dataTransfer: single });
    expect(single.setData).not.toHaveBeenCalledWith('application/vnd.vis.sessions+json', expect.anything());
    const sessions = screen.getByRole('group', { name: 'Sessions outside Private Spaces' });
    const batch = dragCarrier();
    fireEvent.dragStart(strip(document.body, ROWS[1].id), { dataTransfer: batch });
    fireEvent.drop(sessions, { dataTransfer: batch });
    await waitFor(() => expect(client.assignSessionGroup).toHaveBeenCalledTimes(2));
    expect(client.assignSessionGroup).toHaveBeenNthCalledWith(1, ROWS[0].id, null);
    expect(client.assignSessionGroup).toHaveBeenNthCalledWith(2, ROWS[1].id, null);
    await waitFor(() => expect(surface(ROWS[0].id)).toHaveAttribute('aria-pressed', 'true'));
    expect(surface(ROWS[1].id)).toHaveAttribute('aria-pressed', 'true');
    expect(surface(ROWS[2].id)).toHaveAttribute('aria-pressed', 'false');
  });

  it('does not restore moved selection when the target group is closed', async () => {
    finePointer();
    const { user, client } = mount();
    const wallet = await band('Wallet work');
    fireEvent.click(surface(ROWS[2].id));
    fireEvent.click(surface(ROWS[3].id), { shiftKey: true });
    await user.click(within(wallet).getByRole('button', { name: 'Collapse Wallet work' }));
    const batch = dragCarrier();
    fireEvent.dragStart(strip(document.body, ROWS[3].id), { dataTransfer: batch });
    fireEvent.drop(wallet, { dataTransfer: batch });
    await waitFor(() => expect(client.assignSessionGroup).toHaveBeenCalledTimes(2));
    await waitFor(() => expect(surface(ROWS[3].id)).toBeNull());
    await user.click(within(wallet).getByRole('button', { name: 'Expand Wallet work' }));
    expect(surface(ROWS[2].id)).toHaveAttribute('aria-pressed', 'false');
    expect(surface(ROWS[3].id)).toHaveAttribute('aria-pressed', 'false');
  });

  // A DROPPED ROW NEVER FALLS BETWEEN TWO READS. The page under the bands answered first and
  // no longer held the row, while the shelves still waited on the groups read that names
  // them: the row painted in its new band, left the whole project for that roundtrip, then
  // came back.
  it('keeps a dropped row on its band while the groups read is still out', async () => {
    const loose = ROWS.slice(2);
    const before = { rows: loose, total: loose.length, awaiting: [], grouped: ROWS.slice(0, 2), nextCursor: '' };
    let page = before;
    let answerPage: () => void = () => {};
    let answerGroups: () => void = () => {};
    const client = machine({
      heldProjectPage: () => page,
      listProjectPage: vi.fn(async () => {
        if (page !== before) {
          await new Promise<void>((resolve) => {
            answerPage = resolve;
          });
        }
        return page;
      }),
      listSessionGroups: vi.fn(async () => {
        if (page !== before) {
          await new Promise<void>((resolve) => {
            answerGroups = resolve;
          });
        }
        return wall([{ ...WALLET_GROUP, session_count: page.grouped.length }]);
      }),
      assignSessionGroup: vi.fn(async (sid: string, gid: string | null) => {
        const moved = { ...ROWS.find((row) => row.id === sid)!, group_id: gid };
        page = {
          ...before,
          rows: loose.filter((row) => row.id !== sid),
          total: loose.length - 1,
          grouped: [...before.grouped, moved],
        };
        return moved;
      }),
    });
    mount(client);
    const wallet = await band('Wallet work');
    const carrier = dragCarrier();
    fireEvent.dragStart(strip(document.body, ROWS[3].id), { dataTransfer: carrier });
    fireEvent.drop(wallet, { dataTransfer: carrier });
    await waitFor(() => expect(client.listSessionGroups).toHaveBeenCalledTimes(2));
    expect(wallet).toContainElement(surface(ROWS[3].id));
    // The page lands first: the row has left it, and the band still paints it.
    await act(async () => answerPage());
    expect(wallet).toContainElement(surface(ROWS[3].id));
    expect(wallet.querySelectorAll('[data-session-row]')).toHaveLength(3);
    await act(async () => answerGroups());
    expect(wallet).toContainElement(surface(ROWS[3].id));
    expect(wallet.querySelectorAll('[data-session-row]')).toHaveLength(3);
  });

  it('reports partial failures and leaves unsuccessful sessions selected for retry', async () => {
    finePointer();
    let finish!: () => void;
    const pending = new Promise<void>((resolve) => { finish = resolve; });
    const client = machine({
      assignSessionGroup: vi.fn(async (sid: string, gid: string | null) => {
        await pending;
        if (sid === ROWS[3].id) throw new Error('unreachable');
        return { ...ROWS.find((row) => row.id === sid)!, group_id: gid };
      }),
    });
    mount(client);
    const wallet = await band('Wallet work');
    fireEvent.click(surface(ROWS[2].id));
    fireEvent.click(surface(ROWS[3].id), { shiftKey: true });
    const batch = dragCarrier();
    fireEvent.dragStart(strip(document.body, ROWS[2].id), { dataTransfer: batch });
    fireEvent.drop(wallet, { dataTransfer: batch });
    expect(client.assignSessionGroup).toHaveBeenCalledTimes(2);
    expect(wallet).toContainElement(surface(ROWS[2].id));
    expect(wallet).toContainElement(surface(ROWS[3].id));
    await act(async () => finish());
    expect(await screen.findByRole('alert')).toHaveTextContent('1 of 2 sessions could not be moved');
    expect(wallet).not.toContainElement(surface(ROWS[3].id));
    expect(client.assignSessionGroup).toHaveBeenCalledTimes(2);
    expect(surface(ROWS[2].id)).toHaveAttribute('aria-pressed', 'false');
    expect(surface(ROWS[3].id)).toHaveAttribute('aria-pressed', 'true');
  });

  it('ignores foreign batches and malformed drag data', async () => {
    const { client } = mount();
    const wallet = await band('Wallet work');
    const foreign = dragCarrier();
    foreign.setData('application/vnd.vis.sessions+json', JSON.stringify(['another-project']));
    foreign.setData('text/plain', ROWS[2].id);
    fireEvent.drop(wallet, { dataTransfer: foreign });
    const invalid = dragCarrier();
    invalid.setData('application/vnd.vis.sessions+json', '{broken');
    invalid.setData('text/plain', ROWS[2].id);
    fireEvent.drop(wallet, { dataTransfer: invalid });
    expect(client.assignSessionGroup).not.toHaveBeenCalled();
  });

  it('files a session dropped onto a group band', async () => {
    const { client } = mount();
    const wallet = await band('Wallet work');
    const header = within(wallet).getByRole('button', { name: 'Collapse Wallet work' })
      .parentElement as HTMLElement;
    const dataTransfer = carrying(LOOSE.id);
    fireEvent.dragOver(header, { dataTransfer });
    fireEvent.drop(header, { dataTransfer });
    await waitFor(() => expect(client.assignSessionGroup).toHaveBeenCalledWith(LOOSE.id, WALLET));
    await waitFor(() =>
      expect(wallet.querySelectorAll(`[data-session-id="${LOOSE.id}"]`)).toHaveLength(1),
    );
  });

  it('files a session dropped onto any row in a group', async () => {
    const { client } = mount();
    const wallet = await band('Wallet work');
    const row = strip(wallet, ROWS[0].id);
    expect(wallet).toHaveAttribute('data-session-drop');
    const dataTransfer = carrying(LOOSE.id);
    fireEvent.dragOver(row, { dataTransfer });
    // Crossing between rows is still inside this group's drop area.
    const leave = new Event('dragleave', { bubbles: true });
    Object.defineProperty(leave, 'relatedTarget', { value: strip(wallet, ROWS[1].id) });
    fireEvent(row, leave);
    fireEvent.drop(row, { dataTransfer });
    await waitFor(() => expect(client.assignSessionGroup).toHaveBeenCalledWith(LOOSE.id, WALLET));
    await waitFor(() =>
      expect(wallet.querySelectorAll(`[data-session-id="${LOOSE.id}"]`)).toHaveLength(1),
    );
  });

  it('takes a session out of its group over a loose row or the rest of the Sessions area', async () => {
    const { client } = mount();
    const wallet = await band('Wallet work');
    const sessions = screen.getByRole('group', { name: 'Sessions outside Private Spaces' });
    const row = strip(sessions, LOOSE.id);
    expect(sessions).toHaveAttribute('data-session-drop');
    const dataTransfer = carrying(ROWS[0].id);
    fireEvent.dragOver(row, { dataTransfer });
    // Hovering a loose row highlights the drop area without adding a banner beside Sessions.
    expect(within(sessions).queryByText('Drop to ungroup')).toBeNull();
    fireEvent.drop(row, { dataTransfer });
    await waitFor(() => expect(client.assignSessionGroup).toHaveBeenCalledWith(ROWS[0].id, null));
    await waitFor(() =>
      expect(wallet.querySelectorAll(`[data-session-id="${ROWS[0].id}"]`)).toHaveLength(0),
    );

    const other = ROWS[1].id;
    fireEvent.drop(sessions, { dataTransfer: carrying(other) });
    await waitFor(() => expect(client.assignSessionGroup).toHaveBeenCalledWith(other, null));
  });

  it('finds the full group and Sessions areas under a carried row on touch', async () => {
    const { client } = mount();
    const wallet = await band('Wallet work');
    const sessions = screen.getByRole('group', { name: 'Sessions outside Private Spaces' });
    // jsdom does not lay out the list; give the two real drop areas their screen boxes.
    for (const [area, top, bottom] of [
      [wallet, 100, 400],
      [sessions, 400, 700],
    ] as const) {
      vi.spyOn(area, 'getBoundingClientRect').mockReturnValue({
        left: 0,
        right: 390,
        top,
        bottom,
        width: 390,
        height: bottom - top,
      } as DOMRect);
    }
    const at = (y: number) =>
      dropTargetAt({ x: 100, y }, document.querySelectorAll(`[${DROP_TARGET_ATTRIBUTE}]`));
    expect(at(260)).toBe(wallet.getAttribute(DROP_TARGET_ATTRIBUTE));
    expect(at(550)).toBe(sessions.getAttribute(DROP_TARGET_ATTRIBUTE));

    act(() => {
      beginLift(LOOSE.id);
      carryOver(at(260));
      releaseLift();
    });
    await waitFor(() => expect(client.assignSessionGroup).toHaveBeenCalledWith(LOOSE.id, WALLET));

    act(() => {
      beginLift(ROWS[0].id);
      carryOver(at(550));
      releaseLift();
    });
    await waitFor(() => expect(client.assignSessionGroup).toHaveBeenCalledWith(ROWS[0].id, null));
  });

  // A group's area files into itself; the loose Sessions area takes a filed row back out.
  it('takes a session out of its group when it is dropped on the ungrouped set', async () => {
    const { client } = mount();
    const wallet = await band('Wallet work');
    const sessions = screen.getByRole('group', { name: 'Sessions outside Private Spaces' });
    const dataTransfer = carrying(ROWS[0].id);
    fireEvent.dragOver(sessions, { dataTransfer });
    expect(within(sessions).queryByText('Drop to ungroup')).toBeNull();
    fireEvent.drop(sessions, { dataTransfer });
    await waitFor(() => expect(client.assignSessionGroup).toHaveBeenCalledWith(ROWS[0].id, null));
    await waitFor(() =>
      expect(wallet.querySelectorAll(`[data-session-id="${ROWS[0].id}"]`)).toHaveLength(0),
    );
  });

  // A row that is in no group is already where this drop would put it.
  it('leaves an ungrouped session alone when it is dropped on the ungrouped set', async () => {
    const { client } = mount();
    await band('Wallet work');
    const sessions = screen.getByRole('group', { name: 'Sessions outside Private Spaces' });
    const dataTransfer = carrying(LOOSE.id);
    fireEvent.drop(sessions, { dataTransfer });
    expect(client.assignSessionGroup).not.toHaveBeenCalled();
  });

  // Regression, user report: only archived Private Spaces can be paged.
  // Regression, live gateway log: each poll of a project carried all 615 sessions of one
  // band (about 560 KB) while the band painted at most 60 of them. The gateway now sends a
  // shelf only as deep as the band paints, and counts the rest.
  it('counts the shelf rows that the gateway kept back', async () => {
    const page = {
      rows: [LOOSE],
      total: 1,
      awaiting: [],
      grouped: [ROWS[0], ROWS[1]],
      groupedRest: [{ group_id: WALLET, sessions: 40, live: 2, awaiting: 1, unread: 3, stopped: 1 }],
      nextCursor: '',
    };
    const client = machine({ heldProjectPage: () => page, listProjectPage: vi.fn(async () => page) });
    mount(client);

    const shelf = await band('Wallet work');
    expect(
      await within(shelf).findByRole('button', { name: 'Show 40 more sessions in Wallet work' }),
    ).toHaveTextContent('40 hidden');
    expect(screen.getByRole('button', { name: 'Collapse Wallet work' })).toHaveAccessibleDescription(
      '1 session needs input. 2 live sessions. 1 stopped session. 3 sessions with new answers.',
    );
    // The read names the depth a band paints, so the gateway can keep the rest back.
    expect(client.listProjectPage).toHaveBeenCalledWith(
      ROOT, 10, '', expect.any(Map), expect.any(AbortSignal), true, 'exclude', undefined, true, SHELF_ROWS,
    );
  });

  it('shows every live band with no steps over them', async () => {
    const client = shelves();
    mount(client, undefined, '', STORY_NEWER_PROJECT.rows);

    await screen.findByRole('button', { name: 'Expand Band 01' });
    expect(await screen.findByRole('button', { name: 'Expand Band 23' })).toBeInTheDocument();
    expect(screen.queryByText('Private Spaces')).toBeNull();
    expect(screen.queryByRole('navigation', { name: `Pages of ${STORY_NEWER_PROJECT.name} Private Spaces` })).toBeNull();
    // Neither read carries a window of bands: the gateway answers the whole live wall.
    expect(client.listSessionGroups).toHaveBeenLastCalledWith(
      ROOT,
      expect.any(AbortSignal),
      'exclude',
      undefined,
    );
    expect(client.listProjectPage).toHaveBeenLastCalledWith(
      ROOT, 10, '', expect.any(Map), expect.any(AbortSignal), true, 'exclude', undefined, true, SHELF_ROWS,
    );
    // One page of sessions is one page: that set has nothing to step through.
    const sessions = screen.getByRole('group', { name: 'Sessions outside Private Spaces' });
    expect(within(sessions).queryByRole('navigation')).toBeNull();
  });

  // THE ARCHIVE IS THE WALL THAT GROWS. Put-away bands pile up, so that wall alone is paged,
  // ARCHIVED_GROUPS_PAGE bands at a time, from the `Groups` header over the set it moves. Both
  // reads carry the window that cut the bands, so the sessions under this page of shelves are
  // the ones the gateway files there.
  it('pages the archived wall of bands from the header over it', async () => {
    const client = shelves();
    const { user } = mount(client, undefined, '', STORY_NEWER_PROJECT.rows);
    await band('Band 00');
    await user.click(screen.getByRole('button', { name: `Actions for ${STORY_NEWER_PROJECT.name}` }));
    await user.click(within(sheet(STORY_NEWER_PROJECT.name)).getByText('Show archived Private Spaces'));

    const groups = (await screen.findByText('Private Spaces')).parentElement as HTMLElement;
    const steps = await within(groups).findByRole('navigation', {
      name: `Pages of ${STORY_NEWER_PROJECT.name} Private Spaces`,
    });
    await waitFor(() => expect(screen.queryByText('Band 15')).toBeNull());
    expect(screen.getByText('Band 14')).toBeInTheDocument();
    expect(within(steps).getByText('Page 1 of 2')).toBeInTheDocument();
    expect(client.listSessionGroups).toHaveBeenLastCalledWith(
      ROOT,
      expect.any(AbortSignal),
      'only',
      ARCHIVED_BANDS,
    );

    await user.click(within(steps).getByRole('button', { name: 'Next page' }));

    await screen.findByText('Band 15');
    expect(screen.queryByText('Band 00')).toBeNull();
    expect(within(steps).getByText('Page 2 of 2')).toBeInTheDocument();
    const turned = { limit: ARCHIVED_GROUPS_PAGE, offset: ARCHIVED_GROUPS_PAGE };
    expect(client.listSessionGroups).toHaveBeenLastCalledWith(
      ROOT,
      expect.any(AbortSignal),
      'only',
      turned,
    );
    // The loose sessions stay live; the shelves under the archived bands come from the archive.
    expect(client.listProjectPage).toHaveBeenCalledWith(
      ROOT, 10, '', expect.any(Map), expect.any(AbortSignal), true, 'exclude', turned, true, SHELF_ROWS,
    );
    expect(client.listProjectPage).toHaveBeenCalledWith(
      ROOT, 1, '', expect.any(Map), expect.any(AbortSignal), false, 'only', turned, true, SHELF_ROWS,
    );
  });

  // Regression, user report: switching Groups pages changed the sessions under their bands
  // while the two gateway reads were still arriving. Neither answer is a page on its own.
  // Only the archived wall is paged, so that is where the two reads race.
  it.each(['bands', 'sessions'] as const)(
    'keeps the current archived group shelves while %s arrive last',
    async (last) => {
      const names = WIDE_WALL.slice(0, ARCHIVED_GROUPS_PAGE + 1).map((group, index) => ({
        ...group,
        archived_at: PUT_AWAY,
        session_count: index === 0 || index === ARCHIVED_GROUPS_PAGE ? 1 : 0,
      }));
      const firstRow = { ...ROWS[0], group_id: names[0].id };
      const nextRow = { ...ROWS[1], group_id: names[ARCHIVED_GROUPS_PAGE].id };
      const page = (grouped: Session[]) => ({
        rows: [],
        total: 0,
        awaiting: [],
        grouped,
        nextCursor: '',
      });
      const turned = { limit: ARCHIVED_GROUPS_PAGE, offset: ARCHIVED_GROUPS_PAGE };
      let release!: () => void;
      const held = new Promise<void>((resolve) => {
        release = resolve;
      });
      const client = machine({
        heldProjectPage: () => null,
        listProjectPage: vi.fn(
          async (
            _root: string, _limit: number, _after: string, _pins: unknown, _signal: AbortSignal,
            _persist: boolean, view: ArchiveView, bands?: BandWindow,
          ) => {
            // Every band here is archived: the live reads file nothing under any of them.
            if (view !== 'only') return page([]);
            if (bands?.offset === turned.offset && last === 'sessions') await held;
            return page(bands?.offset === turned.offset ? [nextRow] : [firstRow]);
          },
        ),
        listSessionGroups: vi.fn(
          async (_root: string, _signal?: AbortSignal, view?: ArchiveView, bands?: BandWindow) => {
            if (view !== 'only') return wall([]);
            if (bands?.offset === turned.offset && last === 'bands') await held;
            const offset = bands?.offset ?? 0;
            return wall(
              names.slice(offset, offset + ARCHIVED_GROUPS_PAGE),
              names.length,
              offset,
              ARCHIVED_GROUPS_PAGE,
            );
          },
        ),
      });
      const { user } = mount(client, undefined, '', []);
      const name = STORY_NEWER_PROJECT.name;
      await user.click(await screen.findByRole('button', { name: `Actions for ${name}` }));
      await user.click(within(sheet(name)).getByText('Show archived Private Spaces'));
      const firstBand = await band(names[0].name);
      await waitFor(() =>
        expect(firstBand.querySelector(`[data-session-id="${firstRow.id}"]`)).toBeInTheDocument(),
      );
      const steps = screen.getByRole('navigation', {
        name: `Pages of ${STORY_NEWER_PROJECT.name} Private Spaces`,
      });
      await user.click(within(steps).getByRole('button', { name: 'Next page' }));
      await waitFor(() => {
        expect(client.listSessionGroups).toHaveBeenCalledWith(
          ROOT,
          expect.any(AbortSignal),
          'only',
          turned,
        );
        expect(client.listProjectPage).toHaveBeenCalledWith(
          ROOT, 1, '', expect.any(Map), expect.any(AbortSignal), false, 'only', turned, true, SHELF_ROWS,
        );
      });
      const nextName = names[ARCHIVED_GROUPS_PAGE].name;
      expect(screen.getByRole('button', { name: `Collapse ${names[0].name}` })).toBeInTheDocument();
      expect(screen.queryByRole('button', { name: `Collapse ${nextName}` })).toBeNull();
      expect(screen.queryByRole('button', { name: 'Collapse Group' })).toBeNull();
      expect(within(steps).getByText('Page 1 of 2')).toBeInTheDocument();

      await act(async () => {
        release();
      });
      const nextBand = await band(nextName);
      expect(nextBand.querySelector(`[data-session-id="${nextRow.id}"]`)).toBeInTheDocument();
      expect(screen.queryByRole('button', { name: `Collapse ${names[0].name}` })).toBeNull();
      expect(screen.queryByRole('button', { name: 'Collapse Group' })).toBeNull();
      expect(within(steps).getByText('Page 2 of 2')).toBeInTheDocument();

      await user.click(within(steps).getByRole('button', { name: 'Previous page' }));
      const restored = await band(names[0].name);
      await waitFor(() =>
        expect(restored.querySelector(`[data-session-id="${firstRow.id}"]`)).toBeInTheDocument(),
      );
      expect(screen.queryByRole('button', { name: `Collapse ${nextName}` })).toBeNull();
      expect(within(steps).getByText('Page 1 of 2')).toBeInTheDocument();
    },
  );

  it('reads deeper from the top at the end of the list, and keeps that depth when the Groups archive opens', async () => {
    const rows = Array.from({ length: 10 }, (_, index) => ({ ...LOOSE, id: `deep-${index}`, title: `Deep ${index}` }));
    const deep = { rows, total: 24, awaiting: [], grouped: [], nextCursor: '' };
    const listProjectPage = vi.fn(async (_root: string, _limit: number) => deep);
    const client = machine({ heldProjectPage: () => deep, listProjectPage });
    const { user } = mount(client, undefined, '', rows);
    expect(screen.queryByRole('navigation', { name: `Pages of ${STORY_NEWER_PROJECT.name} sessions` })).toBeNull();
    await user.click(await screen.findByRole('button', { name: 'Show more sessions' }));
    await waitFor(() => expect(listProjectPage.mock.calls.at(-1)?.slice(1, 3)).toEqual([20, '']));
    const asked = listProjectPage.mock.calls.length;

    await user.click(screen.getByRole('button', { name: `Actions for ${STORY_NEWER_PROJECT.name}` }));
    await user.click(within(sheet(STORY_NEWER_PROJECT.name)).getByText('Show archived Private Spaces'));
    await waitFor(() =>
      expect(client.listSessionGroups).toHaveBeenLastCalledWith(
        ROOT, expect.any(AbortSignal), 'only', ARCHIVED_BANDS,
      ),
    );
    expect(listProjectPage.mock.calls.slice(asked).some((call) => call[1] === 10)).toBe(false);
  });

  it('keeps the archived Groups page when the Sessions archive opens', async () => {
    const client = shelves();
    const { user } = mount(client, undefined, '', STORY_NEWER_PROJECT.rows);
    await band('Band 00');
    await user.click(screen.getByRole('button', { name: `Actions for ${STORY_NEWER_PROJECT.name}` }));
    await user.click(within(sheet(STORY_NEWER_PROJECT.name)).getByText('Show archived Private Spaces'));
    const groups = (await screen.findByText('Private Spaces')).parentElement as HTMLElement;
    const steps = await within(groups).findByRole('navigation', {
      name: `Pages of ${STORY_NEWER_PROJECT.name} Private Spaces`,
    });
    await user.click(within(steps).getByRole('button', { name: 'Next page' }));
    await screen.findByText('Band 15');

    await user.click(screen.getByRole('button', { name: `Actions for ${STORY_NEWER_PROJECT.name}` }));
    await user.click(within(sheet(STORY_NEWER_PROJECT.name)).getByText('Show archived sessions'));
    await waitFor(() => expect(within(steps).getByText('Page 2 of 2')).toBeInTheDocument());
    expect(client.listSessionGroups).toHaveBeenLastCalledWith(
      ROOT,
      expect.any(AbortSignal),
      'only',
      { limit: ARCHIVED_GROUPS_PAGE, offset: ARCHIVED_GROUPS_PAGE },
    );
  });

  it('names the bands it read last time on the first frame of a cold start', async () => {
    const client = machine({
      heldSessionGroups: vi.fn(() => wall([WALLET_GROUP])),
      listProjectPage: vi.fn(() => new Promise(() => {})),
      listSessionGroups: vi.fn(() => new Promise(() => {})),
    });
    mount(client);

    const wallet = await band('Wallet work');
    expect([...wallet.querySelectorAll('[data-session-id]')].map((row) =>
      row.getAttribute('data-session-id'),
    )).toEqual([ROWS[0].id, ROWS[1].id]);
    expect(client.heldSessionGroups).toHaveBeenCalledWith(ROOT, 'exclude', undefined);
  });

  it('asks again once for a group the wall it read does not hold', async () => {
    const other: SessionGroup = {
      ...WALLET_GROUP,
      id: 'group-other',
      name: 'Other work',
      session_count: 1,
    };
    const rows = ROWS.map((row) => (row.id === LOOSE.id ? { ...row, group_id: other.id } : row));
    const page = { rows, total: rows.length, awaiting: [], grouped: [], nextCursor: '' };
    let answer!: (value: ReturnType<typeof wall>) => void;
    const client = machine({
      heldProjectPage: () => page,
      listProjectPage: vi.fn(async () => page),
      listSessionGroups: vi
        .fn()
        .mockResolvedValueOnce(wall([WALLET_GROUP]))
        .mockReturnValueOnce(new Promise((resolve) => (answer = resolve))),
    });
    mount(client, undefined, '', rows);

    await band('Wallet work');
    await waitFor(() => expect(client.listSessionGroups).toHaveBeenCalledTimes(2));
    expect(surface(LOOSE.id)).toBeNull();
    expect(screen.queryByRole('button', { name: 'Collapse Group' })).toBeNull();

    await act(async () => answer(wall([WALLET_GROUP, other])));
    const shelf = await band('Other work');
    expect(shelf.querySelector(`[data-session-id="${LOOSE.id}"]`)).toBeInTheDocument();
    expect(client.listSessionGroups).toHaveBeenCalledTimes(2);
  });

  // A RUN PARKED ON THE READER IS NEVER HELD BACK: filed under a band this page of the wall
  // does not paint, it stays in sight among the loose sessions instead.
  it('keeps a session waiting for input in sight while its band is not painted', async () => {
    const rows = ROWS.map((row) =>
      row.id === LOOSE.id ? { ...row, group_id: 'group-elsewhere', is_awaiting_input: true } : row,
    );
    const page = { rows, total: rows.length, awaiting: [], grouped: [], nextCursor: '' };
    mount(machine({ heldProjectPage: () => page, listProjectPage: vi.fn(async () => page) }), undefined, '', rows);

    await band('Wallet work');
    expect(surface(LOOSE.id)).toBeInTheDocument();
    expect(screen.queryByRole('button', { name: 'Collapse Group' })).toBeNull();
  });
});
