// @vitest-environment jsdom
import { act, configure, fireEvent, getConfig, screen, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

import type { Session } from '../lib/types';
import { listSession, renderSessionsScreen, searchAnswer } from './sessions-screen-harness';

let restore = () => {};
let user: ReturnType<typeof userEvent.setup>;
const { asyncWrapper } = getConfig();
const DEBOUNCE_MS = 200;

beforeEach(() => {
  vi.useFakeTimers();
  // Testing Library's wrapper auto-advances Jest timers only. Let act flush
  // user events and their resulting renders instead of waiting on that timer.
  configure({ asyncWrapper: async (action) => {
    let result;
    await act(async () => { result = await action(); });
    return result;
  } });
  user = userEvent.setup({ advanceTimers: (ms) => vi.advanceTimersByTime(ms) });
});
afterEach(() => {
  restore();
  restore = () => {};
  configure({ asyncWrapper });
  vi.useRealTimers();
});

/** Advance the app's clock and commit any requests and renders it triggers. */
async function settle(ms = 0) {
  await act(async () => { await vi.advanceTimersByTimeAsync(ms); });
}

/** Settle a typed query; clearing the field takes no debounce. */
async function search(view: ReturnType<typeof renderSessionsScreen>, query: string) {
  view.setQuery(query);
  await settle(query.trim() ? DEBOUNCE_MS : 0);
}

const first = listSession({ id: 'a1', title: 'First' });

/** `First` as the search answers it: a list row carrying where the query hit it. */
const matched = { ...first, match: { rank: 1, is_in_request: true, request_snippet: 'the needle' } };

const machines = (found: Session[]) => [
  {
    label: 'alpha',
    sessions: [first],
    routes: { '/v1/sessions/actions/search': { sessions: found, total: found.length } },
  },
];

/** One query parameter of every search request, in the order they were sent. */
const searchParams = (requests: { path: string }[], name: string) =>
  requests
    .filter((request) => request.path.startsWith('/v1/sessions/actions/search'))
    .map((request) => new URLSearchParams(request.path.split('?')[1]).get(name));

const searches = (requests: { path: string }[]) => searchParams(requests, 'q');

// Search is one ranked FTS query on the active machine and the gateway spends real
// time in SQLite before it answers, so the ONE thing this screen owes the network is
// restraint: ask once when typing rests, and never let a query the user has already
// replaced land on top of the one they are looking at.
describe('search asks the active gateway once per pause', () => {
  it('asks once for the query the typing rested on, not once per keystroke', async () => {
    const view = renderSessionsScreen({ machines: machines([matched]) });
    restore = view.restore;
    await settle();
    expect(screen.getByText('First')).toBeVisible();
    view.requests.length = 0;

    view.setQuery('n');
    await settle(DEBOUNCE_MS - 1);
    view.setQuery('ne');
    await settle(DEBOUNCE_MS - 1);
    expect(searches(view.requests)).toEqual([]);
    await search(view, 'needle');
    expect(searches(view.requests)).toEqual(['needle']);
    // Nothing else lands after the pause either.
    await settle(250);
    expect(searches(view.requests)).toEqual(['needle']);
  });

  it('asks for the recents on a blank field, and never searches its spaces', async () => {
    const view = renderSessionsScreen({ machines: machines([matched]) });
    restore = view.restore;
    await settle();
    expect(screen.getByText('First')).toBeVisible();
    view.requests.length = 0;

    await search(view, '   ');
    expect(searches(view.requests)).toEqual(['']);
    await settle(DEBOUNCE_MS);
    expect(searches(view.requests)).toEqual(['']);
  });

  it('cancels a superseded query: the flight the user replaced is aborted', async () => {
    const view = renderSessionsScreen({ machines: machines([matched]) });
    restore = view.restore;
    await settle();
    expect(screen.getByText('First')).toBeVisible();
    view.requests.length = 0;

    await search(view, 'first');
    expect(searches(view.requests)).toEqual(['first']);
    const superseded = view.requests.find((request) => request.path.includes('/actions/search?q=first'))!;
    await search(view, 'second');
    expect(searches(view.requests)).toEqual(['first', 'second']);
    // A response that outran its own cancellation must not be written on top of the
    // query the user is now looking at.
    expect(superseded.signal?.aborted).toBe(true);
  });

  it('says a machine has no hit, never "No sessions yet"', async () => {
    const view = renderSessionsScreen({ machines: machines([]) });
    restore = view.restore;
    await settle();
    expect(screen.getByText('First')).toBeVisible();

    await search(view, 'needle');
    expect(searches(view.requests)).toEqual(['needle']);
    expect(screen.getByText('No matching sessions')).toBeVisible();
    expect(screen.getByText('0 matches')).toBeVisible();
    const results = screen.getByRole('region', { name: 'Matching sessions' });
    expect(within(results).queryByText('First')).toBeNull();
    expect(document.body.textContent).not.toContain('No sessions yet');
  });

  // Regression, issue: a fleet search sat completely silent for as long as it took —
  // the row above the list said "0 matches" and the empty list said "No matching
  // sessions", both of them answers this screen did not have yet, and the real rows
  // appeared much later with no word in between about where the search was.
  it('says a search is IN FLIGHT before it can say what it found', async () => {
    const view = renderSessionsScreen({ machines: machines([matched]) });
    restore = view.restore;
    await settle();
    expect(screen.getByText('First')).toBeVisible();

    const fetch = globalThis.fetch;
    let release = () => {};
    const response = new Promise<void>((resolve) => { release = resolve; });
    globalThis.fetch = async (input, init) => {
      const answer = await fetch(input, init);
      if (String(input).includes('/actions/search?q=needle')) await response;
      return answer;
    };
    await search(view, 'needle');
    expect(searches(view.requests)).toEqual(['needle']);
    expect(screen.getByText('searching...')).toBeVisible();
    // Not a result, so not a dead end either.
    expect(document.body.textContent).not.toContain('No matching sessions');
    await act(async () => { release(); });
    expect(screen.getByText('1 match')).toBeVisible();
    expect(screen.queryByText('searching...')).toBeNull();
  });

  // Search follows the selected machine. An inactive destination must not add a request
  // or make the active machine's complete answer look unfinished.
  it('does not wait for an inactive machine', async () => {
    const view = renderSessionsScreen({
      machines: [
        ...machines([matched]),
        {
          label: 'beta',
          sessions: [listSession({ id: 'b1', title: 'Second' })],
          searchHangs: true,
        },
      ],
    });
    restore = view.restore;
    await settle();
    expect(screen.getByText('First')).toBeVisible();
    expect(screen.queryByText('Second')).toBeNull();
    view.requests.length = 0;

    await search(view, 'needle');
    expect(screen.getByText('1 match')).toBeVisible();
    expect(searches(view.requests)).toEqual(['needle']);
    expect(document.body.textContent).not.toContain('machines...');
  });
});

// A machine outside the selected scope is not part of the question. In particular, a
// paired machine already known to be unreachable must not turn a complete local answer
// into a partial-fleet warning.
describe('an inactive dead machine is outside the search', () => {
  it('asks only the active machine', async () => {
    const view = renderSessionsScreen({
      machines: [
        ...machines([matched]),
        { label: 'beta', down: true, sessions: [listSession({ id: 'b1', title: 'Second' })] },
      ],
    });
    restore = view.restore;
    await settle();
    expect(screen.getByText('First')).toBeVisible();
    view.requests.length = 0;

    await search(view, 'needle');
    expect(screen.getByText('1 match')).toBeVisible();
    expect(document.body.textContent).not.toContain('did not answer');
    expect(searches(view.requests)).toEqual(['needle']);
  });
});

describe('a search gives up on a silent machine on its own clock', () => {
  it('stops waiting on the selected machine long before the transport would', async () => {
    const view = renderSessionsScreen({
      machines: [
        {
          label: 'alpha',
          sessions: [listSession({ id: 'a1', title: 'First' })],
          searchHangs: true,
        },
      ],
    });
    restore = view.restore;
    await settle(50);

    view.setQuery('needle');
    await settle(300);
    expect(screen.getByText('searching...')).toBeVisible();

    // Seven seconds of silence is still a machine reading its transcripts.
    await settle(7_000);
    expect(screen.getByText('searching...')).toBeVisible();

    // Past the search's own deadline it is absence, not a transport-length wait.
    await settle(2_000);
    expect(screen.queryByText('searching...')).toBeNull();
    expect(screen.getByText('This machine did not answer.')).toBeVisible();
  });

  // A machine that stopped answering is not a machine that read its transcripts and
  // found nothing — the dead end the empty list offers has to say which one happened.
  it('says the machine never answered rather than that nothing matched', async () => {
    const view = renderSessionsScreen({
      machines: [
        {
          label: 'alpha',
          sessions: [listSession({ id: 'a1', title: 'First' })],
          hangs: true,
        },
      ],
    });
    restore = view.restore;
    await settle(50);

    view.setQuery('needle');
    // The query lands one PAUSE after the last keystroke (`SEARCH_DEBOUNCE_MS`), and the
    // search's own deadline starts from there.
    await settle(300);
    await settle(8_700);
    expect(screen.getByText('This machine did not answer.')).toBeVisible();
    expect(screen.queryByText('No matching sessions')).not.toBeInTheDocument();
  });
});

// Regression, user report: an active machine that had just spent a whole search
// deadline in silence was asked again by the very next query, so every further pause
// bought another wait on a gateway already known to be dark.
describe('a machine already known to be dark is not asked again', () => {
  /** Alive to the list, silent to every search — dark in the only way a search can tell. */
  const machine = () => [
    {
      label: 'alpha',
      sessions: [listSession({ id: 'a1', title: 'First' })],
      searchHangs: true,
    },
  ];

  it('answers for a silent machine without spending a second request on it', async () => {
    const view = renderSessionsScreen({ machines: machine() });
    restore = view.restore;
    await settle(50);
    view.requests.length = 0;

    view.setQuery('needle');
    await settle(300);
    await settle(8_700);
    expect(searches(view.requests)).toEqual(['needle']);
    expect(screen.getByText('This machine did not answer.')).toBeVisible();

    view.requests.length = 0;
    view.setQuery('other');
    await settle(300);
    expect(searches(view.requests)).toEqual([]);
    expect(screen.getByText('This machine did not answer.')).toBeVisible();
  });

  it('asks it again as soon as a list read proves the machine alive', async () => {
    const view = renderSessionsScreen({ machines: machine() });
    restore = view.restore;
    await settle(50);

    view.setQuery('needle');
    await settle(300);
    await settle(8_700);
    expect(screen.getByText('This machine did not answer.')).toBeVisible();

    // The blackout is a memory of one failure, not a verdict on the machine: the 10s
    // poll's list read lands and the next search asks this machine again.
    view.requests.length = 0;
    await settle(2_000);
    view.setQuery('third');
    await settle(300);
    expect(searches(view.requests)).toEqual(['third']);
  });
});

// Regression, user report (paraphrased: "now it makes everything jump on every character —
// it is not natural and most likely not debounced"): the pause held back only the NETWORK.
// Every keystroke still re-filed the answers under the half-typed needle, so the transcript
// hits on screen were discarded and the rows they had put in the list vanished and came
// back a pause later — the list rearranging itself under the thumb one letter at a time.
describe('typing does not redraw the list under the thumb', () => {
  /** One machine, two sessions, and a transcript hit in exactly one of them. */
  const machine = () => [
    {
      label: 'alpha',
      sessions: [
        listSession({ id: 'a1', title: 'First' }),
        listSession({ id: 'a2', title: 'Later' }),
      ],
      routes: { '/v1/sessions/actions/search': { sessions: [matched] } },
    },
  ];

  /** The row in the results: the matching-messages pane repeats the picked row's title. */
  const listed = (title: string) =>
    within(screen.getByRole('region', { name: 'Matching sessions' })).getByText(title);

  it('holds the rows and the tally of the settled needle through the whole pause', async () => {
    const view = renderSessionsScreen({ machines: machine() });
    restore = view.restore;
    await settle(50);
    view.requests.length = 0;

    view.setQuery('need');
    await settle(300);
    // A transcript hit, not a title match: this row is on screen only because the answer
    // to "need" put it there, which is exactly what a keystroke used to throw away.
    expect(listed('First')).toBeVisible();
    expect(screen.getByText('1 match')).toBeVisible();
    expect(searches(view.requests)).toEqual(['need']);

    view.setQuery('needl');
    await settle(50);
    expect(listed('First')).toBeVisible();
    expect(screen.getByText('1 match')).toBeVisible();

    view.setQuery('needle');
    await settle(150);
    expect(listed('First')).toBeVisible();
    expect(screen.getByText('1 match')).toBeVisible();

    // One question for the word the typing rested on, not one per letter.
    await settle(300);
    expect(searches(view.requests)).toEqual(['need', 'needle']);
  });

  // A count is an ANSWER. Before a needle has been asked there is nothing filtered to
  // count, and printing the unfiltered list's size would be the screen answering a
  // question nobody has finished typing.
  it('publishes no tally for a needle nobody has rested on', async () => {
    const view = renderSessionsScreen({ machines: machine() });
    restore = view.restore;
    await settle(50);

    view.setQuery('n');
    await settle(50);
    expect(screen.getByText('searching...')).toBeVisible();
    expect(screen.queryByText('2 matches')).toBeNull();
    expect(screen.queryByText('1 match')).toBeNull();

    await settle(300);
    expect(screen.getByText('1 match')).toBeVisible();
  });
});

/** The result row whose title reads exactly `title`; the title's marks split its text. */
const titled = (region: HTMLElement, title: string) =>
  [...region.querySelectorAll('[data-session-id]')].find(
    (row) => row.querySelector('[data-slot="result-title"]')?.textContent === title,
  ) ?? null;

/** The rows the search dialog lists, in the order it paints them. */
const rowOrder = (region = 'Matching sessions') =>
  [...screen.getByRole('region', { name: region }).querySelectorAll('[data-session-id]')].map((row) =>
    row.getAttribute('data-session-id'),
  );

// Regression, user report (paraphrased: "the search results are not sorted by
// freshness — I care far more about freshness than about which band the hit
// landed in"). The screen sorted what a query matched by `SessionMatch.rank`,
// the gateway's relevance band, so every year-old session whose TITLE held the
// word sat above the one touched this morning and the dates jumped up and down
// the list. The gateway now answers freshest-first and the screen paints THAT
// order.
describe('search results are ordered by freshness', () => {
  const ancient = listSession({
    id: 'ancient',
    title: 'star charts',
    modified_at: '2024-01-02T10:00:00Z',
  });
  const today = listSession({ id: 'today', title: 'Deploy', modified_at: '2024-06-01T10:00:00Z' });
  const machines = [
    {
      label: 'alpha',
      sessions: [ancient, today],
      routes: {
        '/v1/sessions/actions/search': {
          // The gateway's own order: today's session first, matched in a REPLY
          // (band 2); the ancient one second, matched in its very TITLE (band 0).
          sessions: [
            { ...today, match: { rank: 2, is_in_reply: true, reply_snippet: 'a star to steer by' } },
            { ...ancient, match: { rank: 0, is_in_title: true } },
          ],
        },
      },
    },
  ];

  it('paints the freshest match first, whatever band it matched in', async () => {
    const view = renderSessionsScreen({ machines });
    restore = view.restore;
    await settle();
    expect(screen.getByText('Deploy')).toBeVisible();

    await search(view, 'star');
    expect(rowOrder()).toEqual(['today', 'ancient']);
  });

  it('keeps that order while the answer is the one being painted', async () => {
    const view = renderSessionsScreen({ machines });
    restore = view.restore;
    await settle();
    expect(screen.getByText('Deploy')).toBeVisible();

    await search(view, 'star');
    expect(rowOrder()).toEqual(['today', 'ancient']);
    await settle(250);
    expect(rowOrder()).toEqual(['today', 'ancient']);
  });
});

// Reported: the search wore the whole session list (stars, status squares, menus, a
// project picker and a preview pane). Each result is now one flat row: the title with
// the words marked, its project at the right and one line of the message that matched.
describe('search lists each session as one flat row', () => {
  const a1 = listSession({ id: 'a1', title: 'First needle', project_name: 'Workbench' });
  const a2 = listSession({ id: 'a2', title: 'Later', root: '/Users/dev/billing' });
  const found = [
    {
      label: 'alpha',
      sessions: [a1, a2],
      routes: {
        '/v1/sessions/actions/search': {
          sessions: [
            {
              ...a1,
              match: {
                rank: 1,
                is_in_request: true,
                hits: [{ turn_id: 'needle-1', turn_position: 12, side: 'request', snippet: 'Where is the\nneedle now?', at: null }],
              },
            },
            {
              ...a2,
              match: { rank: 2, is_in_reply: true, hits: [{ side: 'reply', snippet: 'The needle is in the drawer.', at: null }] },
            },
          ],
        },
      },
    },
  ];
  const results = () => screen.getByRole('region', { name: 'Matching sessions' });
  const row = (sid: string) => results().querySelector<HTMLElement>(`[data-session-id="${sid}"]`)!;

  it('shows the title, the project at the right and one marked line of the match', async () => {
    const view = renderSessionsScreen({ machines: found });
    restore = view.restore;
    await settle();
    await search(view, 'needle');

    expect(rowOrder()).toEqual(['a1', 'a2']);
    expect(row('a1')).toHaveTextContent('First needle');
    expect(row('a1')).toHaveTextContent('Workbench');
    expect(within(row('a1')).getByText('Workbench')).not.toHaveClass('sr-only');
    // The snippet is one line: its line breaks read as spaces.
    expect(row('a1')).toHaveTextContent('Where is the needle now?');
    expect(within(row('a1')).getAllByText('needle', { selector: 'mark' })).toHaveLength(2);
    // A session without a project name is named by its folder.
    expect(row('a2')).toHaveTextContent('billing');
    // One press target per row: no star, no menu, no disclosure.
    expect(within(results()).getAllByRole('button')).toHaveLength(2);
    expect(screen.queryByRole('combobox', { name: 'Project' })).toBeNull();
    expect(screen.queryByRole('region', { name: 'Matching messages' })).toBeNull();
  });

  it('opens a row at its first matching message, or as the session without one', async () => {
    const onOpen = vi.fn();
    const view = renderSessionsScreen({ machines: found, onOpen });
    restore = view.restore;
    await settle();
    await search(view, 'needle');

    fireEvent.click(row('a1'));
    expect(onOpen.mock.calls[0]?.slice(1)).toEqual([
      'a1', false, { turnId: 'needle-1', turnPosition: 12, side: 'request', terms: ['needle'] },
    ]);
    await search(view, 'needle');
    fireEvent.click(row('a2'));
    await settle();
    expect(onOpen.mock.calls[1]?.slice(1)).toEqual(['a2']);
  });
});

// Regression, user report (paraphrased: "the session search should list the recent
// sessions, as the terminal's list does"): the dialog opened on an empty list that only
// said what to type. A blank field now asks the gateway's one search endpoint for the
// recents, and the dialog lists them in the order that answer gave.
describe('the search dialog opens on the recent sessions', () => {
  const older = listSession({ id: 'older', title: 'Older work', modified_at: '2024-01-02T10:00:00Z' });
  const newer = listSession({ id: 'newer', title: 'Newer work', modified_at: '2024-06-01T10:00:00Z' });
  /** One machine whose search answers a blank question with these recents. */
  const recents = (sessions: Session[]) => [
    {
      label: 'alpha',
      sessions: [older, newer],
      routes: { '/v1/sessions/actions/search': { query: '', sessions, total: sessions.length } },
    },
  ];
  const current = () =>
    screen.getByRole('region', { name: 'Recent sessions' }).querySelector('[aria-current="true"]')?.getAttribute('data-session-id');

  it('keeps the close button mounted until the tap click lands', async () => {
    const onCloseSearch = vi.fn();
    const view = renderSessionsScreen({ machines: recents([newer]), isSearchOpen: true, onCloseSearch });
    restore = view.restore;
    await settle();
    const close = screen.getByRole('button', { name: 'Close search' });
    fireEvent.pointerDown(close, { pointerType: 'touch', button: 0 });
    fireEvent.pointerUp(close, { pointerType: 'touch', button: 0 });
    expect(onCloseSearch).not.toHaveBeenCalled();
    fireEvent.click(close);
    expect(onCloseSearch).toHaveBeenCalledTimes(1);
  });

  it('uses the shared field height for the search trigger and open search', async () => {
    const view = renderSessionsScreen({ machines: recents([newer, older]) });
    restore = view.restore;
    await settle();
    const trigger = screen.getByRole('button', { name: 'Search sessions' });
    expect(trigger).toHaveClass('min-h-(--layout-field)', 'type-search', 'rail-list-row');
    view.openSearch();
    await settle();
    const field = screen.getByRole('searchbox');
    expect(field.parentElement).toHaveClass('h-(--layout-field)', 'rail-list-row');
    expect(field).toHaveAttribute('placeholder', trigger.textContent);
    expect(field).toHaveClass('type-search');
    for (const row of [trigger, field.parentElement]) {
      expect(row?.querySelector('svg')).toHaveClass('size-3.5');
    }
    expect(screen.getByRole('button', { name: 'Close search' })).not.toHaveClass('pointer-fine:hidden');
    const recent = screen.getByRole('region', { name: 'Recent sessions' });
    expect(within(recent).getByText('Recent sessions').parentElement).toHaveClass('type-navigation-section');
    expect(within(recent).getByRole('button', { name: /Newer work/ })).toHaveClass('session-row-height');
  });

  it('uses the same compact session titles in projects and search', async () => {
    const view = renderSessionsScreen({ machines: recents([newer, older]) });
    restore = view.restore;
    await settle();
    expect(screen.getByText('Newer work')).toHaveClass('type-navigation-detail');
    expect(screen.getByText('Newer work').closest('[data-row-surface]')).toHaveClass('session-row-height');
    view.openSearch();
    await settle();
    const recent = screen.getByRole('region', { name: 'Recent sessions' });
    expect(within(recent).getByText('Newer work')).toHaveClass('type-navigation-detail');
  });

  it('shows loaded recents in order before the gateway replies on each open', async () => {
    const extra = listSession({ id: 'extra', title: 'Earlier', modified_at: '2023-01-01T10:00:00Z' });
    const view = renderSessionsScreen({ machines: recents([newer, older, extra]) });
    restore = view.restore;
    view.setOpenSession({ conn: view.conns[0], sid: 'older' });
    await settle();
    for (let attempt = 0; attempt < 2; attempt++) {
      view.openSearch();
      expect(rowOrder('Recent sessions')).toEqual(attempt ? ['newer', 'older', 'extra'] : ['newer', 'older']);
      expect(current()).toBe('older');
      await settle();
      expect(rowOrder('Recent sessions')).toEqual(['newer', 'older', 'extra']);
      view.closeSearch();
    }
  });

  it('does not fill gaps in recents with old pins from the sidebar', async () => {
    const machines = recents([newer, older]);
    const pin = { ...newer, favorite_rank: 2 };
    machines[0].sessions = [
      { ...older, id: 'old-pin', favorite_rank: 1, modified_at: '2021-01-01T10:00:00Z' },
      pin, older,
    ];
    const view = renderSessionsScreen({ machines });
    restore = view.restore;
    await settle();
    view.openSearch();
    expect(rowOrder('Recent sessions')).toEqual(['newer', 'older']);
    await settle();
    expect(rowOrder('Recent sessions')).toEqual(['newer', 'older']);
  });

  it('lists the recents in the order the gateway answered', async () => {
    const view = renderSessionsScreen({ machines: recents([newer, older]), isSearchOpen: true });
    restore = view.restore;
    await settle();

    expect(rowOrder('Recent sessions')).toEqual(['newer', 'older']);
    expect(searches(view.requests)).toEqual(['']);
    expect(current()).toBe('newer');
    const recent = screen.getByRole('region', { name: 'Recent sessions' });
    expect(recent.querySelector('svg, kbd, [aria-keyshortcuts]')).toBeNull();
  });

  // Regression, user report (paraphrased: in C-x s s I must move between the sessions with
  // the arrows, on desktop and web): the arrows did nothing, and a blank field dropped
  // every pick.
  it('moves the pick with the arrows and opens it with Enter', async () => {
    const onOpen = vi.fn();
    const view = renderSessionsScreen({ machines: recents([newer, older]), isSearchOpen: true, onOpen });
    restore = view.restore;
    await settle();
    expect(rowOrder('Recent sessions')).toEqual(['newer', 'older']);
    const field = screen.getByRole('searchbox', { name: 'Search session titles and messages' });

    fireEvent.keyDown(field, { key: 'ArrowDown' });
    expect(current()).toBe('older');
    // The last row stays picked.
    fireEvent.keyDown(field, { key: 'ArrowDown' });
    expect(current()).toBe('older');
    fireEvent.keyDown(field, { key: 'ArrowUp' });
    expect(current()).toBe('newer');
    fireEvent.keyDown(field, { key: 'ArrowDown' });
    expect(onOpen).not.toHaveBeenCalled();

    fireEvent.keyDown(field, { key: 'Enter' });
    await settle();
    expect(onOpen.mock.calls.map((call) => call[1])).toEqual(['older']);
  });

  it('asks for the query instead once typing rests, and for the recents again when cleared', async () => {
    const view = renderSessionsScreen({ machines: recents([newer, older]), isSearchOpen: true });
    restore = view.restore;
    await settle();
    expect(searches(view.requests)).toEqual(['']);

    await search(view, 'work');
    expect(searches(view.requests)).toEqual(['', 'work']);
    await search(view, '');
    expect(searches(view.requests)).toEqual(['', 'work', '']);
  });

  // The dialog used to fetch every hit by id, archived sessions included. A typed query
  // still finds a session the human put away; the recents stay the active work.
  it('reads the archive for a typed query, never for the recents', async () => {
    const view = renderSessionsScreen({ machines: recents([newer, older]), isSearchOpen: true });
    restore = view.restore;
    await settle();
    expect(searches(view.requests)).toEqual(['']);

    await search(view, 'work');
    expect(searches(view.requests)).toEqual(['', 'work']);
    expect(searchParams(view.requests, 'archived')).toEqual([null, 'include']);
  });
});

// Regression, user report (paraphrased: "in the search, the session highlighted by default
// should be the one I am in"). The dialog started on the freshest row, whichever session
// stood open beside it; the terminal's switcher starts on the session in use.
describe('the search starts on the session the reader is in', () => {
  const fresh = listSession({
    id: 'fresh',
    title: 'Fresh work',
    modified_at: '2024-06-01T10:00:00Z',
    root: '/Users/dev/alpha',
  });
  const inUse = listSession({
    id: 'in-use',
    title: 'Work in use',
    modified_at: '2024-01-02T10:00:00Z',
    root: '/Users/dev/zulu',
  });
  /** `session` as the search answers it: a list row carrying one message that matched. */
  const hit = (session: Session, snippet: string) => ({
    ...session,
    match: { rank: 1, is_in_request: true, hits: [{ side: 'request', snippet, at: null }] },
  });
  /** One machine holding both sessions, whose search answers with `sessions`. */
  const holding = (sessions: object[]) => [
    {
      label: 'desk',
      sessions: [fresh, inUse],
      routes: { '/v1/sessions/actions/search': { sessions, total: sessions.length } },
    },
  ];
  const row = (sid: string) =>
    screen.getByRole('region', { name: 'Matching sessions' }).querySelector<HTMLElement>(`[data-session-id="${sid}"]`)!;
  it('picks the current session when matched without pinning it above newer work', async () => {
    const view = renderSessionsScreen({
      machines: holding([hit(fresh, 'Fresh work today'), hit(inUse, 'The work I am in')]),
    });
    restore = view.restore;
    view.setOpenSession({ conn: view.conns[0], sid: 'in-use' });
    await settle();
    expect(screen.getByText('Fresh work')).toBeVisible();

    await search(view, 'work');
    expect(rowOrder()).toEqual(['fresh', 'in-use']);
    expect(row('in-use')).toHaveAttribute('aria-current', 'true');
    expect(row('fresh')).not.toHaveAttribute('aria-current');
  });

  it('starts on the first result when the query does not match it', async () => {
    const view = renderSessionsScreen({ machines: holding([hit(fresh, 'Fresh work today')]) });
    restore = view.restore;
    view.setOpenSession({ conn: view.conns[0], sid: 'in-use' });
    await settle();
    expect(screen.getByText('Fresh work')).toBeVisible();

    await search(view, 'fresh');
    expect(rowOrder()).toEqual(['fresh']);
    expect(row('fresh')).toHaveAttribute('aria-current', 'true');
  });
});

// The results page as the reader scrolls, never behind a button.
describe('search results page as they scroll', () => {
  // The results end in a mark that loads the next page once it is in view. jsdom lays
  // nothing out, so `reachEnd` stands in for the reader scrolling to the last row.
  const ends = new Set<EndObserver>();
  let isEndVisible = false;
  class EndObserver {
    callback: IntersectionObserverCallback;
    targets: Element[] = [];
    constructor(callback: IntersectionObserverCallback) {
      this.callback = callback;
      ends.add(this);
    }
    observe(target: Element) {
      this.targets.push(target);
      // Report an already visible mark even when React observes it after the scroll.
      this.notify();
    }
    unobserve() {}
    disconnect() {
      ends.delete(this);
    }
    notify() {
      if (!isEndVisible || this.targets.length === 0) return;
      this.callback(this.targets.map((target) => ({ isIntersecting: true, target }) as never), this as never);
    }
    takeRecords() {
      return [];
    }
  }
  const reachEnd = () =>
    act(async () => {
      isEndVisible = true;
      for (const end of [...ends]) end.notify();
    });
  // The gateway can return a short page with a continuation. Two rows exercise
  // the same observer and cursor without rendering fifty session cards per page.
  function serveShortPages(rows: Session[]) {
    const fetch = globalThis.fetch;
    globalThis.fetch = async (input, init) => {
      const answer = await fetch(input, init);
      const url = new URL(String(input));
      if (url.pathname !== '/v1/sessions/actions/search') return answer;
      url.searchParams.set('limit', '2');
      return Response.json(searchAnswer(rows, url));
    };
  }
  const jsdomObserver = globalThis.IntersectionObserver;
  beforeEach(() => {
    isEndVisible = false;
    globalThis.IntersectionObserver = EndObserver as never;
  });
  afterEach(() => {
    globalThis.IntersectionObserver = jsdomObserver;
    ends.clear();
  });
  // Regression, user report (paraphrased: the results should keep loading as the list
  // scrolls, without a button to press): the next page loads once the list's end is in view.
  it('fills recent sessions on every open without waiting for a scroll', async () => {
    const rows = Array.from({ length: 5 }, (_, i) => listSession({ id: `recent-${i}`, title: `Work ${i}` }));
    const view = renderSessionsScreen({ machines: [{ sessions: rows }] });
    restore = view.restore;
    serveShortPages(rows);
    await settle();
    for (let attempt = 0; attempt < 2; attempt++) {
      view.openSearch();
      await settle();
      expect(rowOrder('Recent sessions')).toHaveLength(rows.length);
      view.closeSearch();
    }
    expect(searchParams(view.requests, 'after').filter(Boolean)).toEqual(['2', '4', '2', '4']);
  });

  it('pages the results as they scroll', async () => {
    const rows = Array.from({ length: 4 }, (_, index) => listSession({ id: `hit-${index}`, title: `Needle ${index}` }));
    const view = renderSessionsScreen({ machines: [{ sessions: rows }] });
    restore = view.restore;
    serveShortPages(rows);
    await search(view, 'needle');
    const results = screen.getByRole('region', { name: 'Matching sessions' });
    expect(screen.getByText('2 of 4 matches')).toBeVisible();
    expect(titled(results, 'Needle 3')).toBeNull();
    expect(within(results).queryByRole('button', { name: /load more/i })).not.toBeInTheDocument();
    await reachEnd();
    expect(titled(results, 'Needle 3')).not.toBeNull();
    expect(screen.getByText('4 matches')).toBeVisible();
    expect(searchParams(view.requests, 'after').filter(Boolean)).toEqual(['2']);
    // The last page leaves nothing more to ask for.
    await reachEnd();
    expect(view.requests.filter((request) => request.path.includes('after=')).length).toBe(1);
  });

  it('loads the next page when the end mark appears after the reader reaches it', async () => {
    const rows = Array.from({ length: 3 }, (_, index) => listSession({ id: `hit-${index}`, title: `Needle ${index}` }));
    const view = renderSessionsScreen({ machines: [{ sessions: rows }] });
    restore = view.restore;
    serveShortPages(rows);
    const fetch = globalThis.fetch;
    let release: (() => void) | undefined;
    globalThis.fetch = async (input, init) => {
      const answer = await fetch(input, init);
      if (String(input).includes('/actions/search') && !String(input).includes('after=')) {
        return new Promise<Response>((resolve) => { release = () => resolve(answer); });
      }
      return answer;
    };
    await search(view, 'needle');
    expect(typeof release).toBe('function');
    // Keep the first page pending so its end mark cannot be observed before the scroll.
    await reachEnd();
    await act(async () => { release!(); });

    const results = screen.getByRole('region', { name: 'Matching sessions' });
    expect(titled(results, 'Needle 2')).not.toBeNull();
    expect(screen.getByText('3 matches')).toBeVisible();
    expect(searchParams(view.requests, 'after').filter(Boolean)).toEqual(['2']);
  });

  it('waits for Try again after a page fails, instead of asking again on its own', async () => {
    const rows = Array.from({ length: 3 }, (_, index) => listSession({ id: `hit-${index}`, title: `Needle ${index}` }));
    const view = renderSessionsScreen({ machines: [{ sessions: rows }] });
    restore = view.restore;
    serveShortPages(rows);
    await search(view, 'needle');
    const results = screen.getByRole('region', { name: 'Matching sessions' });
    await settle();
    expect(screen.getByText('2 of 3 matches')).toBeVisible();
    const fetch = globalThis.fetch;
    let refusals = 1;
    globalThis.fetch = async (input, init) => {
      if (String(input).includes('after=') && refusals-- > 0) throw new TypeError('Failed to fetch');
      return fetch(input, init);
    };
    await reachEnd();
    const retry = within(results).getByRole('button', { name: 'Try loading more results again' });
    expect(within(results).getByText('Could not load more results.')).toBeVisible();
    // The end of the list is still in view, and nothing asks again until the reader does.
    await reachEnd();
    expect(refusals).toBe(0);
    await user.click(retry);
    expect(titled(results, 'Needle 2')).not.toBeNull();
    expect(within(results).queryByRole('button', { name: 'Try loading more results again' })).not.toBeInTheDocument();
  });
});

it('moves across transcript and session results in one keyboard order', async () => {
  const onOpen = vi.fn();
  const view = renderSessionsScreen({ machines: [{
    label: 'one', routes: {
      '/v1/sessions/actions/search': { sessions: [{ ...first, title: 'First needle' }], total: 1 },
      '/v1/sessions/current/transcript/search': {
        hits: [{ turn_id: 't1', turn_position: 1, side: 'request', occurrence: 0, snippet: 'my needle', offsets: [] }],
        total: 1, next_offset: null,
      },
    },
  }], onOpen });
  restore = view.restore;
  view.setOpenSession({ conn: view.conns[0], sid: 'current' });
  await settle();
  await search(view, 'needle');
  const field = screen.getByRole('searchbox');
  const hit = screen.getByRole('button', { name: /my needle.*You/ });
  expect(hit).toHaveAttribute('aria-current', 'true');
  expect(hit).not.toHaveAttribute('aria-keyshortcuts');
  fireEvent.keyDown(field, { key: 'ArrowDown' });
  expect(hit).not.toHaveAttribute('aria-current');
  fireEvent.keyDown(field, { key: 'ArrowUp' });
  fireEvent.keyDown(field, { key: 'Enter' });
  expect(onOpen).toHaveBeenCalledWith(view.conns[0], 'current', false, expect.objectContaining({ turnId: 't1' }));
});

it('keeps close on the right when clearing or editing the query', async () => {
  const view = renderSessionsScreen({
    machines: [{ label: 'one' }], isSearchOpen: true, onQuery: value => view.setQuery(value),
  });
  restore = view.restore;
  await settle();
  await search(view, 'needle');
  const field = screen.getByRole('searchbox');
  const close = screen.getByRole('button', { name: 'Close search' });
  expect(Array.from(field.parentElement!.querySelectorAll('button')).at(-1)).toBe(close);
  expect(close.querySelector('svg.lucide-x')).toBeInTheDocument();
  await user.click(screen.getByRole('button', { name: 'Clear query' }));
  expect(field).toHaveValue('');
  expect(field).toHaveFocus();
  expect(Array.from(field.parentElement!.querySelectorAll('button')).at(-1)).toBe(close);
});
