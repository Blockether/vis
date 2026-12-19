// @vitest-environment jsdom
import { act, screen, waitFor } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, describe, expect, it } from 'vitest';

import { listSession, renderSessionsScreen } from './sessions-screen-harness';

let restore = () => {};
afterEach(() => restore());

const rowOrder = () =>
  [...document.querySelectorAll('[data-session-id]')].map((row) =>
    row.getAttribute('data-session-id'),
  );

// Regression, user report: the star must be visible as soon as it changes, and the
// starred row moves to the top, as the gateway ranks it.
describe('starring a session', () => {
  const machines = [
    {
      sessions: [
        listSession({
          id: 'older',
          title: 'Older session',
          modified_at: '2024-05-01T09:00:00Z',
        }),
        listSession({
          id: 'newer',
          title: 'Newer session',
          modified_at: '2024-05-01T11:00:00Z',
        }),
      ],
    },
  ];

  it('moves the starred row into Pinned, above every project', async () => {
    const view = renderSessionsScreen({ machines });
    restore = view.restore;
    await screen.findByText('Older session');
    const before = rowOrder();
    expect(before).toHaveLength(2);
    expect(screen.queryByRole('region', { name: 'Pinned' })).toBeNull();
    const last = before[1]!;
    const title = last === 'older' ? 'Older session' : 'Newer session';

    await userEvent.click(
      screen
        .getByRole('group', { name: `${title} actions` })
        .querySelector('button[aria-label="Pin"]')!,
    );

    // The row leaves its project for Pinned, which stands over the projects.
    await waitFor(() => expect(rowOrder()).toEqual([last, before[0]]));
    const pinned = screen.getByRole('region', { name: 'Pinned' });
    expect(screen.getByText('Pinned', { selector: 'span.pointer-events-none' })).toHaveClass('type-navigation-section');
    expect(screen.getByRole('button', { name: 'Project list options' })).toHaveClass('type-navigation-section');
    expect(pinned.querySelector(`[data-session-id="${last}"]`)).toBeInTheDocument();
  });

  // Regression, user report (paraphrased: "a starred session moves to the top only after
  // I send a message"): the project page read again only when the machine window
  // changed. A machine window that answers as before must not hold the old order.
  it('moves the starred row to the top when the machine window does not change', async () => {
    const view = renderSessionsScreen({ machines });
    const base = globalThis.fetch;
    let window: string | null = null;
    let starred = false;
    globalThis.fetch = (async (input: RequestInfo | URL, init?: RequestInit) => {
      const url = new URL(
        typeof input === 'string' ? input : input instanceof URL ? input.href : input.url,
      );
      const head = url.pathname === '/v1/sessions' && !url.searchParams.has('root')
        && (init?.method ?? 'GET') === 'GET';
      if (head && starred && window !== null) return new Response(window);
      // A slow link: the page read that the tap starts lands before the star is saved.
      if (init?.method === 'PATCH') await new Promise((resolve) => setTimeout(resolve, 150));
      const response = await base(input, init);
      if (head && !starred) window = await response.clone().text();
      if (init?.method === 'PATCH') starred = true;
      return response;
    }) as typeof fetch;
    restore = () => {
      globalThis.fetch = base;
      view.restore();
    };
    await screen.findByText('Older session');
    const [first, second] = rowOrder();
    const title = second === 'older' ? 'Older session' : 'Newer session';

    await userEvent.click(
      screen
        .getByRole('group', { name: `${title} actions` })
        .querySelector('button[aria-label="Pin"]')!,
    );

    await waitFor(() => expect(rowOrder()).toEqual([second, first]));
  });

  // Regression, user report (paraphrased: the star is in two states at once): the
  // mark was kept in THIS DEVICE's storage, so the machine never heard about it —
  // one screen showed a session starred, another showed it plain, and no answer the
  // gateway could give would settle which was true. The star is its fact now.
  it('tells the gateway, and wears the rank the gateway answers with', async () => {
    const view = renderSessionsScreen({ machines });
    restore = view.restore;
    await screen.findByText('Older session');
    const cell = () => screen.getByRole('group', { name: 'Older session actions' });
    const patched = () => view.requests.filter((request) => request.method === 'PATCH');

    await userEvent.click(cell().querySelector('button[aria-label="Pin"]')!);

    expect(patched().map((request) => [request.path, request.body])).toEqual([
      ['/v1/sessions/older', { is_favorite: true }],
    ]);
    // The mark the row wears is the rank that came BACK — there is no local copy of
    // the tap left over to disagree with it.
    expect(await screen.findByRole('button', { name: 'Unpin' })).toBeVisible();

    await userEvent.click(cell().querySelector('button[aria-label="Unpin"]')!);

    expect(patched().map((request) => request.body)).toEqual([
      { is_favorite: true },
      { is_favorite: false },
    ]);
    expect(cell().querySelector('button[aria-label="Pin"]')).toBeInTheDocument();
  });
  // Regression, user report on iOS ("when I click the star on some other row, first I
  // don't see the star automatically, only after I do slide once again ... there is
  // some mismatch with the state", with the cell painted over its own old caption):
  // the row starred at the TOP of the list showed its mark at once and every other row
  // did not. A verb closed the drawer with an animated slide home that the platform
  // could drop, so the strip stood open over a row whose state said shut — and the
  // mark the tap had just left sits at the row's LEADING edge, which a slid-open row hides.
  it('sends the row it pins home in the same tap, not on an animation', async () => {
    const view = renderSessionsScreen({ machines });
    restore = view.restore;
    await screen.findByText('Older session');
    // The row the pin MOVES: the one not already at the top of its project.
    const moved = rowOrder()[1]!;
    const title = moved === 'older' ? 'Older session' : 'Newer session';
    const row = document.querySelector(`[data-session-id="${moved}"]`) as HTMLElement;
    const track = row.closest('[data-swipe-track]') as HTMLElement;

    const panel = track.firstElementChild as HTMLElement;
    const star = screen
      .getByRole('group', { name: `${title} actions` })
      .querySelector<HTMLElement>('button[aria-label="Pin"]')!;

    // jsdom lays nothing out: the strip gets a phone's width for its verbs.
    const width = Object.getOwnPropertyDescriptor(HTMLElement.prototype, 'offsetWidth');
    Object.defineProperty(HTMLElement.prototype, 'offsetWidth', {
      configurable: true,
      get: () => 216,
    });
    try {
      // The row stands open, as a thumb leaves it.
      act(() => star.focus());
      expect(panel.style.translate).toBe('-216px');
      await userEvent.click(star);
    } finally {
      if (width) Object.defineProperty(HTMLElement.prototype, 'offsetWidth', width);
    }

    // Home in the same frame the star was tapped, with no animation that could
    // cover the changed mark.
    expect(panel.style.translate).toBe('');
    expect(panel.style.transition).toBe('');
    const pinned = await screen.findByRole('region', { name: 'Pinned' });
    const pinnedRow = pinned.querySelector(`[data-session-id="${moved}"]`)!.parentElement!;
    expect(pinnedRow.querySelector("svg[fill='currentColor']")).toBeInTheDocument();
  });

  // A row starred deep in a grown list moves to Pinned, at the top of the list.
  it('moves a row starred deep in the list to the top', async () => {
    const many = Array.from({ length: 17 }, (_, index) =>
      listSession({
        id: `s${String(index + 1).padStart(2, '0')}`,
        title: `Session ${index + 1}`,
        // Descending, so the list order is s01 … s17 before anything is starred.
        modified_at: new Date(Date.UTC(2024, 4, 1, 23 - index, 0, 0)).toISOString(),
      }),
    );
    const view = renderSessionsScreen({ machines: [{ sessions: many }] });
    restore = view.restore;
    await screen.findByText('Session 1');
    expect(rowOrder()).toHaveLength(15);

    await userEvent.click(screen.getByRole('button', { name: 'Show more sessions' }));
    await waitFor(() => expect(rowOrder()).toHaveLength(17));

    await userEvent.click(
      screen
        .getByRole('group', { name: 'Session 17 actions' })
        .querySelector('button[aria-label="Pin"]')!,
    );

    await waitFor(() => expect(rowOrder()[0]).toBe('s17'));
    expect(rowOrder().filter((id) => id === 's17')).toHaveLength(1);
    const row = document.querySelector('[data-session-id="s17"]')?.parentElement ?? null;
    expect(row!.querySelector("svg[fill='currentColor']")).toBeInTheDocument();
  });
  // Regression on iOS: animated scrolling can cover a newly changed star.
  // Place the row and close its swipe strip in the same frame.
  it('places the starred row in the same frame, never on an animation', async () => {
    const view = renderSessionsScreen({ machines });
    restore = view.restore;
    await screen.findByText('Older session');
    // Mark the row not already at the top of its project.
    const marked = rowOrder()[1]!;
    const title = marked === 'older' ? 'Older session' : 'Newer session';

    const asked: (ScrollIntoViewOptions | undefined)[] = [];
    const scrollIntoView = Element.prototype.scrollIntoView;
    Element.prototype.scrollIntoView = function record(
      this: Element,
      options?: boolean | ScrollIntoViewOptions,
    ) {
      asked.push(typeof options === 'object' ? options : undefined);
    } as typeof Element.prototype.scrollIntoView;
    try {
      await userEvent.click(
        screen
          .getByRole('group', { name: `${title} actions` })
          .querySelector('button[aria-label="Pin"]')!,
      );
    } finally {
      Element.prototype.scrollIntoView = scrollIntoView;
    }

    // Nothing in this tap may hand that track an animation the platform can drop.
    expect(asked.some((options) => options?.behavior === 'smooth')).toBe(false);
  });
});
