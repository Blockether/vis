// @vitest-environment jsdom
import { fireEvent, waitFor } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';

import { listSession, renderSessionsScreen } from './sessions-screen-harness';

const at = (rank: number) => new Date(Date.UTC(2024, 4, 1, 10, 0, rank)).toISOString();

// One project deeper than any screen: forty sessions, and an 844px phone holds fifteen
// of them, so the project is three pages long.
const rows = Array.from({ length: 40 }, (_, index) =>
  listSession({
    id: `s${index}`,
    title: `alpha ${String(index).padStart(2, '0')}`,
    root: '/Users/dev/alpha',
    modified_at: at(40 - index),
  }),
);

type View = ReturnType<typeof renderSessionsScreen>;
const shown = (view: View) => view.queryAllByText(/^alpha \d\d$/).map((node) => node.textContent);
const pageReads = (view: View) =>
  view.requests
    // Reads of a project's PAGE: a project's groups are asked for with `?root=` too.
    .filter(({ path }) => path.startsWith('/v1/sessions?') && path.includes('root='))
    .map(({ path }) => decodeURIComponent(path));
const settle = () => new Promise((resolve) => setTimeout(resolve, 60));

afterEach(() => {
  globalThis.localStorage?.clear();
  window.innerHeight = 768;
});

// A pager over a list the client re-filters and re-orders is arithmetic on a lie: the
// gateway counted 1034 sessions in a project this list painted 763 of, so its last page
// sat 27 pages beyond the pager's and the reader watched three rows swap for ten. Every
// read is the gateway's own window now (`GatewayClient.listProjectPage`), asked for in
// steps of the size this screen measured, so no step needs the fleet downloaded first.
describe('gateway-backed project pages', () => {
  // Regression: only the machine's head window survived leaving the screen, so
  // one busy project painted first and every other open project filled in later.
  it('loads open projects concurrently and restores their rows before revalidation', async () => {
    window.innerHeight = 844;
    const sessions = [
      ...Array.from({ length: 120 }, (_, index) =>
        listSession({
          id: `alpha-${index}`,
          title: `Alpha ${index}`,
          root: '/Users/dev/alpha',
          modified_at: at(200 - index),
        }),
      ),
      listSession({ id: 'beta', title: 'Beta session', root: '/Users/dev/beta' }),
    ];
    const first = renderSessionsScreen({ machines: [{ sessions, holdsPages: true }] });
    const conns = first.conns;
    try {
      fireEvent.click(await first.findByLabelText('Expand beta'));
      // Both requests are in flight while neither project's page has answered.
      await waitFor(() => expect(pageReads(first)).toHaveLength(2));
      expect(
        pageReads(first).map((read) => new URL(read, conns[0].url).searchParams.get('root')),
      ).toEqual(['/Users/dev/alpha', '/Users/dev/beta']);
      expect(first.queryByText('Beta session')).not.toBeInTheDocument();
      first.releasePages();
      await first.findByText('Beta session');
      await settle();
    } finally {
      first.unmount();
      first.releasePages();
      await settle();
      first.restore();
    }

    const again = renderSessionsScreen({ machines: [{ sessions, holdsList: true }], at: conns });
    try {
      // The same frame contains both projects, without waiting for any response.
      expect(again.getByText('Alpha 0')).toBeVisible();
      expect(again.getByText('Beta session')).toBeVisible();
      expect(again.getByLabelText('Collapse alpha')).toBeVisible();
      expect(again.getByLabelText('Collapse beta')).toBeVisible();
    } finally {
      again.unmount();
      again.releasePages();
      await settle();
      again.restore();
    }
  });

  // A FOLDED PROJECT PAINTS NO LIST and asks the gateway for nothing. The depth the
  // reader grew it to is kept: the project reopens as deep as it was left.
  it('keeps the grown depth across a fold, and reads nothing while folded', async () => {
    window.innerHeight = 844;
    const view = renderSessionsScreen({ machines: [{ sessions: rows }] });
    try {
      await waitFor(() => expect(shown(view)).toHaveLength(15));
      await settle();
      expect(view.queryByRole('navigation', { name: 'Pages of alpha sessions' })).toBeNull();
      fireEvent.click(view.getByRole('button', { name: 'Show more sessions' }));
      await waitFor(() => expect(shown(view)).toHaveLength(30));
      await settle();
      const reads = pageReads(view).length;

      fireEvent.click(view.getByLabelText('Collapse alpha'));
      await settle();
      expect(shown(view)).toHaveLength(0);
      expect(pageReads(view)).toHaveLength(reads);

      fireEvent.click(view.getByLabelText('Expand alpha'));
      await waitFor(() => expect(shown(view)).toHaveLength(30));
    } finally {
      view.unmount();
      view.restore();
    }
  });

  it('reads deeper from the top as the reader reaches the end', async () => {
    window.innerHeight = 844;
    const view = renderSessionsScreen({ machines: [{ sessions: rows }] });
    try {
      await waitFor(() => expect(shown(view)).toHaveLength(15));
      await settle();

      // Opening the list reads only the first step.
      const first = pageReads(view);
      expect(first).toHaveLength(1);
      // The shelves ride along with the window: a project's filed sessions are answered
      // complete beside it (BLO-167). Live groups are never paged either: the read names
      // no band window, so every live shelf comes back, each as deep as a band paints it.
      expect(first[0]).toBe(
        '/v1/sessions?order=recent&root=/Users/dev/alpha&limit=15&grouped=aside&shelf_limit=60',
      );
      expect(shown(view)[0]).toBe('alpha 00');

      // Each step asks from the top again, one step deeper, with no cursor.
      fireEvent.click(view.getByRole('button', { name: 'Show more sessions' }));
      await waitFor(() => expect(shown(view)).toHaveLength(30));
      await settle();
      fireEvent.click(view.getByRole('button', { name: 'Show more sessions' }));
      await waitFor(() => expect(shown(view)).toHaveLength(40));
      await settle();
      expect(shown(view).at(-1)).toBe('alpha 39');
      // The whole project is on the glass: nothing is left to ask for.
      expect(view.queryByRole('button', { name: 'Show more sessions' })).toBeNull();
      expect(pageReads(view).some((read) => read.includes('after='))).toBe(false);
      expect(pageReads(view).some((read) => read.includes('limit=30&'))).toBe(true);
      expect(pageReads(view).some((read) => read.includes('limit=45&'))).toBe(true);
    } finally {
      view.unmount();
      view.restore();
    }
  });

  // Regression, user report: on a slow connection the rows must not leave the glass
  // while the next step is read.
  it('keeps the rows on screen while a deeper read is slow', async () => {
    window.innerHeight = 844;
    const view = renderSessionsScreen({
      machines: [{ sessions: rows, holdsDeeperPages: true }],
    });
    try {
      await waitFor(() => expect(shown(view)).toHaveLength(15));
      await waitFor(() => expect(pageReads(view)).toHaveLength(1));

      fireEvent.click(view.getByRole('button', { name: 'Show more sessions' }));
      await waitFor(() => expect(pageReads(view).some((read) => read.includes('limit=30&'))).toBe(true));
      // Until the slow answer lands, the first step stays as it was.
      expect(shown(view)).toHaveLength(15);
      expect(shown(view)[0]).toBe('alpha 00');

      view.releasePages();
      await waitFor(() => expect(shown(view)).toHaveLength(30));
      expect(shown(view)[0]).toBe('alpha 00');
    } finally {
      view.releasePages();
      view.unmount();
      view.restore();
    }
  });
});

const onScreen = (height: number) => {
  window.innerHeight = height;
  return renderSessionsScreen({ machines: [{ sessions: rows }] });
};

const expectRows = async (height: number, count: number) => {
  const view = onScreen(height);
  try {
    await waitFor(() => expect(view.getByText('alpha 00')).toBeVisible());
    expect(shown(view)).toHaveLength(count);
  } finally {
    view.unmount();
    view.restore();
  }
};

// A fine pointer uses the desktop row height.
const onADesk = () => {
  const previous = window.matchMedia;
  window.matchMedia = ((query: string) => ({
    matches: query.includes('pointer: fine'),
    media: query,
    onchange: null,
    addListener: () => {},
    removeListener: () => {},
    addEventListener: () => {},
    removeEventListener: () => {},
    dispatchEvent: () => false,
  })) as never;
  return () => {
    window.matchMedia = previous;
  };
};

describe('project page size', () => {
  // Regression, session 482fd0f2-1bee-4203-a959-9f3cd2ae80a5: a short phone
  // window showed only three sessions per project.
  it.each([
    [390, 15],
    [568, 15],
    [844, 15],
    [1200, 18],
  ])('fits %i px of screen with %i project rows', async (height, count) => {
    await expectRows(height, count);
  });

  it('grows by the step the screen holds now when the screen changes shape', async () => {
    const view = onScreen(844);
    try {
      await waitFor(() => expect(view.getByText('alpha 00')).toBeVisible());
      fireEvent.click(view.getByRole('button', { name: 'Show more sessions' }));
      await waitFor(() => expect(shown(view)).toHaveLength(30));

      // The device is turned and the step grows: two steps are now 36 rows.
      window.innerHeight = 1200;
      fireEvent(window, new Event('resize'));
      await waitFor(() => expect(shown(view)).toHaveLength(36));
      expect(shown(view)[0]).toBe('alpha 00');
    } finally {
      view.unmount();
      view.restore();
    }
  });
});

// Regression, user report: two top insets left less room for rows on desktop.
describe('a desk cuts a page for the room it really has', () => {
  it('fills the window the single top inset leaves', async () => {
    const restoreDensity = onADesk();
    const view = onScreen(900);
    try {
      await waitFor(() => expect(view.getByText('alpha 00')).toBeVisible());
      // The wider sidebar exposes row metadata, while inline pages free their old band.
      // Its footer and next-project peek leave room for thirteen two-line rows.
      expect(shown(view)).toHaveLength(13);
    } finally {
      view.unmount();
      view.restore();
      restoreDensity();
    }
  });
});

it('measures the next page from the scrolling project list', async () => {
  const roots = new Map<Element, IntersectionObserverInit['root']>();
  vi.stubGlobal('IntersectionObserver', class {
    readonly options?: IntersectionObserverInit;
    constructor(_: IntersectionObserverCallback, options?: IntersectionObserverInit) { this.options = options; }
    observe(element: Element) { roots.set(element, this.options?.root); }
    disconnect() {}
    unobserve() {}
  });
  const view = renderSessionsScreen({ machines: [{ sessions: rows }] });
  try {
    const more = await view.findByRole('button', { name: 'Show more sessions' });
    expect(roots.get(more)).toBe(more.closest('.overflow-y-auto'));
  } finally {
    view.unmount();
    view.restore();
    vi.unstubAllGlobals();
  }
});
