// @vitest-environment jsdom
import { act, fireEvent, waitFor } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';

import { GatewayClient } from '../lib/gateway';
import { listSession, renderSessionsScreen } from './sessions-screen-harness';

const at = (rank: number) => new Date(Date.UTC(2024, 4, 1, 10, 0, rank)).toISOString();

// One project deeper than any screen: forty sessions, and an 844px phone holds fifteen
// of them, so the project is three pages long.
const rows = Array.from({ length: 40 }, (_, index) =>
  listSession({
    id: `s${index}`,
    title: `alpha ${String(index).padStart(2, '0')}`,
    workspace: { root: '/Users/dev/alpha' },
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
// page is the gateway's own window now (`GatewayClient.listProjectPage`), asked for at
// the size this screen measured, so the header's count and the pager's arithmetic are
// one number and no page needs the fleet downloaded first.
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
          workspace: { root: '/Users/dev/alpha' },
          modified_at: at(200 - index),
        }),
      ),
      listSession({ id: 'beta', title: 'Beta session', workspace: { root: '/Users/dev/beta' } }),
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

  // A FOLDED PROJECT PAINTS NO LIST, so it offers no way to page one: the steps stand over
  // the set they move (`SetHeader`) and leave the screen with it. The PLACE is kept — the
  // project reopens on the page the reader left, and folding asks the gateway for nothing.
  it('takes the pager away with the set it moves, and reopens on the same page', async () => {
    window.innerHeight = 844;
    const view = renderSessionsScreen({ machines: [{ sessions: rows }] });
    try {
      await waitFor(() => expect(shown(view)).toHaveLength(15));
      await settle();
      fireEvent.click(view.getByLabelText('Next page'));
      await waitFor(() => expect(shown(view)[0]).toBe('alpha 15'));
      await settle();
      const reads = pageReads(view).length;

      fireEvent.click(view.getByLabelText('Collapse alpha'));
      expect(view.queryByRole('navigation', { name: 'Pages of alpha sessions' })).toBeNull();
      expect(view.queryByRole('textbox', { name: 'Current page' })).toBeNull();
      await settle();
      expect(shown(view)).toHaveLength(0);
      expect(pageReads(view)).toHaveLength(reads);

      fireEvent.click(view.getByLabelText('Expand alpha'));
      await waitFor(() => expect(shown(view)[0]).toBe('alpha 15'));
      const current = view.getByRole('textbox', { name: 'Current page' });
      expect(current).toHaveValue('2');
      expect(current).toBeEnabled();
      fireEvent.click(view.getByRole('button', { name: 'Next page' }));
      await waitFor(() => expect(current).toHaveValue('3'));
    } finally {
      view.unmount();
      view.restore();
    }
  });

  it('shows no pager for a project restored in its folded state', async () => {
    window.innerHeight = 844;
    let releaseLookAhead!: () => void;
    let lookAheadSignal: AbortSignal | undefined;
    const heldLookAhead = new Promise<void>((resolve) => { releaseLookAhead = resolve; });
    const readPage = GatewayClient.prototype.listProjectPage;
    // A canceled look-ahead can resume after the next screen installs its gateway.
    const pageRead = vi.spyOn(GatewayClient.prototype, 'listProjectPage').mockImplementation(
      async function (this: GatewayClient, ...args) {
        if (args[2]) {
          lookAheadSignal = args[4];
          await heldLookAhead;
        }
        return readPage.apply(this, args);
      },
    );
    try {
      const first = renderSessionsScreen({ machines: [{ sessions: rows }] });
      const conns = first.conns;
      try {
        await waitFor(() => expect(shown(first)).toHaveLength(15));
        await waitFor(() => expect(lookAheadSignal?.aborted).toBe(false));
        fireEvent.click(first.getByLabelText('Collapse alpha'));
        expect(lookAheadSignal!.aborted).toBe(true);
      } finally {
        first.unmount();
        first.restore();
      }
      const again = renderSessionsScreen({ machines: [{ sessions: rows }], at: conns });
      try {
        await act(async () => { releaseLookAhead(); });
        await again.findByLabelText('Expand alpha');
        expect(again.queryByRole('navigation', { name: 'Pages of alpha sessions' })).toBeNull();
        expect(again.queryByRole('textbox', { name: 'Current page' })).toBeNull();
        expect(shown(again)).toHaveLength(0);
        expect(pageReads(again)).toHaveLength(0);
      } finally {
        again.unmount();
        again.restore();
      }
    } finally {
      releaseLookAhead();
      pageRead.mockRestore();
    }
  });

  it('asks once for the page on screen, and reads the pages after it ahead', async () => {
    window.innerHeight = 844;
    const view = renderSessionsScreen({ machines: [{ sessions: rows }] });
    try {
      await waitFor(() => expect(shown(view)).toHaveLength(15));
      await settle();

      // The page on screen is ONE read, cut where the screen was measured — not a
      // slice of a fleet this device had to download first. Behind it, and only
      // behind it, the next two pages are warmed: what that buys is their cursors
      // and a validator each, so a page turn is a paint instead of a wait.
      const first = pageReads(view);
      expect(first).toHaveLength(3);
      // The shelves ride along with the window: a project's filed sessions are answered
      // complete beside it, so a group is never cut by the pager (BLO-167). Live groups are
      // never paged either: the read names no band window, so every live shelf comes back,
      // each one as deep as a band paints it.
      expect(first[0]).toBe(
        '/v1/sessions?order=recent&root=/Users/dev/alpha&limit=15&grouped=aside&shelf_limit=60',
      );
      expect(first.slice(1).every((read) => read.includes('&after='))).toBe(true);
      expect(first.every((read) => read.includes('limit=15'))).toBe(true);
      expect(shown(view)[0]).toBe('alpha 00');
      expect(view.getAllByText('40 sessions').length).toBeGreaterThan(0);
      expect(view.getByRole('textbox', { name: 'Current page' })).toHaveValue('1');

      // THE TURN COSTS NO ROUND TRIP: the page the reader steps onto is already
      // held, so it paints in the frame of the tap. It used to stand on the page
      // before it until the gateway answered.
      fireEvent.click(view.getByLabelText('Next page'));
      expect(shown(view)[0]).toBe('alpha 15');
      expect(view.getByRole('textbox', { name: 'Current page' })).toHaveValue('2');
      await settle();

      // The last page, tapped from page two, paints the ten rows the header's
      // forty leaves, with no second paint under the thumb.
      fireEvent.click(view.getByLabelText('Next page'));
      await waitFor(() => expect(shown(view)).toHaveLength(10));
      await settle();
      expect(shown(view)).toEqual([
        'alpha 30',
        'alpha 31',
        'alpha 32',
        'alpha 33',
        'alpha 34',
        'alpha 35',
        'alpha 36',
        'alpha 37',
        'alpha 38',
        'alpha 39',
      ]);
      expect(view.getByText('Page 3 of 3')).toHaveAttribute('aria-live', 'polite');
      expect(view.getByLabelText('Next page')).toBeDisabled();
      // Later pages refresh the grouped sidecar with one loose row, never the whole machine.
      const sidecar = '/v1/sessions?order=recent&root=/Users/dev/alpha&limit=1&grouped=aside&shelf_limit=60';
      expect(pageReads(view).filter((read) => !read.includes('limit=15'))).toEqual([sidecar]);
    } finally {
      view.unmount();
      view.restore();
    }
  });

  // Regression, user report: on a slow connection the pager moved to the next
  // number while the rows still belonged to the previous page, making page turns
  // look ignored and sessions appear under the wrong page.
  it.each(['step', 'jump'])(
    'keeps a slow page %s attached to the rows the pager names',
    async (action) => {
      window.innerHeight = 844;
      const view = renderSessionsScreen({
        machines: [{ sessions: rows, holdsDeeperPages: true }],
      });
      try {
        await waitFor(() => expect(shown(view)).toHaveLength(15));
        expect(shown(view)[0]).toBe('alpha 00');
        await waitFor(() => expect(pageReads(view)).toHaveLength(2));

        if (action === 'step') fireEvent.click(view.getByLabelText('Next page'));
        else {
          const current = view.getByRole('textbox', { name: 'Current page' });
          current.focus();
          fireEvent.change(current, { target: { value: '2' } });
          fireEvent.keyDown(current, { key: 'Enter' });
        }

        // Until the slow answer lands, both halves keep saying page one. It used to
        // announce page two over page one's rows for the whole network round trip.
        expect(shown(view)[0]).toBe('alpha 00');
        expect(view.getByRole('textbox', { name: 'Current page' })).toHaveValue('1');
        expect(view.getByText('Page 1 of 3')).toHaveAttribute('aria-live', 'polite');
        expect(view.queryByText('Page 2 of 3')).not.toBeInTheDocument();

        view.releasePages();
        await waitFor(() => expect(shown(view)[0]).toBe('alpha 15'));
        expect(view.getByRole('textbox', { name: 'Current page' })).toHaveValue('2');
        expect(view.getByText('Page 2 of 3')).toHaveAttribute('aria-live', 'polite');
      } finally {
        view.releasePages();
        view.unmount();
        view.restore();
      }
    },
  );

  it('jumps directly to a typed page without visiting the pages between', async () => {
    window.innerHeight = 844;
    const view = renderSessionsScreen({ machines: [{ sessions: rows }] });
    try {
      await waitFor(() => expect(shown(view)).toHaveLength(15));
      await settle();
      const current = view.getByRole('textbox', { name: 'Current page' });
      current.focus();
      fireEvent.change(current, { target: { value: '3' } });
      expect(shown(view)[0]).toBe('alpha 00');
      fireEvent.keyDown(current, { key: 'Enter' });
      expect(shown(view)[0]).toBe('alpha 30');
      expect(shown(view)).toHaveLength(10);
      expect(current).toHaveValue('3');
      expect(view.getByText('Page 3 of 3')).toHaveAttribute('aria-live', 'polite');
      expect(view.getByLabelText('Next page')).toBeDisabled();
    } finally {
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

  it('keeps the row the reader is on when the screen changes shape', async () => {
    const view = onScreen(844);
    try {
      await waitFor(() => expect(view.getByText('alpha 00')).toBeVisible());
      fireEvent.click(view.getByLabelText('Next page'));
      await waitFor(() => expect(view.getByText('alpha 15')).toBeVisible());
      fireEvent.click(view.getByLabelText('Next page'));
      // Page 3 of 3 at fifteen rows a page: the reader is holding `alpha 30`.
      await waitFor(() => expect(view.getByText('alpha 30')).toBeVisible());

      // The device is turned, and the step under the pager grows. A page NUMBER
      // kept across that would name a different stretch, so the row index is kept.
      window.innerHeight = 1200;
      fireEvent(window, new Event('resize'));
      await waitFor(() => expect(shown(view)).toHaveLength(18));
      expect(view.getByText('alpha 30')).toBeVisible();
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
