// @vitest-environment jsdom
import { describe, expect, it, vi } from 'vitest';
import { act, fireEvent, screen, waitFor } from '@testing-library/react';

import { renderApp } from '../app-harness';
import { listSession, renderSessionsScreen } from './sessions-screen-harness';
import { draftMessageKey, flushDraftMessages, writeDraftMessage } from '../lib/draft-messages';
import { GatewayClient } from '../lib/gateway';

const settle = (ms = 0) => new Promise((done) => setTimeout(done, ms));

/** A read of the fleet's own list — not a search, not one session. */
// A project's page is a read of ITS own (`GatewayClient.listProjectPage`); the
// FLEET read this screen owns is the one asked without a `root=`.
const isListRead = (request: { method: string; path: string }) =>
  request.method === 'GET' &&
  (request.path === '/v1/sessions' ||
    (request.path.startsWith('/v1/sessions?') && !request.path.includes('root=')));

const fleet = () => [
  {
    label: 'laptop',
    sessions: [
      listSession({ id: 's1', title: 'A session' }),
      listSession({ id: 's2', title: 'Another session' }),
    ],
  },
];

// Regression, reported from a phone ("writing in the input of the companion app
// hangs for a second or two, and it happens many times"): the sessions list stays
// MOUNTED behind an open transcript so its rows, scope and scroll position survive
// the trip — and it went on polling the whole fleet every ten seconds while nobody
// could see it. Every answer re-ran the fleet-wide filter and sort and re-rendered
// every project group, on the same main thread as the composer being typed in.
// It still may not POLL there — repetition is what the report was about — but a list
// with no rows at all takes ONE read wherever the reader is, so a relaunch straight into
// a session is not a skeleton the moment they leave it (`SessionsScreen.poll.test.tsx`).
describe('a sessions list that is not on the glass', () => {
  it('reads the fleet once, and not again until it is shown', async () => {
    const view = renderSessionsScreen({ isVisible: false, machines: fleet() });
    await settle(60);

    // ONE read: the warm-up that gives this list rows to arrive on. The poll is what
    // may not run off the glass, and it is pinned in `SessionsScreen.poll.test.tsx`.
    expect(view.requests.filter(isListRead)).toHaveLength(1);

    view.setVisible(true);
    await waitFor(() => expect(view.requests.filter(isListRead).length).toBeGreaterThan(1));
    // Shown means CURRENT: the load is the first thing coming back does.
    expect(await screen.findByText('A session')).toBeVisible();
    view.unmount();
    view.restore();
  });

  it('updates visible drafts and catches up once after hidden draft changes', async () => {
    const view = renderSessionsScreen({
      machines: [{ label: 'laptop', sessions: [listSession({ id: 's1', title: '' })] }],
    });
    const key = draftMessageKey(view.conns[0].url, 's1');
    const save = async (text: string) => {
      await act(async () => {
        writeDraftMessage(key, { text });
        await flushDraftMessages();
      });
    };
    try {
      await screen.findByText('Untitled session');
      await save('Visible draft');
      expect(await screen.findByText('Visible draft')).toBeVisible();

      view.setVisible(false);
      const before = view.requests.filter(isListRead).length;
      await save('Changed while hidden');
      // An unrelated shell render can read the latest snapshot even while unsubscribed.
      view.setVisible(false);
      await settle();
      expect(view.requests.filter(isListRead)).toHaveLength(before);

      view.setVisible(true);
      expect(await screen.findByText('Changed while hidden')).toBeVisible();
      await waitFor(() => expect(view.requests.filter(isListRead)).toHaveLength(before + 1));
      await save('Visible again');
      expect(await screen.findByText('Visible again')).toBeVisible();
    } finally {
      view.unmount();
      view.restore();
    }
  });

  it.each([false, true])(
    'adopts hidden draft changes without changing recency (initially dirty: %s)',
    async (initiallyDirty) => {
      const view = renderSessionsScreen({ machines: fleet() });
      const key = draftMessageKey(view.conns[0].url, 's2');
      const order = () =>
        [...document.querySelectorAll('[data-session-id]')].map((row) =>
          row.getAttribute('data-session-id'),
        );
      const save = async (text: string) => {
        await act(async () => {
          writeDraftMessage(key, { text });
          await flushDraftMessages();
        });
      };
      try {
        await waitFor(() => expect(order()).toEqual(['s1', 's2']));
        if (initiallyDirty) {
          await save('Unsent words');
          await waitFor(() => expect(order()).toEqual(['s1', 's2']));
        }
        view.setVisible(false);
        const before = view.requests.filter(isListRead).length;
        await save(initiallyDirty ? '' : 'Unsent words');
        // A hidden shell render must not consume the pending draft change.
        view.setVisible(false);
        await settle();
        expect(view.requests.filter(isListRead)).toHaveLength(before);

        view.setVisible(true);
        await waitFor(() => expect(order()).toEqual(['s1', 's2']));
        expect(view.requests.filter(isListRead)).toHaveLength(before + 1);
      } finally {
        view.unmount();
        view.restore();
      }
    },
  );

  // Regression: a message sent from an open session moved its row only after the reader
  // went back, so the list changed in front of them. The accepted message now reads the
  // new order behind the open session, once, and the list is in place before it shows.
  it('takes the order of a sent message before it is shown again', async () => {
    const newer = listSession({ id: 's1', title: 'Newer session', modified_at: '2026-01-02T00:00:00Z' });
    const older = listSession({ id: 's2', title: 'Older session', modified_at: '2026-01-01T00:00:00Z' });
    const view = renderSessionsScreen({
      machines: [
        {
          label: 'laptop',
          sessions: [newer, older],
          routes: { '/v1/sessions/s2/turns': { turn_id: 'turn-1', status: 'running' } },
        },
      ],
    });
    const order = () =>
      [...document.querySelectorAll('[data-session-id]')].map((row) =>
        row.getAttribute('data-session-id'),
      );
    try {
      await waitFor(() => expect(order()).toEqual(['s1', 's2']));
      view.setVisible(false);
      await settle(60);
      const before = view.requests.filter(isListRead).length;
      // The gateway ranks the session by the message as soon as it accepts it.
      view.setRows(0, [{ ...older, modified_at: '2026-01-03T00:00:00Z' }, newer]);
      await act(async () => {
        await new GatewayClient(view.conns[0]).submitTurn('s2', 'Next step');
      });
      await waitFor(() => expect(order()).toEqual(['s2', 's1']));
      // One read for the message, and no poll behind the open session.
      await settle(60);
      expect(view.requests.filter(isListRead)).toHaveLength(before + 1);
    } finally {
      view.unmount();
      view.restore();
    }
  });
  it('is reloaded by the shell on the way back out of a session', async () => {
    const matchMedia = window.matchMedia.bind(window);
    const media = vi.spyOn(window, 'matchMedia').mockImplementation((query) => ({
      ...matchMedia(query),
      matches: query === '(prefers-reduced-motion: reduce)',
    }));
    const view = renderApp({ machines: fleet() });
    const inner = globalThis.fetch;
    let listReads = 0;
    globalThis.fetch = ((input: RequestInfo | URL, init?: RequestInit) => {
      const href =
        typeof input === 'string' ? input : input instanceof URL ? input.href : input.url;
      const asked = new URL(href);
      if (
        (init?.method ?? 'GET') === 'GET' &&
        asked.pathname === '/v1/sessions' &&
        !asked.searchParams.has('root')
      )
        listReads += 1;
      return inner(input, init);
    }) as typeof fetch;

    try {
      fireEvent.click(await screen.findByText('A session'));
      await screen.findByLabelText('Message Vis');
      await settle(60);
      const whileReading = listReads;

      fireEvent.click(screen.getByRole('button', { name: 'Back to sessions' }));

      await waitFor(() => expect(listReads).toBeGreaterThan(whileReading));
    } finally {
      view.unmount();
      view.restore();
      media.mockRestore();
    }
  });
});
