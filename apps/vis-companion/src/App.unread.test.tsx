// @vitest-environment jsdom
import { fireEvent, screen, waitFor } from '@testing-library/react';
import { afterEach, describe, expect, it } from 'vitest';

import { renderApp } from './app-harness';
import { listSession, renderSessionsScreen } from '@/scenes/Sessions/sessions-screen-harness';

let restore = () => {};
afterEach(() => {
  restore();
  restore = () => {};
});

// Regression, user report: on a phone, quickly opening a NEW session and returning
// to the list left NEW in place. The session detail request can take longer than the
// visit, but the gateway already knows the settled answers behind the list badge.
describe('reading a session on a phone', () => {
  it('retires NEW even when the reader leaves before session detail loads', async () => {
    window.location.hash = '';
    const row = listSession({
      id: 'unread',
      title: 'Unread session',
      turn_count: 3,
      answer_count: 3,
      is_unread: true,
      unread_answers: 2,
    });
    let seenAnswers = 1;
    const marks: (number | undefined)[] = [];
    const view = renderApp({ machines: [{
      sessions: [row],
      routes: {
        session: ({ init }) => new Promise((_resolve, reject) => {
          init?.signal?.addEventListener('abort', () => reject(new DOMException('Aborted', 'AbortError')), { once: true });
        }),
        markRead: ({ body }) => {
          const { seen_answers } = body as { seen_answers?: number };
          marks.push(seen_answers);
          seenAnswers = Math.max(seenAnswers, seen_answers ?? 3);
          row.is_unread = seenAnswers < 3;
          row.unread_answers = 3 - seenAnswers;
          return { seen_answers: seenAnswers, is_unread: row.is_unread };
        },
      },
    }] });
    restore = () => {
      view.unmount();
      view.restore();
    };

    expect(await screen.findByText('NEW ×2')).toBeInTheDocument();
    fireEvent.click(screen.getByText('Unread session'));
    const back = await screen.findByRole('button', { name: 'Back to sessions' });
    await waitFor(() => expect(marks.length).toBeGreaterThan(0));
    fireEvent.click(back);
    await waitFor(() =>
      expect(screen.queryByRole('button', { name: 'Back to sessions' })).not.toBeInTheDocument(),
    );
    expect(marks).toContain(undefined);
    expect(row.is_unread).toBe(false);
    expect(screen.getByRole('region', { name: 'Sessions' })).toHaveTextContent('Unread session');
    await waitFor(() =>
      expect(screen.queryByText(/^NEW(?: ×\d+)?$/)).not.toBeInTheDocument(),
    );
  });
});

// A read changes only the gateway's unread fields, not the session's title or
// transcript time. The visible row must adopt that otherwise unchanged list answer.
it('updates a row whose only change is its read position', async () => {
  const row = listSession({ answer_count: 3, is_unread: true, unread_answers: 2 });
  const view = renderSessionsScreen({ machines: [{ sessions: [row] }] });
  restore = () => {
    view.unmount();
    view.restore();
  };
  expect(await screen.findByText('NEW ×2')).toBeInTheDocument();

  view.setVisible(false);
  view.setRows(0, [{ ...row, is_unread: false, unread_answers: 0 }]);
  view.setVisible(true);
  await waitFor(() => expect(screen.queryByText('NEW ×2')).not.toBeInTheDocument());
});
