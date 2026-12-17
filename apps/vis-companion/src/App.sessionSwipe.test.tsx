// @vitest-environment jsdom
import { act, fireEvent, screen, waitFor } from '@testing-library/react';
import { expect, it, vi } from 'vitest';
import { renderApp, sessionArrived } from './app-harness';
import { drag } from './lib/pull-to-search.fixture';
import { listSession } from './screens/sessions-screen-harness';

vi.mock('./lib/host', async (original) => ({
  ...await original<typeof import('./lib/host')>(),
  shellHost: () => 'native',
}));

it('pages through Search recents from the title without adding history or losing the draft', async () => {
  window.location.hash = '';
  const view = renderApp({ machines: [{ sessions: [
    listSession({ id: 'old', title: 'Older', modified_at: '2026-01-01T00:00:00Z' }),
    listSession({ id: 'new', title: 'Newer', modified_at: '2026-01-02T00:00:00Z' }),
  ] }] });
  const swipe = (dx: number) => act(() => drag(document.querySelector('[data-session-header] h1')!,
    { x: 180, y: 40 }, [{ x: 180 + dx, y: 40 }]));
  try {
    fireEvent.click(await screen.findByText('Newer'));
    const composer = await screen.findByLabelText('Message Vis');
    await sessionArrived();
    fireEvent.input(composer, { target: { value: 'keep this' } });
    const entries = history.length;
    const title = document.querySelector('[data-session-header] h1')!;
    const from = { x: 180, y: 40 };
    act(() => {
      drag(title, from, [{ x: 165, y: 40 }]);
      drag(title, from, [{ x: 90, y: 140 }]);
      drag(title, from, [{ x: 90, y: 40 }], 'cancel');
      drag(title, from, [{ x: 90, y: 40 }, from]);
      drag(title, { x: 12, y: 40 }, [{ x: -80, y: 40 }]);
      drag(composer, from, [{ x: 90, y: 40 }]);
    });
    expect(location.hash).toContain('new');
    swipe(100);
    expect(location.hash).toContain('new');
    swipe(-100);
    await waitFor(() => expect(location.hash).toContain('old'));
    expect((await screen.findByLabelText('Message Vis') as HTMLTextAreaElement).value).toBe('');
    swipe(100);
    await waitFor(() => expect(location.hash).toContain('new'));
    expect((await screen.findByLabelText('Message Vis') as HTMLTextAreaElement).value).toBe('keep this');
    expect(history.length).toBe(entries);

    // The pane can sit to the right of the viewport edge. Its own edge still
    // belongs to Back, even when the finger lands on a swipeable title.
    const pane = document.querySelector('main')!.lastElementChild!;
    vi.spyOn(pane, 'getBoundingClientRect').mockReturnValue(new DOMRect(40, 0, 360, 800));
    const heading = document.querySelector('[data-session-header] h1')!;
    act(() => {
      drag(heading, { x: 52, y: 40 }, [{ x: -40, y: 40 }]);
      drag(heading, { x: 390, y: 40 }, [{ x: 290, y: 40 }]);
    });
    expect(location.hash).toContain('new');
  } finally {
    view.restore();
  }
});
