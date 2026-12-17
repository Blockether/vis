// @vitest-environment jsdom
import { act, fireEvent, screen, waitFor } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';

import { renderApp, sessionArrived } from './app-harness';
import { listSession } from './screens/sessions-screen-harness';
import { drag, fireTouch } from './lib/pull-to-search.fixture';

let restore = () => {};
afterEach(() => {
  restore();
  restore = () => {};
});

const fleet = () => [
  {
    label: 'laptop',
    sessions: [
      listSession({
        id: 'one',
        title: 'Alpha one',
        root: '/Users/dev/alpha',
        modified_at: '2024-05-01T11:00:00Z',
      }),
    ],
  },
];

/** Past the middle of the transcript: a lift there leaves it, however slow the finger. */
const FAR = window.innerWidth / 2 + 20;

/** Carry a finger in from `x` by `distance`, and lift. */
const swipe = (element: Element, x: number, distance: number) =>
  act(() =>
    drag(element, { x, y: 300 }, [
      { x: x + distance / 2, y: 300 },
      { x: x + distance, y: 300 },
    ]),
  );

// On a phone the transcript is the whole screen, so the stroke that means "back"
// everywhere else on that phone — a finger in from the left edge — has to mean it
// here too, without reaching for the arrow at the top of the glass.
describe('swiping in from the edge of a transcript', () => {
  it('keeps the list as the destination when the parent arrives mid-swipe', async () => {
    window.location.hash = '#/s/child';
    const child = listSession({
      id: 'child', title: 'Child task',
      agent: { role: 'subagent', parent_id: 'lead', leader_id: 'lead' },
    });
    const view = renderApp({ machines: [{
      sessions: [listSession({ id: 'lead', title: 'Leader session' })],
      routes: { '/v1/sessions/child': child },
    }] });
    restore = view.restore;
    const fetch = globalThis.fetch;
    let resume!: () => void;
    const delay = new Promise<void>((resolve) => { resume = resolve; });
    globalThis.fetch = async (input, init) => {
      if (String(input).includes('/sessions/child')) await delay;
      return fetch(input, init);
    };
    const pane = await waitFor(() => {
      const top = view.baseElement.querySelector('main')?.lastElementChild;
      expect(top).toHaveClass('bg-ink');
      return top!;
    });
    await sessionArrived();
    act(() => {
      fireTouch(pane, 'touchstart', [{ x: 6, y: 300 }]);
      fireTouch(pane, 'touchmove', [{ x: FAR, y: 300 }]);
    });
    expect(screen.getByRole('region', { name: 'Sessions' })).toBeVisible();
    resume();
    await screen.findAllByTitle('Open the parent session');
    act(() => { fireTouch(pane, 'touchend', []); });
    await waitFor(() => expect(location.hash).toBe('#/'));
    view.unmount();
  });

  it('goes back to the session list', async () => {
    window.location.hash = '';
    const view = renderApp({ machines: fleet() });
    restore = view.restore;
    await screen.findByText('Alpha one');
    fireEvent.click(screen.getByText('Alpha one'));
    await screen.findByLabelText('Message Vis');
    await sessionArrived();
    const pane = (view.baseElement.querySelector('main') as HTMLElement)
      .lastElementChild as HTMLElement;

    swipe(pane, 6, FAR);

    await waitFor(() => expect(screen.queryByLabelText('Message Vis')).toBeNull());
    expect(screen.getByRole('region', { name: 'Sessions' })).toBeVisible();
    view.unmount();
  });

  it('keeps the session open for a drag that began inside the transcript', async () => {
    window.location.hash = '';
    const view = renderApp({ machines: fleet() });
    restore = view.restore;
    await screen.findByText('Alpha one');
    fireEvent.click(screen.getByText('Alpha one'));
    await screen.findByLabelText('Message Vis');
    const pane = (view.baseElement.querySelector('main') as HTMLElement)
      .lastElementChild as HTMLElement;

    swipe(pane, 200, FAR);

    expect(screen.getByLabelText('Message Vis')).toBeVisible();
    view.unmount();
  });

  // Regression, user report (paraphrased: after a swipe back from a session to the list, the
  // list flickers and reflows; seen on iOS). A session opened from the list is a history
  // entry, so leaving it is a pop, and WebKit delivers the pop a round trip after the call.
  // The stroke stood down at the lift, so until the pop arrived the app bar went away, the
  // list was laid out again and the transcript came back over it.
  it('keeps the list visible without an empty app bar during and after the swipe', async () => {
    window.location.hash = '';
    const view = renderApp({ machines: fleet() });
    // Hold the pop the way WebKit does: it lands only when this test lets it.
    const pop = history.back.bind(history);
    const back = vi.spyOn(history, 'back').mockImplementation(() => {});
    restore = () => {
      back.mockRestore();
      view.restore();
    };
    await screen.findByText('Alpha one');
    fireEvent.click(screen.getByText('Alpha one'));
    await screen.findByLabelText('Message Vis');
    await sessionArrived();
    const main = view.baseElement.querySelector('main') as HTMLElement;
    const list = main.firstElementChild as HTMLElement;
    const pane = main.lastElementChild as HTMLElement;

    swipe(pane, 6, FAR);
    await waitFor(() => expect(back).toHaveBeenCalledTimes(1));
    // Frames go by before the pop.
    await act(() => new Promise((done) => setTimeout(done, 50)));

    expect(view.baseElement.querySelector('[data-app-header]')).toBeNull();
    expect(list.getAttribute('aria-hidden')).toBeNull();
    expect(pane.style.transform).toBe(`translateX(${window.innerWidth}px)`);

    act(() => pop());

    await waitFor(() => expect(screen.queryByLabelText('Message Vis')).toBeNull());
    expect(view.baseElement.querySelector('[data-app-header]')).toBeNull();
    await waitFor(() => expect(list.style.transform).toBe(''));
    view.unmount();
  });
});
