// @vitest-environment jsdom
import { act, fireEvent, screen, waitFor } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';

import { renderApp, sessionArrived } from './app-harness';
import { listSession } from './screens/sessions-screen-harness';
import { drag } from './lib/pull-to-search.fixture';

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
        modified_at: Date.parse('2024-05-01T11:00:00Z'),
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

describe('phone session navigation', () => {
  it('ignores a swipe from the edge and keeps the history arrows visible', async () => {
    window.location.hash = '';
    const view = renderApp({ machines: fleet() });
    restore = view.restore;
    fireEvent.click(await screen.findByText('Alpha one'));
    await screen.findByLabelText('Message Vis');
    await sessionArrived();
    const pane = view.baseElement.querySelector('main')!.lastElementChild!;
    swipe(pane, 6, FAR);
    expect(screen.queryByRole('region', { name: 'Sessions' })).toBeNull();
    expect(screen.getByRole('button', { name: 'Previous session' })).toBeDisabled();
    expect(screen.getByRole('button', { name: 'Next session' })).toBeDisabled();
    view.unmount();
  });

  // WebKit throws after 100 address changes in 10 s, and the error page replaced the app.
  it('opens a session when the browser refuses the new address', async () => {
    window.location.hash = '';
    const view = renderApp({ machines: fleet() });
    const push = vi.spyOn(history, 'pushState').mockImplementation(() => { throw new DOMException('', 'SecurityError'); });
    restore = () => {
      push.mockRestore();
      view.restore();
    };
    fireEvent.click(await screen.findByText('Alpha one'));
    expect(await screen.findByLabelText('Message Vis')).toBeVisible();
    expect(push).toHaveBeenCalled();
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

  it('keeps the session visible until the browser delivers the list pop', async () => {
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
    fireEvent.click(screen.getByRole('button', { name: 'Back to sessions' }));
    await waitFor(() => expect(back).toHaveBeenCalledTimes(1));
    // Frames go by before the pop.
    await act(() => new Promise((done) => setTimeout(done, 50)));

    expect(view.baseElement.querySelector('[data-app-header]')).toBeNull();
    expect(screen.getByLabelText('Message Vis')).toBeVisible();

    act(() => pop());

    await waitFor(() => expect(screen.queryByLabelText('Message Vis')).toBeNull());
    expect(view.baseElement.querySelector('[data-app-header]')).toBeNull();
    expect(screen.getByRole('region', { name: 'Sessions' })).toBeVisible();
    view.unmount();
  });
});
