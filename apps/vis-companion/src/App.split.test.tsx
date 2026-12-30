// @vitest-environment jsdom
import { fireEvent, screen, waitFor, within } from '@testing-library/react';
import { afterEach, describe, expect, it } from 'vitest';

import { renderApp } from './app-harness';
import { listSession } from '@/scenes/Sessions/sessions-screen-harness';
import { sessionAgent } from './test-wire';

let restore = () => {};
afterEach(() => {
  restore();
  restore = () => {};
});

// `DESK_RAIL` as `fit-rows.ts` spells it — a wide window under a fine pointer.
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

// Regression, user report (desktop review: the list was a 1400px table with a second
// fleet index beside it, and opening a session replaced the whole window with the
// transcript): a desk is a SPLIT — the list stands in a sidebar, the conversation
// fills the rest, and nothing navigates away from the list to read one.
describe('a desk keeps the list beside the conversation', () => {
  it('keeps the app name row in place under search so the list never moves', async () => {
    const restoreDensity = onADesk();
    const view = renderApp({ machines: fleet() });
    restore = () => {
      view.restore();
      restoreDensity();
    };
    await screen.findByText('Alpha one');
    const trigger = screen.getByRole('button', { name: 'Search sessions' });
    const heading = document.querySelector('[data-app-name]')!;
    const band = trigger.closest('[data-window-band]');
    expect(band).toBeInTheDocument();
    fireEvent.click(trigger);
    const dialog = await screen.findByRole('dialog', { name: 'Search sessions' });
    expect(heading).toBeInTheDocument();
    expect(heading.closest('[inert]')).toBeInTheDocument();
    expect(band!.closest('[inert]')).toBeInTheDocument();
    fireEvent.keyDown(dialog, { key: 'Escape' });
    expect(screen.getByRole('button', { name: 'Search sessions' })).toBe(trigger);
    expect(heading.closest('[inert]')).toBeNull();
    fireEvent.click(trigger);
    fireEvent.click(screen.getByRole('button', { name: 'Close search' }));
    expect(screen.queryByRole('dialog', { name: 'Search sessions' })).toBeNull();
    view.unmount();
  });

  it('opens a session beside the list, with no way back because nothing was left', async () => {
    const restoreDensity = onADesk();
    const view = renderApp({ machines: fleet() });
    restore = () => {
      view.restore();
      restoreDensity();
    };
    await screen.findByText('Alpha one');
    fireEvent.click(screen.getByText('Alpha one'));
    await screen.findByLabelText('Message Vis');

    // The list did not leave; the empty pane did.
    expect(screen.getByRole('region', { name: 'Sessions' })).toBeVisible();
    expect(screen.queryByRole('region', { name: 'No session open' })).toBeNull();
    expect(screen.queryByRole('button', { name: 'Back to sessions' })).toBeNull();
    // The shell's bar is still over both columns.
    expect(screen.getByRole('button', { name: 'Open preferences' })).toBeVisible();
    view.unmount();
  });

  it('walks subagent visits with ← and the history arrows', async () => {
    const restoreDensity = onADesk();
    const lead = listSession({ id: 'lead', title: 'Leader session' });
    const child = listSession({
      id: 'child',
      title: 'Child task',
      agent: sessionAgent({ role: 'subagent', parent_id: 'lead', leader_id: 'lead' }),
    });
    window.location.hash = '#/s/child';
    const view = renderApp({
      machines: [{
        sessions: [lead],
        routes: {
          session: ({ params }) => ({ ...(params.sid === 'lead' ? lead : child), queued_turns: [] }),
        },
      }],
    });
    restore = () => { view.restore(); restoreDensity(); };
    await screen.findByRole('heading', { name: 'Child task' });
    fireEvent.keyDown(document.body, { key: 'ArrowLeft' });
    await waitFor(() => expect(window.location.hash).toContain('#/s/lead'));
    fireEvent.click(screen.getByRole('button', { name: 'Previous session' }));
    await waitFor(() => expect(window.location.hash).toContain('#/s/child'));
    await screen.findByRole('heading', { name: 'Child task' });
    fireEvent.click(screen.getByRole('button', { name: 'Next session' }));
    await waitFor(() => expect(window.location.hash).toContain('#/s/lead'));
    view.unmount();
  });

  it('walks session visits in both directions and drops forward visits after a new choice', async () => {
    const restoreDensity = onADesk();
    window.location.hash = '';
    const machines = fleet();
    machines[0].sessions.push(listSession({ id: 'two', title: 'Alpha two', root: '/Users/dev/alpha' }));
    const view = renderApp({ machines });
    restore = () => { view.restore(); restoreDensity(); };
    const list = within(await screen.findByRole('region', { name: 'Sessions' }));
    fireEvent.click(await list.findByText('Alpha one'));
    const back = () => screen.getByRole('button', { name: 'Previous session' });
    const forward = () => screen.getByRole('button', { name: 'Next session' });
    expect(back()).toBeDisabled();
    for (const arrow of [back(), forward()]) expect(arrow).toHaveClass('disabled:[&_svg]:opacity-(--disabled-muted-opacity)');
    fireEvent.click(list.getByText('Alpha two'));
    expect(forward()).toBeDisabled();
    fireEvent.click(back());
    await waitFor(() => expect(window.location.hash).toContain('#/s/one'));
    expect(back()).toBeDisabled();
    fireEvent.click(forward());
    await waitFor(() => expect(window.location.hash).toContain('#/s/two'));
    fireEvent.click(back());
    expect(forward()).toBeEnabled();
    fireEvent.click(list.getByText('Alpha two'));
    expect(forward()).toBeDisabled();
    view.unmount();
  });

  // Regression, user report (paraphrased: there is no button to hide the sidebar):
  // the split had no way out, so a wide transcript was never readable wide.
  it('puts the sidebar away from the bar, hands the screen to what is open, and brings it back', async () => {
    const restoreDensity = onADesk();
    // The test above left its session in the route; this one starts with none open.
    window.location.hash = '';
    localStorage.setItem('vis.sidebar', 'hidden');
    const view = renderApp({ machines: fleet() });
    restore = () => {
      view.restore();
      restoreDensity();
    };
    const toggle = await screen.findByRole('button', { name: 'Show the session list' });
    await screen.findByText('Alpha one');
    const empty = within(screen.getByRole('region', { name: 'No session open' }));
    expect(empty.getByRole('heading', { name: 'Chat' }).closest('header')).toContainElement(toggle);
    expect(screen.queryByRole('button', { name: 'Previous session' })).toBeNull();
    expect(screen.queryByRole('button', { name: 'Next session' })).toBeNull();
    expect(screen.queryByRole('button', { name: 'Search sessions' })).toBeNull();
    expect(screen.queryByRole('button', { name: 'Open preferences' })).toBeNull();
    // With nothing open, putting the list away leaves the empty pane and the
    // bar's explicit way back; it never relabels a list that is still visible.
    expect(screen.getByRole('region', { name: 'No session open' })).toBeVisible();
    expect(screen.getByRole('button', { name: 'Show the session list' })).toBeVisible();
    expect(localStorage.getItem('vis.sidebar')).toBe('hidden');

    fireEvent.click(screen.getByRole('button', { name: 'Show the session list' }));
    // User report: the sidebar toggle belongs to the session view only.
    expect(screen.queryByRole('button', { name: 'Hide the session list' })).toBeNull();
    fireEvent.click(screen.getByText('Alpha one'));
    await screen.findByLabelText('Message Vis');

    // With the sidebar up, the toggle and the arrows stand in the session band.
    const hide = screen.getByRole('button', { name: 'Hide the session list' });
    expect(hide.closest('[data-session-header]')).not.toBeNull();
    // User report: the band has the same inset on the left and on the right.
    const panel = screen.getByRole('button', { name: 'Right sidebar' });
    // User report: icons, text and the frame of the message box stand on one line, `--layout-edge`.
    expect(panel.parentElement).toHaveClass('edge-end');
    expect(hide.parentElement).toHaveClass('edge-start');
    const composer = screen.getByLabelText('Message Vis').closest('footer');
    expect(composer).toHaveClass('sm:edge-start', 'sm:edge-end');
    const usage = screen.getByRole('button', { name: 'Usage' }).closest('footer');
    expect(usage).toHaveClass('edge-start', 'edge-end');
    // User report: the app name stands on the top line, left of the search.
    expect(screen.getByRole('button', { name: 'Vis menu' }).closest('[data-window-band]'))
      .toContainElement(screen.getByRole('button', { name: 'Search sessions' }));
    expect(screen.getByRole('button', { name: 'Vis menu' })).toBeVisible();
    for (const name of ['Previous session', 'Next session']) {
      expect(screen.getByRole('button', { name }).closest('[data-session-header]')).not.toBeNull();
    }
    fireEvent.click(hide);
    expect(screen.queryByRole('button', { name: 'Back to sessions' })).toBeNull();
    // With it away, the pencil joins them there.
    const show = screen.getByRole('button', { name: 'Show the session list' });
    const band = show.closest('[data-session-header]') as HTMLElement;
    expect(band).not.toBeNull();
    expect(within(band).getByRole('button', { name: 'New session' })).toBeEnabled();
    fireEvent.click(show);
    expect(screen.getByRole('region', { name: 'Sessions' })).toBeVisible();
    expect(screen.getByRole('button', { name: 'Hide the session list' })).toBeVisible();
    view.unmount();
  });

  // User request: the sidebar has one width; the person cannot make it narrower or wider.
  it('gives the sidebar one width that no drag or stored width changes', async () => {
    const restoreDensity = onADesk();
    window.location.hash = '';
    localStorage.setItem('vis.sidebar.chosen-width', '260');
    const view = renderApp({ machines: fleet() });
    restore = () => {
      view.restore();
      restoreDensity();
      localStorage.removeItem('vis.sidebar.chosen-width');
    };
    await screen.findByText('Alpha one');
    expect(screen.queryByRole('separator', { name: 'Resize the session list' })).toBeNull();
    const rail = screen.getByRole('region', { name: 'Sessions' }).closest('main > div') as HTMLElement;
    expect(rail.style.width).toBe('');
    view.unmount();
  });

  it('still hands a phone the whole screen and a way back', async () => {
    window.location.hash = '';
    const view = renderApp({ machines: fleet() });
    restore = view.restore;
    await screen.findByText('Alpha one');
    expect(screen.queryByRole('region', { name: 'No session open' })).toBeNull();
    fireEvent.click(screen.getByText('Alpha one'));
    await screen.findByLabelText('Message Vis');
    expect(screen.getByRole('button', { name: 'Back to sessions' })).toBeVisible();
    expect(screen.getByRole('button', { name: 'Previous session' })).toBeDisabled();
    expect(screen.getByRole('button', { name: 'Next session' })).toBeDisabled();
    await waitFor(() =>
      expect(screen.queryByRole('button', { name: 'Open preferences' })).toBeNull(),
    );
    view.unmount();
  });

  // Regression, user report (paraphrased: the NEW mark sits on a row whose session is
  // already open, and only writing or sending something retires it): the transcript
  // reports the read mark through its OWN gateway client, so the list beside it went on
  // painting the badge until its next poll answered.
  it('retires the NEW mark on the row whose session the pane is showing', async () => {
    const restoreDensity = onADesk();
    // The tests above leave a session in the route; this one starts with none open.
    window.location.hash = '';
    const view = renderApp({
      machines: [
        {
          label: 'laptop',
          sessions: [
            listSession({
              id: 'one',
              title: 'Alpha one',
              root: '/Users/dev/alpha',
              modified_at: Date.parse('2024-05-01T11:00:00Z'),
              turn_count: 6,
              answer_count: 3,
              is_unread: true,
              unread_answers: 2,
            }),
          ],
        },
      ],
    });
    restore = () => {
      view.restore();
      restoreDensity();
    };
    const mark = await screen.findByText('NEW ×2');
    // In the row's ONE status mark, which an idle, read row leaves empty.
    expect(mark.closest('[data-session-status]')).toBeVisible();

    fireEvent.click(screen.getByText('Alpha one'));
    await screen.findByLabelText('Message Vis');
    // Nothing was written and nothing was sent: the conversation on screen is read.
    await waitFor(() => expect(screen.queryByText('NEW ×2')).toBeNull());
    // A read, idle row shows no status mark at all.
    expect(within(screen.getByRole('region', { name: 'Sessions' })).queryByText('IDLE')).toBeNull();
    view.unmount();
  });
});

// Regression: a change of the row commands dropped the early read, and no test saw it.
it('asks for a session with the press on its row, and not again with the click', async () => {
  window.location.hash = '';
  const view = renderApp({ machines: fleet() });
  restore = view.restore;
  const [row] = await screen.findAllByText('Alpha one');
  const asked = () => view.requests.filter(({ route, query }) => route === 'session' && query.include);
  expect(asked()).toHaveLength(0);
  fireEvent.pointerDown(row!, { button: 0, pointerType: 'touch' });
  await waitFor(() => expect(asked()).toHaveLength(1));
  fireEvent.pointerUp(row!);
  fireEvent.click(row!);
  await waitFor(() => expect(location.hash).toContain('one'));
  await waitFor(() => expect(document.querySelector('textarea, [contenteditable]')).toBeInTheDocument());
  expect(asked()).toHaveLength(1);
});
